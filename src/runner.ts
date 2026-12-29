/**
 * Runs steps as R processes. A full ExWAS can take an hour, longer than any
 * MCP call should block, so runs are detached by default: analysis.R writes
 * its own status.json, and `sync` folds finished runs back into the manifest.
 */
import { spawn } from "child_process";
import fs from "fs";
import path from "path";
import { rEnv } from "./config.js";
import { dataFingerprint } from "./fingerprint.js";
import { nowIso, type RunRecord, type Step, type StudyManifest, type StudyStore } from "./study.js";

export interface StartOptions {
  reason: RunRecord["reason"];
  wait: boolean;
}

function pidAlive(pid: number | undefined): boolean {
  if (!pid) return false;
  try {
    process.kill(pid, 0);
    return true;
  } catch {
    return false;
  }
}

function archiveOutput(store: StudyStore, m: StudyManifest, step: Step): void {
  const prev = store.lastRun(step, "done");
  const out = store.outputDir(m, step);
  if (!prev || !fs.existsSync(out) || fs.readdirSync(out).length === 0) return;
  const dest = path.join(store.stepDir(m, step), "history", prev.run_id);
  fs.mkdirSync(path.dirname(dest), { recursive: true });
  if (!fs.existsSync(dest)) fs.renameSync(out, dest);
  else fs.rmSync(out, { recursive: true, force: true });
  fs.mkdirSync(out, { recursive: true });
}

export function isRunning(step: Step): boolean {
  const r = step.runs[step.runs.length - 1];
  return !!r && r.status === "running";
}

export async function startRun(store: StudyStore, m: StudyManifest, step: Step, opts: StartOptions): Promise<RunRecord> {
  if (isRunning(step)) throw new Error(`${step.id} is already running (pid ${step.runs[step.runs.length - 1].pid}).`);
  const cfg = store.cfg;
  if (!cfg.nhanesDb) throw new Error("No NHANES database found. Set EXWAS_STUDIO_NHANES_DB or EXWAS_STUDIO_DATA_DIR.");
  if (step.type === "atlas_seed" && !cfg.atlasDb) throw new Error("No atlas summary database found. Set EXWAS_STUDIO_ATLAS_DB or EXWAS_STUDIO_DATA_DIR.");

  let sourceRunId: string | undefined;
  if (step.type === "evidence" && !cfg.evidenceDir && !cfg.ctdDir) throw new Error("Neither the Evidence Atlas parquet nor the CTD parquet was found. Build the atlas with exposomeql's `npm run atlas-etl` (into <data dir>/exposomeatlas/parquet) and CTD with `npx tsx scripts/ctd-etl.ts` (into <data dir>/ctd/parquet), or set EXWAS_STUDIO_EVIDENCE_DIR / EXWAS_STUDIO_CTD_DIR.");
  if (step.type === "literature_check" && !cfg.evidenceDir) throw new Error("The Evidence Atlas parquet was not found. Build it with exposomeql's `npm run atlas-etl` (into <data dir>/exposomeatlas/parquet) or set EXWAS_STUDIO_EVIDENCE_DIR.");
  if (step.type === "replication" || step.type === "evidence" || step.type === "literature_check") {
    const src = store.getStep(m, String(step.params.source_step_id));
    const srcRun = store.lastRun(src, "done");
    if (!srcRun) throw new Error(`${step.type} needs ${src.id} to have finished first.`);
    sourceRunId = srcRun.run_id;
  }

  archiveOutput(store, m, step);
  const dir = store.stepDir(m, step);
  fs.rmSync(path.join(dir, "status.json"), { force: true });
  const run: RunRecord = {
    run_id: `${step.id}-${new Date().toISOString().replace(/[-:]/g, "").replace(/\..*/, "")}`,
    reason: opts.reason,
    started_at: nowIso(),
    status: "running",
    data_fingerprint: dataFingerprint(cfg),
    engine_sha256: store.engineSha(m),
    stats_version: store.statsVersion(m, step.type),
    source_run_id: sourceRunId,
  };

  const logFd = fs.openSync(path.join(dir, "log.txt"), "w");
  const child = spawn(cfg.rscript, [path.join(dir, "analysis.R")], {
    cwd: dir,
    env: rEnv(cfg),
    detached: !opts.wait,
    stdio: ["ignore", logFd, logFd],
  });
  run.pid = child.pid;
  // keeps an idle Mac awake until the step ends (not with the lid closed)
  if (process.platform === "darwin" && child.pid) spawn("/usr/bin/caffeinate", ["-i", "-w", String(child.pid)], { stdio: "ignore", detached: true }).on("error", () => {}).unref();
  step.runs.push(run);
  store.journal(m, "run", `${step.id} started (${opts.reason}); data ${run.data_fingerprint.nhanes?.name ?? "?"}.`);
  store.save(m);

  const finished = new Promise<void>((resolve) => {
    child.on("error", (err) => {
      run.status = "failed";
      run.error = `could not start ${cfg.rscript}: ${err.message}`;
      resolve();
    });
    child.on("exit", () => resolve());
  });

  if (!opts.wait) {
    child.unref();
    fs.closeSync(logFd);
    // spawn errors (e.g. Rscript missing) fire asynchronously; give them a tick
    await Promise.race([finished, new Promise((r) => setTimeout(r, 300))]);
    if (run.status === "failed") store.save(m);
    return run;
  }
  await finished;
  fs.closeSync(logFd);
  syncStep(store, m, step);
  store.save(m);
  return run;
}

/** Fold status.json of a running step back into its run record. */
export function syncStep(store: StudyStore, m: StudyManifest, step: Step): boolean {
  const run = step.runs[step.runs.length - 1];
  if (!run || run.status !== "running") return false;
  const dir = store.stepDir(m, step);
  const statusFile = path.join(dir, "status.json");
  let st: { state?: string; error?: string; at?: string } = {};
  if (fs.existsSync(statusFile)) {
    try {
      st = JSON.parse(fs.readFileSync(statusFile, "utf8"));
    } catch {
      /* partially written; try again later */
    }
  }
  if (st.state === "done" || st.state === "failed") {
    run.status = st.state;
    run.finished_at = nowIso();
    if (st.error) run.error = st.error;
    store.journal(m, "run", `${step.id} ${st.state}${st.error ? `: ${st.error}` : ""}.`);
    return true;
  }
  if (!pidAlive(run.pid)) {
    run.status = "failed";
    run.finished_at = nowIso();
    run.error = run.error ?? `R process ended without writing a status; see ${path.join(dir, "log.txt")}`;
    store.journal(m, "run", `${step.id} failed: ${run.error}`);
    return true;
  }
  return false;
}

export function syncStudy(store: StudyStore, m: StudyManifest): StudyManifest {
  let changed = false;
  for (const s of m.steps) changed = syncStep(store, m, s) || changed;
  if (changed) store.save(m);
  return m;
}

export function logTail(store: StudyStore, m: StudyManifest, step: Step, lines = 8): string {
  const f = path.join(store.stepDir(m, step), "log.txt");
  if (!fs.existsSync(f)) return "";
  const all = fs.readFileSync(f, "utf8").trimEnd().split("\n");
  return all.slice(-lines).join("\n");
}

/** Resolve when the step's latest run is no longer running (used by the CLI). */
export async function waitForStep(store: StudyStore, id: string, stepId: string, pollMs = 5000): Promise<StudyManifest> {
  for (;;) {
    const m = syncStudy(store, store.load(id));
    if (!isRunning(store.getStep(m, stepId))) return m;
    await new Promise((r) => setTimeout(r, pollMs));
  }
}
