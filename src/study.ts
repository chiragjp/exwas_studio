/**
 * Study store. A study is a folder:
 *
 *   <studiesDir>/<study-id>/
 *     study.json              manifest: anchor, population, steps, runs, journal
 *     engine/                 pinned copy of the R engine (sha recorded per run)
 *     steps/s01-atlas-seed/
 *       params.json           the step's full specification
 *       analysis.R            the exact script that produced output/ (runnable)
 *       output/               meta.csv/json, per_unit.csv/json, run_info.json, ...
 *       status.json           written by analysis.R (running / done / failed)
 *       log.txt               R log of the latest run
 *       history/<run-id>/     outputs of earlier runs, kept for diffs
 *     figures/  paper/  CHANGES.md  run_all.R  README.md
 *
 * Everything is plain files so a study can be zipped, put in git, attached to
 * a paper's supplement, and re-run with nothing but R and the data.
 */
import { createHash } from "crypto";
import fs from "fs";
import path from "path";
import type { StudioConfig } from "./config.js";
import type { DataFingerprint } from "./fingerprint.js";

export type AnchorType = "phenotype" | "exposure" | "profile";

/** A demographic profile ("people like me"): age and sex required. */
export interface Profile {
  age: number;
  sex: "male" | "female";
  ethnicity?: "mexican_american" | "other_hispanic" | "non_hispanic_white" | "non_hispanic_black" | "other";
  pir?: number;
  label?: string;
}

export function profileLabel(p: Profile): string {
  if (p.label) return p.label;
  const eth = p.ethnicity ? `${p.ethnicity.replace(/_/g, " ").replace("non hispanic", "non-Hispanic")} ` : "";
  return `${p.age}-year-old ${eth}${p.sex}${p.pir !== undefined ? `, income-to-poverty ratio ${p.pir}` : ""}`;
}

export type StepType =
  | "atlas_seed"
  | "scan"
  | "replication"
  | "stratified"
  | "sensitivity"
  | "dose_response"
  | "vibration"
  | "evidence"
  | "literature_check"
  | "ranges";

export interface RunRecord {
  run_id: string;
  reason: "initial" | "rerun" | "refresh";
  started_at: string;
  finished_at?: string;
  status: "running" | "done" | "failed";
  pid?: number;
  data_fingerprint: DataFingerprint;
  engine_sha256: string;
  /** Statistics version of the step's family in the pinned engine (see STUDIO_STATS_VERSION). */
  stats_version?: number;
  source_run_id?: string;
  error?: string;
}

export interface Step {
  id: string; // s01, s02, ...
  slug: string;
  type: StepType;
  title: string;
  rationale: string;
  prespecified: boolean;
  /** The chat question that this step was run for. */
  asked?: string;
  created_at: string;
  params: Record<string, unknown>;
  runs: RunRecord[];
}

export interface JournalEntry {
  at: string;
  kind: "created" | "step" | "run" | "refresh" | "note" | "paper";
  text: string;
}

export interface StudyManifest {
  schema: 1;
  id: string;
  title: string;
  question: string;
  created_at: string;
  source: "nhanes";
  anchor: { type: AnchorType; variable: string; description?: string; profile?: Profile };
  population: { label: string; criteria: string };
  primary_model: number;
  /** Step whose results are the paper's primary scan (Table 1, rigor checks). Default: the latest unrestricted scan. */
  primary_step?: string;
  steps: Step[];
  journal: JournalEntry[];
}

/** Mortality outcomes (r/studio_mortality.R): estimates are log hazard ratios from Cox models. */
export const isMortality = (variable: string): boolean => /^MORT_[A-Z]+$/.test(variable);

export const nowIso = (): string => new Date().toISOString();

export function slugify(s: string, max = 40): string {
  return s
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-+|-+$/g, "")
    .slice(0, max)
    .replace(/-+$/g, "") || "step";
}

/** Identifies the statistics of an engine folder: the engine and, where present, the mortality models. */
export function engineHash(dir: string): string {
  const h = createHash("sha256").update(fs.readFileSync(path.join(dir, "studio_engine.R")));
  const deaths = path.join(dir, "studio_mortality.R");
  if (fs.existsSync(deaths)) h.update(fs.readFileSync(deaths));
  return h.digest("hex");
}

/** Validate an inclusion-criteria expression before it reaches R. */
export function validateCriteria(criteria: string): string | null {
  if (!criteria.trim()) return null;
  if (!/^[A-Za-z0-9_ .()<>=!&|%,+*/-]*$/.test(criteria)) return "criteria may only use variable names, numbers, comparisons (== != < <= > >=), & | !, %in%, c(), is.na(), parentheses";
  const fnCalls = criteria.match(/[A-Za-z_.][A-Za-z0-9_.]*\s*\(/g) ?? [];
  for (const f of fnCalls) {
    const name = f.replace(/\s*\($/, "");
    if (!["c", "is.na", "abs"].includes(name)) return `function ${name}() is not allowed in criteria (allowed: c, is.na, abs)`;
  }
  const pct = criteria.match(/%[^%]*%/g) ?? [];
  for (const p of pct) if (p !== "%in%") return `operator ${p} is not allowed in criteria`;
  if (/(^|[^=!<>])=($|[^=])/.test(criteria)) return "use == for comparison, not =";
  let depth = 0;
  for (const ch of criteria) {
    if (ch === "(") depth++;
    if (ch === ")") depth--;
    if (depth < 0) return "unbalanced parentheses";
  }
  if (depth !== 0) return "unbalanced parentheses";
  return null;
}

export class StudyStore {
  constructor(public cfg: StudioConfig) {
    fs.mkdirSync(cfg.studiesDir, { recursive: true });
  }

  dir(id: string): string {
    return path.join(this.cfg.studiesDir, id);
  }

  stepDir(m: StudyManifest, step: Step): string {
    return path.join(this.dir(m.id), "steps", `${step.id}-${step.slug}`);
  }

  list(): StudyManifest[] {
    if (!fs.existsSync(this.cfg.studiesDir)) return [];
    return fs
      .readdirSync(this.cfg.studiesDir)
      .filter((d) => fs.existsSync(path.join(this.cfg.studiesDir, d, "study.json")))
      .map((d) => this.load(d))
      .sort((a, b) => b.created_at.localeCompare(a.created_at));
  }

  exists(id: string): boolean {
    return fs.existsSync(path.join(this.dir(id), "study.json"));
  }

  load(id: string): StudyManifest {
    const f = path.join(this.dir(id), "study.json");
    if (!fs.existsSync(f)) throw new Error(`No study named "${id}". Use study_list to see studies.`);
    return JSON.parse(fs.readFileSync(f, "utf8")) as StudyManifest;
  }

  save(m: StudyManifest): void {
    const f = path.join(this.dir(m.id), "study.json");
    const tmp = f + ".tmp";
    fs.writeFileSync(tmp, JSON.stringify(m, null, 2));
    fs.renameSync(tmp, f);
  }

  journal(m: StudyManifest, kind: JournalEntry["kind"], text: string): void {
    m.journal.push({ at: nowIso(), kind, text });
  }

  uniqueId(base: string): string {
    let id = base;
    let i = 2;
    while (this.exists(id)) id = `${base}-${i++}`;
    return id;
  }

  create(opts: {
    anchorType: AnchorType;
    variable: string;
    description?: string;
    title?: string;
    question?: string;
    criteria?: string;
    populationLabel?: string;
    primaryModel?: number;
    profile?: Profile;
  }): StudyManifest {
    const criteria = opts.criteria?.trim() ?? "";
    const err = validateCriteria(criteria);
    if (err) throw new Error(`Invalid inclusion criteria: ${err}`);
    const kind = opts.anchorType === "phenotype" ? "exwas" : opts.anchorType === "exposure" ? "phewas" : "ranges";
    const popSlug = opts.populationLabel ? `-${slugify(opts.populationLabel, 20)}` : criteria ? "-restricted" : "";
    const id = this.uniqueId(`${kind}-${opts.variable.toLowerCase()}${popSlug}`);
    const dir = this.dir(id);
    for (const sub of ["engine", "steps", "figures", "paper"]) fs.mkdirSync(path.join(dir, sub), { recursive: true });
    this.pinEngine(dir);
    const label = opts.anchorType === "phenotype" ? "ExWAS" : opts.anchorType === "exposure" ? "PheWAS" : "Exposure ranges";
    const m: StudyManifest = {
      schema: 1,
      id,
      title: opts.title ?? `${label} ${opts.anchorType === "profile" ? "for a" : "of"} ${opts.description ?? opts.variable}${opts.populationLabel ? ` in ${opts.populationLabel}` : ""}`,
      question: opts.question ?? "",
      created_at: nowIso(),
      source: "nhanes",
      anchor: { type: opts.anchorType, variable: opts.variable, description: opts.description, ...(opts.profile ? { profile: opts.profile } : {}) },
      population: { label: opts.populationLabel ?? (criteria ? "restricted sample" : "all NHANES participants"), criteria },
      // deaths depend strongly on income and education, so mortality studies adjust for them by default
      primary_model: opts.primaryModel ?? (opts.anchorType === "phenotype" && isMortality(opts.variable) ? 2 : 6),
      steps: [],
      journal: [],
    };
    this.journal(m, "created", `Study created: ${m.title}. Anchor ${opts.anchorType} ${opts.variable}; population: ${m.population.label}${criteria ? ` (${criteria})` : ""}.`);
    this.save(m);
    this.writeRunAll(m);
    return m;
  }

  /** Copy the engine into the study so the study is self-contained. */
  pinEngine(studyDir: string): void {
    for (const f of fs.readdirSync(this.cfg.engineDir)) {
      if (f.endsWith(".R") || f.endsWith(".csv")) fs.copyFileSync(path.join(this.cfg.engineDir, f), path.join(studyDir, "engine", f));
    }
  }

  /** STUDIO_STATS_VERSION of the pinned engine, by step family. Runs from before it existed count as 1. */
  statsVersion(m: StudyManifest, type: StepType): number {
    return statsVersionFrom(fs.readFileSync(path.join(this.dir(m.id), "engine", "studio_engine.R"), "utf8"), type);
  }

  /** Studies pinned before mortality outcomes existed cannot run them until their engine is upgraded. */
  hasMortality(m: StudyManifest): boolean {
    return fs.existsSync(path.join(this.dir(m.id), "engine", "studio_mortality.R")) && fs.readFileSync(path.join(this.dir(m.id), "engine", "studio_engine.R"), "utf8").includes("studio_mortality.R");
  }

  /** Studies pinned before the CTD lookup existed cannot run it until their engine is upgraded. */
  hasCtd(m: StudyManifest): boolean {
    return fs.existsSync(path.join(this.dir(m.id), "engine", "studio_ctd.R")) && fs.readFileSync(path.join(this.dir(m.id), "engine", "studio_engine.R"), "utf8").includes("studio_ctd.R");
  }

  engineSha(m: StudyManifest): string {
    return engineHash(path.join(this.dir(m.id), "engine"));
  }

  addStep(
    m: StudyManifest,
    s: { type: StepType; title: string; rationale: string; prespecified: boolean; params: Record<string, unknown> },
  ): Step {
    const n = m.steps.length + 1;
    const step: Step = {
      id: `s${String(n).padStart(2, "0")}`,
      slug: slugify(s.title),
      type: s.type,
      title: s.title,
      rationale: s.rationale,
      prespecified: s.prespecified,
      ...(this.cfg.question ? { asked: this.cfg.question } : {}),
      created_at: nowIso(),
      params: s.params,
      runs: [],
    };
    const full = {
      type: s.type,
      step_id: step.id,
      anchor_type: m.anchor.type,
      anchor: m.anchor.variable,
      ...s.params,
    } as Record<string, unknown>;
    // The study population applies to every recomputed step unless the step
    // explicitly overrides it.
    if (!["atlas_seed", "replication", "evidence", "literature_check"].includes(s.type) && full.criteria === undefined && m.population.criteria) {
      full.criteria = m.population.criteria;
    }
    if (this.cfg.cores && full.cores === undefined) full.cores = this.cfg.cores;
    step.params = full;
    m.steps.push(step);
    const dir = this.stepDir(m, step);
    fs.mkdirSync(path.join(dir, "output"), { recursive: true });
    fs.writeFileSync(path.join(dir, "params.json"), JSON.stringify(full, null, 2));
    fs.writeFileSync(path.join(dir, "analysis.R"), analysisScript(m, step));
    this.journal(m, "step", `${step.id} added (${step.type}, ${step.prespecified ? "pre-specified" : "exploratory"}): ${step.title}. Rationale: ${step.rationale}`);
    this.save(m);
    this.writeRunAll(m);
    return step;
  }

  getStep(m: StudyManifest, idOrSlug: string): Step {
    const s = m.steps.find((x) => x.id === idOrSlug || x.slug === idOrSlug || `${x.id}-${x.slug}` === idOrSlug);
    if (!s) throw new Error(`Study ${m.id} has no step "${idOrSlug}". Steps: ${m.steps.map((x) => x.id).join(", ") || "(none)"}`);
    return s;
  }

  lastRun(step: Step, status?: RunRecord["status"]): RunRecord | undefined {
    const runs = status ? step.runs.filter((r) => r.status === status) : step.runs;
    return runs[runs.length - 1];
  }

  outputDir(m: StudyManifest, step: Step): string {
    return path.join(this.stepDir(m, step), "output");
  }

  readOutput<T = Record<string, unknown>[]>(m: StudyManifest, step: Step, name: string): T | null {
    const f = path.join(this.outputDir(m, step), `${name}.json`);
    if (!fs.existsSync(f)) return null;
    const txt = fs.readFileSync(f, "utf8").trim();
    if (!txt) return null;
    const v = JSON.parse(txt);
    // jsonlite writes an empty data frame as {} or []
    if (v && !Array.isArray(v) && typeof v === "object" && Object.keys(v).length === 0) return [] as unknown as T;
    return v as T;
  }

  writeRunAll(m: StudyManifest): void {
    const lines = [
      "# run_all.R: re-run every step of this study, in order, from the raw data.",
      `# Study: ${m.title}`,
      "# Requires: R with nhanespewas, survey, survival, dplyr, tidyr, purrr, jsonlite, DBI, RSQLite.",
      "# Set EXWAS_STUDIO_NHANES_DB (and EXWAS_STUDIO_ATLAS_DB for the atlas seed) before running:",
      "#   EXWAS_STUDIO_NHANES_DB=/path/nhanes_031725.sqlite EXWAS_STUDIO_ATLAS_DB=/path/pe_summary_stats_01_2025.sqlite Rscript run_all.R",
      "",
      "args <- commandArgs(trailingOnly = FALSE)",
      'here <- dirname(normalizePath(sub("^--file=", "", args[grep("^--file=", args)][1])))',
      "",
      ...m.steps.map((s) => `system2("Rscript", file.path(here, "steps", "${s.id}-${s.slug}", "analysis.R"))  # ${s.type}: ${s.title.replace(/\n/g, " ")}`),
      "",
    ];
    fs.writeFileSync(path.join(this.dir(m.id), "run_all.R"), lines.join("\n"));
  }
}

export function analysisScript(m: StudyManifest, step: Step): string {
  const wrap = (s: string) => s.replace(/\s+/g, " ").trim();
  return `# ${step.id}: ${wrap(step.title)}
# Study:      ${m.id} (${wrap(m.title)})
# Step type:  ${step.type} (${step.prespecified ? "pre-specified" : "exploratory"})
# Rationale:  ${wrap(step.rationale)}
#
# This file is the exact script exwas-studio ran to produce ./output.
# Parameters are in ./params.json; the statistics are in ../../engine/studio_engine.R.
# To reproduce:
#   EXWAS_STUDIO_NHANES_DB=/path/to/nhanes.sqlite \\
#   EXWAS_STUDIO_ATLAS_DB=/path/to/pe_summary_stats.sqlite \\
#   Rscript ${path.join("steps", `${step.id}-${step.slug}`, "analysis.R")}

args <- commandArgs(trailingOnly = FALSE)
step_dir <- dirname(normalizePath(sub("^--file=", "", args[grep("^--file=", args)][1])))
source(file.path(step_dir, "..", "..", "engine", "studio_engine.R"))

status_file <- file.path(step_dir, "status.json")
write_status <- function(state, extra = list()) {
  jsonlite::write_json(c(list(state = state, pid = Sys.getpid(), at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), extra),
                       status_file, auto_unbox = TRUE)
}
write_status("running")
ok <- tryCatch({ studio_run_step(step_dir); TRUE },
               error = function(e) { write_status("failed", list(error = conditionMessage(e))); message("ERROR: ", conditionMessage(e)); FALSE })
if (ok) write_status("done")
quit(status = if (ok) 0 else 1)
`;
}

export function statsFamily(type: StepType): "atlas_seed" | "scan" | "stratified" | "replication" | "evidence" | "literature_check" | "ranges" {
  return type === "atlas_seed" || type === "replication" || type === "evidence" || type === "literature_check" || type === "ranges" || type === "stratified" ? type : "scan";
}

export function statsVersionFrom(engineSource: string, type: StepType): number {
  const block = /STUDIO_STATS_VERSION\s*<-\s*list\(([^)]*)\)/.exec(engineSource);
  if (!block) return 1;
  const fam = statsFamily(type);
  const m = new RegExp(`\\b${fam}\\s*=\\s*(\\d+)`).exec(block[1]);
  return m ? Number(m[1]) : 1;
}
