/**
 * Deaths as phenotypes, on the synthetic NHANES fixture (test/engine/make_fixture.R).
 * Needs Rscript with nhanespewas installed; skipped otherwise.
 */
import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { loadConfig } from "../config.js";
import { renderManuscript } from "../paper.js";
import { loadMeta, summarizeStep } from "../results.js";
import { startRun } from "../runner.js";
import { Studio } from "../studio.js";
import type { StudyManifest } from "../study.js";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..");
const hasR = spawnSync("Rscript", ["-e", "library(nhanespewas)"], { stdio: "ignore" }).status === 0;

test("mortality studies on the fixture", { skip: !hasR && "Rscript + nhanespewas not available", timeout: 900_000 }, async () => {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "exwas-studio-"));
  const data = path.join(tmp, "data");
  execFileSync("Rscript", [path.join(ROOT, "test", "engine", "make_fixture.R"), data], { stdio: "ignore" });
  const studio = new Studio(loadConfig({ ...process.env, EXWAS_STUDIO_DATA_DIR: data, EXWAS_STUDIO_HOME: path.join(tmp, "studies"), EXWAS_STUDIO_CORES: "1" }));

  // deaths as phenotypes: planted effects are cadmium on cancer death (log HR 0.6 per SD) and nothing else
  const finish = async (study: StudyManifest, type: any, params: Record<string, unknown>) => {
    const { step } = await studio.addAnalysis(study, { type, title: `${type} deaths`, rationale: "test", prespecified: true, params, run: false });
    await startRun(studio.store, study, step, { reason: "initial", wait: true });
    const last = studio.store.lastRun(step)!;
    assert.equal(last.status, "done", `${type}: ${last.error}`);
    return step;
  };
  assert.equal((await studio.findVariable("death from cancer", "phenotype"))[0].variable, "MORT_CANCER");
  const { m: all } = await studio.newStudy({ anchorType: "phenotype", variable: "MORT_ALL" });
  assert.equal(all.primary_model, 2);
  assert.ok(Math.abs(summarizeStep(studio.store, all, all.steps[0])!.top[0].hazard_ratio! - Math.exp(0.3)) < 1e-6, "seeded from the pre-computed scan");
  const { m: can, seed: canScan } = await studio.newStudy({ anchorType: "phenotype", variable: "MORT_CANCER" });
  assert.equal(canScan.type, "scan", "no pre-computed scan for this cause in the fixture");
  while (studio.store.lastRun(studio.store.getStep(studio.study(can.id), canScan.id))!.status === "running") await new Promise((r) => setTimeout(r, 1000));
  const cm = studio.study(can.id);
  const hit = (step: any, v: string, model: number, study = cm) => loadMeta(studio.store, study, step).find((r) => r.model_number === model && (r.exposure === v || r.phenotype === v) && r.term.startsWith("expo"))!;
  assert.equal(studio.store.lastRun(cm.steps[0])!.status, "done", studio.store.lastRun(cm.steps[0])!.error);
  for (const v of [2, 6]) assert.ok(Math.abs(hit(cm.steps[0], "LBXBCD", v).estimate - 0.6) < 2.5 * hit(cm.steps[0], "LBXBCD", v).std_error, JSON.stringify(hit(cm.steps[0], "LBXBCD", v)));
  assert.ok(hit(cm.steps[0], "LBXBPB", 1).p_value < 0.01 && hit(cm.steps[0], "LBXBPB", 2).p_value > 0.01, "lead is confounded by age only");
  assert.ok(Number(hit(cm.steps[0], "LBXBCD", 2).n_events) > 200 && hit(cm.steps[0], "LBXBCD", 2).k === 6);
  const lag = await finish(cm, "sensitivity", { exclude_first_years: 2, extra_covariates: ["LBXCOT"], models: [2] });
  assert.ok(Number(hit(lag, "LBXBCD", 2).n_events) < Number(hit(cm.steps[0], "LBXBCD", 2).n_events));
  const q4 = loadMeta(studio.store, cm, await finish(cm, "dose_response", { targets: ["LBXBCD"], models: [2] }));
  assert.deepEqual(q4.map((r) => r.term).sort(), ["expoq2", "expoq3", "expoq4"]);
  assert.ok(q4.find((r) => r.term === "expoq4")!.estimate > q4.find((r) => r.term === "expoq2")!.estimate);
  const bySex = await finish(cm, "stratified", { models: [2], strata: [{ label: "men", criteria: "RIAGENDR == 1" }, { label: "women", criteria: "RIAGENDR == 2" }], null_splits: 3 });
  const hs = studio.store.readOutput<any[]>(cm, bySex, "heterogeneity")!.find((r) => r.exposure === "LBXBCD");
  assert.ok(hs.p_heterogeneity > 0.001 && hs.stratum_slopes.split(";").every((x: string) => Number(x) > 0.3), JSON.stringify(hs));
  const half = await finish(cm, "replication", { source_step_id: cm.steps[0].id, discovery: ["A", "C", "E"], replication: ["B", "D", "F"] });
  assert.ok((summarizeStep(studio.store, cm, half)!.extra!.replicated as any[]).some((r) => r.target === "LBXBCD"));
  const manD = await studio.manhattan(cm, cm.steps[0], { rankBy: "r2", draw: true });
  assert.equal(manD.data.lead, "LBXBCD");
  assert.ok(manD.data.n_with_r >= 4 && manD.data.points[0].effect === "log_hr" && manD.data.points[0].r2! > 0);
  assert.ok(fs.existsSync((await studio.figure(cm, cm.steps[0], { kind: "volcano" })).png) && fs.existsSync((await studio.figure(cm, cm.steps[0], { kind: "forest" })).png));
  const paperD = fs.readFileSync(renderManuscript(studio.store, cm).file, "utf8");
  assert.match(paperD, /Cox proportional hazards/);
  assert.match(paperD, /HR \(95% CI\)/);
  assert.doesNotMatch(paperD, /linear regression \(R package/);
  // the reverse view: a PheWAS covers deaths, beside the measured phenotypes
  const { m: cdm } = await studio.newStudy({ anchorType: "exposure", variable: "LBXBCD" });
  const cdScan = await finish(cdm, "scan", { models: [2] });
  const rowsCd = loadMeta(studio.store, cdm, cdScan);
  assert.ok(hit(cdScan, "MORT_CANCER", 2, cdm).p_value < 1e-6 && hit(cdScan, "MORT_HEART", 2, cdm).p_value > 0.001, JSON.stringify(rowsCd));
  assert.ok(rowsCd.some((r) => r.phenotype === "LBXGLU" && r.effect !== "log_hr"));
  assert.ok((await studio.manhattan(cdm, cdScan, { order: "category", draw: true })).data.points.some((x) => x.group === "mortality"));
});
