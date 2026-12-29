/**
 * End-to-end test against the synthetic NHANES fixture (test/engine/make_fixture.R).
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
import { renderManuscript, writeSection } from "../paper.js";
import { compareMeta, loadMeta, summarizeStep } from "../results.js";
import { startRun } from "../runner.js";
import { Studio } from "../studio.js";
import { createWebServer } from "../web.js";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..");
const hasPyDuck = spawnSync("python3", ["-c", "import duckdb"], { stdio: "ignore" }).status === 0;
const hasR = spawnSync("Rscript", ["-e", "library(nhanespewas)"], { stdio: "ignore" }).status === 0;

test("full study lifecycle on the fixture", { skip: !hasR && "Rscript + nhanespewas not available", timeout: 900_000 }, async () => {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "exwas-studio-"));
  const data = path.join(tmp, "data");
  execFileSync("Rscript", [path.join(ROOT, "test", "engine", "make_fixture.R"), data], { stdio: "ignore" });
  if (hasPyDuck) execFileSync("python3", [path.join(ROOT, "test", "engine", "make_evidence_fixture.py"), path.join(data, "exposomeatlas", "parquet")], { stdio: "ignore" });
  const cfg = loadConfig({ ...process.env, EXWAS_STUDIO_DATA_DIR: data, EXWAS_STUDIO_HOME: path.join(tmp, "studies"), EXWAS_STUDIO_CORES: "1" });
  const studio = new Studio(cfg);

  // catalog
  const hits = await studio.findVariable("cadmium", "exposure");
  assert.equal(hits[0].variable, "LBXBCD");

  // ExWAS study in adults with diabetes
  const { m } = await studio.newStudy({ anchorType: "phenotype", variable: "LBXGLU", criteria: "DIQ010 == 1 & RIDAGEYR >= 20", populationLabel: "adults with diabetes" });
  assert.equal(m.population.criteria, "DIQ010 == 1 & RIDAGEYR >= 20");
  const seed = summarizeStep(studio.store, m, m.steps[0]);
  assert.equal(seed?.top[0].target, "LBXBCD");

  const run = async (type: any, title: string, params: Record<string, unknown>) => {
    const { step } = await studio.addAnalysis(m, { type, title, rationale: "test", prespecified: true, params, run: false });
    await startRun(studio.store, m, step, { reason: "initial", wait: true });
    const last = studio.store.lastRun(step)!;
    assert.equal(last.status, "done", `${step.id} ${type} failed: ${last.error}\n${fs.readFileSync(path.join(studio.store.stepDir(m, step), "log.txt"), "utf8").slice(-1500)}`);
    return step;
  };

  // inclusion criteria with a criteria variable from another table (DIQ010)
  const scan = await run("scan", "ExWAS in adults with diabetes", { models: [1, 6], min_n_after: 80 });
  const scanSum = summarizeStep(studio.store, m, scan)!;
  assert.equal(scanSum.top[0].target, "LBXBCD");
  const samples = JSON.parse(fs.readFileSync(path.join(studio.store.outputDir(m, scan), "samples.json"), "utf8"));
  assert.ok(samples.every((s: any) => s.n_after_criteria < s.n_merged / 4), "criteria should restrict the sample");
  assert.ok(samples.filter((s: any) => s.unit === "F").every((s: any) => s.n_after_criteria > 50), "cycle F must use DIQ_F, not the P_DIQ decoy");

  // replication by cycle
  const rep = await run("replication", "Discovery A-C, replication D-F", { source_step_id: scan.id, discovery: ["A", "B", "C"], replication: ["D", "E", "F"] });
  const repSum = summarizeStep(studio.store, m, rep)!;
  assert.equal(typeof repSum.extra!.n_discovered, "number");

  // stratified by sex (sex is dropped as an adjuster within strata)
  const strat = await run("stratified", "By sex", { models: [6], strata: [{ label: "men", criteria: "RIAGENDR == 1" }, { label: "women", criteria: "RIAGENDR == 2" }], min_n_after: 30, null_splits: 5 });
  assert.deepEqual((summarizeStep(studio.store, m, strat)!.extra!.strata as string[]).sort(), ["men", "women"]);
  const het = studio.store.readOutput<any[]>(m, studio.store.getStep(m, strat.id), "heterogeneity")!;
  const hetCd = het.find((r) => r.exposure === "LBXBCD" && Number(r.model_number) === 6);
  const nul = summarizeStep(studio.store, m, studio.store.getStep(m, strat.id))!.extra!.null_calibration as any;
  assert.ok(nul && nul.n_splits === 5 && nul.null_share_p05 >= 0 && nul.null_share_p05 <= 1 && nul.empirical_p > 0, JSON.stringify(nul));
  assert.ok(String(hetCd?.stratum_slope_ses ?? "").split(";").length === 2, JSON.stringify(hetCd));
  assert.ok(hetCd && hetCd.method === "interaction" && hetCd.p_heterogeneity > 0 && hetCd.p_heterogeneity <= 1 && hetCd.df > 0, JSON.stringify(het.slice(0, 3)));

  // sensitivity on the scan's hits, dose-response and vibration
  const sens = await run("sensitivity", "Adjust for cotinine", { targets_from: { step_id: scan.id, filter: "fdr" }, extra_covariates: ["LBXCOT"], models: [6], min_n_after: 80 });
  assert.ok((sens.params.targets as string[]).includes("LBXBCD"));
  const dose = await run("dose_response", "Quartiles", { targets: ["LBXBCD"], models: [6], min_n_after: 80 });
  assert.ok(loadMeta(studio.store, m, dose).some((r) => r.term === "expoq4"));
  const vib = await run("vibration", "All models", { targets: ["LBXBCD", "LBXBPB"], min_n_after: 80 });
  assert.equal(new Set(loadMeta(studio.store, m, vib).map((r) => r.model_number)).size, 9);

  // literature triangulation (Exposome Evidence Atlas)
  if (hasPyDuck) {
    // a study-local 'related outcome' map row: glucose -> type 2 diabetes
    const mapFile = path.join(studio.store.dir(m.id), "engine", "evidence_entity_map.csv");
    const mapOrig = fs.readFileSync(mapFile, "utf8");
    fs.appendFileSync(mapFile, "LBXGLU,EAO-0003,related,test only\n");
    const ev = await run("evidence", "Literature evidence for hits", { source_step_id: scan.id, filter: "fdr" });
    fs.writeFileSync(mapFile, mapOrig);
    const evs = summarizeStep(studio.store, m, ev)!;
    const cov = evs.extra!.coverage as Record<string, number>;
    assert.equal(Object.values(cov).reduce((a, b) => a + b, 0), evs.extra!.n_targets);
    assert.ok(Number(evs.extra!.n_atlas_can_answer) >= 1, JSON.stringify(evs.extra));
    assert.equal(Number(evs.extra!.n_atlas_can_answer) + Number(evs.extra!.n_not_covered), evs.extra!.n_targets);
    // related-outcome literature is reported, but never counted as papers or support
    const rel = (evs.extra!.related_outcome_literature as any[]).find((r) => r.target === "LBXBCD");
    assert.ok(rel && rel.papers === 1 && rel.external_papers === 1, JSON.stringify(evs.extra));
    assert.equal(evs.extra!.n_externally_supported, 1, JSON.stringify(evs.extra));
    const row = (evs.extra!.evidence as any[])[0];
    assert.equal(row.target, "LBXBCD");
    assert.equal(row.papers, 4); // includes the NHANES-based paper; nhanes_atlas layer excluded
    assert.equal(row.external_label, "partial");

    // CTD: mechanism for the same hits (cadmium is curated for hyperglycaemia; lead only inferred)
    const ctd = evs.extra!.ctd as any;
    assert.ok(ctd, JSON.stringify(evs.extra));
    const cd = (ctd.links as any[]).find((r) => r.target === "LBXBCD");
    assert.equal(cd.link, "curated chemical-disease link");
    assert.equal(cd.ctd_chemical, "Cadmium");
    assert.match(cd.curated_diseases, /Hyperglycemia/);
    assert.doesNotMatch(cd.curated_diseases, /Kidney|Neoplasms/); // other diseases of the chemical are not this pair's
    assert.equal(cd.genes, 2); // human genes only
    assert.match(cd.top_genes, /^MT1A/); // most interactions first
    assert.match(cd.top_pathways, /Metallothioneins/);
    assert.doesNotMatch(cd.top_pathways, /Not enriched/);
    assert.equal(ctd.n_curated, 1);
    const lead = (ctd.links as any[]).find((r) => r.target === "LBXBPB");
    if (lead) assert.equal(lead.link, "inferred link only (shared genes)");
    // a hit whose exposure CTD does not know is "not looked up", never "no link"
    assert.ok((ctd.not_looked_up as any[]).every((r) => /not in the CTD chemical map|no CTD disease term/.test(r.reason)));

    // a phenotype with no CTD disease term: the chemical context, not a crash and not "no link"
    const ctdMap = path.join(studio.store.dir(m.id), "engine", "ctd_phenotype_map.csv");
    const mapKeep = fs.readFileSync(ctdMap, "utf8");
    fs.writeFileSync(ctdMap, mapKeep.split("\n").filter((l) => !l.startsWith("LBXGLU")).join("\n"));
    const noTerm = await run("evidence", "CTD without a disease term", { source_step_id: scan.id, filter: "fdr" });
    fs.writeFileSync(ctdMap, mapKeep);
    const nt = summarizeStep(studio.store, m, noTerm)!.extra!.ctd as any;
    assert.equal(nt.error, undefined, JSON.stringify(nt));
    assert.equal(nt.n_curated, 0);
    assert.ok(nt.n_cannot_answer >= 1);
    const ctx = (nt.chemical_context as any[]).find((r) => r.target === "LBXBCD");
    assert.equal(ctx.diseases_curated_for_this_chemical, 4); // the whole chemical, not this phenotype
    assert.match(ctx.examples, /Kidney Diseases/);
    assert.ok((nt.not_looked_up as any[]).every((r) => /no CTD disease term/.test(r.reason)));

    // the reverse lookup: start from the literature, report what the scan says, nulls included
    fs.appendFileSync(mapFile, "LBXGLU,EAO-0003,related,test only\nLBXBPB,EAX-0001,same,a second NHANES variable for one published exposure\n");
    const lit = await run("literature_check", "What this scan says about published findings", { source_step_id: scan.id });
    const ls = summarizeStep(studio.store, m, lit)!;
    const lx = ls.extra!;
    // three non-NHANES glucose papers plus one related-outcome paper; the NHANES-based one is excluded
    assert.equal(lx.n_published_findings, 4, JSON.stringify(lx));
    assert.equal((lx.verdicts as Record<string, number>)["this scan finds an association where the paper reported none"], 1, JSON.stringify(lx)); // the paper reported no association; this scan does
    const all = [...(lx.same_direction as any[]), ...(lx.opposite_direction as any[]), ...(lx.null_here as any[]), ...(lx.found_here_not_in_the_paper as any[]), ...(lx.both_null as any[])];
    assert.equal(all.length, 4, JSON.stringify(lx)); // every published finding got an estimate from this scan
    assert.ok(all.every((r) => r.nhanes_variable === "LBXBCD" && r.this_scan && typeof r.this_scan.p_value === "number"), JSON.stringify(all));
    assert.ok(all.some((r) => r.related_outcome === "y"), JSON.stringify(all)); // the related outcome is labelled, not silently mixed in
    assert.equal(Object.values(lx.verdicts as Record<string, number>).reduce((a, b) => a + b, 0), 4);
    // one published finding measured by two NHANES variables gets ONE verdict, from the better-measured one
    assert.ok(all.every((r) => r.other_variables_for_this_exposure && /LBXBPB/.test(r.other_variables_for_this_exposure)), JSON.stringify(all[0]));
    assert.equal(new Set(all.map((r) => r.published_in + r.published)).size, all.length);
    // with NHANES-based papers kept, the fourth glucose paper comes back too
    const litAll = await run("literature_check", "Published findings including NHANES papers", { source_step_id: scan.id, include_nhanes_papers: true });
    assert.equal(summarizeStep(studio.store, m, litAll)!.extra!.n_published_findings, 4 + 1);
    fs.writeFileSync(mapFile, mapOrig);

    // CTD alone, on a machine without the Evidence Atlas export
    const atlasFile = path.join(data, "exposomeatlas", "parquet", "atlas_associations.parquet");
    fs.renameSync(atlasFile, atlasFile + ".hidden");
    const noAtlas = new Studio(loadConfig({ ...process.env, EXWAS_STUDIO_DATA_DIR: data, EXWAS_STUDIO_HOME: path.join(tmp, "studies"), EXWAS_STUDIO_CORES: "1" }));
    assert.equal(noAtlas.cfg.evidenceDir, null);
    assert.ok(noAtlas.cfg.ctdDir);
    const mn = noAtlas.study(m.id);
    const { step: ctdOnly } = await noAtlas.addAnalysis(mn, { type: "evidence", title: "CTD only", rationale: "test", prespecified: true, params: { source_step_id: scan.id, filter: "fdr" }, run: true });
    const co = summarizeStep(noAtlas.store, mn, noAtlas.store.getStep(noAtlas.study(m.id), ctdOnly.id))!;
    fs.renameSync(atlasFile + ".hidden", atlasFile);
    assert.equal((co.extra!.ctd as any).n_curated, 1, JSON.stringify(co.extra));
    assert.equal(co.extra!.n_atlas_can_answer, 0);
  }

  // figures
  const fig = await studio.figure(m, scan, { kind: "forest" });
  assert.ok(fs.existsSync(fig.png));
  // Manhattan: lead first, r within the step's population, groups contiguous, cache keyed to the run
  const man = await studio.manhattan(m, scan, { draw: true });
  assert.ok(fs.statSync(man.png!).size > 10_000 && fs.existsSync(man.pdf!));
  const at = (t: string, d = man.data) => d.points.find((p) => p.target === t)!;
  assert.equal(man.data.lead, "LBXBCD");
  assert.equal(at("LBXBCD").x_correlation, 1);
  assert.equal(at("LBXBCD").r, 1);
  assert.ok(Math.abs(at("LBXBPB").r!) < 0.25, "independent exposures");
  assert.ok(at("LBXBPB").n_pairs! < 6000 * 0.2, "r uses the diabetes sub-population only");
  assert.ok(at("LBXBCD").r2! > at("URXMEP").r2!);
  assert.equal(at("URXMEP").group, "phthalates");
  for (const g of man.data.groups) assert.ok(man.data.points.filter((p) => p.axis_group === g.group).every((p) => p.x_category >= g.from && p.x_category <= g.to));
  // r must not depend on the current sample-size file, only on what the step used
  const emptySizes = path.join(tmp, "sizes.csv");
  fs.writeFileSync(emptySizes, "pvarname,evarname,n,e_table_name,p_table_name\nBMXBMI,LBXPFOA,900,X,Y\n");
  const other = new Studio({ ...cfg, sampleSizeFile: emptySizes });
  assert.equal(at("LBXBPB", (await other.manhattan(m, scan, {})).data).r, at("LBXBPB").r);
  assert.ok((await studio.manhattan(m, m.steps[0], {})).data.n_with_r >= 4, "the atlas seed gets correlations too");
  const led = await studio.manhattan(m, scan, { lead: "LBXCOT", order: "category", rankBy: "r2", draw: true });
  assert.equal(at("LBXCOT", led.data).x_correlation, 1);
  assert.equal(led.data.lead_is_top, false);
  await assert.rejects(() => studio.manhattan(m, strat, {}), /choose a stratum/);
  assert.equal((await studio.manhattan(m, strat, { stratum: "women" })).data.points.length > 0, true);

  // the local page's server
  const web = createWebServer(cfg);
  await new Promise<void>((r) => web.listen(0, "127.0.0.1", r));
  const base = `http://127.0.0.1:${(web.address() as { port: number }).port}`;
  try {
    assert.match(await (await fetch(base)).text(), /<title>exwas-studio/);
    const got = (await (await fetch(`${base}/api/studies/${m.id}/${scan.id}/manhattan`)).json()) as typeof man.data;
    assert.equal(got.lead, "LBXBCD");
    assert.equal((await fetch(`${base}/api/studies`, { method: "POST", headers: { origin: "http://evil.example" } })).status, 403);
    assert.equal((await fetch(`${base}/api/studies/..%2F..%2Fetc/s01/manhattan`)).status, 404);
    assert.equal((await fetch(`${base}/api/studies/${m.id}/${scan.id}/manhattan?lead=../x`)).status, 400);
  } finally {
    web.close();
    web.closeAllConnections();
  }

  const conc = await studio.figure(m, scan, { kind: "concordance", compareStep: m.steps[0] });
  assert.ok(fs.existsSync(conc.pdf));

  // living manuscript
  writeSection(studio.store, m, "results", "We found {{s02.n_fdr}} association(s); cadmium β = {{s02.hit.LBXBCD.estimate|2}} (p = {{s02.hit.LBXBCD.p|p}}). {{s03.n_replicated}} replicated. {{s99.nothing}}");
  const r = renderManuscript(studio.store, m);
  const text = fs.readFileSync(r.file, "utf8");
  assert.deepEqual(r.unresolved, ["s99.nothing"]);
  assert.match(text, new RegExp(`We found ${scanSum.n_fdr05} association`));
  assert.match(text, /### Statistical analysis/);
  assert.match(text, /adults with diabetes/);

  // refresh: nothing changed
  let report = await studio.refresh(m, { checkOnly: true, force: false });
  assert.ok(report.every((x) => x.action === "up to date"), JSON.stringify(report));

  // simulate a data refresh: a newer NHANES build appears in the data dir
  fs.copyFileSync(path.join(data, "nhanes_fixture.sqlite"), path.join(data, "nhanes_fixture_v2.sqlite"));
  execFileSync("sqlite3", [path.join(data, "nhanes_fixture_v2.sqlite"), "PRAGMA user_version = 2;"], { stdio: "ignore" });
  const cfg2 = loadConfig({ ...process.env, EXWAS_STUDIO_DATA_DIR: data, EXWAS_STUDIO_HOME: path.join(tmp, "studies"), EXWAS_STUDIO_CORES: "1" });
  assert.match(cfg2.nhanesDb!, /v2/);
  const studio2 = new Studio(cfg2);
  const m2 = studio2.study(m.id);
  report = await studio2.refresh(m2, { checkOnly: true, force: false });
  assert.ok(report.filter((x) => x.action === "stale").length >= 6, JSON.stringify(report));
  report = await studio2.refresh(m2, { checkOnly: false, force: false });
  assert.ok(report.filter((x) => x.action === "re-run").length >= 6, JSON.stringify(report));
  const changes = fs.readFileSync(path.join(studio2.store.dir(m.id), "CHANGES.md"), "utf8");
  assert.match(changes, /refresh/);
  assert.ok(fs.existsSync(path.join(studio2.store.stepDir(m2, studio2.store.getStep(m2, scan.id)), "history")));
  const cmp = compareMeta(m2, loadMeta(studio2.store, m2, studio2.store.getStep(m2, scan.id)), loadMeta(studio2.store, m2, studio2.store.getStep(m2, scan.id)), 6);
  assert.equal(cmp.correlation === null || cmp.correlation > 0.99, true);

  // engine pinning: nothing to upgrade; a changed pinned engine makes steps stale
  assert.equal(studio2.upgradeEngine(m2).changed, false);
  // an edit that does not touch the statistics leaves every step up to date
  const pinned = path.join(studio2.store.dir(m.id), "engine", "studio_engine.R");
  fs.appendFileSync(pinned, "\n# local edit\n");
  report = await studio2.refresh(m2, { checkOnly: true, force: false });
  assert.ok(report.every((x) => x.action !== "stale"), JSON.stringify(report));
  // bumping the scan statistics version makes scan-family steps stale, not the atlas seed or evidence
  fs.writeFileSync(pinned, fs.readFileSync(pinned, "utf8").replace(/scan = (\d+)L/, (_s, n) => `scan = ${Number(n) + 1}L`));
  report = await studio2.refresh(m2, { checkOnly: true, force: false });
  const statsStale = report.filter((x) => x.reasons.some((r) => r.startsWith("engine statistics updated")));
  assert.ok(statsStale.length >= 4, JSON.stringify(report));
  assert.ok(statsStale.every((x) => !["atlas_seed", "evidence", "replication"].includes(x.type)), JSON.stringify(report));
  assert.equal(studio2.upgradeEngine(m2).changed, true);

  // PheWAS (reverse) study for cotinine
  const { m: p } = await studio2.newStudy({ anchorType: "exposure", variable: "LBXCOT" });
  const { step: pscan } = await studio2.addAnalysis(p, { type: "scan", title: "PheWAS", rationale: "test", prespecified: true, params: { models: [6], mortality: false }, run: false });
  await startRun(studio2.store, p, pscan, { reason: "initial", wait: true });
  const ps = summarizeStep(studio2.store, p, pscan)!;
  assert.equal(ps.top[0].target, "BMXBMI");
  assert.ok(ps.top[0].estimate < 0);
  const { step: prep } = await studio2.addAnalysis(p, { type: "replication", title: "A-C vs D-F", rationale: "test", prespecified: true, params: { source_step_id: pscan.id, discovery: ["A", "B", "C"], replication: ["D", "E", "F"] }, run: true });
  const prs = summarizeStep(studio2.store, p, studio2.store.getStep(p, prep.id))!;
  assert.equal(prs.extra!.n_replicated, 1, JSON.stringify(prs.extra));
  if (hasPyDuck) {
    const { step: pev } = await studio2.addAnalysis(p, { type: "evidence", title: "Literature", rationale: "test", prespecified: true, params: { source_step_id: pscan.id }, run: true });
    const pes = summarizeStep(studio2.store, p, studio2.store.getStep(p, pev.id))!;
    assert.equal(pes.extra!.n_externally_supported, 1, JSON.stringify(pes.extra)); // cotinine via the manual entity map
  }

  // "people like me": exposure ranges for a demographic profile
  const { m: prof, step: prStep } = await studio2.newProfileStudy({ profile: { age: 60, sex: "male" }, wait: true });
  assert.equal(studio2.store.lastRun(studio2.store.getStep(prof, prStep.id))?.status, "done", fs.readFileSync(path.join(studio2.store.stepDir(prof, prStep), "log.txt"), "utf8").slice(-1500));
  const prSum = summarizeStep(studio2.store, prof, studio2.store.getStep(prof, prStep.id))!;
  assert.equal((prSum.extra!.coverage as any).estimated, 4, JSON.stringify(prSum.extra));
  assert.equal(prSum.extra!.compared_with, "everyone");
  const higher = prSum.extra!.higher_than_reference as any[];
  assert.equal(higher[0].exposure, "LBXBPB", JSON.stringify(prSum.extra)); // planted: lead rises with age, higher in men
  assert.ok(higher[0].fold_vs_reference > 1.1 && higher[0].p05 < higher[0].median && higher[0].median < higher[0].p95);
  await assert.rejects(studio2.addAnalysis(prof, { type: "scan", title: "x", rationale: "x", prespecified: true, params: {}, run: false }));
  // a restricted reference population (pregnant women), one exposure, more cycles
  const { m: pg, step: pgs } = await studio2.newProfileStudy({ profile: { age: 30, sex: "female" }, criteria: "RIDEXPRG == 1", populationLabel: "pregnant women", targets: ["LBXBPB"], recentCycles: 6, minFitN: 60 });
  const pgRun = studio2.store.lastRun(studio2.store.getStep(pg, pgs.id))!;
  assert.equal(pgRun.status, "done", pgRun.error);
  assert.equal((summarizeStep(studio2.store, pg, studio2.store.getStep(pg, pgs.id))!.extra!.ranges as any[])[0].exposure, "LBXBPB");
  assert.match(renderManuscript(studio2.store, studio2.study(prof.id)).file, /manuscript\.md$/);
});
