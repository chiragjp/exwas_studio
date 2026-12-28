/**
 * The service layer shared by the MCP server and the CLI.
 */
import { spawn } from "child_process";
import { createHash } from "crypto";
import fs from "fs";
import path from "path";
import { rEnv, type StudioConfig } from "./config.js";
import { changedInputs, dataFingerprint, shortFingerprint } from "./fingerprint.js";
import { renderManuscript } from "./paper.js";
import { compareMeta, chooseModel, loadMeta, type MetaRow } from "./results.js";
import { isRunning, startRun, syncStudy } from "./runner.js";
import { isMortality, nowIso, profileLabel, slugify, engineHash, statsFamily, StudyStore, type Profile, validateCriteria, type AnchorType, type Step, type StepType, type StudyManifest } from "./study.js";

export interface CatalogEntry {
  variable: string;
  kind: "phenotype" | "exposure";
  description?: string | null;
  category?: string | null;
  subcategory?: string | null;
  n_partners?: number;
  max_n?: number;
  n_cycles?: number;
  first_year?: number;
  last_year?: number;
  /** Mortality outcomes: linked deaths. */
  n_deaths?: number;
}

export interface ManhattanPoint {
  target: string;
  term: string;
  description: string | null;
  estimate: number;
  std_error: number;
  p: number;
  p_fdr: number | null;
  logp: number;
  r2: number | null;
  /** "log_hr" when the estimate is a log hazard ratio (mortality). */
  effect?: string | null;
  n_events?: number | null;
  k: number | null;
  group: string;
  /** The group's label on the category axis: `group`, or "other" when it is very small. */
  axis_group: string;
  /** Spearman r with the lead; null when too few people have both. */
  r: number | null;
  n_pairs: number | null;
  x_correlation: number;
  x_category: number;
}

export interface ManhattanData {
  model: number;
  rank_by: "p" | "r2";
  lead: string;
  lead_is_top: boolean;
  /** Why this variable leads, in words. */
  lead_rule: string;
  anchor_type: AnchorType;
  n_variables: number;
  n_with_r: number;
  criteria: string;
  fdr_line: number | null;
  groups: Array<{ group: string; group_order: number; from: number; to: number }>;
  points: ManhattanPoint[];
  source_run?: string;
}

export function runR(cfg: StudioConfig, script: string, args: string[], cwd?: string): Promise<{ code: number; log: string }> {
  return new Promise((resolve) => {
    const child = spawn(cfg.rscript, [script, ...args], { env: rEnv(cfg), cwd });
    let log = "";
    child.stdout.on("data", (d) => (log += d));
    child.stderr.on("data", (d) => (log += d));
    child.on("error", (e) => resolve({ code: 127, log: `could not start ${cfg.rscript}: ${e.message}` }));
    child.on("exit", (code) => resolve({ code: code ?? 1, log }));
  });
}

export class Studio {
  store: StudyStore;
  current: string | null = null;
  private catalogCache: CatalogEntry[] | null = null;

  constructor(public cfg: StudioConfig) {
    this.store = new StudyStore(cfg);
  }

  // ---------------------------------------------------------------- catalog
  async catalog(): Promise<CatalogEntry[]> {
    if (this.catalogCache) return this.catalogCache;
    const fp = dataFingerprint(this.cfg);
    const tag = `${fp.nhanes?.sha256_head_tail.slice(0, 12) ?? "none"}-${fp.sample_size?.sha256_head_tail.slice(0, 8) ?? "pkg"}`;
    const dir = path.join(this.cfg.studiesDir, ".catalog");
    const file = path.join(dir, `catalog-v2-${tag}.json`);
    if (!fs.existsSync(file)) {
      if (!this.cfg.nhanesDb) throw new Error("No NHANES database configured (EXWAS_STUDIO_NHANES_DB or EXWAS_STUDIO_DATA_DIR).");
      fs.mkdirSync(dir, { recursive: true });
      const r = await runR(this.cfg, path.join(this.cfg.engineDir, "studio_catalog.R"), [file]);
      if (r.code !== 0 || !fs.existsSync(file)) throw new Error(`Building the variable catalog failed:\n${r.log.slice(-2000)}`);
    }
    this.catalogCache = JSON.parse(fs.readFileSync(file, "utf8")) as CatalogEntry[];
    return this.catalogCache;
  }

  async findVariable(query: string, kind?: "phenotype" | "exposure", limit = 15): Promise<CatalogEntry[]> {
    return searchCatalog(await this.catalog(), query, kind, limit);
  }

  async describe(variable: string, kind: "phenotype" | "exposure"): Promise<CatalogEntry | undefined> {
    return (await this.catalog()).find((c) => c.variable === variable && c.kind === kind);
  }

  // ---------------------------------------------------------------- studies
  study(id?: string): StudyManifest {
    const sid = id ?? this.current;
    if (!sid) throw new Error("No study is open. Use study_new or study_open first.");
    const m = syncStudy(this.store, this.store.load(sid));
    this.current = m.id;
    return m;
  }

  async newStudy(opts: {
    anchorType: Exclude<AnchorType, "profile">;
    variable: string;
    title?: string;
    question?: string;
    criteria?: string;
    populationLabel?: string;
    primaryModel?: number;
  }): Promise<{ m: StudyManifest; seed: Step }> {
    const variable = opts.variable.trim().toUpperCase();
    const entry = await this.describe(variable, opts.anchorType).catch(() => undefined);
    if (!entry) {
      const near = await this.findVariable(opts.variable, opts.anchorType, 5).catch(() => []);
      throw new Error(`${variable} is not a ${opts.anchorType} in the atlas catalog.${near.length ? ` Did you mean: ${near.map((n) => `${n.variable} (${n.description})`).join("; ")}?` : ""}`);
    }
    const m = this.store.create({ ...opts, variable, description: entry.description ?? undefined });
    this.current = m.id;
    if (isMortality(variable)) {
      // The atlas has no deaths, and the mortality tables stored for exposomeql hold false hits from
      // rarely detected chemicals (p < 1e-100 on a constant), so start with a scan
      const { step } = await this.addAnalysis(m, {
        type: "scan",
        title: `Full scan, ${m.population.label}`,
        rationale: "Starting point: the scan of every exposure, run from the individual-level data.",
        prespecified: true,
        params: {},
        run: true,
      });
      return { m: this.study(m.id), seed: step };
    }
    const seed = this.store.addStep(m, {
      type: "atlas_seed",
      title: `Atlas ${opts.anchorType === "phenotype" ? "ExWAS" : "PheWAS"} for ${variable}`,
      rationale: "Starting point: the published exposome-phenome atlas estimates for the anchor variable (all participants).",
      prespecified: true,
      params: { models: [1, 2, 3, 4, 5, 6, 7, 8, 9] },
    });
    await startRun(this.store, m, seed, { reason: "initial", wait: true });
    return { m: this.study(m.id), seed };
  }

  /** Translate a typed analysis request into step params. */
  buildParams(m: StudyManifest, type: StepType, p: Record<string, any>): Record<string, unknown> {
    const out: Record<string, unknown> = {};
    const copy = (k: string) => p[k] !== undefined && p[k] !== null && (out[k] = p[k]);
    ["models", "series", "targets", "criteria", "extra_covariates", "min_n", "min_n_after", "quantile_breaks", "cores", "min_events", "exclude_first_years"].forEach(copy);
    const deaths = (m.anchor.type === "phenotype" && isMortality(m.anchor.variable)) || (m.anchor.type === "exposure" && ((p.targets as string[] | undefined) ?? []).some(isMortality));
    if (deaths && !this.store.hasMortality(m)) throw new Error("This study was created before mortality outcomes existed. Upgrade its engine first (study_upgrade_engine).");
    if (typeof out.criteria === "string") {
      const err = validateCriteria(out.criteria);
      if (err) throw new Error(`Invalid criteria: ${err}`);
      if (m.population.criteria && p.combine_with_population !== false) out.criteria = `(${m.population.criteria}) & (${out.criteria})`;
    }
    if (p.targets_from) {
      const src = this.store.getStep(m, p.targets_from.step_id);
      const rows = loadMeta(this.store, m, src);
      if (!rows.length) throw new Error(`${src.id} has no results yet; run it before taking targets from it.`);
      const model = chooseModel(m, rows, p.targets_from.model);
      const thr = p.targets_from.filter ?? "fdr";
      const sel = rows.filter((r) => r.model_number === model).filter((r) => (thr === "fdr" ? (r.p_fdr ?? 1) < 0.05 : thr === "bonferroni" ? (r.p_bonferroni ?? 1) < 0.05 : r.p_value < 0.05));
      const vars = [...new Set(sel.map((r) => (m.anchor.type === "phenotype" ? r.exposure : r.phenotype)))];
      if (!vars.length) throw new Error(`${src.id} has no ${thr} hits in model ${model} to carry forward.`);
      out.targets = vars;
      out.targets_from = { step_id: src.id, model, filter: thr, n: vars.length };
    }
    // a PheWAS covers deaths too, unless it is limited to chosen phenotypes
    if (m.anchor.type === "exposure" && !out.targets && ["scan", "sensitivity", "dose_response", "vibration", "stratified"].includes(type) && this.store.hasMortality(m)) out.mortality = p.mortality !== false;
    switch (type) {
      case "scan":
        break;
      case "sensitivity":
        if (!out.extra_covariates && !p.criteria && !p.exclude_first_years) throw new Error("A sensitivity step needs extra_covariates, criteria and/or (for deaths) exclude_first_years.");
        break;
      case "dose_response":
        out.quantile = true;
        if (!out.quantile_breaks) out.quantile_breaks = [0, 0.25, 0.5, 0.75, 1];
        break;
      case "vibration":
        out.models = p.models ?? [1, 2, 3, 4, 5, 6, 7, 8, 9];
        break;
      case "stratified": {
        if (!Array.isArray(p.strata) || p.strata.length < 2) throw new Error("A stratified step needs at least two strata, each {label, criteria}.");
        for (const s of p.strata) {
          const err = validateCriteria(String(s.criteria ?? ""));
          if (err || !s.criteria) throw new Error(`Invalid criteria for stratum ${s.label}: ${err ?? "empty"}`);
        }
        out.strata = p.strata;
        if (p.heterogeneity_method === "cochran") out.heterogeneity_method = "cochran";
        if (p.null_splits) out.null_splits = Math.min(200, Math.max(0, Math.round(p.null_splits)));
        if (p.null_model) out.null_model = p.null_model;
        if (p.min_variation !== undefined) out.min_variation = p.min_variation;
        break;
      }
      case "replication": {
        const src = this.store.getStep(m, p.source_step_id);
        if (!["scan", "sensitivity", "vibration"].includes(src.type)) throw new Error(`Replication splits the cycles of a scan; ${src.id} is a ${src.type} step.`);
        if (!p.discovery?.length || !p.replication?.length) throw new Error("Replication needs discovery and replication cycle lists, e.g. A-D vs E-J.");
        const overlap = (p.discovery as string[]).filter((u) => (p.replication as string[]).includes(u));
        if (overlap.length) throw new Error(`Cycles ${overlap.join(", ")} are in both discovery and replication.`);
        out.source_step_id = src.id;
        out.source_step = `${src.id}-${src.slug}`;
        out.discovery = p.discovery;
        out.replication = p.replication;
        out.fdr = p.fdr ?? 0.05;
        out.replication_alpha = p.replication_alpha ?? 0.05;
        break;
      }
      case "evidence": {
        const src = this.store.getStep(m, p.source_step_id);
        if (["replication", "evidence"].includes(src.type)) throw new Error(`Evidence triangulates the hits of a scan-type step; ${src.id} is ${src.type}.`);
        delete out.targets_from;
        out.source_step_id = src.id;
        out.source_step = `${src.id}-${src.slug}`;
        out.filter = p.filter ?? "fdr";
        out.model = p.source_model ?? chooseModel(m, loadMeta(this.store, m, src));
        out.max_targets = p.max_targets ?? 100;
        if (p.related_outcomes === false) out.related_outcomes = false;
        break;
      }
      case "literature_check": {
        const src = this.store.getStep(m, p.source_step_id);
        if (["replication", "evidence", "literature_check", "ranges"].includes(src.type)) throw new Error(`The literature check reads a scan's estimates; ${src.id} is ${src.type}.`);
        if (m.anchor.type !== "phenotype") throw new Error("The literature check starts from the literature on an anchor phenotype; this study is anchored on an exposure.");
        delete out.targets_from;
        delete out.targets;
        out.source_step_id = src.id;
        out.source_step = `${src.id}-${src.slug}`;
        out.model = p.source_model ?? chooseModel(m, loadMeta(this.store, m, src));
        out.alpha = p.alpha ?? 0.05;
        if (p.related_outcomes === false) out.related_outcomes = false;
        if (p.include_nhanes_papers) out.include_nhanes_papers = true;
        break;
      }
      case "ranges": {
        const prof = (p.profile ?? m.anchor.profile) as Profile | undefined;
        if (!prof || typeof prof.age !== "number" || !["male", "female"].includes(prof.sex)) throw new Error("A ranges step needs a profile with at least age (years) and sex ('male' or 'female').");
        if (prof.age < 1 || prof.age > 85) throw new Error("Profile age must be between 1 and 85 (NHANES top-codes age at 80 or 85).");
        out.profile = prof;
        out.recent_cycles = p.recent_cycles ?? 2;
        if (p.min_fit_n) out.min_fit_n = p.min_fit_n;
        if (p.atlas_model) out.atlas_model = p.atlas_model;
        delete out.models;
        break;
      }
      default:
        throw new Error(`Unknown analysis type ${type}`);
    }
    return out;
  }

  async addAnalysis(m: StudyManifest, a: { type: StepType; title: string; rationale: string; prespecified: boolean; params: Record<string, any>; run: boolean; wait?: boolean }) {
    if (m.anchor.type === "profile" && a.type !== "ranges") throw new Error("A profile study holds exposure-range steps only; start an ExWAS or PheWAS study for association analyses.");
    const raw = { ...a.params };
    if (a.type === "ranges" && raw.category && !raw.targets) raw.targets = await this.exposuresInCategory(String(raw.category));
    const params = this.buildParams(m, a.type, raw);
    const step = this.store.addStep(m, { type: a.type, title: a.title, rationale: a.rationale, prespecified: a.prespecified, params });
    // splitting a mortality scan fits its Cox models again
    const refits = a.type === "replication" && loadMeta(this.store, m, this.store.getStep(m, String(params.source_step_id))).some((r) => r.effect === "log_hr");
    const quick = (a.type === "replication" && !refits) || a.type === "evidence" || a.type === "literature_check" || (a.type === "ranges" && Array.isArray(params.targets) && params.targets.length <= 60);
    if (a.run) await startRun(this.store, m, step, { reason: "initial", wait: a.wait ?? quick });
    return { m: this.study(m.id), step };
  }

  /** Exposures whose atlas category or subcategory matches (case-insensitive substring), e.g. "metals", "pfas", "phthalates". */
  async exposuresInCategory(category: string): Promise<string[]> {
    const cat = await this.catalog();
    const c = category.toLowerCase();
    const hits = cat.filter((e) => e.kind === "exposure" && [e.category, e.subcategory].some((x) => (x ?? "").toLowerCase().includes(c)));
    if (!hits.length) {
      const cats = [...new Set(cat.filter((e) => e.kind === "exposure").flatMap((e) => [e.category, e.subcategory]).filter(Boolean))].sort();
      throw new Error(`No exposures in category "${category}". Categories: ${cats.join(", ")}`);
    }
    return hits.map((e) => e.variable);
  }

  /** "People like me": a study whose anchor is a demographic profile; starts with the exposure ranges for it. */
  async newProfileStudy(opts: { profile: Profile; criteria?: string; populationLabel?: string; targets?: string[]; category?: string; recentCycles?: number; minFitN?: number; wait?: boolean; title?: string }) {
    const label = profileLabel(opts.profile);
    const m = this.store.create({
      anchorType: "profile",
      variable: slugify(label, 30),
      description: label,
      title: opts.title,
      criteria: opts.criteria,
      populationLabel: opts.populationLabel,
      profile: opts.profile,
    });
    this.current = m.id;
    const { m: m2, step } = await this.addAnalysis(m, {
      type: "ranges",
      title: `Exposure ranges for a ${label}${opts.category ? ` (${opts.category})` : ""}`,
      rationale: "Starting point: the survey-weighted distribution of each exposure for people with this profile.",
      prespecified: true,
      params: { targets: opts.targets, category: opts.category, recent_cycles: opts.recentCycles, min_fit_n: opts.minFitN },
      run: true,
      wait: opts.wait,
    });
    return { m: m2, step };
  }

  // ---------------------------------------------------------------- refresh
  async refresh(m: StudyManifest, opts: { checkOnly: boolean; force: boolean; log?: (s: string) => void }) {
    const log = opts.log ?? (() => {});
    const now = dataFingerprint(this.cfg);
    const report: Array<{ step: string; type: string; reasons: string[]; action: string; comparison?: ReturnType<typeof compareMeta> }> = [];
    for (const step of m.steps) {
      const last = this.store.lastRun(step, "done");
      if (!last) {
        report.push({ step: step.id, type: step.type, reasons: [], action: isRunning(step) ? "running" : "never completed; skipped" });
        continue;
      }
      const reasons = changedInputs(step.type, last.data_fingerprint, now).map((k) => `${k} data changed (${last.data_fingerprint[k]?.name ?? "none"} → ${now[k]?.name ?? "none"})`);
      if (step.type === "replication" || step.type === "evidence") {
        const src = this.store.getStep(m, String(step.params.source_step_id));
        const srcRun = this.store.lastRun(src, "done");
        if (srcRun && srcRun.run_id !== last.source_run_id) reasons.push(`source ${src.id} was re-run`);
      }
      // Only a change to the statistics (a bumped STUDIO_STATS_VERSION) makes a step stale;
      // engine edits that cannot change numbers (docs, messages, other step families) do not.
      const statsNow = this.store.statsVersion(m, step.type);
      const statsThen = last.stats_version ?? 1;
      if (statsThen !== statsNow) reasons.push(`engine statistics updated (${statsFamily(step.type)} v${statsThen} → v${statsNow})`);
      if (opts.force && !reasons.length) reasons.push("forced");
      if (!reasons.length) {
        report.push({ step: step.id, type: step.type, reasons, action: "up to date" });
        continue;
      }
      if (opts.checkOnly) {
        report.push({ step: step.id, type: step.type, reasons, action: "stale" });
        continue;
      }
      log(`${m.id} ${step.id}: re-running (${reasons.join("; ")})`);
      const before = loadMeta(this.store, m, step);
      await startRun(this.store, m, step, { reason: "refresh", wait: true });
      const status = this.store.lastRun(step)?.status ?? "failed";
      const after: MetaRow[] = status === "done" ? loadMeta(this.store, m, step) : [];
      const comparison = before.length && after.length ? compareMeta(m, before, after, chooseModel(m, after)) : undefined;
      report.push({ step: step.id, type: step.type, reasons, action: status === "done" ? "re-run" : `re-run failed: ${this.store.lastRun(step)?.error ?? "see log.txt"}`, comparison });
    }
    if (!opts.checkOnly && report.some((r) => r.action.startsWith("re-run"))) {
      this.writeChanges(m, report, shortFingerprint(now));
      this.store.journal(m, "refresh", `Refresh re-ran ${report.filter((r) => r.action === "re-run").map((r) => r.step).join(", ")}.`);
      this.store.save(m);
      renderManuscript(this.store, m);
    }
    return report;
  }

  private writeChanges(m: StudyManifest, report: Awaited<ReturnType<Studio["refresh"]>>, fp: string) {
    const lines = [`## ${nowIso().slice(0, 10)} refresh`, "", `Data: \`${fp}\``, ""];
    for (const r of report) {
      if (!r.action.startsWith("re-run")) continue;
      lines.push(`- **${r.step}** (${r.type}): ${r.action}; ${r.reasons.join("; ")}.`);
      const c = r.comparison;
      if (c) {
        lines.push(`  - FDR hits ${c.fdr_hits_a} → ${c.fdr_hits_b} (${c.gained.length} gained, ${c.lost.length} lost); estimate correlation ${c.correlation?.toFixed(3) ?? "NA"}; largest change ${c.largest_changes[0] ? `${c.largest_changes[0].target} Δ=${c.largest_changes[0].delta.toFixed(3)}` : "none"}.`);
        if (c.gained.length) lines.push(`  - gained: ${c.gained.map((h) => h.target).join(", ")}`);
        if (c.lost.length) lines.push(`  - lost: ${c.lost.map((h) => h.target).join(", ")}`);
      }
    }
    const f = path.join(this.store.dir(m.id), "CHANGES.md");
    const prev = fs.existsSync(f) ? fs.readFileSync(f, "utf8").replace(/^# Changes\n+/, "") : "";
    fs.writeFileSync(f, `# Changes\n\n${lines.join("\n")}\n\n${prev}`);
  }

  /** Replace the study's pinned engine with the current one, keeping the old copy. */
  upgradeEngine(m: StudyManifest): { changed: boolean; from: string; to: string; backup?: string } {
    const dir = this.store.dir(m.id);
    const from = this.store.engineSha(m);
    const to = engineHash(this.cfg.engineDir);
    const sameFiles = fs.readdirSync(this.cfg.engineDir).filter((f) => /\.(R|csv)$/.test(f)).every((f) => {
      const pinned = path.join(dir, "engine", f);
      return fs.existsSync(pinned) && fs.readFileSync(pinned).equals(fs.readFileSync(path.join(this.cfg.engineDir, f)));
    });
    if (sameFiles) return { changed: false, from, to };
    const backup = path.join(dir, "engine-history", `${from.slice(0, 12)}-${nowIso().slice(0, 10)}`);
    fs.mkdirSync(path.dirname(backup), { recursive: true });
    fs.cpSync(path.join(dir, "engine"), backup, { recursive: true });
    this.store.pinEngine(dir);
    this.store.journal(m, "note", `Engine upgraded ${from.slice(0, 8)} → ${to.slice(0, 8)}; previous engine kept in ${path.relative(dir, backup)}. Steps whose statistics version changed are stale until refreshed.`);
    this.store.save(m);
    return { changed: true, from, to, backup };
  }

  // ---------------------------------------------------------------- manhattan
  /**
   * The numbers behind a Manhattan-style plot (r/studio_manhattan.R), and the PNG/PDF if `draw`.
   * Without `draw`, a file made from the step's latest run is reused.
   */
  async manhattan(m: StudyManifest, step: Step, opts: { model?: number; order?: "correlation" | "category"; rankBy?: "p" | "r2"; lead?: string; stratum?: string; topN?: number; draw?: boolean }) {
    if (["replication", "evidence", "literature_check", "ranges"].includes(step.type)) throw new Error(`A Manhattan plot needs a scan-type step; ${step.id} is a ${step.type} step.`);
    const rows = loadMeta(this.store, m, step);
    if (!rows.length) throw new Error(`${step.id} has no results yet.`);
    const strata = [...new Set(rows.map((r) => r.stratum).filter(Boolean))] as string[];
    if (strata.length && !strata.includes(opts.stratum ?? "")) throw new Error(`${step.id} is stratified; choose a stratum: ${strata.join(", ")}`);
    if (!strata.length && opts.stratum) throw new Error(`${step.id} is not stratified.`);
    const model = chooseModel(m, rows, opts.model);
    const rankBy = opts.rankBy ?? "p";
    const order = opts.order ?? "correlation";
    const figDir = path.join(this.store.dir(m.id), "figures");
    fs.mkdirSync(figDir, { recursive: true });
    const clean = (s: string) => s.replace(/[^A-Za-z0-9_-]/g, "_");
    const base = clean(`${step.id}-manhattan-by-${rankBy}${opts.lead ? `-lead-${opts.lead}` : ""}${opts.stratum ? `-${opts.stratum}` : ""}-m${model}`);
    const name = opts.draw ? `${base}-${order}` : base;
    const dataFile = path.join(figDir, `${base}.data.json`);
    // Figure code, not statistics: every study uses the current copy, and its pinned engine stays as it is.
    const script = path.join(this.store.dir(m.id), "engine", "studio_manhattan.R");
    const current = fs.readFileSync(path.join(this.cfg.engineDir, "studio_manhattan.R"));
    if (!fs.existsSync(script) || !fs.readFileSync(script).equals(current)) fs.writeFileSync(script, current);
    // Everything the numbers depend on: the step's run, the data, and this code.
    const sourceRun = [this.store.lastRun(step, "done")?.run_id ?? "none", shortFingerprint(dataFingerprint(this.cfg)), createHash("sha256").update(current).digest("hex").slice(0, 12)].join("|");
    if (!opts.draw && fs.existsSync(dataFile)) {
      const cached = JSON.parse(fs.readFileSync(dataFile, "utf8")) as ManhattanData;
      if (cached.source_run === sourceRun) return { data: cached, data_file: dataFile, model };
    }
    const spec = {
      step_dir: path.relative(figDir, path.dirname(this.store.outputDir(m, step))),
      model,
      order,
      rank_by: rankBy,
      lead: opts.lead,
      stratum: opts.stratum,
      label_n: opts.topN ?? 10,
      title: `${m.anchor.description ?? m.anchor.variable}: ${step.title}${opts.stratum ? ` (${opts.stratum})` : ""}`,
      source_run: sourceRun,
      data_file: `${base}.data.json`,
      out_base: opts.draw ? name : undefined,
    };
    fs.writeFileSync(path.join(figDir, `${name}.json`), JSON.stringify(spec, null, 2));
    if (opts.draw) fs.writeFileSync(path.join(figDir, `${name}.sh`), `#!/bin/sh\n# Re-draw this figure (needs the NHANES and atlas databases; see run_all.R).\ncd "$(dirname "$0")" && Rscript ../engine/studio_manhattan.R ${name}.json\n`);
    const r = await runR(this.cfg, script, [`${name}.json`], figDir);
    if (r.code !== 0) throw new Error(`Manhattan plot failed:\n${r.log.slice(-1500)}`);
    const data = JSON.parse(fs.readFileSync(dataFile, "utf8")) as ManhattanData;
    return { data, data_file: dataFile, model, ...(opts.draw ? { png: path.join(figDir, `${name}.png`), pdf: path.join(figDir, `${name}.pdf`) } : {}) };
  }

  // ---------------------------------------------------------------- figures
  async figure(m: StudyManifest, step: Step, opts: { kind: "volcano" | "forest" | "concordance"; model?: number; topN?: number; compareStep?: Step; stratum?: string; byStratum?: boolean }) {
    const rows = loadMeta(this.store, m, step);
    if (!rows.length) throw new Error(`${step.id} has no results yet.`);
    const model = chooseModel(m, rows, opts.model);
    const name = `${step.id}-${opts.kind}${opts.compareStep ? `-vs-${opts.compareStep.id}` : ""}${opts.stratum ? `-${opts.stratum}` : ""}-m${model}`.replace(/[^A-Za-z0-9_-]/g, "_");
    const figDir = path.join(this.store.dir(m.id), "figures");
    fs.mkdirSync(figDir, { recursive: true });
    const spec = {
      kind: opts.kind,
      anchor_type: m.anchor.type,
      model,
      top_n: opts.topN ?? 25,
      label_n: 10,
      stratum: opts.stratum ?? null,
      stratum_compare: opts.byStratum ? true : null,
      output_dir: path.relative(figDir, this.store.outputDir(m, step)),
      compare_dir: opts.compareStep ? path.relative(figDir, this.store.outputDir(m, opts.compareStep)) : null,
      compare_label: opts.compareStep ? `${opts.compareStep.id}: ${opts.compareStep.title}` : null,
      self_label: `${step.id}: ${step.title}`,
      title: `${m.anchor.description ?? m.anchor.variable}: ${step.title}`,
      out_base: name,
    };
    const specFile = path.join(figDir, `${name}.json`);
    fs.writeFileSync(specFile, JSON.stringify(spec, null, 2));
    fs.writeFileSync(path.join(figDir, `${name}.sh`), `#!/bin/sh\n# Re-draw this figure from the step's outputs.\ncd "$(dirname "$0")" && Rscript ../engine/studio_figures.R ${name}.json\n`);
    const r = await runR(this.cfg, path.join(this.store.dir(m.id), "engine", "studio_figures.R"), [`${name}.json`], figDir);
    if (r.code !== 0) throw new Error(`Figure failed:\n${r.log.slice(-1500)}`);
    return { png: path.join(figDir, `${name}.png`), pdf: path.join(figDir, `${name}.pdf`), model };
  }
}

export function searchCatalog(cat: CatalogEntry[], query: string, kind?: "phenotype" | "exposure", limit = 15): CatalogEntry[] {
  const q = query.trim().toLowerCase();
  const toks = q.split(/[^a-z0-9]+/).filter((t) => t.length > 1);
  const scored = cat
    .filter((c) => !kind || c.kind === kind)
    .map((c) => {
      const code = c.variable.toLowerCase();
      const hay = `${c.description ?? ""} ${c.category ?? ""} ${c.subcategory ?? ""}`.toLowerCase();
      let s = 0;
      if (code === q) s += 100;
      else if (code.startsWith(q)) s += 40;
      for (const t of toks) {
        if (new RegExp(`\\b${t.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")}`).test(hay)) s += 10;
        else if (hay.includes(t)) s += 4;
      }
      if (toks.length && toks.every((t) => hay.includes(t))) s += 15;
      return { c, s: s + Math.min(5, (c.n_partners ?? 0) / 100) };
    })
    .filter((x) => x.s >= 4)
    .sort((a, b) => b.s - a.s);
  return scored.slice(0, limit).map((x) => x.c);
}
