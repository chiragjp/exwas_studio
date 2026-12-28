/**
 * The living manuscript.
 *
 * - Methods are generated from the manifest and each run's run_info.json, so
 *   they always describe what actually ran.
 * - Prose is written per section (paper/sections/<name>.md). Numbers in prose
 *   are tokens such as {{s02.n_fdr}} or {{s02.hit.LBXBCD.estimate|3}}; render
 *   replaces them with values from the latest outputs. After a data refresh
 *   the same prose re-renders with the new numbers.
 */
import fs from "fs";
import path from "path";
import { chooseModel, fmtNum, fmtP, hitsTableMarkdown, loadMeta, summarizeStep, targetOf, toHit, type MetaRow } from "./results.js";
import { isMortality, type Step, type StudyManifest, type StudyStore } from "./study.js";

export const MODEL_DESCRIPTIONS: Record<number, string> = {
  1: "unadjusted",
  2: "age, age², sex, race/ethnicity, income-to-poverty ratio and education",
  3: "age, age² and sex",
  4: "age and age²",
  5: "sex",
  6: "age, age², sex and race/ethnicity",
  7: "age, age², sex, income-to-poverty ratio and education",
  8: "income-to-poverty ratio and education",
  9: "race/ethnicity",
};

const SERIES_LABEL: Record<string, string> = {
  A: "1999–2000", B: "2001–2002", C: "2003–2004", D: "2005–2006", E: "2007–2008",
  F: "2009–2010", G: "2011–2012", H: "2013–2014", I: "2015–2016", J: "2017–2018",
  K: "2019–2020", L: "2021–2023",
};

const SECTION_ORDER = ["title", "abstract", "introduction", "methods", "results", "discussion", "conclusion", "acknowledgements", "references"];

type Bindings = Map<string, string | number | null>;

function done(store: StudyStore, step: Step): boolean {
  return !!store.lastRun(step, "done");
}

function runInfo(store: StudyStore, m: StudyManifest, step: Step): Record<string, any> | null {
  const f = path.join(store.outputDir(m, step), "run_info.json");
  return fs.existsSync(f) ? JSON.parse(fs.readFileSync(f, "utf8")) : null;
}

function unitsOf(rows: MetaRow[]): string[] {
  const s = new Set<string>();
  for (const r of rows) for (const u of String(r.units ?? "").split(";")) if (u) s.add(u);
  return [...s].sort();
}

/** All tokens available for rendering, from every finished step. */
export function bindings(store: StudyStore, m: StudyManifest): Bindings {
  const b: Bindings = new Map();
  b.set("study.title", m.title);
  b.set("study.anchor", m.anchor.variable);
  b.set("study.anchor_description", m.anchor.description ?? m.anchor.variable);
  b.set("study.population", m.population.label);
  b.set("study.criteria", m.population.criteria || "none");
  for (const step of m.steps) {
    if (!done(store, step)) continue;
    const sum = summarizeStep(store, m, step, undefined, 10);
    if (!sum) continue;
    const p = step.id;
    b.set(`${p}.model`, sum.model);
    b.set(`${p}.model_description`, MODEL_DESCRIPTIONS[sum.model] ?? `model ${sum.model}`);
    b.set(`${p}.n_tests`, sum.n_tests);
    b.set(`${p}.n_fdr`, sum.n_fdr05);
    b.set(`${p}.n_bonferroni`, sum.n_bonferroni05);
    b.set(`${p}.n_nominal`, sum.n_nominal05);
    sum.top.forEach((h, i) => {
      const t = `${p}.top${i + 1}`;
      b.set(`${t}.target`, h.target);
      b.set(`${t}.description`, h.description);
      b.set(`${t}.estimate`, h.estimate);
      b.set(`${t}.ci_low`, h.ci_low);
      b.set(`${t}.ci_high`, h.ci_high);
      b.set(`${t}.p`, h.p_value);
      b.set(`${t}.q`, h.p_fdr);
      b.set(`${t}.i2`, h.i_squared);
      b.set(`${t}.k`, h.k);
      b.set(`${t}.n`, h.n_total);
      b.set(`${t}.stratum`, h.stratum ?? "all participants");
      if (h.hazard_ratio !== undefined) {
        b.set(`${t}.hr`, h.hazard_ratio);
        b.set(`${t}.hr_low`, h.hr_low!);
        b.set(`${t}.hr_high`, h.hr_high!);
        b.set(`${t}.deaths`, h.n_deaths ?? null);
      }
    });
    if (sum.extra) {
      for (const [k, v] of Object.entries(sum.extra)) if (typeof v === "number" || v === null) b.set(`${p}.${k}`, v as number | null);
    }
    const rows = loadMeta(store, m, step);
    const units = unitsOf(rows);
    if (units.length) b.set(`${p}.cycles`, units.map((u) => SERIES_LABEL[u] ?? u).join(", "));
    const nMax = rows.reduce((mx, r) => Math.max(mx, Number(r.n_total ?? 0)), 0);
    if (nMax) b.set(`${p}.n_max`, nMax);
    const dMax = rows.reduce((mx, r) => Math.max(mx, Number(r.n_events ?? 0)), 0);
    if (dMax) b.set(`${p}.deaths_max`, dMax);
    for (const r of rows) {
      const t = targetOf(m, r);
      const suffix = r.term === "expo" ? "" : `.${r.term}`;
      const strat = r.stratum ? `.${r.stratum.replace(/[^A-Za-z0-9_]/g, "_")}` : "";
      const add = (base: string) => {
        const h = toHit(m, r);
        b.set(`${base}.estimate`, h.estimate);
        b.set(`${base}.se`, h.std_error);
        b.set(`${base}.ci_low`, h.ci_low);
        b.set(`${base}.ci_high`, h.ci_high);
        b.set(`${base}.p`, h.p_value);
        b.set(`${base}.q`, h.p_fdr);
        b.set(`${base}.i2`, h.i_squared);
        b.set(`${base}.k`, h.k);
        b.set(`${base}.n`, h.n_total);
        if (h.hazard_ratio !== undefined) {
          b.set(`${base}.hr`, h.hazard_ratio);
          b.set(`${base}.hr_low`, h.hr_low!);
          b.set(`${base}.hr_high`, h.hr_high!);
          b.set(`${base}.deaths`, h.n_deaths ?? null);
        }
      };
      add(`${p}.hit.${t}${suffix}${strat}.m${r.model_number}`);
      if (r.model_number === sum.model) add(`${p}.hit.${t}${suffix}${strat}`);
    }
  }
  return b;
}

const TOKEN = /\{\{\s*([A-Za-z0-9_.]+)(?:\|([a-z0-9]+))?\s*\}\}/g;

function format(v: string | number | null | undefined, fmt?: string): string {
  if (v === null || v === undefined) return "NA";
  if (typeof v === "string") return v;
  if (!fmt) return Number.isInteger(v) ? String(v) : fmtNum(v, 3);
  if (fmt === "p") return fmtP(v);
  if (fmt === "pct") return `${(v * 100).toFixed(0)}%`;
  if (fmt === "int") return Math.round(v).toLocaleString("en-US");
  if (fmt === "e") return v.toExponential(2);
  if (/^\d$/.test(fmt)) return v.toFixed(Number(fmt));
  return String(v);
}

export function renderText(text: string, b: Bindings): { text: string; unresolved: string[] } {
  const unresolved: string[] = [];
  const out = text.replace(TOKEN, (whole, key: string, fmt?: string) => {
    if (!b.has(key)) {
      unresolved.push(key);
      return `**[[${key}?]]**`;
    }
    return format(b.get(key), fmt);
  });
  return { text: out, unresolved: [...new Set(unresolved)] };
}

/** Methods generated from the manifest and run records. */
export function generateMethods(store: StudyStore, m: StudyManifest): string {
  const P: string[] = [];
  const isEx = m.anchor.type === "phenotype";
  const deathAnchor = isEx && isMortality(m.anchor.variable);
  const anchorName = m.anchor.description ? `${deathAnchor ? m.anchor.description.replace(/^D/, "d") : m.anchor.description} (${m.anchor.variable})` : m.anchor.variable;
  const scans = m.steps.filter((s) => done(store, s) && s.type !== "atlas_seed" && s.type !== "replication");
  const allUnits = new Set<string>();
  const count = (s: Step) => new Set(loadMeta(store, m, s).map((r) => targetOf(m, r))).size;
  const things = (n: number) => `${n} ${isEx ? "exposure" : "phenotype"}${n === 1 ? "" : "s"}`;
  // How many variables were scanned: from a scan of all of them, else from the atlas. A step limited
  // to chosen variables is a follow-up, and its count must not pass for the size of the scan.
  const whole = scans.filter((s) => s.type === "scan" && !isRestricted(s));
  const atlas = m.steps.find((s) => s.type === "atlas_seed" && done(store, s));
  const nTargets = whole.length ? Math.max(...whole.map(count)) : atlas ? count(atlas) : 0;
  const reEstimated = whole.length ? 0 : new Set(scans.filter((s) => ["scan", "sensitivity", "stratified", "dose_response", "vibration"].includes(s.type)).flatMap((s) => loadMeta(store, m, s).map((r) => targetOf(m, r)))).size;
  let anyDeaths = deathAnchor;
  for (const s of scans) {
    const rows = loadMeta(store, m, s);
    unitsOf(rows).forEach((u) => allUnits.add(u));
    anyDeaths ||= rows.some((r) => r.effect === "log_hr");
  }
  const cycles = [...allUnits].sort().map((u) => SERIES_LABEL[u] ?? u);

  P.push("### Study population and data");
  P.push(
    `We used individual-level data from the National Health and Nutrition Examination Survey (NHANES)${cycles.length ? `, survey cycles ${cycles.join(", ")}` : ""}, as harmonised for the exposome–phenome atlas (nhanespewas). ` +
      (m.population.criteria
        ? `Analyses were restricted to ${m.population.label}, defined as participants meeting \`${m.population.criteria}\`; criteria variables were linked by participant identifier (SEQN) within each cycle. `
        : "All participants with non-missing data were eligible. ") +
      (deathAnchor
        ? `Each exposure was analysed in the cycles where at least 500 participants had it measured. `
        : `Within each cycle, an ${isEx ? "exposure" : "phenotype"} was analysed when at least 500 participants had both measurements in that cycle (the atlas threshold)${m.population.criteria ? `, and at least ${scans.map((x) => Number((x.params as any).min_n_after ?? 200)).reduce((a, b) => Math.min(a, b), 200)} remained after applying the inclusion criteria` : ""}.`),
  );
  if (anyDeaths) {
    const minDeaths = Math.min(...scans.map((x) => Number((x.params as any).min_events ?? 50)), 50);
    P.push(
      `Vital status and underlying cause of death came from the NHANES public-use linkage to the National Death Index, with follow-up to 31 December 2019, for adults aged 18 years or older in survey cycles 1999–2000 to 2017–2018. Follow-up ran from the examination (from the interview for people who were not examined) to death or the end of follow-up. An exposure was analysed when the sample included at least ${minDeaths} deaths.`,
    );
  }

  P.push("### Statistical analysis");
  const primary = MODEL_DESCRIPTIONS[m.primary_model] ?? `model ${m.primary_model}`;
  const cox =
    "using survey-weighted Cox proportional hazards models (R package survey; svycoxph) that pooled all cycles, with weights divided by the number of cycles, design strata nested within cycle, and a separate baseline hazard for each cycle. Standard errors were the larger of the design-based and model-based estimates, because design-based errors are too small when few participants have a detectable exposure. " +
    "Hazard ratios are per standard deviation of the exposure, or relative to the lowest level for categorical exposures. For a specific cause of death, participants who died of another cause were censored at death. Heterogeneity between cycles (I²) was computed from cycle-specific Cox models in cycles with at least 20 deaths.";
  if (deathAnchor) {
    P.push(
      `We conducted an exposome-wide association study (ExWAS) of ${anchorName}${nTargets ? ` across ${things(nTargets)}` : ""}, ${cox} ` +
        `Continuous exposures were log10-transformed (zeros replaced by the square root of the minimum positive value) and standardised; ordinal exposures were standardised without transformation. ` +
        `The primary model adjusted for ${primary}. Urinary exposures were additionally adjusted for urinary creatinine and dietary exposures for total energy intake. ` +
        "We controlled the false discovery rate within each scan with the Benjamini–Hochberg procedure (q < 0.05) and also report Bonferroni-corrected significance.",
    );
  } else P.push(
    `We conducted an ${isEx ? `exposome-wide association study (ExWAS) of ${anchorName}` : `phenome-wide association study (PheWAS) of ${anchorName}`}${nTargets ? ` across ${things(nTargets)}` : ""}. ` +
      (reEstimated && atlas ? `The estimates of the whole scan are those of the published atlas; ${things(reEstimated)} selected from it ${reEstimated === 1 ? "was" : "were"} estimated again from individual-level data. ` : "") +
      `Each ${isEx ? "exposure" : "phenotype"} was associated with the ${isEx ? "phenotype" : "exposure"} separately in each survey cycle using survey-weighted linear regression (R package survey; svyglm) accounting for primary sampling units, strata and the appropriate examination, subsample or dietary weight. ` +
      `Phenotypes were standardised to unit standard deviation. Continuous exposures were log10-transformed (zeros replaced by the square root of the minimum positive value) and standardised; ordinal exposures were standardised without transformation; categorical exposures were modelled as indicator variables relative to the lowest level. ` +
      `The primary model adjusted for ${primary}. Urinary exposures were additionally adjusted for urinary creatinine and dietary exposures for total energy intake, following the atlas.`,
  );
  if (!deathAnchor) P.push(
    "Cycle-specific estimates were combined with unrestricted weighted least squares (UWLS) meta-analysis (Stanley & Doucouliagos, 2013), and heterogeneity across cycles was summarised with I². " +
      "We controlled the false discovery rate within each scan with the Benjamini–Hochberg procedure (q < 0.05) and also report Bonferroni-corrected significance." +
      (anyDeaths ? ` Mortality outcomes were analysed ${cox}` : ""),
  );

  const typeText = (s: Step): string | null => {
    const pr = s.params as Record<string, any>;
    const tag = s.prespecified ? "Pre-specified" : "Exploratory";
    const models = Array.isArray(pr.models) ? (pr.models as number[]).map((n) => MODEL_DESCRIPTIONS[n] ?? n).join("; ") : null;
    switch (s.type) {
      case "atlas_seed":
        return `The starting point was the published atlas estimate set for ${anchorName} (step ${s.id}).`;
      case "scan":
        return `${tag} (step ${s.id}): ${s.title}.${models ? ` Models: ${models}.` : ""}${pr.series ? ` Cycles: ${(pr.series as string[]).map((u) => SERIES_LABEL[u] ?? u).join(", ")}.` : ""}`;
      case "replication":
        return `${tag} (step ${s.id}): to assess internal replication, cycles ${(pr.discovery as string[]).map((u) => SERIES_LABEL[u] ?? u).join(", ")} formed a discovery set and cycles ${(pr.replication as string[]).map((u) => SERIES_LABEL[u] ?? u).join(", ")} a replication set, each ${deathAnchor ? "analysed" : "meta-analysed"} separately. An association was considered replicated when it reached FDR q < ${pr.fdr ?? 0.05} in discovery and p < ${pr.replication_alpha ?? 0.05} in replication with the same direction of effect.`;
      case "stratified":
        return `${tag} (step ${s.id}): analyses were repeated within strata (${(pr.strata as Array<{ label: string; criteria: string }>).map((x) => `${x.label}: \`${x.criteria}\``).join("; ")}); ${pr.heterogeneity_method === "cochran" ? "differences between strata were tested with Cochran's Q on the meta-analytic estimates." : `differences between strata were tested with a survey-weighted regression (a Cox model for deaths) pooling all cycles (weights divided by the number of cycles, design strata nested within cycle) that included an exposure × stratum interaction, with the outcome and exposure standardised on the combined sample and adjustment for cycle; the interaction was tested against the design's residual degrees of freedom and the false discovery rate was controlled across exposures. Exposures with fewer than ${pr.min_variation ?? 10} participants per stratum whose value differed from the most common value (typically non-detects) were not tested, because the interaction test is unreliable with so little variation.`}${pr.null_splits ? ` To calibrate this test, it was repeated in ${pr.null_splits} random pseudo-stratifications that shuffled stratum labels within each cycle (keeping stratum sizes), giving the number of between-stratum differences expected by chance.` : ""}`;
      case "sensitivity":
        return `${tag} (step ${s.id}): ${s.title}.${pr.extra_covariates ? ` Models were additionally adjusted for ${(pr.extra_covariates as string[]).join(", ")}.` : ""}${pr.criteria && pr.criteria !== m.population.criteria ? ` The sample was restricted to \`${pr.criteria}\`.` : ""}${pr.exclude_first_years ? ` Participants with less than ${pr.exclude_first_years} years of follow-up were excluded to reduce reverse causation.` : ""}`;
      case "dose_response":
        return `${tag} (step ${s.id}): to examine the shape of association, continuous exposures were categorised at survey-weighted quantiles (${((pr.quantile_breaks as number[]) ?? [0, 0.25, 0.5, 0.75, 1]).join(", ")}) and compared with the lowest category.`;
      case "vibration":
        return `${tag} (step ${s.id}): vibration of effects was assessed by re-estimating associations across ${models ?? "all nine atlas adjustment models"}.`;
      case "ranges": {
        const prof = pr.profile as Record<string, unknown> | undefined;
        const conditioned = ["age (with a quadratic term)", "sex", prof?.ethnicity ? "race/ethnicity" : "", prof?.pir !== undefined ? "income-to-poverty ratio" : ""].filter(Boolean).join(", ");
        return `${tag} (step ${s.id}): for each continuous exposure, the 5th, 25th, 50th, 75th and 95th percentiles for the profile were estimated by quantile regression of the log10 exposure on ${conditioned}, weighted by the NHANES survey weights divided by the number of cycles pooled, in the ${pr.recent_cycles ?? 2} most recent cycles that measured the exposure${prof?.age !== undefined && Number(prof.age) >= 18 ? " among adults" : " among participants under 18"} (quantreg), and compared with the weighted median of the whole reference population.`;
      }
      case "evidence":
        return `${tag} (step ${s.id}): associations passing ${pr.filter ?? "fdr"} in step ${pr.source_step_id} were compared with the literature layer of the Exposome Evidence Atlas (evidence.exposomeatlas.com), matching NHANES variables to atlas entities by identifier or shared ontology term. For each association we counted papers and independent cohorts and the direction reported; findings were considered externally supported when non-NHANES studies (≥2 papers and ≥2 cohorts) agreed with the NHANES direction in ≥60% of records. Where the atlas had no entity, or no literature, for the exposure or the phenotype, the association was reported as not covered rather than as lacking evidence${pr.related_outcomes === false ? "" : "; literature on related outcomes (listed in the entity map) was reported separately and not counted as support"}.`;
      case "literature_check":
        return `${tag} (step ${s.id}): the comparison with the literature was also run in reverse. Every association the literature layer of the Exposome Evidence Atlas (evidence.exposomeatlas.com) reports for this phenotype was taken, each published exposure was mapped to the NHANES variable measuring it, and this study's own estimate for that exposure in model ${pr.model ?? 6} of step ${pr.source_step_id} was reported whatever its p-value, so that published findings these data do not reproduce are visible alongside those they do${pr.include_nhanes_papers ? "" : "; papers based on NHANES itself were excluded"}. A non-significant estimate here is reported as what these data show for that exposure, not as evidence against the published finding, since populations, exposure contrasts and covariates differ.`;
      default:
        return null;
    }
  };
  const extra = m.steps.filter((s) => s.type !== "scan" || m.steps.filter((x) => x.type === "scan").indexOf(s) > 0).map(typeText).filter(Boolean);
  if (extra.length) {
    P.push("### Additional analyses");
    P.push(extra.join("\n\n"));
  }

  const info = scans.map((s) => runInfo(store, m, s)).find(Boolean);
  P.push("### Software and reproducibility");
  P.push(
    `Analyses were run with exwas-studio (engine ${info?.engine_version ?? "?"}) in ${info?.r_version ?? "R"} using nhanespewas ${info?.packages?.nhanespewas ?? "?"} and survey ${info?.packages?.survey ?? "?"}. ` +
      `Each analysis step is stored with its full parameter set and the exact R script that produced it; the complete analysis can be re-run from the raw data with \`Rscript run_all.R\`. ` +
      (m.steps.every((s) => s.prespecified)
        ? `All ${m.steps.length} analysis steps were pre-specified.`
        : `${m.steps.filter((s) => s.prespecified).length} of ${m.steps.length} analysis steps were pre-specified; the others (${m.steps.filter((s) => !s.prespecified).map((s) => s.id).join(", ")}) are exploratory and labelled as such.`),
  );
  return P.join("\n\n");
}

function readSections(store: StudyStore, m: StudyManifest): Map<string, string> {
  const dir = path.join(store.dir(m.id), "paper", "sections");
  const map = new Map<string, string>();
  if (!fs.existsSync(dir)) return map;
  for (const f of fs.readdirSync(dir).filter((f) => f.endsWith(".md"))) map.set(f.replace(/\.md$/, ""), fs.readFileSync(path.join(dir, f), "utf8"));
  return map;
}

export function writeSection(store: StudyStore, m: StudyManifest, section: string, markdown: string): string {
  const name = section.toLowerCase().replace(/[^a-z0-9_-]+/g, "-");
  const dir = path.join(store.dir(m.id), "paper", "sections");
  fs.mkdirSync(dir, { recursive: true });
  const f = path.join(dir, `${name}.md`);
  const text = markdown.trim() + "\n";
  // a rewrite must not lose what the author typed into the file
  if (fs.existsSync(f) && fs.readFileSync(f, "utf8") !== text) {
    const old = path.join(store.dir(m.id), "paper", "history");
    fs.mkdirSync(old, { recursive: true });
    fs.renameSync(f, path.join(old, `${name}-${new Date().toISOString().replace(/[:.]/g, "")}.md`));
  }
  fs.writeFileSync(f, text);
  return f;
}

function isRestricted(s: Step): boolean {
  const p = s.params as Record<string, unknown>;
  return (Array.isArray(p.targets) && p.targets.length > 0) || !!p.targets_from;
}

/** The paper's primary scan: the one named in the manifest, else the latest finished scan of every eligible variable, else the latest finished scan, else the atlas seed. */
export function primaryScan(store: StudyStore, m: StudyManifest): Step | undefined {
  if (m.primary_step) {
    const s = m.steps.find((x) => x.id === m.primary_step);
    if (s && done(store, s)) return s;
  }
  const scans = m.steps.filter((s) => s.type === "scan" && done(store, s));
  return [...scans].reverse().find((s) => !isRestricted(s)) ?? scans[scans.length - 1] ?? m.steps.find((s) => s.type === "atlas_seed" && done(store, s));
}

export function table1(store: StudyStore, m: StudyManifest, topN = 20): string {
  const step = primaryScan(store, m);
  if (!step) return "";
  const rows = loadMeta(store, m, step);
  const model = chooseModel(m, rows);
  const hits = rows.filter((r) => r.model_number === model).sort((a, b) => a.p_value - b.p_value).slice(0, topN).map((r) => toHit(m, r));
  const few = hits.filter((h) => (h.k ?? 0) < 3).length;
  const note = few ? ` ${few} of these rest on fewer than 3 survey cycles (k < 3); treat them as less reliable.` : "";
  return `**Table 1.** Top ${hits.length} associations with ${m.anchor.description ?? m.anchor.variable} (step ${step.id}, ${MODEL_DESCRIPTIONS[model] ?? `model ${model}`}). ${hits[0]?.hazard_ratio !== undefined && isMortality(m.anchor.variable) ? "HR, hazard ratio per SD of the log10 exposure (or vs the lowest level)" : "β is per SD of the log10 exposure, in SD units of the phenotype"}.${note}\n\n${hitsTableMarkdown(hits)}`;
}

export function analysisLog(m: StudyManifest): string {
  const rows = m.steps.map((s) => `| ${s.id} | ${s.type} | ${s.prespecified ? "pre-specified" : "exploratory"} | ${s.title} | ${s.rationale.replace(/\|/g, "/")} |`);
  return `| Step | Type | Status | Title | Rationale |\n|---|---|---|---|---|\n${rows.join("\n")}`;
}

export interface RigorItem {
  check: string;
  ok: boolean;
  detail: string;
}

/**
 * Built-in checks against the failure modes of formulaic single-factor NHANES
 * papers (Suchak et al., PLoS Biol 2025): no false-discovery control, single
 * factors without context, and selective cycles or subgroups.
 */
export function rigorChecklist(store: StudyStore, m: StudyManifest, sections: Map<string, string>): RigorItem[] {
  const finished = m.steps.filter((s) => done(store, s));
  const scans = finished.filter((s) => ["scan", "sensitivity", "stratified", "dose_response", "vibration"].includes(s.type));
  const ps = primaryScan(store, m);
  const primary = ps && ps.type === "scan" ? ps : undefined;
  const primaryRows = primary ? loadMeta(store, m, primary) : [];
  const pm = primaryRows.length ? chooseModel(m, primaryRows) : m.primary_model;
  const fdrHits = primaryRows.filter((r) => r.model_number === pm && (r.p_fdr ?? 1) < 0.05);
  const thin = fdrHits.filter((r) => Number(r.k ?? 0) < 3);
  const prose = [...sections.values()].join("\n").toLowerCase();
  const pre = m.steps.filter((s) => s.prespecified).length;
  return [
    { check: "Associations reported in the context of the whole scan", ok: !!primary && !isRestricted(primary), detail: !primary ? "no recomputed scan yet; only the atlas seed" : isRestricted(primary) ? `${primary.id} is restricted to chosen targets; add a scan of every eligible ${m.anchor.type === "phenotype" ? "exposure" : "phenotype"}` : `${primary.id} scans every eligible ${m.anchor.type === "phenotype" ? "exposure" : "phenotype"}` },
    { check: "FDR findings rest on at least 3 survey cycles", ok: !!primary && thin.length === 0, detail: !primary ? "no recomputed scan yet" : thin.length ? `${thin.length} of ${fdrHits.length} FDR hits in ${primary.id} have k < 3 (${thin.slice(0, 5).map((r) => r.exposure === m.anchor.variable ? r.phenotype : r.exposure).join(", ")}${thin.length > 5 ? ", …" : ""}); don't headline them` : `all ${fdrHits.length} FDR hits have k ≥ 3` },
    { check: "False discovery control stated in the text", ok: /fdr|false discovery|bonferroni/.test(prose), detail: "Results/Discussion should mention FDR or Bonferroni next to the headline findings" },
    { check: "All available survey cycles used in the primary scan", ok: !!primary && !primary.params.series, detail: primary?.params.series ? `primary scan restricted to ${(primary.params.series as string[]).join(",")}; justify this in the rationale` : "all cycles" },
    { check: "Population restriction is justified", ok: !m.population.criteria || m.question.length > 0 || m.journal.some((j) => j.kind === "note"), detail: m.population.criteria ? `criteria: ${m.population.criteria}` : "no restriction" },
    { check: "Internal replication across cycles", ok: finished.some((s) => s.type === "replication"), detail: "add a replication step (discovery vs replication cycles)" },
    { check: "Robustness to adjustment (sensitivity or vibration)", ok: finished.some((s) => s.type === "sensitivity" || s.type === "vibration"), detail: "add a sensitivity or vibration step" },
    ...(isMortality(m.anchor.variable)
      ? [
          { check: "Early deaths excluded in a sensitivity step (reverse causation)", ok: finished.some((s) => Number((s.params as any).exclude_first_years ?? 0) >= 1), detail: "add a sensitivity step with exclude_first_years = 2" },
          { check: "Smoking adjusted in at least one step", ok: finished.some((s) => ((s.params as any).extra_covariates ?? []).some((v: string) => /^(LBXCOT|SMQ|SMD)/.test(v))), detail: "add a sensitivity step with extra_covariates LBXCOT or SMQ020" },
        ]
      : []),
    { check: "Published findings for this phenotype checked against these data", ok: finished.some((s) => s.type === "literature_check"), detail: finished.some((s) => s.type === "literature_check") ? "a literature_check step reports what this scan says about each published finding, nulls included" : "add a literature_check step: the evidence step only looks up this study's own hits, so a published finding these data do not reproduce is never shown" },
    { check: "Analyses labelled pre-specified vs exploratory", ok: true, detail: `${pre} of ${m.steps.length} steps pre-specified` },
    { check: "Every step re-runnable from raw data", ok: scans.every((s) => !!store.lastRun(s, "done")?.engine_sha256), detail: "run_all.R + steps/*/analysis.R" },
  ];
}

/** Assemble and render paper/manuscript.md. `written` lists the sections someone wrote (Methods are generated). */
export function renderManuscript(store: StudyStore, m: StudyManifest): { file: string; text: string; written: string[]; unresolved: string[]; sections: string[]; rigor: RigorItem[] } {
  const b = bindings(store, m);
  const sections = readSections(store, m);
  const methodsGenerated = generateMethods(store, m);
  fs.writeFileSync(path.join(store.dir(m.id), "paper", "methods.generated.md"), methodsGenerated + "\n");
  const names = [...sections.keys()].sort((a, c) => {
    const ia = SECTION_ORDER.indexOf(a), ic = SECTION_ORDER.indexOf(c);
    return (ia < 0 ? 99 : ia) - (ic < 0 ? 99 : ic) || a.localeCompare(c);
  });
  const parts: string[] = [`# ${sections.get("title")?.trim() ?? m.title}`];
  const ordered = names.filter((n) => n !== "title");
  if (!ordered.includes("methods")) {
    const at = ordered.findIndex((n) => SECTION_ORDER.indexOf(n) > SECTION_ORDER.indexOf("methods") || SECTION_ORDER.indexOf(n) < 0);
    ordered.splice(at < 0 ? ordered.length : at, 0, "methods");
  }
  for (const n of ordered) {
    const body = n === "methods" && !sections.has("methods") ? methodsGenerated : sections.get(n) ?? "";
    parts.push(`## ${n[0].toUpperCase()}${n.slice(1)}\n\n${body.trim()}`);
  }
  const t1 = table1(store, m);
  if (t1) parts.push(`## Tables\n\n${t1}`);
  parts.push(`## Supplementary: analysis log\n\n${analysisLog(m)}`);
  const rigor = rigorChecklist(store, m, sections);
  parts.push(`## Supplementary: rigor checklist\n\n${rigor.map((r) => `- [${r.ok ? "x" : " "}] ${r.check} (${r.detail})`).join("\n")}`);
  const { text, unresolved } = renderText(parts.join("\n\n"), b);
  const stamp = `<!-- rendered by exwas-studio ${new Date().toISOString()} from study ${m.id}; edit paper/sections/*.md, not this file -->\n\n`;
  const file = path.join(store.dir(m.id), "paper", "manuscript.md");
  fs.writeFileSync(file, stamp + text + "\n");
  return { file, text, written: [...sections.keys()], unresolved, sections: ordered, rigor };
}
