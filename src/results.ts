/**
 * Reading, summarising and comparing step outputs. Everything here works on
 * the meta.json tables the R engine writes, so it can be tested without R.
 */
import type { Step, StudyManifest, StudyStore } from "./study.js";

export interface MetaRow {
  phenotype: string;
  exposure: string;
  term: string;
  model_number: number;
  scenario?: string;
  estimate: number;
  std_error: number;
  p_value: number;
  i_squared?: number | null;
  k?: number;
  n_total?: number | null;
  n_tests?: number;
  p_fdr?: number;
  p_bonferroni?: number;
  phenotype_desc?: string | null;
  exposure_desc?: string | null;
  stratum?: string;
  /** "log_hr": the estimate is a log hazard ratio (mortality outcomes); otherwise SD units. */
  effect?: string | null;
  n_events?: number | null;
  [key: string]: unknown;
}

export interface Hit {
  target: string;
  description: string;
  term: string;
  estimate: number;
  std_error: number;
  ci_low: number;
  ci_high: number;
  p_value: number;
  p_fdr: number | null;
  i_squared: number | null;
  k: number | null;
  n_total: number | null;
  stratum?: string;
  /** Mortality outcomes only; estimate, std_error and ci_* are then on the log scale. */
  hazard_ratio?: number;
  hr_low?: number;
  hr_high?: number;
  n_deaths?: number | null;
}

export const targetOf = (m: StudyManifest, r: MetaRow): string => (m.anchor.type === "phenotype" ? r.exposure : r.phenotype);
export const targetDesc = (m: StudyManifest, r: MetaRow): string =>
  String((m.anchor.type === "phenotype" ? r.exposure_desc : r.phenotype_desc) ?? "");

export function toHit(m: StudyManifest, r: MetaRow): Hit {
  return {
    target: targetOf(m, r),
    description: targetDesc(m, r),
    term: r.term,
    estimate: r.estimate,
    std_error: r.std_error,
    ci_low: r.estimate - 1.96 * r.std_error,
    ci_high: r.estimate + 1.96 * r.std_error,
    p_value: r.p_value,
    p_fdr: r.p_fdr ?? null,
    i_squared: r.i_squared ?? null,
    k: r.k ?? null,
    n_total: r.n_total ?? null,
    ...(r.stratum ? { stratum: r.stratum } : {}),
    ...(r.effect === "log_hr"
      ? { hazard_ratio: Math.exp(r.estimate), hr_low: Math.exp(r.estimate - 1.96 * r.std_error), hr_high: Math.exp(r.estimate + 1.96 * r.std_error), n_deaths: r.n_events ?? null }
      : {}),
  };
}

export function loadMeta(store: StudyStore, m: StudyManifest, step: Step): MetaRow[] {
  return (store.readOutput<MetaRow[]>(m, step, "meta") ?? []).map((r) => ({ ...r, model_number: Number(r.model_number) }));
}

export function modelsIn(rows: MetaRow[]): number[] {
  return [...new Set(rows.map((r) => r.model_number))].sort((a, b) => a - b);
}

/** The study's primary model if the step has it, else the first model in the step. */
export function chooseModel(m: StudyManifest, rows: MetaRow[], requested?: number): number {
  const models = modelsIn(rows);
  if (requested !== undefined) return requested;
  return models.includes(m.primary_model) ? m.primary_model : models[0] ?? m.primary_model;
}

export interface StepSummary {
  step: string;
  type: string;
  model: number;
  models_available: number[];
  n_tests: number;
  n_fdr05: number;
  n_bonferroni05: number;
  n_nominal05: number;
  top: Hit[];
  extra?: Record<string, unknown>;
}

export function summarizeMeta(m: StudyManifest, step: Step, rows: MetaRow[], model?: number, topN = 10): StepSummary {
  const mod = chooseModel(m, rows, model);
  const sel = rows.filter((r) => r.model_number === mod).sort((a, b) => a.p_value - b.p_value);
  return {
    step: step.id,
    type: step.type,
    model: mod,
    models_available: modelsIn(rows),
    n_tests: sel.length,
    n_fdr05: sel.filter((r) => (r.p_fdr ?? 1) < 0.05).length,
    n_bonferroni05: sel.filter((r) => (r.p_bonferroni ?? 1) < 0.05).length,
    n_nominal05: sel.filter((r) => r.p_value < 0.05).length,
    top: sel.slice(0, topN).map((r) => toHit(m, r)),
  };
}

export interface RangeRow {
  exposure: string;
  description?: string;
  n: number;
  n_similar: number;
  cycles: string;
  years?: string;
  historical?: boolean;
  kind?: string;
  below_detection?: boolean;
  pct_at_min: number;
  p05?: number;
  p25?: number;
  p50?: number;
  p75?: number;
  p95?: number;
  population_p50?: number;
  similar_p50?: number | null;
  log2_ratio?: number;
  error?: string | null;
  atlas_n_phenotypes_fdr?: number | null;
  atlas_top_phenotypes?: string | null;
  atlas_top_descriptions?: string | null;
}

const sig = (x: number | null | undefined, d = 3) => (x === null || x === undefined || !Number.isFinite(x) ? null : Number(x.toPrecision(d)));

export function rangeView(r: RangeRow, comparedWith = "everyone") {
  const floor = r.below_detection === true;
  const cautions = [
    floor ? `mostly below detection: ${Math.round(r.pct_at_min * 100)}% at the lowest value, so the percentiles are not a real range` : "",
    r.historical ? `historical: most recent data ${r.years}` : "",
    r.n_similar < 50 ? `only ${r.n_similar} participants like this profile` : "",
    (r.p95 ?? 0) > 100 * (r.p50 ?? Infinity) ? "very skewed (likely two groups, e.g. users and non-users): read the percentiles, not the median" : "",
    r.kind?.startsWith("supplement") ? "a dose among people who report taking supplements, not an exposure level" : "",
  ].filter(Boolean);
  return {
    exposure: r.exposure,
    description: r.description,
    kind: r.kind,
    years: r.years ?? r.cycles,
    ...(floor ? { median: sig(r.p50) } : { p05: sig(r.p05), p25: sig(r.p25), median: sig(r.p50), p75: sig(r.p75), p95: sig(r.p95) }),
    [`${comparedWith.replace(/\W+/g, "_")}_median`]: sig(r.population_p50),
    fold_vs_reference: r.log2_ratio === undefined || r.log2_ratio === null ? null : sig(2 ** r.log2_ratio, 2),
    n: r.n, n_like_profile: r.n_similar,
    share_at_lowest_value: r.pct_at_min,
    caution: cautions.length ? cautions.join("; ") : undefined,
    atlas_phenotypes: r.atlas_top_descriptions ? `${r.atlas_n_phenotypes_fdr} FDR phenotypes in the atlas, e.g. ${r.atlas_top_descriptions}` : undefined,
  };
}

export function loadRanges(store: StudyStore, m: StudyManifest, step: Step): RangeRow[] {
  return store.readOutput<RangeRow[]>(m, step, "ranges") ?? [];
}

export function summarizeStep(store: StudyStore, m: StudyManifest, step: Step, model?: number, topN = 10): StepSummary | null {
  if (step.type === "ranges") {
    const rr = loadRanges(store, m, step);
    if (!rr.length) return null;
    const ok = rr.filter((r) => !r.error);
    const targets = (step.params.targets as string[] | undefined) ?? [];
    const ref = m.population.criteria ? `everyone in the reference population (${m.population.label})` : "everyone";
    const refKey = m.population.criteria ? "reference" : "everyone";
    const view = (r: RangeRow) => rangeView(r, refKey);
    const reliable = ok.filter((r) => r.n_similar >= 50 && !r.below_detection && !r.kind?.startsWith("supplement") && !r.historical);
    const reasons = rr.filter((r) => r.error).reduce<Record<string, number>>((acc, r) => {
      const k = String(r.error).replace(/\(.*\)/, "").replace(/: .*/, "").trim();
      acc[k] = (acc[k] ?? 0) + 1;
      return acc;
    }, {});
    return {
      step: step.id, type: step.type, model: 0, models_available: [], n_tests: ok.length,
      n_fdr05: 0, n_bonferroni05: 0, n_nominal05: 0, top: [],
      extra: {
        profile: (step.params.profile as Record<string, unknown>) ?? m.anchor.profile,
        compared_with: ref,
        coverage: {
          considered: rr.length,
          estimated: ok.length,
          mostly_below_detection: ok.filter((r) => r.below_detection).length,
          historical_only: ok.filter((r) => r.historical).length,
          supplements: ok.filter((r) => r.kind?.startsWith("supplement")).length,
          not_estimated: reasons,
        },
        note: `Percentiles are for people with this profile (survey-weighted quantile regression on the log scale, in the most recent cycles that measured each exposure; see years). fold_vs_reference compares the profile's median with the median of ${ref}. These are population ranges, not a prediction for one person. The higher/lower lists leave out exposures mostly below detection, supplement doses, exposures whose latest data are more than three cycles older than the newest, and profiles with fewer than 50 similar participants.`,
        ...(targets.length && targets.length <= topN * 3
          ? { ranges: ok.map(view) }
          : {
              higher_than_reference: reliable.filter((r) => (r.log2_ratio ?? 0) > 0).slice(0, topN).map(view),
              lower_than_reference: reliable.filter((r) => (r.log2_ratio ?? 0) < 0).slice(0, topN).map(view),
              supplements_among_users: ok.filter((r) => r.kind?.startsWith("supplement") && !r.below_detection).slice(0, 5).map(view),
            }),
        not_estimated: rr.filter((r) => r.error).slice(0, 10).map((r) => ({ exposure: r.exposure, reason: r.error })),
      },
    };
  }
  if (step.type === "literature_check") {
    const lc = store.readOutput<Record<string, any>[]>(m, step, "literature_check") ?? [];
    const info = store.readOutput<Record<string, any>>(m, step, "run_info") ?? {};
    const checked = lc.filter((r) => r.estimated_in_this_study === true);
    const view = (r: Record<string, any>) => ({
      published_exposure: r.published_exposure,
      nhanes_variable: r.nhanes_code ?? null,
      published: `${r.published_direction}${r.published_estimate != null && r.published_estimate !== "" ? ` (${r.published_estimate} ${r.published_metric})` : ""}`,
      published_in: [r.citation, r.year].filter(Boolean).join(" "),
      doi: r.doi || undefined,
      cohort: r.cohort || undefined,
      cohort_kind: r.cohort_kind || undefined,
      this_scan: r.nhanes_estimate != null ? { estimate: r.nhanes_estimate, p_value: r.nhanes_p_value, p_fdr: r.nhanes_p_fdr, k: r.nhanes_k ?? undefined } : null,
      other_variables_for_this_exposure: r.other_nhanes_variables || undefined,
      verdict: r.verdict,
      related_outcome: r.phenotype_relation === "related" ? r.published_phenotype : undefined,
    });
    return {
      step: step.id, type: step.type, model: Number(step.params.model ?? 6), models_available: [], n_tests: lc.length,
      n_fdr05: 0, n_bonferroni05: 0, n_nominal05: 0, top: [],
      extra: {
        n_published_findings: lc.length,
        n_papers: new Set(lc.map((r) => r.paper_id)).size,
        n_checked: checked.length,
        verdicts: lc.reduce<Record<string, number>>((acc, r) => {
          const k = String(r.verdict ?? "unknown");
          acc[k] = (acc[k] ?? 0) + 1;
          return acc;
        }, {}),
        same_direction: checked.filter((r) => r.verdict === "same direction").slice(0, topN).map(view),
        opposite_direction: checked.filter((r) => r.verdict === "opposite direction").map(view),
        null_here: checked.filter((r) => String(r.verdict).startsWith("null in this scan")).slice(0, topN * 2).map(view),
        found_here_not_in_the_paper: checked.filter((r) => r.verdict === "this scan finds an association where the paper reported none").slice(0, topN).map(view),
        both_null: checked.filter((r) => r.verdict === "both null").slice(0, topN).map(view),
        not_measured: [...new Set(lc.filter((r) => r.measured_in_this_study !== true).map((r) => String(r.published_exposure)))].slice(0, topN * 2),
        note: (info.note as string) ?? "Published findings for this phenotype, checked against this study's own estimate for the same exposure. A null here does not refute the paper: populations, exposure contrasts and covariates differ, and a cross-section of the US population cannot see what a highly exposed cohort can. It does say what these data show, which a paper reporting only its own significant result never does.",
      },
    };
  }
  const rows = loadMeta(store, m, step);
  if (!rows.length && step.type !== "replication") return null;
  const base = summarizeMeta(m, step, rows, model, topN);
  if (step.type === "replication") {
    const rep = (store.readOutput<Record<string, unknown>[]>(m, step, "replication") ?? []).filter((r) => Number(r.model_number) === base.model);
    const disc = rep.filter((r) => r.discovered === true);
    const repl = rep.filter((r) => r.replicated === true);
    base.extra = {
      n_discovered: disc.length,
      n_replicated: repl.length,
      replication_rate: disc.length ? repl.length / disc.length : null,
      replicated: repl.slice(0, topN).map((r) => ({
        target: m.anchor.type === "phenotype" ? r.exposure : r.phenotype,
        description: m.anchor.type === "phenotype" ? r.exposure_desc : r.phenotype_desc,
        term: r.term,
        estimate_discovery: r.estimate_discovery,
        p_fdr_discovery: r.p_fdr_discovery,
        estimate_replication: r.estimate_replication,
        p_value_replication: r.p_value_replication,
      })),
    };
  }
  if (step.type === "stratified") {
    const het = (store.readOutput<Record<string, unknown>[]>(m, step, "heterogeneity") ?? []).filter((r) => Number(r.model_number) === base.model);
    const strata = [...new Set(rows.map((r) => r.stratum).filter(Boolean))];
    base.extra = {
      strata,
      per_stratum: strata.map((s) => {
        const sr = rows.filter((r) => r.stratum === s && r.model_number === base.model);
        return { stratum: s, n_tests: sr.length, n_fdr05: sr.filter((r) => (r.p_fdr ?? 1) < 0.05).length };
      }),
      heterogeneity_method: het[0]?.method ?? "cochran",
      n_not_tested_sparse: (store.readOutput<Record<string, unknown>[]>(m, step, "heterogeneity") ?? []).filter((r) => String(r.error ?? "").startsWith("not tested: sparse")).length,
      ...(() => {
        const nul = store.readOutput<Record<string, unknown>>(m, step, "null_summary");
        return nul ? { null_calibration: nul } : {};
      })(),
      n_heterogeneous_fdr05: het.filter((r) => Number(r.p_heterogeneity_fdr) < 0.05).length,
      most_heterogeneous: het.filter((r) => r.p_heterogeneity !== null && r.p_heterogeneity !== undefined).slice(0, topN),
      ...(het[0]?.method === "cochran" && het.some((r) => Number(r.min_k) < 4)
        ? { warning: "Cochran's Q on UWLS estimates is anti-conservative when an association rests on few cycles (k < 4); use the default interaction test." }
        : {}),
    };
  }
  if (step.type === "evidence") {
    const ev = store.readOutput<Record<string, any>[]>(m, step, "evidence") ?? [];
    base.extra = {
      n_targets: ev.length,
      n_with_literature: ev.filter((r) => Number(r.n_records) > 0).length,
      n_externally_supported: ev.filter((r) => r.externally_supported === true).length,
      n_externally_contradicted: ev.filter((r) => r.externally_contradicted === true).length,
      // Absence of literature only means something where the atlas covers both variables.
      n_atlas_can_answer: ev.filter((r) => r.atlas_can_answer === true).length,
      n_not_covered: ev.filter((r) => r.atlas_can_answer === false).length,
      n_with_related_outcome_literature: ev.filter((r) => Number(r.n_related_records) > 0).length,
      coverage: ev.reduce<Record<string, number>>((acc, r) => {
        const k = String(r.coverage ?? "unknown");
        acc[k] = (acc[k] ?? 0) + 1;
        return acc;
      }, {}),
      not_covered: ev.filter((r) => r.atlas_can_answer === false).slice(0, topN).map((r) => ({
        target: m.anchor.type === "phenotype" ? r.exposure : r.phenotype, coverage: r.coverage,
      })),
      ...(ev.some((r) => String(r.coverage) === "only related outcomes in the atlas literature")
        ? { coverage_note: "\"only related outcomes in the atlas literature\" means the atlas has no entity for this phenotype itself (its NHANES side has none for body size, death or cognition), and the literature shown is for a related outcome named in r/evidence_entity_map.csv. It is context, not support." }
        : {}),
      related_outcome_literature: ev.filter((r) => Number(r.n_related_records) > 0).slice(0, topN).map((r) => ({
        target: m.anchor.type === "phenotype" ? r.exposure : r.phenotype,
        related_phenotypes: r.related_phenotypes, papers: r.n_related_papers, external_papers: r.n_related_external_papers,
      })),
      ...(() => {
        const ctd = store.readOutput<Record<string, any>[]>(m, step, "ctd") ?? [];
        const info = store.readOutput<Record<string, any>>(m, step, "run_info") as Record<string, any> | null;
        const failed = (info?.ctd as Record<string, any> | null)?.error;
        if (!ctd.length) {
          if (failed) return { ctd: { error: `The CTD lookup failed: ${failed}` } };
          if (step.params.ctd === false) return {};
          if (!store.hasCtd(m)) return { ctd: { not_run: "This study's pinned engine predates the CTD lookup. Run study_upgrade_engine, then re-run this step." } };
          return { ctd: { not_run: "No CTD data was found on this machine (<data dir>/ctd/parquet, or EXWAS_STUDIO_CTD_DIR). Build it with exposomeql's `npx tsx scripts/ctd-etl.ts`." } };
        }
        const by = (f: (r: Record<string, any>) => boolean) => ctd.filter(f).length;
        return {
          ctd: {
            note: "CTD (ctdbase.org) is laboratory and literature knowledge about a chemical: which genes it interacts with, which diseases it is linked to, which pathways those genes enrich. It has no direction, no effect size and no population, so it can make an association biologically plausible but can never support, replicate or contradict it. A curated link means CTD curators read a paper linking the chemical to the disease (marker/mechanism, or therapeutic use); an inferred link only means they share interacting genes. Read mesh_match before quoting a link: 'exact' is the measured substance itself, 'parent' is the compound a measured metabolite comes from and 'class' a group of substances, so the CTD evidence is then about the parent or the group, not about what NHANES measured. shares_chemical_with names the other variables of this scan that CTD treats as the same chemical; their links are the same evidence, not independent corroboration.",
            n_curated: by((r) => r.ctd_link === "curated chemical-disease link"),
            n_inferred_only: by((r) => r.ctd_link === "inferred link only (shared genes)"),
            n_no_link: by((r) => r.ctd_link === "no CTD link for this disease"),
            n_cannot_answer: by((r) => r.ctd_can_answer === false),
            links: ctd.filter((r) => r.ctd_can_answer !== false).slice(0, topN).map((r) => ({
              target: m.anchor.type === "phenotype" ? r.ex_code : r.ph_code,
              ctd_chemical: r.ctd_name, mesh_match: r.mesh_match, link: r.ctd_link,
              curated_diseases: r.curated_diseases || undefined, evidence_type: r.curated_evidence || undefined,
              inferred_diseases: r.inferred_diseases || undefined, max_inference_score: r.max_inference_score ?? undefined,
              genes: r.n_genes || undefined, top_genes: r.top_genes || undefined, top_pathways: r.top_pathways || undefined,
              shares_chemical_with: r.shares_chemical_with || undefined,
            })),
            // The chemical itself, for hits whose phenotype has no CTD disease term (all-cause death, say)
            chemical_context: ctd.filter((r) => r.ctd_can_answer === false && r.mesh_id).slice(0, topN).map((r) => ({
              target: m.anchor.type === "phenotype" ? r.ex_code : r.ph_code,
              ctd_chemical: r.ctd_name, mesh_match: r.mesh_match,
              diseases_curated_for_this_chemical: r.n_curated_diseases || undefined, examples: r.top_curated_diseases || undefined,
              genes: r.n_genes || undefined, top_genes: r.top_genes || undefined, top_pathways: r.top_pathways || undefined,
            })),
            not_looked_up: ctd.filter((r) => r.ctd_can_answer === false).slice(0, topN).map((r) => ({ exposure: r.ex_code, phenotype: r.ph_code, reason: r.ctd_link })),
          },
        };
      })(),
      evidence: ev.filter((r) => Number(r.n_records) > 0).slice(0, topN).map((r) => ({
        target: m.anchor.type === "phenotype" ? r.exposure : r.phenotype,
        description: m.anchor.type === "phenotype" ? r.exposure_desc : r.phenotype_desc,
        nhanes_direction: r.nhanes_direction,
        papers: r.n_papers, cohorts: r.n_cohorts, label: r.label, dominant: r.dominant,
        external_label: r.external_label, external_dominant: r.external_dominant,
        supported: r.externally_supported, contradicted: r.externally_contradicted,
      })),
    };
  }
  if (step.type === "vibration") base.extra = { vibration: vibration(m, rows).slice(0, topN) };
  return base;
}

/** Vibration of effects: spread of the estimate across adjustment models. */
export function vibration(m: StudyManifest, rows: MetaRow[]) {
  const by = new Map<string, MetaRow[]>();
  for (const r of rows) {
    const key = `${targetOf(m, r)}|${r.term}`;
    by.set(key, [...(by.get(key) ?? []), r]);
  }
  return [...by.values()]
    .filter((rs) => rs.length > 1)
    .map((rs) => {
      const est = rs.map((r) => r.estimate);
      const lp = rs.map((r) => -Math.log10(Math.max(r.p_value, 1e-300)));
      const pos = est.filter((e) => e > 0).length;
      return {
        target: targetOf(m, rs[0]),
        description: targetDesc(m, rs[0]),
        term: rs[0].term,
        n_models: rs.length,
        estimate_min: Math.min(...est),
        estimate_max: Math.max(...est),
        neglog10p_min: Math.min(...lp),
        neglog10p_max: Math.max(...lp),
        sign_flip: pos > 0 && pos < est.length,
      };
    })
    .sort((a, b) => Number(b.sign_flip) - Number(a.sign_flip) || b.estimate_max - b.estimate_min - (a.estimate_max - a.estimate_min));
}

export interface Comparison {
  note?: string;
  n_a: number;
  n_b: number;
  n_shared: number;
  correlation: number | null;
  sign_agreement: number | null;
  fdr_hits_a: number;
  fdr_hits_b: number;
  fdr_hits_both: number;
  gained: Hit[];
  lost: Hit[];
  only_in_a: Array<{ target: string; term: string; p_fdr: number | null }>;
  only_in_b: Array<{ target: string; term: string; p_fdr: number | null }>;
  largest_changes: Array<{ target: string; description: string; term: string; estimate_a: number; estimate_b: number; delta: number; p_a: number; p_b: number }>;
}

function pearson(x: number[], y: number[]): number | null {
  const n = x.length;
  if (n < 3) return null;
  const mx = x.reduce((a, b) => a + b, 0) / n;
  const my = y.reduce((a, b) => a + b, 0) / n;
  let sxy = 0, sxx = 0, syy = 0;
  for (let i = 0; i < n; i++) {
    sxy += (x[i] - mx) * (y[i] - my);
    sxx += (x[i] - mx) ** 2;
    syy += (y[i] - my) ** 2;
  }
  return sxx > 0 && syy > 0 ? sxy / Math.sqrt(sxx * syy) : null;
}

/** Compare two result tables (two steps, or two runs of one step). */
export function compareMeta(m: StudyManifest, a: MetaRow[], b: MetaRow[], model: number, fdr = 0.05, topN = 10): Comparison {
  const key = (r: MetaRow) => `${targetOf(m, r)}|${r.term}|${r.stratum ?? ""}`;
  const A = new Map(a.filter((r) => r.model_number === model).map((r) => [key(r), r]));
  const B = new Map(b.filter((r) => r.model_number === model).map((r) => [key(r), r]));
  const shared = [...A.keys()].filter((k) => B.has(k));
  const ea = shared.map((k) => A.get(k)!.estimate);
  const eb = shared.map((k) => B.get(k)!.estimate);
  const isHit = (r?: MetaRow) => !!r && (r.p_fdr ?? 1) < fdr;
  // Gained/lost only make sense for associations tested in both: a target
  // absent from one side was not tested there, not "lost".
  const sharedSet = new Set(shared);
  const hitsA = [...A.values()].filter((r) => sharedSet.has(key(r)) && isHit(r));
  const hitsB = [...B.values()].filter((r) => sharedSet.has(key(r)) && isHit(r));
  const both = hitsA.filter((r) => isHit(B.get(key(r))));
  return {
    note:
      A.size !== B.size
        ? `The steps tested different numbers of associations (${A.size} vs ${B.size}); hit counts are restricted to the ${shared.length} shared ones, and FDR q-values are not directly comparable across steps.`
        : undefined,
    n_a: A.size,
    n_b: B.size,
    n_shared: shared.length,
    correlation: pearson(ea, eb),
    sign_agreement: shared.length ? shared.filter((k) => Math.sign(A.get(k)!.estimate) === Math.sign(B.get(k)!.estimate)).length / shared.length : null,
    fdr_hits_a: hitsA.length,
    fdr_hits_b: hitsB.length,
    fdr_hits_both: both.length,
    gained: hitsB.filter((r) => !isHit(A.get(key(r)))).sort((x, y) => x.p_value - y.p_value).slice(0, topN).map((r) => toHit(m, r)),
    lost: hitsA.filter((r) => !isHit(B.get(key(r)))).sort((x, y) => x.p_value - y.p_value).slice(0, topN).map((r) => toHit(m, r)),
    only_in_a: [...A.values()].filter((r) => !B.has(key(r))).sort((x, y) => x.p_value - y.p_value).slice(0, topN).map((r) => ({ target: targetOf(m, r), term: r.term, p_fdr: r.p_fdr ?? null })),
    only_in_b: [...B.values()].filter((r) => !A.has(key(r))).sort((x, y) => x.p_value - y.p_value).slice(0, topN).map((r) => ({ target: targetOf(m, r), term: r.term, p_fdr: r.p_fdr ?? null })),
    largest_changes: shared
      .map((k) => {
        const ra = A.get(k)!;
        const rb = B.get(k)!;
        return { target: targetOf(m, ra), description: targetDesc(m, ra), term: ra.term, estimate_a: ra.estimate, estimate_b: rb.estimate, delta: rb.estimate - ra.estimate, p_a: ra.p_value, p_b: rb.p_value };
      })
      .sort((x, y) => Math.abs(y.delta) - Math.abs(x.delta))
      .slice(0, topN),
  };
}

export function filterRows(
  m: StudyManifest,
  rows: MetaRow[],
  opts: { model: number; filter: "fdr" | "bonferroni" | "nominal" | "all"; variables?: string[]; stratum?: string },
): MetaRow[] {
  return rows
    .filter((r) => r.model_number === opts.model)
    .filter((r) => !opts.stratum || r.stratum === opts.stratum)
    .filter((r) => !opts.variables?.length || opts.variables.includes(targetOf(m, r)))
    .filter((r) => {
      if (opts.filter === "fdr") return (r.p_fdr ?? 1) < 0.05;
      if (opts.filter === "bonferroni") return (r.p_bonferroni ?? 1) < 0.05;
      if (opts.filter === "nominal") return r.p_value < 0.05;
      return true;
    })
    .sort((a, b) => a.p_value - b.p_value);
}

export function fmtNum(x: number | null | undefined, digits = 3): string {
  if (x === null || x === undefined || !Number.isFinite(x)) return "NA";
  return x.toFixed(digits);
}

export function fmtP(p: number | null | undefined): string {
  if (p === null || p === undefined || !Number.isFinite(p)) return "NA";
  if (p < 1e-4) return p.toExponential(1).replace("e", "×10^").replace("+", "");
  return p < 0.001 ? p.toFixed(4) : p.toFixed(3);
}

export function hitsTableMarkdown(hits: Hit[]): string {
  if (hits.length && hits.every((h) => h.hazard_ratio !== undefined)) {
    return `| Variable | Description | Term | HR (95% CI) | p | FDR q | I² | k | n | Deaths |\n|---|---|---|---|---|---|---|---|---|---|\n${hits
      .map((h) => `| ${h.target} | ${h.description} | ${h.term} | ${fmtNum(h.hazard_ratio, 2)} (${fmtNum(h.hr_low, 2)}, ${fmtNum(h.hr_high, 2)}) | ${fmtP(h.p_value)} | ${fmtP(h.p_fdr)} | ${h.i_squared === null ? "NA" : fmtNum(h.i_squared, 2)} | ${h.k ?? "NA"} | ${h.n_total ?? "NA"} | ${h.n_deaths ?? "NA"} |`)
      .join("\n")}`;
  }
  const head = "| Variable | Description | Term | β (95% CI) | p | FDR q | I² | k |\n|---|---|---|---|---|---|---|---|";
  const body = hits
    .map((h) => `| ${h.target} | ${h.description} | ${h.term} | ${h.hazard_ratio === undefined ? "" : "log HR "}${fmtNum(h.estimate)} (${fmtNum(h.ci_low)}, ${fmtNum(h.ci_high)}) | ${fmtP(h.p_value)} | ${fmtP(h.p_fdr)} | ${h.i_squared === null ? "NA" : fmtNum(h.i_squared, 2)} | ${h.k ?? "NA"} |`)
    .join("\n");
  return `${head}\n${body}`;
}
