/**
 * exwas-studio MCP server: a small, study-centric tool surface for writing
 * ExWAS and PheWAS papers. Every tool acts on the open study; every number
 * the assistant reports should come from a step's outputs.
 */
import { McpServer } from "@modelcontextprotocol/sdk/server/mcp.js";
import fs from "fs";
import path from "path";
import { z } from "zod";
import type { StudioConfig } from "./config.js";
import { makeExample } from "./example.js";
import { dataFingerprint } from "./fingerprint.js";
import { bindings, generateMethods, MODEL_DESCRIPTIONS, renderManuscript, writeSection } from "./paper.js";
import { chooseModel, compareMeta, filterRows, fmtNum, fmtP, loadMeta, loadRanges, rangeView, summarizeStep, toHit } from "./results.js";
import { isRunning, logTail, startRun } from "./runner.js";
import { Studio } from "./studio.js";
import type { StepType, StudyManifest } from "./study.js";

export const INSTRUCTIONS = `exwas-studio helps one researcher take one question from an exposome-phenome atlas entry to a reproducible paper.

How to work:
- One study at a time. A study is anchored on ONE phenotype (ExWAS: all exposures vs that phenotype) or ONE exposure (PheWAS: that exposure vs all phenotypes), optionally in a restricted population (inclusion criteria such as "RIDEXPRG == 1" for pregnant participants or "DIQ010 == 1" for people with diabetes).
- Start with find_variable, then study_new. The atlas results seed the study as step s01.
- Third entry point, "people like me": profile_ranges takes a demographic profile (age, sex, optionally ethnicity and income-to-poverty ratio, plus inclusion criteria such as pregnancy) and returns survey-weighted exposure percentiles for people with that profile. Present these as population ranges, never as a person's own levels or risk; mention the cycles used, flag ranges with few similar participants or most values at the detection limit, and point to an ExWAS/PheWAS study for associations.
- Plan analyses as steps with add_analysis. Each step has a rationale and is labelled pre-specified or exploratory: say which honestly. Prefer a few well-motivated steps (recompute in the study population, discovery/replication by cycle, stratification, sensitivity adjustment, dose-response, vibration of effects) over many ad hoc ones.
- Deaths are phenotypes too: MORT_ALL (any cause) and MORT_CVD, MORT_HEART, MORT_STROKE, MORT_CANCER, MORT_DIABETES, MORT_KIDNEY and others (find_variable "mortality"). NHANES adults are linked to the National Death Index up to the end of 2019. Results are hazard ratios from survey-weighted Cox models (estimate = log hazard ratio); report hazard_ratio with hr_low-hr_high and n_deaths. These studies are prospective, but sick people can have altered exposures: check reverse causation with a sensitivity step that sets exclude_first_years (2 or 5), and adjust for smoking (extra_covariates LBXCOT or SMQ020), which the default models leave out. A PheWAS scan includes the mortality outcomes.
- Recomputed scans run in the background (minutes to an hour). Check study_status; do not re-add a step to "retry" it, use run_step.
- Report only numbers returned by get_results/compare_steps/study_status. Cite the step id (e.g. "s03") next to each number. NHANES is cross-sectional (except for deaths): write "associated with", never causal language, and mention multiple testing (FDR) and heterogeneity (I²).
- The evidence step adds CTD (Comparative Toxicogenomics Database) to the literature lookup: for each hit, whether curators have linked that chemical to that disease, which human genes it interacts with and which pathways those genes enrich. Report it as mechanism and plausibility only. CTD carries no direction, no effect size and no population, so never write that CTD "supports", "confirms" or "replicates" an association, and never infer a direction from it. A chemical that is not in the CTD map, or a phenotype with no disease term, is "not looked up", not "no link".
- For the paper, use paper_methods for Methods, and write other sections with paper_write using tokens such as {{s02.n_fdr}}, {{s02.top1.description}} or {{s02.hit.LBXBCD.estimate|3}} instead of typing numbers. paper_render resolves tokens and lists any that are unresolved. Formats: |p (p-value), |2 (decimals), |pct, |int.
- When data is refreshed, refresh_data re-runs stale steps and records what changed in CHANGES.md; the manuscript re-renders with the new numbers.`;

function json(obj: unknown) {
  return { content: [{ type: "text" as const, text: JSON.stringify(obj, (_k, v) => (typeof v === "number" && !Number.isInteger(v) ? Number(v.toPrecision(5)) : v), 2) }] };
}
function fail(err: unknown) {
  return { content: [{ type: "text" as const, text: `Error: ${(err as Error).message ?? String(err)}` }], isError: true };
}
const safe =
  <A,>(fn: (a: A) => Promise<unknown> | unknown) =>
  async (a: A) => {
    try {
      return json(await fn(a));
    } catch (e) {
      return fail(e);
    }
  };

const MODEL = z.number().int().min(1).max(9).optional().describe("Atlas adjustment model (1 unadjusted, 2 full SES+demographics, 6 age/sex/ethnicity [default primary]). Defaults to the study's primary model.");

export function studyStatus(studio: Studio, m: StudyManifest) {
  const now = dataFingerprint(studio.cfg);
  return {
    study: m.id,
    title: m.title,
    question: m.question || undefined,
    anchor: m.anchor,
    population: m.population,
    primary_model: `${m.primary_model}: ${MODEL_DESCRIPTIONS[m.primary_model]}`,
    folder: studio.store.dir(m.id),
    data: { nhanes: now.nhanes?.name ?? null, atlas: now.atlas?.name ?? null },
    steps: m.steps.map((s) => {
      const last = studio.store.lastRun(s);
      const sum = last?.status === "done" ? summarizeStep(studio.store, m, s, undefined, 3) : null;
      return {
        id: s.id,
        type: s.type,
        title: s.title,
        prespecified: s.prespecified,
        status: last?.status ?? "not run",
        runs: s.runs.length,
        finished_at: last?.finished_at,
        error: last?.status === "failed" ? last.error : undefined,
        progress: last?.status === "running" ? logTail(studio.store, m, s, 3) : undefined,
        stale: last?.status === "done" && (last.data_fingerprint.nhanes?.sha256_head_tail !== now.nhanes?.sha256_head_tail) ? true : undefined,
        summary: sum ? { model: sum.model, n_tests: sum.n_tests, n_fdr05: sum.n_fdr05, top: sum.top.map((h) => `${h.target} ${h.description} ${h.hazard_ratio === undefined ? `β=${fmtNum(h.estimate, 3)}` : `HR=${fmtNum(h.hazard_ratio, 2)}`} p=${fmtP(h.p_value)}`), ...(sum.extra && typeof sum.extra.n_replicated === "number" ? { n_discovered: sum.extra.n_discovered, n_replicated: sum.extra.n_replicated } : {}) } : undefined,
      };
    }),
    recent_journal: m.journal.slice(-5),
  };
}

export function createServer(cfg: StudioConfig): McpServer {
  const studio = new Studio(cfg);
  // the web page's chat starts a server per message; it says which study is open
  if (process.env.EXWAS_STUDIO_OPEN_STUDY) studio.current = process.env.EXWAS_STUDIO_OPEN_STUDY;
  const server = new McpServer({ name: "exwas-studio", version: "0.1.0" }, { instructions: INSTRUCTIONS });

  server.registerTool(
    "find_variable",
    {
      title: "Find a phenotype or exposure",
      description: "Search the atlas catalog of NHANES phenotypes and exposures by name, code or category (e.g. 'fasting glucose', 'cadmium', 'LBXGLU', 'mortality', 'death from cancer'). Returns codes, descriptions, categories, cycles and the largest per-cycle sample size.",
      inputSchema: {
        query: z.string().describe("Words or a variable code"),
        kind: z.enum(["phenotype", "exposure"]).optional(),
        limit: z.number().int().min(1).max(50).optional(),
      },
    },
    safe(async ({ query, kind, limit }) => ({ results: await studio.findVariable(query, kind, limit ?? 15) })),
  );

  server.registerTool(
    "study_new",
    {
      title: "Start a study from an atlas entry",
      description: "Create a study anchored on one phenotype (ExWAS) or one exposure (PheWAS), optionally restricted to a population by inclusion criteria. Seeds step s01 with the published atlas estimates and returns its top associations.",
      inputSchema: {
        phenotype: z.string().optional().describe("Phenotype code for an ExWAS, e.g. LBXGLU, or MORT_ALL / MORT_HEART / MORT_CANCER ... for deaths"),
        exposure: z.string().optional().describe("Exposure code for a PheWAS, e.g. LBXBCD"),
        title: z.string().optional(),
        question: z.string().optional().describe("The research question in one or two sentences"),
        criteria: z.string().optional().describe("Inclusion criteria as an expression over NHANES variables, e.g. 'RIDEXPRG == 1' (pregnant) or 'DIQ010 == 1 & RIDAGEYR >= 20'. Applies to every recomputed step."),
        population_label: z.string().optional().describe("Plain-language name for the population, e.g. 'pregnant women'"),
        primary_model: MODEL,
      },
    },
    safe(async (a) => {
      if (!!a.phenotype === !!a.exposure) throw new Error("Give exactly one of phenotype (ExWAS) or exposure (PheWAS).");
      const { m, seed } = await studio.newStudy({
        anchorType: a.phenotype ? "phenotype" : "exposure",
        variable: (a.phenotype ?? a.exposure)!,
        title: a.title,
        question: a.question,
        criteria: a.criteria,
        populationLabel: a.population_label,
        primaryModel: a.primary_model,
      });
      const s = studio.store.getStep(m, seed.id);
      const last = studio.store.lastRun(s);
      if (last?.status === "running") return { study: m.id, title: m.title, folder: studio.store.dir(m.id), population: m.population, step: s.id, status: "running", note: "The atlas has no deaths, so the full scan is running in the background as the first step (a few minutes); check study_status." };
      return {
        study: m.id,
        title: m.title,
        folder: studio.store.dir(m.id),
        population: m.population,
        seed: last?.status === "done" ? summarizeStep(studio.store, m, s, undefined, 10) : { status: last?.status, error: last?.error, log: logTail(studio.store, m, s, 15) },
        note: m.population.criteria
          ? "The atlas seed covers all participants; recompute the scan in this population with add_analysis(type='scan')."
          : "Next: add_analysis to recompute (scan), replicate, stratify or test sensitivity.",
      };
    }),
  );

  server.registerTool(
    "profile_ranges",
    {
      title: "Exposure ranges for people like me",
      description: "Third entry point: describe a person (age and sex, optionally ethnicity and income-to-poverty ratio, and inclusion criteria such as pregnancy) and get, for every exposure or one category, the survey-weighted 5th-95th percentiles for people with that profile, how their median compares with everyone's, and which phenotypes each exposure is associated with in the atlas. Creates a re-runnable profile study. All exposures take a few minutes and run in the background; a category or a list of exposures returns at once.",
      inputSchema: {
        age: z.number().min(1).max(85).describe("Age in years"),
        sex: z.enum(["male", "female"]),
        ethnicity: z.enum(["mexican_american", "other_hispanic", "non_hispanic_white", "non_hispanic_black", "other"]).optional().describe("NHANES RIDRETH1 groups. Leave out to average over ethnicity"),
        income_to_poverty_ratio: z.number().min(0).max(5).optional().describe("Family income-to-poverty ratio (NHANES INDFMPIR, 0-5). Leave out to average over income"),
        criteria: z.string().optional().describe("Who the reference population is, e.g. 'RIDEXPRG == 1' (pregnant) or 'DIQ010 == 1' (diagnosed diabetes)"),
        population_label: z.string().optional().describe("Plain-language name for the reference population, e.g. 'pregnant women'"),
        exposures: z.array(z.string()).optional().describe("Only these exposures, e.g. ['LBXBPB','LBXBCD']"),
        category: z.string().optional().describe("Only one atlas category or subcategory, e.g. 'metals', 'pfas', 'phthalates'"),
        recent_cycles: z.number().int().min(1).max(5).optional().describe("Use the most recent N cycles that measured each exposure (default 2)"),
        label: z.string().optional().describe("Name for the profile, e.g. 'me' or 'pregnant woman, 30'"),
      },
    },
    safe(async (a) => {
      const profile = { age: a.age, sex: a.sex, ethnicity: a.ethnicity, pir: a.income_to_poverty_ratio, label: a.label };
      Object.keys(profile).forEach((k) => (profile as any)[k] === undefined && delete (profile as any)[k]);
      const { m, step } = await studio.newProfileStudy({ profile, criteria: a.criteria, populationLabel: a.population_label, targets: a.exposures, category: a.category, recentCycles: a.recent_cycles });
      const s = studio.store.getStep(m, step.id);
      const last = studio.store.lastRun(s);
      return {
        study: m.id,
        title: m.title,
        population: m.population,
        status: last?.status,
        result: last?.status === "done" ? summarizeStep(studio.store, m, s, undefined, 10) : undefined,
        error: last?.status === "failed" ? last.error : undefined,
        note: last?.status === "running" ? "Running in the background over all exposures; check study_status, then get_results." : "Use get_results with targets for more exposures, or add_analysis(type='ranges') with another profile to compare.",
      };
    }),
  );

  server.registerTool(
    "study_list",
    { title: "List studies", description: "List all studies with their anchor, population and number of steps.", inputSchema: {} },
    safe(() => ({ current: studio.current, studies: studio.store.list().map((m) => ({ id: m.id, title: m.title, anchor: m.anchor.variable, population: m.population.label, steps: m.steps.length, created_at: m.created_at })) })),
  );

  server.registerTool(
    "study_open",
    { title: "Open a study", description: "Make a study the current one and show its status.", inputSchema: { study_id: z.string() } },
    safe(({ study_id }) => studyStatus(studio, studio.study(study_id))),
  );

  server.registerTool(
    "study_status",
    { title: "Study status", description: "Steps, run status and progress, headline results, staleness against the current data, and the latest journal entries.", inputSchema: { study_id: z.string().optional() } },
    safe(({ study_id }) => studyStatus(studio, studio.study(study_id))),
  );

  server.registerTool(
    "add_analysis",
    {
      title: "Add an analysis step",
      description: `Add one analysis step to the open study and (by default) start it. Types:
- scan: recompute the full ExWAS/PheWAS from individual-level data (in the study population). Optional models, series (cycles A..J), targets.
- replication: split a finished scan's cycles into discovery and replication sets (no recompute; fast).
- stratified: repeat a scan within strata (>= 2 {label, criteria}) and test whether associations differ between strata. The default test is a pooled survey-weighted model with an exposure x stratum interaction (outcome and exposure standardised on the combined sample, all cycles stacked); Cochran's Q on per-stratum UWLS estimates is anti-conservative with few cycles and is only kept for comparison.
- sensitivity: re-run with extra_covariates and/or narrower criteria, usually on targets_from an earlier step's hits.
- dose_response: exposures as survey-weighted quartiles (or quantile_breaks) vs the lowest.
- vibration: re-estimate across all 9 adjustment models to show sensitivity to model choice.
- ranges: exposure percentiles for a demographic profile (profile {age, sex, ethnicity?, pir?}; targets or category), e.g. for the exposures that came up in a scan.
- evidence: triangulate a finished step's hits against the published literature in the Exposome Evidence Atlas (papers, independent cohorts, direction agreement, with NHANES-based papers excluded for "external" support), and against CTD (ctdbase.org): curated chemical-disease links, the chemical's interacting genes and its enriched pathways. CTD has no direction and no population: it speaks to biological plausibility, never to whether an association replicates.
- literature_check: the reverse lookup. Instead of starting from this study's hits, it starts from every published finding the atlas holds for the study's phenotype, maps each published exposure back to the NHANES variable that measures it, and reports what a finished scan says about it - including the nulls. Use it to answer "the literature says X moves this outcome; what do these data say?", which the evidence step cannot answer because it only looks up associations that already passed a filter.`,
      inputSchema: {
        type: z.enum(["scan", "replication", "stratified", "sensitivity", "dose_response", "vibration", "evidence", "literature_check", "ranges"]),
        title: z.string().describe("Short name, e.g. 'Full ExWAS in pregnant women'"),
        rationale: z.string().describe("Why this analysis: what question it answers or what bias it addresses"),
        prespecified: z.boolean().describe("true if planned before seeing results of this study; false if exploratory/data-driven"),
        run: z.boolean().optional().describe("Start immediately (default true)"),
        models: z.array(z.number().int().min(1).max(9)).optional().describe("Adjustment models to fit (default 1, 2, 6)"),
        series: z.array(z.string()).optional().describe("Restrict to cycles, e.g. ['E','F','G','H','I','J']"),
        targets: z.array(z.string()).optional().describe("Restrict to these exposures (ExWAS) or phenotypes (PheWAS)"),
        targets_from: z.object({ step_id: z.string(), filter: z.enum(["fdr", "bonferroni", "nominal"]).optional(), model: z.number().int().optional() }).optional().describe("Take targets from an earlier step's hits"),
        criteria: z.string().optional().describe("Extra inclusion criteria for this step (combined with the study population)"),
        extra_covariates: z.array(z.string()).optional().describe("Additional adjustment variables, e.g. ['BMXBMI','LBXCOT']"),
        strata: z.array(z.object({ label: z.string(), criteria: z.string() })).optional().describe("For stratified: e.g. [{label:'men',criteria:'RIAGENDR == 1'},{label:'women',criteria:'RIAGENDR == 2'}]"),
        source_step_id: z.string().optional().describe("For replication: the scan to split. For evidence: the step whose hits to look up. For literature_check: the scan whose estimates to read"),
        filter: z.enum(["fdr", "bonferroni", "nominal", "all"]).optional().describe("For evidence: which hits of the source step (default fdr)"),
        source_model: z.number().int().min(1).max(9).optional().describe("For evidence: model of the source step (default primary)"),
        max_targets: z.number().int().optional().describe("For evidence: at most this many hits (default 100)"),
        related_outcomes: z.boolean().optional().describe("For evidence: also report literature on related outcomes from the entity map (labelled related, never counted as support). Default true"),
        ctd: z.boolean().optional().describe("For evidence: also look the hits up in CTD (chemical-disease links, genes, pathways). Default true when the CTD data is present"),
        profile: z.object({
          age: z.number().min(1).max(85),
          sex: z.enum(["male", "female"]),
          ethnicity: z.enum(["mexican_american", "other_hispanic", "non_hispanic_white", "non_hispanic_black", "other"]).optional(),
          pir: z.number().min(0).max(5).optional(),
          label: z.string().optional(),
        }).optional().describe("For ranges: the person to describe (defaults to the study's profile)"),
        category: z.string().optional().describe("For ranges: only exposures of this atlas category, e.g. 'metals'"),
        null_splits: z.number().int().min(0).max(200).optional().describe("For stratified: also calibrate the between-stratum test against N random pseudo-strata splits (labels shuffled within cycle), reporting how many 'differences' a scan finds by chance. 20-60 is typical; costs N refits of the interaction model"),
        min_variation: z.number().int().min(0).optional().describe("For stratified: skip the between-stratum test when fewer than this many people in a stratum have a non-modal exposure value (often all but a few are non-detects); reported as 'not tested: sparse variation'. Default 10"),
        null_model: z.number().int().min(1).max(9).optional().describe("For stratified null calibration: the model to calibrate (default: the first requested)"),
        recent_cycles: z.number().int().min(1).max(5).optional().describe("For ranges: most recent N cycles per exposure (default 2)"),
        discovery: z.array(z.string()).optional().describe("For replication: discovery cycles, e.g. ['A','B','C','D']"),
        replication: z.array(z.string()).optional().describe("For replication: replication cycles"),
        quantile_breaks: z.array(z.number()).optional(),
        exclude_first_years: z.number().min(0).max(15).optional().describe("Mortality outcomes only: leave out people followed for less than this many years (deaths and others), e.g. 2, to reduce reverse causation"),
        mortality: z.boolean().optional().describe("PheWAS only: include the mortality outcomes when no targets are given (default true)"),
        min_events: z.number().int().min(10).optional().describe("Mortality outcomes only: minimum deaths per exposure (default 50)"),
        min_n_after: z.number().int().optional().describe("Minimum participants per cycle after criteria (default 200)"),
      },
    },
    safe(async (a) => {
      const m = studio.study();
      const { type, title, rationale, prespecified, run, ...params } = a;
      const { m: m2, step } = await studio.addAnalysis(m, { type: type as StepType, title, rationale, prespecified, run: run ?? true, params });
      const s = studio.store.getStep(m2, step.id);
      const last = studio.store.lastRun(s);
      return {
        step: s.id,
        type: s.type,
        params: s.params,
        status: last?.status ?? "not started",
        result: last?.status === "done" ? summarizeStep(studio.store, m2, s) : undefined,
        error: last?.status === "failed" ? last.error : undefined,
        script: path.join(studio.store.stepDir(m2, s), "analysis.R"),
        note: last?.status === "running" ? "Running in the background; check study_status." : undefined,
      };
    }),
  );

  server.registerTool(
    "run_step",
    { title: "Re-run a step", description: "Re-run a step (after a failure, or to refresh it). Earlier outputs are kept in history/ for comparison.", inputSchema: { step_id: z.string(), wait: z.boolean().optional().describe("Block until done (only for quick steps)") } },
    safe(async ({ step_id, wait }) => {
      const m = studio.study();
      const s = studio.store.getStep(m, step_id);
      await startRun(studio.store, m, s, { reason: "rerun", wait: !!wait });
      const last = studio.store.lastRun(s);
      return { step: s.id, status: last?.status, error: last?.error, result: last?.status === "done" ? summarizeStep(studio.store, m, s) : undefined };
    }),
  );

  server.registerTool(
    "get_results",
    {
      title: "Get results of a step",
      description: "Associations from a finished step: β (SD units), 95% CI, p, FDR q, I², number of cycles k and total n. For deaths: hazard_ratio with hr_low and hr_high, and n_deaths (estimate is then the log hazard ratio). For replication steps also returns discovery/replication estimates; for stratified steps, per-stratum results and heterogeneity.",
      inputSchema: {
        step_id: z.string(),
        model: MODEL,
        filter: z.enum(["fdr", "bonferroni", "nominal", "all"]).optional().describe("Default: all, sorted by p"),
        variables: z.array(z.string()).optional(),
        stratum: z.string().optional(),
        top_n: z.number().int().min(1).max(500).optional(),
      },
    },
    safe(({ step_id, model, filter, variables, stratum, top_n }) => {
      const m = studio.study();
      const s = studio.store.getStep(m, step_id);
      if (isRunning(s)) return { step: s.id, status: "running", progress: logTail(studio.store, m, s, 5) };
      if (s.type === "ranges") {
        const rr = loadRanges(studio.store, m, s);
        const want = variables?.map((v) => v.toUpperCase());
        const sel = (want ? rr.filter((r) => want.includes(r.exposure.toUpperCase())) : rr.filter((r) => !r.error)).slice(0, top_n ?? 25);
        return { step: s.id, title: s.title, profile: s.params.profile, results: sel.map((r) => (r.error ? { exposure: r.exposure, not_estimated: r.error } : rangeView(r, m.population.criteria ? "reference" : "everyone"))), files: { ranges: path.join(studio.store.outputDir(m, s), "ranges.csv") } };
      }
      const rows = loadMeta(studio.store, m, s);
      const mod = chooseModel(m, rows, model);
      const sel = filterRows(m, rows, { model: mod, filter: filter ?? "all", variables, stratum }).slice(0, top_n ?? 25);
      const sum = summarizeStep(studio.store, m, s, mod, 0);
      return {
        step: s.id,
        title: s.title,
        model: `${mod}: ${MODEL_DESCRIPTIONS[mod]}`,
        counts: sum ? { n_tests: sum.n_tests, n_fdr05: sum.n_fdr05, n_bonferroni05: sum.n_bonferroni05 } : undefined,
        extra: summarizeStep(studio.store, m, s, mod, top_n ?? 10)?.extra,
        results: sel.map((r) => toHit(m, r)),
        files: { meta: path.join(studio.store.outputDir(m, s), "meta.csv"), per_cycle: path.join(studio.store.outputDir(m, s), "per_unit.csv") },
      };
    }),
  );

  server.registerTool(
    "compare_steps",
    { title: "Compare two steps", description: "Concordance between two steps' results (e.g. atlas seed vs recomputed scan, all participants vs a sub-population): correlation of estimates, sign agreement, FDR hits gained and lost, largest changes.", inputSchema: { step_a: z.string(), step_b: z.string(), model: MODEL } },
    safe(({ step_a, step_b, model }) => {
      const m = studio.study();
      const a = studio.store.getStep(m, step_a);
      const b = studio.store.getStep(m, step_b);
      const rb = loadMeta(studio.store, m, b);
      const mod = chooseModel(m, rb, model);
      return { a: a.id, b: b.id, model: mod, ...compareMeta(m, loadMeta(studio.store, m, a), rb, mod) };
    }),
  );

  server.registerTool(
    "refresh_data",
    {
      title: "Check for new data and re-run",
      description: "Compare each step's recorded data fingerprint with the current data files. With check_only, list stale steps; otherwise re-run them in order (this blocks until done; use the CLI `exwas-studio refresh` for long refreshes), write CHANGES.md and re-render the manuscript.",
      inputSchema: { check_only: z.boolean().optional(), force: z.boolean().optional().describe("Re-run every step even if data is unchanged") },
    },
    safe(async ({ check_only, force }) => {
      const m = studio.study();
      return { study: m.id, data: dataFingerprint(cfg), steps: await studio.refresh(m, { checkOnly: check_only ?? true, force: !!force }) };
    }),
  );

  server.registerTool(
    "study_upgrade_engine",
    {
      title: "Upgrade the study's engine",
      description: "Each study pins its own copy of the R engine so results stay reproducible. After exwas-studio is updated, this replaces the pinned copy (keeping the old one in engine-history/) and journals the change; steps run with the old engine then show as stale and refresh_data re-runs them.",
      inputSchema: {},
    },
    safe(() => {
      const m = studio.study();
      return studio.upgradeEngine(m);
    }),
  );

  server.registerTool(
    "make_figure",
    {
      title: "Make a figure",
      description: "Draw a publication figure from a step (PNG + PDF in the study's figures/ folder, with the spec to re-draw it): volcano (all associations), forest (top N with 95% CI; by_stratum for stratified steps), concordance (this step vs compare_step_id), manhattan (every association; order='correlation' puts the top finding leftmost and the rest by |Spearman r| with it, showing which hits may be one signal; order='category' groups by nhanespewas category; rank_by p or approximate partial R²; lead overrides the top finding).",
      inputSchema: {
        step_id: z.string(),
        kind: z.enum(["volcano", "forest", "concordance", "manhattan"]),
        model: MODEL,
        top_n: z.number().int().min(3).max(60).optional(),
        compare_step_id: z.string().optional(),
        stratum: z.string().optional(),
        by_stratum: z.boolean().optional(),
        order: z.enum(["correlation", "category"]).optional().describe("manhattan only; default correlation"),
        rank_by: z.enum(["p", "r2"]).optional().describe("manhattan only: y axis and what makes the top finding; default p"),
        lead: z.string().optional().describe("manhattan only: variable code to put leftmost instead of the top finding"),
      },
    },
    safe(async (a) => {
      const m = studio.study();
      const s = studio.store.getStep(m, a.step_id);
      const cmp = a.compare_step_id ? studio.store.getStep(m, a.compare_step_id) : undefined;
      if (a.kind === "concordance" && !cmp) throw new Error("concordance needs compare_step_id");
      if (a.kind === "manhattan") {
        const r = await studio.manhattan(m, s, { model: a.model, order: a.order, rankBy: a.rank_by, lead: a.lead, stratum: a.stratum, topN: a.top_n, draw: true });
        const near = r.data.points.filter((p) => p.target !== r.data.lead && p.r !== null && (p.p_fdr ?? 1) < 0.05).sort((x, y) => Math.abs(y.r!) - Math.abs(x.r!));
        return {
          png: r.png, pdf: r.pdf, data_file: r.data_file, model: r.model, lead: r.data.lead,
          variables: r.data.n_variables, r_unknown: r.data.n_variables - r.data.n_with_r,
          fdr_hits_most_correlated_with_lead: near.slice(0, 10).map((p) => ({ variable: p.target, description: p.description, r: p.r, n_pairs: p.n_pairs, p: p.p })),
        };
      }
      return studio.figure(m, s, { kind: a.kind, model: a.model, topN: a.top_n, compareStep: cmp, stratum: a.stratum, byStratum: a.by_stratum });
    }),
  );

  server.registerTool(
    "make_example",
    {
      title: "Make a reproducible example",
      description: "Package ONE association of a finished step as a small folder that anyone with R and the data can run: the study's R engine, the parameters, the reported numbers and example.R, which re-estimates the association from individual-level data and compares. The example is run once here; `reproduced` says whether every number came back. Takes up to a minute.",
      inputSchema: { step_id: z.string(), variable: z.string().describe("Exposure (ExWAS) or phenotype (PheWAS) code"), model: MODEL },
    },
    safe(async ({ step_id, variable, model }) => {
      const m = studio.study();
      return { study: m.id, ...(await makeExample(studio.store, m, studio.store.getStep(m, step_id), variable, model)) };
    }),
  );

  if (process.env.EXWAS_STUDIO_WEB) {
    server.registerTool(
      "wait_for_step",
      {
        title: "Wait for a step to finish",
        description: "Block until a background step finishes, then return its headline results (or its error). Returns after 20 minutes at the latest with status running; call it again to keep waiting.",
        inputSchema: { step_id: z.string() },
      },
      safe(async ({ step_id }) => {
        const until = Date.now() + 20 * 60_000;
        for (;;) {
          const m = studio.study();
          const s = studio.store.getStep(m, step_id);
          const last = studio.store.lastRun(s);
          if (last?.status !== "running") return { step: s.id, status: last?.status ?? "not started", error: last?.error, result: last?.status === "done" ? summarizeStep(studio.store, m, s) : undefined };
          if (Date.now() > until) return { step: s.id, status: "running", progress: logTail(studio.store, m, s, 3) };
          await new Promise((r) => setTimeout(r, 2000));
        }
      }),
    );
    server.registerTool(
      "show_plot",
      {
        title: "Change the plot on the page",
        description: "Change what the plot on the web page shows. view: correlation (Manhattan, variables ordered by correlation with `lead`), category (Manhattan by nhanespewas category) or volcano. lead: any variable code in the step's results, default the top finding. The step must have results.",
        inputSchema: {
          step_id: z.string(),
          view: z.enum(["correlation", "category", "volcano"]).optional(),
          lead: z.string().optional(),
          rank_by: z.enum(["p", "r2"]).optional(),
          model: MODEL,
          stratum: z.string().optional().describe("Required for a stratified step"),
        },
      },
      safe((a) => {
        const m = studio.study();
        const s = studio.store.getStep(m, a.step_id);
        const rows = loadMeta(studio.store, m, s);
        if (!rows.length || ["replication", "evidence", "literature_check", "ranges"].includes(s.type)) throw new Error(`${s.id} (${s.type}) has nothing to plot${studio.store.lastRun(s)?.status === "running" ? " yet; it is still running" : ""}.`);
        const strata = [...new Set(rows.map((r) => r.stratum).filter(Boolean))];
        if (strata.length && !strata.includes(a.stratum)) throw new Error(`Choose a stratum: ${strata.join(", ")}`);
        const model = chooseModel(m, rows, a.model);
        if (!rows.some((r) => r.model_number === model)) throw new Error(`${s.id} has no model ${model}.`);
        if (a.lead && !rows.some((r) => r.model_number === model && (m.anchor.type === "phenotype" ? r.exposure : r.phenotype) === a.lead)) throw new Error(`${a.lead} is not in the results of ${s.id}.`);
        if (a.rank_by === "r2" && s.type === "atlas_seed") throw new Error("The atlas step has no R2; use a scan step.");
        return { study: m.id, step: s.id, view: a.view ?? "correlation", lead: a.lead ?? null, rank_by: a.rank_by ?? "p", model, stratum: a.stratum ?? null };
      }),
    );
  }

  server.registerTool(
    "paper_methods",
    { title: "Generate Methods", description: "Write the Methods section from the study manifest and run records (data, cycles, population, models, meta-analysis, multiple testing, each additional analysis, software versions). Regenerated on every render, so it always matches what ran.", inputSchema: {} },
    safe(() => {
      const m = studio.study();
      const text = generateMethods(studio.store, m);
      fs.writeFileSync(path.join(studio.store.dir(m.id), "paper", "methods.generated.md"), text + "\n");
      return { methods: text };
    }),
  );

  server.registerTool(
    "paper_write",
    {
      title: "Write a manuscript section",
      description: "Save a section (title, abstract, introduction, results, discussion, or any name) as Markdown. Use tokens for every number, e.g. {{s02.n_fdr}}, {{s02.top1.description}}, {{s02.hit.LBXBCD.estimate|3}} (p-values: |p). Omit a 'methods' section to use the generated one. Returns the rendered text and unresolved tokens.",
      inputSchema: { section: z.string(), markdown: z.string() },
    },
    safe(({ section, markdown }) => {
      const m = studio.study();
      writeSection(studio.store, m, section, markdown);
      studio.store.journal(m, "paper", `Section ${section} written.`);
      studio.store.save(m);
      const r = renderManuscript(studio.store, m);
      return { saved: section, manuscript: r.file, unresolved_tokens: r.unresolved, rigor_gaps: r.rigor.filter((x) => !x.ok).map((x) => x.check) };
    }),
  );

  server.registerTool(
    "paper_render",
    {
      title: "Render the manuscript",
      description: "Assemble paper/manuscript.md from the sections, generated Methods, Table 1 and the analysis log, filling tokens from the latest outputs. With list_tokens, also return the available tokens (optionally only those starting with a prefix such as 's03.').",
      inputSchema: {
        list_tokens: z.boolean().optional(),
        prefix: z.string().optional(),
        primary_step_id: z.string().optional().describe("Make this scan the paper's primary scan (Table 1, rigor checks). Default: the latest scan of every eligible variable"),
      },
    },
    safe(({ list_tokens, prefix, primary_step_id }) => {
      const m = studio.study();
      if (primary_step_id) {
        const s = studio.store.getStep(m, primary_step_id);
        if (s.type !== "scan") throw new Error(`${s.id} is a ${s.type} step; the primary step must be a scan.`);
        m.primary_step = s.id;
        studio.store.journal(m, "note", `Primary scan for the paper set to ${s.id}.`);
        studio.store.save(m);
      }
      const r = renderManuscript(studio.store, m);
      const out: Record<string, unknown> = { manuscript: r.file, sections: r.sections, unresolved_tokens: r.unresolved, citations_needed: (r.text.match(/\[citation needed/g) ?? []).length, rigor_gaps: r.rigor.filter((x) => !x.ok) };
      if (list_tokens) {
        const b = bindings(studio.store, m);
        out.tokens = [...b.keys()].filter((k) => !prefix || k.startsWith(prefix)).filter((k) => prefix || !k.includes(".hit.")).slice(0, 300);
        if (!prefix) out.hint = "Per-variable tokens look like sNN.hit.<VARIABLE>.estimate|ci_low|ci_high|p|q|i2|k|n (add .mN for another model). Pass prefix='sNN.hit.' to list them.";
      }
      return out;
    }),
  );

  server.registerTool(
    "study_note",
    { title: "Add a note to the journal", description: "Record an interpretation, decision or caveat in the study journal (kept with the study and shown in status).", inputSchema: { text: z.string() } },
    safe(({ text }) => {
      const m = studio.study();
      studio.store.journal(m, "note", text);
      studio.store.save(m);
      return { ok: true, journal_entries: m.journal.length };
    }),
  );

  server.registerPrompt(
    "start-exwas-paper",
    { title: "Start an ExWAS paper", description: "Begin a phenotype-anchored ExWAS study", argsSchema: { phenotype: z.string().describe("Phenotype name or code"), population: z.string().optional().describe("Optional population, e.g. 'pregnant women'") } },
    ({ phenotype, population }) => ({
      messages: [{
        role: "user",
        content: {
          type: "text",
          text: `I want to write an ExWAS paper on ${phenotype}${population ? ` in ${population}` : ""}. Use exwas-studio: find the variable${population ? " and the NHANES variables that define the population" : ""}, start the study, summarise the atlas seed (number of FDR hits, top associations, heterogeneity), then propose 3-5 pre-specified analyses with a one-line rationale each and wait for my go-ahead before adding them.`,
        },
      }],
    }),
  );

  server.registerPrompt(
    "start-phewas-paper",
    { title: "Start a PheWAS (reverse) paper", description: "Begin an exposure-anchored PheWAS study to find the phenotypes an exposure is associated with", argsSchema: { exposure: z.string(), population: z.string().optional() } },
    ({ exposure, population }) => ({
      messages: [{
        role: "user",
        content: {
          type: "text",
          text: `I want to find the evidence for ${exposure} across the phenome${population ? ` in ${population}` : ""} (a reverse PheWAS). Use exwas-studio: find the exposure, start the study, summarise the atlas seed by phenotype category, then propose 3-5 pre-specified analyses (recompute, replication by cycle, sensitivity, vibration) and wait for my go-ahead.`,
        },
      }],
    }),
  );

  return server;
}
