# exwas-studio

**A focused, reproducible agent for writing ExWAS and PheWAS papers on the exposome–phenome atlas.**

[ExposomeQL](https://github.com/chiragjp/exposomeql) (live at [ea.exposomeatlas.com](https://ea.exposomeatlas.com)) exposes ~74 tools: a broad, open-ended analysis surface. exwas-studio is the opposite: about 15 tools that take **one question** from an atlas entry (e.g. [fasting glucose](https://pe.exposomeatlas.com/?phenotype=LBXGLU)) to a paper you could submit, with every number traceable to a script that can be re-run, and re-run automatically when the data is refreshed.

- **Two entry points.** *ExWAS:* start from a phenotype and scan every exposure. *PheWAS (reverse):* start from an exposure and scan every phenotype, i.e. "what is the evidence for this exposure across the phenome?"
- **Populations.** Restrict a study with inclusion criteria, e.g. pregnant participants (`RIDEXPRG == 1`) or adults with diabetes (`DIQ010 == 1 & RIDAGEYR >= 20`). Criteria variables are pulled from their own NHANES tables and linked by `SEQN`.
- **The atlas method, recomputed.** Each pair is estimated within each survey cycle with nhanespewas (`pe_by_table_flex_adjust`, survey-weighted, phenotype in SD units, log10 + SD-scaled exposures), then combined with UWLS meta-analysis and BH-FDR. This mirrors `pipeline/pe_by_tables_adj.R` and `pipeline/pe_meta_uwls_adj.R`, so a recomputed scan in all participants should reproduce the published atlas. Use `compare_steps s01 s02` to check.
- **Three ways in.** Phenotype-first (ExWAS), exposure-first (PheWAS), or **people like me**: `profile_ranges` takes a demographic profile (age, sex, optionally ethnicity and income-to-poverty ratio, plus criteria such as pregnancy) and returns survey-weighted 5th–95th percentiles of every exposure for that profile (quantile regression of the log10 exposure, most recent cycles per exposure), how the profile's median compares with everyone's, and the phenotypes each exposure is associated with in the atlas. These are population ranges, not a person's own levels or risk.
- **A small set of analyses**, each a logged step with a rationale and a *pre-specified / exploratory* label: `scan`, `replication` (discovery vs replication cycles), `stratified` (with between-stratum heterogeneity), `sensitivity` (extra covariates / narrower criteria), `dose_response` (quantiles), `vibration` (all 9 adjustment models), and `evidence`: triangulate hits against the literature layer of the [Exposome Evidence Atlas](https://evidence.exposomeatlas.com) (papers, independent cohorts, direction agreement, with NHANES-based papers excluded for external support) and against [CTD](https://ctdbase.org) (curated chemical-disease links, interacting genes, enriched pathways).
- **Reproducible by construction.** Each step folder holds `params.json`, the exact `analysis.R` that produced `output/`, and the R log; the study pins its own copy of the engine; `run_all.R` re-runs everything from raw data.
- **Auto-refresh.** Every run records a fingerprint of the data it read. When a new NHANES or atlas build appears, `exwas-studio refresh --all` re-runs stale steps in order, keeps the old outputs in `history/`, writes what changed to `CHANGES.md`, and re-renders the manuscript.
- **A living manuscript.** Methods are generated from the manifest and run records. Prose uses tokens (`{{s02.n_fdr}}`, `{{s02.hit.LBXBCD.estimate|3}}`, `{{s03.replication_rate|pct}}`) instead of typed numbers, so the paper updates when the data does. A rigor checklist (whole-scan context, FDR, all cycles, replication, robustness, pre-registration labels) is appended to every render: the built-in answer to the formulaic single-factor NHANES papers described by [Suchak et al., PLoS Biol 2025](https://doi.org/10.1371/journal.pbio.3003152).

## Deaths as phenotypes

Death from any cause and from single causes can be chosen like any other phenotype: `study_new(phenotype="MORT_ALL")`, or search "mortality" on the page. NHANES adults are linked to the National Death Index, with follow-up to the end of 2019 (the `mortality` table of the nhanespewas database; survey cycles 1999–2000 to 2017–2018).

| Code | Death from |
|---|---|
| `MORT_ALL` | any cause |
| `MORT_CVD` | heart disease or stroke |
| `MORT_HEART`, `MORT_STROKE`, `MORT_CANCER`, `MORT_RESP`, `MORT_ACCIDENT`, `MORT_ALZHEIMER`, `MORT_DIABETES`, `MORT_FLU`, `MORT_KIDNEY`, `MORT_OTHER` | one underlying cause |

A cause is listed when the data has at least 50 deaths from it. What differs from the other phenotypes (`r/studio_mortality.R`):

- **Model.** One survey-weighted Cox model per exposure over all cycles, with a separate baseline hazard per cycle. Cycles are not meta-analysed, because recent ones have few deaths; cycle-specific models are used only for I², in cycles with at least 20 deaths. For a single cause, people who die of something else are censored at death. A `replication` step therefore fits each half of the cycles again.
- **Estimate.** The hazard ratio per SD of the exposure. `estimate` is its log; results, tables and tokens also give `hazard_ratio`/`hr`, `hr_low`, `hr_high` and the number of deaths. R² is 1 − exp(−t²/deaths) and cannot be compared with the R² of a measured phenotype.
- **Adjustment.** The primary model is 2 (age, sex, ethnicity, income, education). Smoking is not in it: add `LBXCOT` or `SMQ020` as `extra_covariates`.
- **Reverse causation.** `exclude_first_years: 2` in a `sensitivity` step leaves out people followed for less than 2 years. The rigor checklist asks for this step and for a smoking-adjusted one.
- **Few deaths.** An exposure needs 50 deaths in its sample (`min_events`); a level of a categorical exposure needs 5, and so does the group whose value differs from their cycle's most common one (often the detection limit). The standard error is the larger of the design-based and the model-based one, because the design-based one is too small for rarely detected chemicals.
- **Start of the study.** `s01` is a new scan (about 3 minutes on a laptop), not a stored result: the atlas has no deaths, and the `mortality_exwas*` tables that exposomeql stores were made without the checks above and hold false hits from chemicals that almost nobody has at detectable levels.
- **PheWAS.** A scan that starts from an exposure includes the deaths too (`mortality: false` leaves them out). Studies made before this need `study_upgrade_engine` first.

## CTD: what is known about the chemical

An `evidence` step also looks each hit up in the [Comparative Toxicogenomics Database](https://ctdbase.org), as filtered to the NHANES chemicals and written to parquet by exposomeql (`npx tsx scripts/ctd-etl.ts`, into `<data dir>/ctd/parquet`; `EXWAS_STUDIO_CTD_DIR` overrides). `ctd: false` turns it off.

For every hit it reports whether CTD curators have linked that chemical to that disease (`marker/mechanism` or `therapeutic`), the diseases they inferred from shared genes with the inference score, the human genes the chemical interacts with most often, and the pathways those genes enrich.

**CTD is not evidence for the association.** It is laboratory and literature knowledge about a chemical, with no direction, no effect size and no population, so it speaks to biological plausibility and to a mechanism worth naming, never to whether an association replicates. The tools and the agent are told so, and the paper layer never counts it as support.

Two mappings make the lookup, both plain CSVs beside the engine so they can be extended:

| File | Maps |
|---|---|
| `r/ctd_chemical_map.csv` | NHANES exposure code → MeSH chemical id (747 rows, generated from exposomeql's `src/variables/ctd-chemical-map.ts`) |
| `r/ctd_phenotype_map.csv` | NHANES phenotype code (deaths included: `MORT_CANCER`, `MORT_HEART`, …) → CTD disease-name patterns |

A hit whose exposure is in neither map is reported as "not looked up", never as "no link", so a gap in the mapping cannot read as absence of evidence. The matched CTD disease names are in the output, so a wrong pattern is visible.

## Mortality vibration of effects (specification curves)

`r/studio_voe_survival.R` asks how much an exposure → all-cause mortality hazard ratio (NHANES linked to the National Death Index) moves across defensible analytic choices, and which choices move it:

- **Specification space:** every subset of 12 adjustment blocks (sex, race/ethnicity, income, education, smoking, BMI, kidney function [eGFR, urine ACR], albumin, cholesterol, self-rated health, prevalent disease [CVD, cancer, diabetes], fish intake [blood mercury, EPA+DHA]) × lag (0 or 2 years excluded) × time scale (time on study or attained age) = 16,384 Cox models per exposure, all on the same complete-case sample. Age and survey cycle are always adjusted.
- **Explanations:** the average shift in log HR when each block is added (`block_effects.csv`), strata (sex, women under/over 50, age, income, never smokers, healthy participants), causes of death (CVD, cancer, other), 5-year lag, exposure × modifier interactions, what the exposure tracks (`correlates.csv`), and quartile HRs.
- PFOA and PFOS are harmonised across the 2013+ split into linear and branched isomers, so they cover 2003-2016.

```
Rscript r/voe_survival_cli.R --db $EXWAS_STUDIO_NHANES_DB --out voe_pfas --cores 8
Rscript r/voe_survival_cli.R --db ... --exposures LBXBCD,LBXTHG --quick   # 64 covariate sets, lag 0
```

Test fixture with a known answer (PFAS have no effect; confounded by income and albumin): `Rscript test/engine/make_voe_fixture.R /tmp/fx.sqlite`.

## A session

```
> I want to write an ExWAS paper on fasting glucose in adults with diabetes.

find_variable("fasting glucose")                → LBXGLU
study_new(phenotype="LBXGLU", criteria="DIQ010 == 1 & RIDAGEYR >= 20",
          population_label="adults with diabetes")
   → s01 atlas seed: 744 exposures, 86 at FDR<5% (all participants)
add_analysis(type="scan", title="ExWAS in adults with diabetes", prespecified=true, ...)       → s02 (background)
add_analysis(type="replication", source_step_id="s02", discovery=[A..D], replication=[E..J]) → s03
add_analysis(type="stratified", strata=[{men: RIAGENDR == 1}, {women: RIAGENDR == 2}])       → s04
add_analysis(type="sensitivity", targets_from={step_id:"s02"}, extra_covariates=["BMXBMI","LBXCOT"]) → s05
make_figure(step_id="s02", kind="forest")
paper_methods()
paper_write("results", "Of {{s02.n_tests}} exposures, {{s02.n_fdr}} were associated with ... ({{s02.top1.description}}, β = {{s02.top1.estimate|2}}, p = {{s02.top1.p|p}}); {{s03.n_replicated}} replicated ...")
paper_render()                                  → paper/manuscript.md (+ unresolved tokens, rigor gaps)
```

## Looking at a scan in the browser

```
npm run web        # builds, then http://localhost:8787 (or: exwas-studio web --port=9000)
```

The page lists your studies and draws the volcano and Manhattan plots of any scan. It can start a new study from a phenotype or an exposure, and save a Manhattan plot as PNG + PDF. It listens on this machine only.

**Agent chat.** The panel beside the plot takes a question ("is the cadmium finding real?") or a direct request ("repeat this scan in men and women"). For a question the agent plans a few analyses, including one that could prove the finding wrong, logs the plan in the study journal, runs them, decides what to do after each result, and reports everything it ran, null results included. It runs at most 6 steps per message, and finished steps open in the plot. Closing the page or pressing Stop ends the agent; steps already started keep running. The agent pauses while the computer sleeps, so plug a laptop in and keep it open for long questions. It uses [Claude Code](https://claude.com/claude-code) on this computer with your existing sign-in, so install it and run `claude` once first. The chat can find variables, start studies, run and compare analyses, read results, draw figures, change the plot, make reproducible examples and draft the paper. It cannot touch other files or run commands, and it leaves data refresh and engine upgrades to the full MCP server. Its analyses are logged as exploratory unless you say they were planned. Settings: `EXWAS_STUDIO_CLAUDE_PATH` (where `claude` is), `EXWAS_STUDIO_CHAT_MODEL` (which model; by default the one Claude Code uses for your account). The panel shows the model that answered. The model plans and writes; every estimate comes from the R engine.

**Which question a plot belongs to.** The line above the plot names the question that its analysis was run for (stored with the step as `asked`), the people, the adjustment and any restriction, and says so when the plot is not the one for your latest question. Step ids in the chat (s04) are buttons that open that step's plot.

**Reproducible example.** Ask the studio for one — it is offered as a prompt in the chat, and *Reproducible example* on a selected association asks the same question with that variable filled in (tool `make_example`). The studio writes a small folder with the study's engine, the settings, the reported numbers and `example.R`, runs it once from the individual-level data, and says whether the numbers came back; the chat reports the result and where the folder is. The folder holds no NHANES data. `run_all.R` still re-runs the whole study.

**Paper.** The *Paper* tab shows the manuscript, with what is missing before it is ready. *Draft the paper* asks the agent to fill the gaps with analyses and write the sections. Numbers are filled in from the results, not typed. The agent cannot search the literature, so it marks `[citation needed: …]` except for papers that an `evidence` step returned. Rewritten sections keep their earlier text in `paper/history`.

The **Manhattan plot** (also `make_figure(kind="manhattan")`) has two x-axis orders:

- `correlation`: the top finding (by p, or by R²) is leftmost, and the other variables follow by decreasing |Spearman r| with it. Hits next to the lead may be the same signal; hits far to the right are separate from it. Order by any other variable instead: search for it in the page's "Order by" box, click its point, or pass `lead` to `make_figure`. It need not be a hit. r is computed without survey weights, within each cycle, in people of the step's population who have both measurements, then pooled over cycles. NHANES runs many labs in different subsamples, so some pairs share fewer than 100 people; those are shaded at the right with r unknown.
- `category`: the nhanespewas exposure groups, ordered by the mean R² of their Bonferroni hits, as in the atlas paper's figure; very small groups are pooled as "other".

With `rank_by="r2"` the top finding is the largest R² among FDR hits estimated in at least 3 cycles (when there are any), because a single small cycle can have a large R² by chance. R² here is an approximate partial R², t²/(t² + n) averaged over cycles; the survey design effect makes it differ from the atlas's R² difference between models.

## Tools

| Tool | What it does |
|---|---|
| `find_variable` | Search phenotypes/exposures by words, code or category |
| `study_new` | Create an ExWAS (phenotype) or PheWAS (exposure) study, optional population; seeds `s01` from the atlas |
| `study_list`, `study_open`, `study_status` | Navigate studies; status shows steps, progress, headline results, staleness |
| `add_analysis` | Add and start a step: `scan`, `replication`, `stratified`, `sensitivity`, `dose_response`, `vibration`, `evidence`, `literature_check` |
| `run_step` | Re-run a step (old outputs kept in `history/`) |
| `get_results` | Associations from a step (β, 95% CI, p, q, I², k, n) |
| `compare_steps` | Concordance between two steps: correlation, sign agreement, hits gained/lost |
| `study_upgrade_engine` | Re-pin the current engine after an update (old copy kept; affected steps become stale) |
| `refresh_data` | Check data fingerprints; re-run stale steps; write `CHANGES.md` |
| `make_figure` | Volcano, forest (optionally by stratum), concordance, Manhattan (by correlation with the top finding, or by category); PNG + PDF + a script to re-draw |
| `paper_methods` | Generate Methods from what actually ran |
| `paper_write`, `paper_render` | Write sections with tokens; render the manuscript with Table 1, analysis log and rigor checklist |
| `make_example` | One association as a small folder that re-runs from raw data and checks the reported numbers |
| `study_note` | Record interpretations and decisions in the study journal |

Prompts: `start-exwas-paper`, `start-phewas-paper`.

## A study on disk

```
~/exwas-studies/exwas-lbxglu-adults-with-diabetes/
  study.json            manifest: anchor, population, steps, runs (data fingerprints, engine sha), journal
  engine/               pinned copy of r/*.R
  steps/
    s01-atlas-exwas-for-lbxglu/   params.json  analysis.R  output/  log.txt  status.json
    s02-exwas-in-adults-with-diabetes/
      output/meta.csv           one row per (exposure, term, model): UWLS β, SE, p, I², k, n, FDR, Bonferroni
      output/per_unit.csv       cycle-level estimates
      output/samples.csv        n per cycle before/after criteria
      output/errors.csv         pairs that could not be estimated, and why
      output/run_info.json      R and package versions, options
      history/<run-id>/         earlier runs, for refresh diffs
  figures/  paper/sections/*.md  paper/manuscript.md  run_all.R  CHANGES.md
```

## Install

Requirements: Node ≥ 18, R ≥ 4.0 with `nhanespewas` (`devtools::install_github("chiragjp/nhanespewas")`), `survey`, `dplyr`, `purrr`, `jsonlite`, `DBI`, `RSQLite`, `ggplot2` (figures).

```bash
git clone https://github.com/chiragjp/exwas_studio && cd exwas_studio
npm install && npm run build
EXWAS_STUDIO_DATA_DIR=/path/to/data node dist/cli.js doctor   # shows which files were found
```

Claude Desktop / Claude Code:

```json
{
  "mcpServers": {
    "exwas-studio": {
      "command": "node",
      "args": ["/path/to/exwas_studio/dist/cli.js", "serve"],
      "env": { "EXWAS_STUDIO_DATA_DIR": "/path/to/data" }
    }
  }
}
```

### Configuration

| Variable | Default | Purpose |
|---|---|---|
| `EXWAS_STUDIO_DATA_DIR` (or `EXPOSOMEQL_DATA_DIR`) | – | Directory searched for the newest `nhanes_*.sqlite`, `pe_summary_stats_*.sqlite`, `sample_size_pe*.csv` |
| `EXWAS_STUDIO_NHANES_DB` / `EXWAS_STUDIO_ATLAS_DB` | newest in data dir | Pin specific files |
| `EXWAS_STUDIO_SAMPLE_SIZE_FILE` | newest in data dir, else the copy in nhanespewas | Eligible (phenotype, exposure, cycle) pairs with n |
| `EXWAS_STUDIO_HOME` | `~/exwas-studies` | Where studies live |
| `EXWAS_STUDIO_CTD_DIR` | `<data dir>/ctd/parquet` | CTD parquet files for the evidence step |
| `EXWAS_STUDIO_CORES` | min(4, cores−1) | Parallel workers per scan (fork) |
| `NHANESPEWAS_PATH` | installed package | Use a local nhanespewas checkout (`devtools::load_all`) |
| `RSCRIPT_PATH` | `Rscript` | |

### Keeping studies current

Data discovery picks the newest matching file, so dropping a new database build into the data directory *is* a data refresh. Schedule:

```bash
# crontab -e: every night at 2am
0 2 * * * cd /path/to/exwas_studio && EXWAS_STUDIO_DATA_DIR=/path/to/data node dist/cli.js refresh --all >> ~/exwas-studies/refresh.log 2>&1
```

`exwas-studio refresh --check` lists stale steps without re-running; `--force` re-runs everything.

## Design notes

- **Units, not cycles.** The engine estimates within *units* and meta-analyses across them. In NHANES a unit is a survey cycle. A cohort adapter (e.g. the cardiovascular cohorts) would supply cohorts as units with their own design (weights or none); scan, meta-analysis, replication and the paper layer stay the same.
- **UWLS with few units is conservative.** The p-value uses a t distribution with k−1 degrees of freedom (as in the atlas). A replication split into 2–3 cycles per arm has little power; prefer splits with ≥ 4 cycles per arm when possible.
- **What the atlas seed is.** `s01` is the published estimate set for *all participants* and every model. When a study has a population restriction, recompute with `scan` and compare.
- **Validated against the atlas.** On the real data, a recomputed fasting-glucose scan of 9 metals/cotinine reproduces all 720 cycle-level and 81 pooled atlas estimates to ~1e-15, and the full LBXGLU ExWAS (835 associations, 99 s on 14 cores) gives identical estimates for 827 of 835 associations in models 2 and 6 (r = 0.9998, all 86 and 41 FDR hits shared). The other 8 are the exposures that the atlas counts twice in one cycle (choice (2) below); with `allow_duplicate_units: true` they match too.
- **Where the studio departs from the atlas, on purpose.** (1) Criteria/covariate variables are taken from the cycle's own table, never the 2017–2020 `P_*` files, which `get_table_names_for_varname` would pick for 2017. (2) When an exposure appears in two tables in the same cycle, only the larger is used, so a cycle is not counted twice in the meta-analysis (`allow_duplicate_units: true` restores the atlas behaviour). Confirmed as the intended default by the atlas author, 2026-12-21.
- **Matching the atlas exactly.** Exposure type (log-transformed / ordinal / categorical) is decided per table as in `pipeline/pe_by_tables_adj.R`; continuous exposures are log-transformed (zeros → √min positive, the intended nhanespewas rule) on the merged table before rows with missing covariates are dropped; and the sample is complete cases on the covariates of all 9 models whichever models are requested (`sample_definition: "atlas"`).
- **Engine pinning.** A study keeps the engine it was created with. After updating exwas-studio, `exwas-studio upgrade-engine --all` (or `study_upgrade_engine`) re-pins it and keeps the old copy in `engine-history/`; only steps whose statistics changed become stale. The engine declares `STUDIO_STATS_VERSION` per step family (`atlas_seed`, `scan` (incl. stratified, sensitivity, dose_response, vibration), `replication`, `evidence`); bump a family's number only when an edit can change its numbers. Each run records the version it used, so documentation or plumbing edits never trigger re-runs, and the atlas seed only goes stale when the atlas data change.
- **Evidence atlas.** The `evidence` step reads the parquet export built by exposomeql (`npm run atlas-etl`, in `<data dir>/exposomeatlas/parquet`). NHANES codes map to `ATX-<code>`/`ATO-<code>` entities and on to literature entities through shared ontology terms; `r/evidence_entity_map.csv` holds hand mappings (e.g. cotinine → `EAX-0166`, blood lead → `EAX-0388`). Each target gets a `coverage` value so a paper cannot read a mapping gap as absence of evidence: `studies found`, `no studies of this pair` (both variables are in the literature, so the absence is informative), or `… not mapped to the atlas` / `… not studied in the atlas literature` (the atlas cannot answer; labelled `not covered`). Map rows with `relation = related` (e.g. glucose → type 2 diabetes) add literature on related outcomes; it is reported separately and never counted as papers or support (`related_outcomes: false` turns it off). It needs one of: the R `duckdb` package, the `duckdb` CLI, or Python with `duckdb`.
- **What the atlas cannot answer.** The NHANES side of the atlas export has no entity for body size, death or cognition, and only 29 of its 293 NHANES phenotypes share an ontology term with a literature entity, so most phenotypes reach the literature only through a hand row in `r/evidence_entity_map.csv` that names the literature entity directly (e.g. `MORT_ALL` → `EAO-0021` all-cause mortality, `BMXBMI` → `EAO-0889`, the cognition scores → `EAO-0105`, and `BMXWAIST` → the waist–hip-ratio entities as `related`). Phenotypes with no usable literature are left unmapped on purpose (haemoglobin has no entity at all; serum calcium has one association, postoperative). On the exposure side the shared-curie path reaches about 120 of the ~800 exposures in a scan, which collapse to 59 distinct chemicals holding 6% of the literature, so bulk hand rows are not worth writing. They are worth it one at a time for heavily studied biomarkers the curie path misses, and it misses a lot of them: 14 of the 25 most-studied literature exposures carry no curie at all, PFOA and PFOS among them, and where the atlas holds two entities for one chemical the uncurated duplicate is usually the larger (MEHHP is `EAX-0446` with 23 associations and `EAX-1039` with 1; only the second has a curie). The map therefore names the PFAS, phthalate-metabolite and PCB entities directly. Even so, the two sides rarely meet: of the 114 exposure-phenotype combinations those entities appear in, only 13 land on a phenotype the map covers, and all 13 are lipids, blood pressure or TSH. Fasting glucose can never gain a same-match either, because its one matching literature entity has three exposures and all three are prenatal. Total cholesterol is the phenotype where the lookup does pay off: PFOA, PFOS and MEHHP all have independent non-NHANES cohort records there. The literature corpus is mostly air pollution and the built environment, which NHANES does not measure, so even with a complete map most NHANES hits will read `not covered` — which is the honest answer, and never means "no evidence".

## The reverse lookup: what these data say about published findings

The `evidence` step only looks up associations that already passed a filter, so a published finding this scan contradicts — or finds nothing for — is never looked up at all. That is the shape of a formulaic literature: every paper reports its own significant result and nothing reports the nulls.

`literature_check` turns it round. It takes every association the Evidence Atlas literature holds for the study's phenotype, maps each published exposure back to the NHANES variable that measures it, and reports this study's own estimate for that exposure whatever its p-value:

```
add_analysis(study_id, { type: "literature_check", source_step_id: "s05", title: "What this scan says about published findings", rationale: "…", prespecified: true })
```

Each published finding comes back with one of: `same direction`, `opposite direction`, `null in this scan (point estimate in the same direction)` or `… in the opposite direction`, `this scan finds an association where the paper reported none`, `both null`, `no NHANES variable measures this exposure`, or `not estimated in this study`. One row per published finding: where several NHANES variables measure the same exposure (PFOA is `LBXPFOA` in 2003–2012 and `LBXNFOA` in 2015–2020), the verdict comes from the best-measured one — most cycles, then most participants, never whichever happens to be significant — and the others are listed beside it, so one finding can never land in two contradictory buckets. `literature_check_variables.csv` keeps the per-variable rows. Papers based on NHANES itself are excluded unless `include_nhanes_papers` is set, and literature on related outcomes is labelled as such.

A null here is a result, not a gap — but it is never a refutation: populations, exposure contrasts and covariates differ, and a cross-section of the US population cannot see what a highly exposed cohort can. The step says what these data show, which is the part a single-finding paper leaves out. Thyroid-stimulating hormone is the example that prompted it: the published TSH findings are mono-ethyl phthalate, parabens, BPA and benzophenone-3, and every one of them is null in NHANES (p 0.12–0.70), which the studio could not say before.

## Tests

```bash
npm test     # unit tests + an end-to-end run on a synthetic NHANES-shaped database (needs R + nhanespewas)
```

`test/engine/make_fixture.R` builds a six-cycle synthetic database with the nhanespewas schema (planted cadmium→glucose and cotinine→BMI signals), an atlas summary database and a sample-size file. The end-to-end test creates ExWAS and PheWAS studies, runs every step type, draws figures, renders the manuscript, then drops a "new" database into the data directory and checks that refresh detects it, re-runs every step and records the changes.

## License

AGPL-3.0-only, as for ExposomeQL.
