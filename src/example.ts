/**
 * A small reproducible example: one association of a finished step, in a folder that runs with
 * nothing but R and the data. It holds the study's own engine, the parameters limited to that one
 * variable, and the numbers the step reported; example.R re-estimates them and compares.
 */
import { spawn } from "child_process";
import fs from "fs";
import path from "path";
import { chooseModel, loadMeta, targetOf } from "./results.js";
import { MODEL_DESCRIPTIONS } from "./paper.js";
import { runR } from "./studio.js";
import { isMortality, slugify, type Step, type StudyManifest, type StudyStore } from "./study.js";

export const EXAMPLE_STEPS = ["atlas_seed", "scan", "stratified", "sensitivity", "dose_response", "vibration"];

export interface ExampleCheck {
  term: string;
  stratum: string | null;
  reported: number;
  rerun: number | null;
  match: boolean;
}

export interface Example {
  name: string;
  folder: string;
  /** The .tar.gz beside the folder; null when tar is not available. */
  archive: string | null;
  variable: string;
  description: string | null;
  /** Every reported number came back when the example was run. */
  reproduced: boolean;
  seconds: number;
  checks: ExampleCheck[];
}

const SCRIPT = `# Re-estimates one association from the raw data and compares it with the reported number.
#   EXWAS_STUDIO_NHANES_DB=/path/to/nhanes.sqlite Rscript example.R
args <- commandArgs(trailingOnly = FALSE)
here <- dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", args[grep("^--file=", args)][1]), fixed = TRUE)))
db <- Sys.getenv("EXWAS_STUDIO_NHANES_DB")
if (!file.exists(db)) stop("set EXWAS_STUDIO_NHANES_DB to the nhanespewas NHANES database (.sqlite)")
if (file.exists(file.path(here, "sample_size.csv"))) Sys.setenv(EXWAS_STUDIO_SAMPLE_SIZE_FILE = file.path(here, "sample_size.csv"))
source(file.path(here, "engine", "studio_engine.R"))
options(exwas_studio.engine_dir = file.path(here, "engine"))

params <- jsonlite::read_json(file.path(here, "params.json"), simplifyVector = FALSE)
pair <- list(pvarname = if (params$anchor_type == "phenotype") params$anchor else params$targets[[1]],
             evarname = if (params$anchor_type == "phenotype") params$targets[[1]] else params$anchor)
sizes <- utils::read.csv(sample_size_file(), stringsAsFactors = FALSE)
if (!grepl("^MORT_", pair$pvarname) && !any(sizes$pvarname == pair$pvarname & sizes$evarname == pair$evarname)) {
  # The step was run with another list of pairs: use the tables that it recorded.
  used <- jsonlite::read_json(file.path(here, "tables.json"), simplifyVector = TRUE)
  if (!length(used)) stop("this pair is not in the sample-size file and the step did not record its tables")
  con <- DBI::dbConnect(RSQLite::SQLite(), db, flags = RSQLite::SQLITE_RO)
  has <- function(tab, v) vapply(tab, function(t) DBI::dbExistsTable(con, t) && v %in% DBI::dbListFields(con, t), logical(1))
  used <- used[has(used$p_table, pair$pvarname) & has(used$e_table, pair$evarname), ]
  DBI::dbDisconnect(con)
  f <- tempfile(fileext = ".csv")
  # n only has to pass the size limit again, which these tables did, and rank tables of one cycle
  utils::write.csv(data.frame(pair, n = used$n_merged + 1e6, e_table_name = used$e_table, p_table_name = used$p_table), f, row.names = FALSE)
  Sys.setenv(EXWAS_STUDIO_SAMPLE_SIZE_FILE = f)
}
out <- file.path(here, "output")
dir.create(out, showWarnings = FALSE)
studio_scan(params, out, db)

expected <- jsonlite::read_json(file.path(here, "expected.json"), simplifyVector = TRUE)
got <- jsonlite::read_json(file.path(out, "meta.json"), simplifyVector = TRUE)
id <- function(d) paste(d$term, if (is.null(d$stratum)) "" else ifelse(is.na(d$stratum), "", d$stratum))
at <- match(id(expected), id(got))
expected$rerun <- got$estimate[at]
expected$rerun_se <- got$std_error[at]
near <- function(a, b) !is.na(a) & !is.na(b) & abs(a - b) <= 1e-6 * pmax(abs(b), 1e-6)
expected$match <- near(expected$rerun, expected$estimate) & near(expected$rerun_se, expected$std_error)
jsonlite::write_json(expected, file.path(out, "check.json"), dataframe = "rows", na = "null", digits = NA)
print(expected[c("term", if (!is.null(expected$stratum)) "stratum", "estimate", "rerun", "match")])
cat(if (all(expected$match)) "Reproduced: every number matches.\\n" else "NOT reproduced: see the rows above.\\n")
`;

function tar(parent: string, name: string): Promise<string | null> {
  return new Promise((resolve) => {
    const file = path.join(parent, `${name}.tar.gz`);
    // COPYFILE_DISABLE keeps macOS from adding ._ files
    const p = spawn("tar", ["-czf", file, "-C", parent, name], { stdio: "ignore", env: { ...process.env, COPYFILE_DISABLE: "1" } });
    p.on("error", () => resolve(null));
    p.on("close", (code) => resolve(code === 0 ? file : null));
  });
}

/** Writes the example, runs it once, and says whether it gave the reported numbers. */
export async function makeExample(store: StudyStore, m: StudyManifest, step: Step, variable: string, requested?: number): Promise<Example> {
  if (!EXAMPLE_STEPS.includes(step.type)) throw new Error(`An example needs a step that estimates associations; ${step.id} is a ${step.type} step.`);
  const rows = loadMeta(store, m, step);
  if (!rows.length) throw new Error(`${step.id} has no results yet.`);
  const model = chooseModel(m, rows, requested);
  const mine = rows.filter((r) => r.model_number === model && targetOf(m, r) === variable);
  if (!mine.length) throw new Error(`${variable} is not in the results of ${step.id}, model ${model}.`);

  const seed = step.type === "atlas_seed";
  const { targets_from: _from, null_splits: _null, null_model: _model, mortality: _deaths, cores: _cores, ...kept } = step.params;
  const params: Record<string, unknown> = {
    ...kept, step_id: "example", targets: [variable], models: [model], cores: 1,
    // the atlas counts an exposure measured in two tables of one cycle twice
    ...(seed ? { type: "scan", allow_duplicate_units: true } : {}),
  };
  const name = `example-${m.id}-${step.id}-${slugify(variable)}-m${model}`;
  const folder = path.join(store.dir(m.id), "examples", name);
  fs.rmSync(folder, { recursive: true, force: true });
  fs.mkdirSync(folder, { recursive: true });
  fs.cpSync(path.join(store.dir(m.id), "engine"), path.join(folder, "engine"), { recursive: true });
  // the pair's rows of the sample-size file (deaths are not in it, so then the exposure's rows)
  const inFile = [m.anchor.variable, variable].filter((v) => !isMortality(v)).map((v) => new RegExp(`(^|[",])${v}([",]|$)`));
  if (store.cfg.sampleSizeFile) {
    const [head, ...lines] = fs.readFileSync(store.cfg.sampleSizeFile, "utf8").split(/\r?\n/);
    const own = lines.filter((l) => inFile.every((x) => x.test(l)));
    if (own.length) fs.writeFileSync(path.join(folder, "sample_size.csv"), [head, ...own].join("\n") + "\n");
  }
  const units = new Set((store.readOutput<any[]>(m, step, "per_unit") ?? []).filter((r) => targetOf(m, r) === variable).map((r) => r.unit));
  const tables = (store.readOutput<any[]>(m, step, "samples") ?? []).filter((r) => units.has(r.unit)).map((r) => ({ unit: r.unit, p_table: r.p_table, e_table: r.e_table, n_merged: r.n_merged }));
  fs.writeFileSync(path.join(folder, "tables.json"), JSON.stringify([...new Map(tables.map((t) => [`${t.unit} ${t.p_table} ${t.e_table}`, t])).values()], null, 2));
  fs.writeFileSync(path.join(folder, "params.json"), JSON.stringify(params, null, 2));
  fs.writeFileSync(path.join(folder, "expected.json"), JSON.stringify(mine.map((r) => ({ term: r.term, ...(r.stratum ? { stratum: r.stratum } : {}), estimate: r.estimate, std_error: r.std_error, p_value: r.p_value, cycles: r.k ?? null })), null, 2));
  fs.writeFileSync(path.join(folder, "example.R"), SCRIPT);

  const desc = (m.anchor.type === "phenotype" ? mine[0].exposure_desc : mine[0].phenotype_desc) ?? null;
  const data = store.lastRun(step, "done")?.data_fingerprint.nhanes;
  const death = mine[0].effect === "log_hr";
  fs.writeFileSync(path.join(folder, "README.md"), `# Reproducible example: ${desc ?? variable} (${variable}) and ${m.anchor.description ?? m.anchor.variable} (${m.anchor.variable})

One association from step ${step.id} ("${step.title}") of the study "${m.title}".

- Population: ${params.criteria ? `\`${params.criteria}\`` : "all NHANES participants"}
- Adjusted for: ${MODEL_DESCRIPTIONS[model] ?? `model ${model}`}${Array.isArray(params.extra_covariates) ? `; also ${params.extra_covariates.join(", ")}` : ""}
- Data: ${data?.name ?? "the nhanespewas NHANES database"}${data?.sha256_head_tail ? ` (fingerprint ${data.sha256_head_tail})` : ""}
- Estimate: ${death ? "log hazard ratio" : "SD of the phenotype"} per SD of the exposure (or against the lowest level)

Run it (R with nhanespewas, survey, survival, dplyr, tidyr, purrr, jsonlite, DBI and RSQLite):

\`\`\`
EXWAS_STUDIO_NHANES_DB=/path/to/nhanes.sqlite Rscript example.R
\`\`\`

It estimates the association again from individual-level data and compares it with \`expected.json\`. The false discovery rate is not repeated, because it depends on the whole scan of ${new Set(rows.filter((r) => r.model_number === model).map((r) => targetOf(m, r))).size} variables${seed ? "; the reported numbers here are the published atlas estimates" : ""}. To re-run the whole study use \`run_all.R\` in its folder.
`);

  const t0 = Date.now();
  const { code, log } = await runR(store.cfg, path.join(folder, "example.R"), [], folder);
  const checkFile = path.join(folder, "output", "check.json");
  if (code !== 0 || !fs.existsSync(checkFile)) throw new Error(`The example did not run: ${log.trim().split("\n").slice(-4).join(" ")}`);
  const checks = (JSON.parse(fs.readFileSync(checkFile, "utf8")) as any[]).map((r) => ({ term: r.term, stratum: r.stratum ?? null, reported: r.estimate, rerun: r.rerun ?? null, match: r.match === true }));
  const seconds = Math.round((Date.now() - t0) / 1000);
  fs.rmSync(path.join(folder, "output"), { recursive: true, force: true });
  return { name, folder, archive: await tar(path.dirname(folder), name), variable, description: desc, reproduced: checks.every((c) => c.match), seconds, checks };
}
