/**
 * Configuration: where studies live, where the data is, and how to run R.
 *
 * Data discovery is deliberately simple so that a data refresh is visible:
 * if EXWAS_STUDIO_NHANES_DB / EXWAS_STUDIO_ATLAS_DB are not set, the newest
 * `nhanes_*.sqlite` and `pe_summary_stats_*.sqlite` in the data directory are
 * used. Dropping a newer build into that directory is a data refresh.
 */
import fs from "fs";
import os from "os";
import path from "path";
import { fileURLToPath } from "url";

export interface StudioConfig {
  studiesDir: string;
  dataDir: string | null;
  nhanesDb: string | null;
  atlasDb: string | null;
  sampleSizeFile: string | null;
  evidenceDir: string | null;
  /** CTD parquet directory (exposomeql's data/ctd/parquet). */
  ctdDir: string | null;
  rscript: string;
  nhanespewasPath: string | null;
  engineDir: string;
  cores: number | null;
  /** The chat message being answered; steps added meanwhile record it as `asked`. */
  question: string | null;
}

const HERE = path.dirname(fileURLToPath(import.meta.url));

/** The repository's r/ directory (works from src/ via tsx and from dist/). */
export function findEngineDir(): string {
  const candidates = [path.resolve(HERE, "..", "r"), path.resolve(HERE, "..", "..", "r")];
  for (const c of candidates) if (fs.existsSync(path.join(c, "studio_engine.R"))) return c;
  return candidates[0];
}

export function newestMatching(dir: string | null, pattern: RegExp): string | null {
  if (!dir || !fs.existsSync(dir)) return null;
  const hits = fs
    .readdirSync(dir)
    .filter((f) => pattern.test(f))
    .map((f) => {
      const p = path.join(dir, f);
      return { p, mtime: fs.statSync(p).mtimeMs };
    })
    .sort((a, b) => b.mtime - a.mtime || b.p.localeCompare(a.p));
  return hits[0]?.p ?? null;
}

function firstExisting(...dirs: Array<string | undefined>): string | null {
  for (const d of dirs) if (d && fs.existsSync(d)) return path.resolve(d);
  return null;
}

export function loadConfig(env: NodeJS.ProcessEnv = process.env): StudioConfig {
  const dataDir = firstExisting(env.EXWAS_STUDIO_DATA_DIR, env.EXPOSOMEQL_DATA_DIR);
  const studiesDir = path.resolve(env.EXWAS_STUDIO_HOME ?? path.join(os.homedir(), "exwas-studies"));
  const nhanesDb = env.EXWAS_STUDIO_NHANES_DB ?? newestMatching(dataDir, /^nhanes_.*\.sqlite$/);
  const atlasDb = env.EXWAS_STUDIO_ATLAS_DB ?? newestMatching(dataDir, /^pe_summary_stats.*\.sqlite$/);
  const sampleSizeFile = env.EXWAS_STUDIO_SAMPLE_SIZE_FILE ?? newestMatching(dataDir, /^sample_size_pe.*\.csv$/);
  const evCandidates = [env.EXWAS_STUDIO_EVIDENCE_DIR, dataDir ? path.join(dataDir, "exposomeatlas", "parquet") : undefined];
  const evidenceDir = evCandidates.find((d) => d && fs.existsSync(path.join(d, "atlas_associations.parquet"))) ?? null;
  const ctdCandidates = [env.EXWAS_STUDIO_CTD_DIR, dataDir ? path.join(dataDir, "ctd", "parquet") : undefined, nhanesDb ? path.join(path.dirname(nhanesDb), "ctd", "parquet") : undefined];
  const ctdDir = ctdCandidates.find((d) => d && fs.existsSync(path.join(d, "ctd_chem_disease.parquet"))) ?? null;
  return {
    studiesDir,
    evidenceDir,
    ctdDir,
    dataDir,
    nhanesDb,
    atlasDb,
    sampleSizeFile,
    rscript: env.RSCRIPT_PATH ?? "Rscript",
    nhanespewasPath: env.NHANESPEWAS_PATH ?? null,
    engineDir: env.EXWAS_STUDIO_ENGINE_DIR ?? findEngineDir(),
    cores: env.EXWAS_STUDIO_CORES ? Number(env.EXWAS_STUDIO_CORES) : null,
    question: env.EXWAS_STUDIO_QUESTION?.trim().slice(0, 500) || null,
  };
}

/** Environment passed to every R step. */
export function rEnv(cfg: StudioConfig): NodeJS.ProcessEnv {
  const env: NodeJS.ProcessEnv = { ...process.env };
  if (cfg.nhanesDb) env.EXWAS_STUDIO_NHANES_DB = cfg.nhanesDb;
  if (cfg.atlasDb) env.EXWAS_STUDIO_ATLAS_DB = cfg.atlasDb;
  if (cfg.sampleSizeFile) env.EXWAS_STUDIO_SAMPLE_SIZE_FILE = cfg.sampleSizeFile;
  if (cfg.evidenceDir) env.EXWAS_STUDIO_EVIDENCE_DIR = cfg.evidenceDir;
  if (cfg.ctdDir) env.EXWAS_STUDIO_CTD_DIR = cfg.ctdDir;
  if (cfg.nhanespewasPath) env.NHANESPEWAS_PATH = cfg.nhanespewasPath;
  return env;
}
