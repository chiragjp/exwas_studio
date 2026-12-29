/**
 * Data fingerprints. Each step run records the fingerprint of the inputs it
 * read; a refresh compares those against the current inputs.
 *
 * Hashing a 20 GB SQLite file on every check is too slow, so a fingerprint is
 * (file name, size, mtime, sha256 of the first and last 4 MiB). SQLite writes
 * its header (page 1, including the file change counter) at the start of the
 * file, so any committed write changes the head hash.
 */
import { createHash } from "crypto";
import fs from "fs";
import path from "path";
import type { StudioConfig } from "./config.js";

export interface FileFingerprint {
  name: string;
  size: number;
  mtime: string;
  sha256_head_tail: string;
}

export interface DataFingerprint {
  nhanes: FileFingerprint | null;
  atlas: FileFingerprint | null;
  sample_size: FileFingerprint | null;
  evidence?: FileFingerprint | null;
  ctd?: FileFingerprint | null;
}

const CHUNK = 4 * 1024 * 1024;

export function fingerprintFile(file: string | null): FileFingerprint | null {
  if (!file || !fs.existsSync(file)) return null;
  const st = fs.statSync(file);
  const h = createHash("sha256");
  const fd = fs.openSync(file, "r");
  try {
    const head = Buffer.alloc(Math.min(CHUNK, st.size));
    fs.readSync(fd, head, 0, head.length, 0);
    h.update(head);
    if (st.size > CHUNK) {
      const tailLen = Math.min(CHUNK, st.size - CHUNK);
      const tail = Buffer.alloc(tailLen);
      fs.readSync(fd, tail, 0, tailLen, st.size - tailLen);
      h.update(tail);
    }
  } finally {
    fs.closeSync(fd);
  }
  h.update(String(st.size));
  return {
    name: path.basename(file),
    size: st.size,
    mtime: new Date(st.mtimeMs).toISOString(),
    sha256_head_tail: h.digest("hex"),
  };
}

export function dataFingerprint(cfg: StudioConfig): DataFingerprint {
  return {
    nhanes: fingerprintFile(cfg.nhanesDb),
    atlas: fingerprintFile(cfg.atlasDb),
    sample_size: fingerprintFile(cfg.sampleSizeFile),
    evidence: fingerprintFile(cfg.evidenceDir ? path.join(cfg.evidenceDir, "atlas_associations.parquet") : null),
    ctd: fingerprintFile(cfg.ctdDir ? path.join(cfg.ctdDir, "ctd_chem_disease.parquet") : null),
  };
}

export function sameFile(a: FileFingerprint | null | undefined, b: FileFingerprint | null | undefined): boolean {
  if (!a && !b) return true;
  if (!a || !b) return false;
  return a.sha256_head_tail === b.sha256_head_tail && a.size === b.size;
}

/** Which inputs a step type depends on. */
export function inputsFor(stepType: string): Array<keyof DataFingerprint> {
  if (stepType === "atlas_seed") return ["atlas", "nhanes"];
  if (stepType === "replication") return []; // depends on its source step's run
  if (stepType === "evidence") return ["evidence", "ctd"]; // plus its source step's run
  if (stepType === "literature_check") return ["evidence"]; // the literature half only
  if (stepType === "ranges") return ["nhanes", "sample_size", "atlas"];
  return ["nhanes", "sample_size"];
}

export function changedInputs(stepType: string, then: DataFingerprint, now: DataFingerprint): Array<keyof DataFingerprint> {
  return inputsFor(stepType).filter((k) => !sameFile(then[k], now[k]));
}

export function shortFingerprint(fp: DataFingerprint): string {
  const parts = (Object.keys(fp) as Array<keyof DataFingerprint>).map((k) => `${k}:${fp[k]?.sha256_head_tail.slice(0, 10) ?? "none"}`);
  return parts.join(" ");
}
