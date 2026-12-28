import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { test } from "node:test";
import { renderText } from "../paper.js";
import { compareMeta, summarizeMeta, vibration, type MetaRow } from "../results.js";
import { searchCatalog } from "../studio.js";
import { slugify, statsVersionFrom, validateCriteria, type Step, type StudyManifest } from "../study.js";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..");

const m = { anchor: { type: "phenotype", variable: "LBXGLU" }, primary_model: 6 } as unknown as StudyManifest;
const step = { id: "s02", type: "scan" } as Step;
const row = (exposure: string, estimate: number, p: number, model = 6, extra: Partial<MetaRow> = {}): MetaRow => ({
  phenotype: "LBXGLU", exposure, term: "expo", model_number: model, estimate, std_error: 0.05, p_value: p, p_fdr: Math.min(1, p * 4), p_bonferroni: Math.min(1, p * 4), ...extra,
});

test("criteria validation", () => {
  assert.equal(validateCriteria("RIDEXPRG == 1"), null);
  assert.equal(validateCriteria("DIQ010 == 1 & RIDAGEYR >= 20"), null);
  assert.equal(validateCriteria("RIDRETH1 %in% c(1, 2) & !is.na(LBXGLU)"), null);
  assert.match(validateCriteria("system('rm -rf /')")!, /may only use|not allowed/);
  assert.match(validateCriteria("RIAGENDR = 1")!, /==/);
  assert.match(validateCriteria("(RIAGENDR == 1")!, /parenthes/);
  assert.match(validateCriteria("x %o% y")!, /operator/);
  assert.match(validateCriteria("file.remove(x)")!, /not allowed/);
});

test("slugify", () => {
  assert.equal(slugify("Full ExWAS in pregnant women!"), "full-exwas-in-pregnant-women");
  assert.equal(slugify("???"), "step");
});

test("summaries pick the primary model and count FDR hits", () => {
  const rows = [row("A", 0.3, 1e-6), row("B", 0.1, 0.02), row("C", 0, 0.9), row("A", 0.5, 1e-9, 1)];
  const s = summarizeMeta(m, step, rows);
  assert.equal(s.model, 6);
  assert.equal(s.n_tests, 3);
  assert.equal(s.n_fdr05, 1);
  assert.equal(s.top[0].target, "A");
});

test("comparison finds gained and lost hits", () => {
  const a = [row("A", 0.3, 1e-6), row("B", 0.1, 0.002), row("C", 0, 0.9)];
  const b = [row("A", 0.31, 1e-6), row("B", 0.02, 0.5), row("C", 0.2, 1e-5)];
  const c = compareMeta(m, a, b, 6);
  assert.deepEqual(c.gained.map((h) => h.target), ["C"]);
  assert.deepEqual(c.lost.map((h) => h.target), ["B"]);
  assert.equal(c.n_shared, 3);
  assert.equal(c.largest_changes[0].target, "C");
  // a hit that was never tested on the other side is not "lost"
  const c2 = compareMeta(m, [...a, row("Z", 0.5, 1e-9)], b, 6);
  assert.deepEqual(c2.lost.map((h) => h.target), ["B"]);
  assert.match(c2.note!, /different numbers/);
});

test("vibration flags sign flips", () => {
  const rows = [row("A", 0.2, 0.01, 1), row("A", -0.05, 0.4, 2), row("B", 0.2, 0.01, 1), row("B", 0.25, 0.001, 2)];
  const v = vibration(m, rows);
  assert.equal(v[0].target, "A");
  assert.equal(v[0].sign_flip, true);
  assert.equal(v[1].sign_flip, false);
});

test("token rendering and formats", () => {
  const b = new Map<string, string | number | null>([["s02.n_fdr", 12], ["s02.hit.LBXBCD.estimate", 0.123456], ["s02.hit.LBXBCD.p", 3.2e-8], ["s03.replication_rate", 0.75]]);
  const r = renderText("{{s02.n_fdr}} hits; β={{ s02.hit.LBXBCD.estimate|2 }}, p={{s02.hit.LBXBCD.p|p}}, {{s03.replication_rate|pct}} replicated, {{s09.x}}", b);
  assert.equal(r.text, "12 hits; β=0.12, p=3.2×10^-8, 75% replicated, **[[s09.x?]]**");
  assert.deepEqual(r.unresolved, ["s09.x"]);
});

test("catalog search ranks codes and words", () => {
  const cat = [
    { variable: "LBXGLU", kind: "phenotype" as const, description: "Fasting Glucose (mg/dL)" },
    { variable: "LBXBCD", kind: "exposure" as const, description: "Cadmium, blood (ug/L)", subcategory: "metals" },
    { variable: "URXUCD", kind: "exposure" as const, description: "Cadmium, urine (ug/L)", subcategory: "metals" },
  ];
  assert.equal(searchCatalog(cat, "LBXGLU")[0].variable, "LBXGLU");
  assert.equal(searchCatalog(cat, "fasting glucose")[0].variable, "LBXGLU");
  assert.deepEqual(searchCatalog(cat, "cadmium urine").map((c) => c.variable)[0], "URXUCD");
  assert.equal(searchCatalog(cat, "cadmium", "phenotype").length, 0);
});

test("statistics versions are read per step family", () => {
  const src = 'STUDIO_STATS_VERSION <- list(atlas_seed = 1L, scan = 3L, replication = 1L, evidence = 2L)';
  assert.equal(statsVersionFrom(src, "scan"), 3);
  assert.equal(statsVersionFrom(src, "vibration"), 3);
  assert.equal(statsVersionFrom(src, "evidence"), 2);
  assert.equal(statsVersionFrom(src, "atlas_seed"), 1);
  assert.equal(statsVersionFrom("# no versions", "scan"), 1);
});

test("the evidence entity map is well formed", () => {
  const file = path.join(ROOT, "r", "evidence_entity_map.csv");
  const lines = fs.readFileSync(file, "utf8").trim().split("\n");
  assert.deepEqual(lines[0].split(","), ["nhanes_code", "entity_id", "relation", "note"]);
  const seen = new Set<string>();
  for (const line of lines.slice(1)) {
    const cells = line.split(",");
    assert.equal(cells.length, 4, `four columns (no commas in the note): ${line}`);
    const [code, entity, relation] = cells;
    assert.match(code, /^[A-Z0-9_]+$/, line);
    assert.match(entity, /^(EA[XO]-\d{4}|AT[XO]-[A-Z0-9_]+)$/, line);
    assert.ok(relation === "same" || relation === "related", line);
    const key = `${code}|${entity}`;
    assert.ok(!seen.has(key), `duplicate row: ${key}`);
    seen.add(key);
  }
});
