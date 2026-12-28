/** The page's chat, with test/web/fake-claude.mjs in place of the `claude` command. */
import assert from "node:assert/strict";
import { execFile, execFileSync, spawnSync } from "node:child_process";
import { randomUUID } from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";
import { type ChatEvent, findClaude, StreamReader } from "../chat.js";
import { loadConfig } from "../config.js";
import { createWebServer } from "../web.js";

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..");
const hasR = spawnSync("Rscript", ["-e", "library(nhanespewas)"], { stdio: "ignore" }).status === 0;

test("stream-json becomes page events", () => {
  const r = new StreamReader();
  const read = (o: unknown) => r.read(JSON.stringify(o));
  assert.deepEqual(r.read("not json"), []);
  assert.deepEqual(read({ type: "stream_event", event: { type: "content_block_delta", delta: { type: "text_delta", text: "hi" } } }), [{ type: "text", text: "hi" }]);
  assert.deepEqual(read({ type: "assistant", message: { content: [{ type: "text", text: "hi" }, { type: "tool_use", id: "a", name: "mcp__studio__add_analysis", input: {} }] } }), [{ type: "tool", id: "a", name: "add_analysis" }]);
  assert.deepEqual(read({ type: "user", message: { content: [{ type: "tool_result", tool_use_id: "a", content: [{ type: "text", text: '{"step":"s02"}' }] }] } }), [{ type: "tool_done", id: "a", name: "add_analysis", ok: true, step: "s02" }]);
  const start = { type: "stream_event", event: { type: "message_start" } };
  assert.deepEqual(read(start), [{ type: "status", text: "Thinking" }]);
  assert.deepEqual(read(start), []);
  assert.deepEqual(read({ type: "system", subtype: "api_retry", attempt: 2, max_retries: 10, error_status: 529 }), [{ type: "status", text: "Claude is not answering (error 529); retrying, attempt 2 of 10" }]);
  assert.deepEqual(read({ type: "assistant", message: { content: [{ type: "tool_use", id: "n", name: "mcp__studio__study_note", input: { text: "Plan" } }] } }), [{ type: "tool", id: "n", name: "study_note", note: "Plan" }]);
  assert.deepEqual(read({ type: "result", subtype: "success", is_error: true, result: "Not logged in" }), [{ type: "done", ok: false, error: "Not logged in" }]);
});

test("a missing claude command is not found", () => {
  assert.equal(findClaude({ PATH: "/nonexistent", EXWAS_STUDIO_CLAUDE_PATH: "/x/claude" }), "/x/claude");
});

test("chat runs the studio's tools in the open study", { skip: !hasR && "Rscript + nhanespewas not available", timeout: 300_000 }, async () => {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "exwas-chat-"));
  const data = path.join(tmp, "data");
  execFileSync("Rscript", [path.join(ROOT, "test", "engine", "make_fixture.R"), data], { stdio: "ignore" });
  const cfg = loadConfig({ ...process.env, EXWAS_STUDIO_DATA_DIR: data, EXWAS_STUDIO_HOME: path.join(tmp, "studies"), EXWAS_STUDIO_CORES: "1" });
  process.env.EXWAS_STUDIO_CLAUDE_PATH = path.join(ROOT, "test", "web", "fake-claude.mjs");
  const web = createWebServer(cfg);
  await new Promise<void>((r) => web.listen(0, "127.0.0.1", r));
  const base = `http://127.0.0.1:${(web.address() as { port: number }).port}`;
  const chat = randomUUID();
  const post = (body: unknown, headers: Record<string, string> = {}) => fetch(`${base}/api/chat`, { method: "POST", headers: { "content-type": "application/json", ...headers }, body: JSON.stringify(body) });
  const ask = async (calls: unknown[], page: object, resume = false) => {
    const r = await post({ message: JSON.stringify(calls), chat, resume, page });
    assert.equal(r.status, 200);
    return (await r.text()).trim().split("\n").map((l) => JSON.parse(l) as ChatEvent);
  };
  const doneOf = (evs: ChatEvent[], name: string) => evs.find((e) => e.type === "tool_done" && e.name === name) as Extract<ChatEvent, { type: "tool_done" }>;
  try {
    const first = await ask([["study_new", { phenotype: "LBXGLU" }]], {});
    const study = doneOf(first, "study_new").study!;
    assert.match(study, /^exwas-lbxglu/);
    assert.deepEqual(first.at(-1), { type: "done", ok: true });

    const second = await ask([
      ["show_plot", { step_id: "s01", lead: "LBXBPB" }],
      ["show_plot", { step_id: "s01", lead: "NOPE" }],
      ["add_analysis", { type: "scan", title: "Women", rationale: "t", prespecified: false, criteria: "RIAGENDR == 2", targets: ["LBXBCD"], models: [6] }],
    ], { study, step: "s01" }, true);
    assert.deepEqual(doneOf(second, "show_plot").plot, { study, step: "s01", view: "correlation", lead: "LBXBPB", rank_by: "p", model: 6, stratum: null });
    assert.ok(second.some((e) => e.type === "tool_done" && !e.ok && /NOPE is not in the results/.test(e.error!)));
    assert.equal(doneOf(second, "add_analysis").step, "s02");
    assert.match(second.filter((e) => e.type === "text").map((e) => (e as { text: string }).text).join(""), /resumed/);

    // the agent can wait for its own step and read the result in the same reply
    const third = await ask([["wait_for_step", { step_id: "s02" }], ["study_note", { text: "plan" }]], { study }, true);
    assert.equal(doneOf(third, "wait_for_step").step, "s02");
    assert.ok(doneOf(third, "wait_for_step").ok && doneOf(third, "study_note").ok);

    // the step started by the chat outlives it, and the page can see it finish
    let state: any;
    for (let i = 0; i < 60; i++) {
      state = await (await fetch(`${base}/api/studies/${study}`)).json();
      if (!state.running.length) break;
      await new Promise((r) => setTimeout(r, 1000));
    }
    assert.deepEqual(state.failed, []);
    assert.ok(state.steps.some((s: any) => s.id === "s02"));

    // the step remembers the question, so the page can say what a plot belongs to
    assert.match(state.steps.find((s: any) => s.id === "s02").asked, /"title":"Women"/);
    assert.match(state.steps.find((s: any) => s.id === "s01").asked, /study_new/);
    assert.ok(second.some((e) => e.type === "model" && e.model === "claude-test"));

    // one association as a folder: re-run from the raw data, it gives the reported numbers
    const fourth = await ask([
      ["make_example", { step_id: "s02", variable: "LBXBCD" }],
      ["paper_write", { section: "results", markdown: "In women, {{s02.n_tests}} test(s) [citation needed: x]" }],
      ["paper_write", { section: "results", markdown: "Second version {{s02.top1.n}} {{s02.top1.stratum}}" }],
    ], { study }, true);
    assert.ok(doneOf(fourth, "make_example").ok, doneOf(fourth, "make_example").error);
    const ex = (await (await fetch(`${base}/api/studies/${study}/s02/example?variable=LBXBCD&model=6`, { method: "POST" })).json()) as any;
    assert.equal(ex.reproduced, true, JSON.stringify(ex));
    assert.ok(!fs.existsSync(path.join(ex.folder, "output")));
    const gz = await fetch(`${base}/api/studies/${study}/examples/${ex.name}.tar.gz`);
    assert.equal(gz.status, 200);
    fs.writeFileSync(path.join(tmp, "ex.tar.gz"), Buffer.from(await gz.arrayBuffer()));
    // not the Sync version: that would block the page server in this process
    const run = promisify(execFile);
    await run("tar", ["-xzf", path.join(tmp, "ex.tar.gz"), "-C", tmp]);
    const { stdout: again } = await run("Rscript", [path.join(tmp, ex.name, "example.R")], { env: { ...process.env, EXWAS_STUDIO_NHANES_DB: cfg.nhanesDb! } });
    assert.match(again, /Reproduced: every number matches/);
    // a wrong reported number is noticed
    const exp = path.join(tmp, ex.name, "expected.json");
    fs.writeFileSync(exp, fs.readFileSync(exp, "utf8").replace(/"estimate": -?[\d.e-]+/, '"estimate": 9'));
    assert.match((await run("Rscript", [path.join(tmp, ex.name, "example.R")], { env: { ...process.env, EXWAS_STUDIO_NHANES_DB: cfg.nhanesDb! } })).stdout, /NOT reproduced/);
    // a step run with another list of pairs (as for the cognition study) uses the tables it recorded
    const sizes = cfg.sampleSizeFile!, keep = fs.readFileSync(sizes, "utf8");
    fs.writeFileSync(sizes, keep.split("\n").filter((l) => !l.includes("LBXGLU")).join("\n"));
    const other = (await (await fetch(`${base}/api/studies/${study}/s02/example?variable=LBXBCD&model=6`, { method: "POST" })).json()) as any;
    fs.writeFileSync(sizes, keep);
    assert.equal(other.reproduced, true, JSON.stringify(other));
    assert.equal((await fetch(`${base}/api/studies/${study}/s02/example?variable=../x&model=6`, { method: "POST" })).status, 400);
    assert.equal((await fetch(`${base}/api/studies/${study}/examples/..%2Fstudy.tar.gz`)).status, 404);

    // the draft is readable on the page, and a rewrite keeps the earlier text
    const paper = (await (await fetch(`${base}/api/studies/${study}/paper`)).json()) as any;
    assert.deepEqual(paper.written, ["results"]);
    assert.deepEqual(paper.unresolved, []);
    assert.match(paper.text, /Second version/);
    // one re-estimated exposure is not the size of the scan
    assert.match(paper.text, /across 4 exposures/);
    assert.match(paper.text, /1 exposure selected from it was estimated again/);
    assert.ok(paper.gaps.length > 0);
    const kept = fs.readdirSync(path.join(cfg.studiesDir, study, "paper", "history"));
    assert.equal(kept.length, 1);

    // tools outside the chat's list, bad ids and other origins are refused
    const denied = await ask([["refresh_data", {}]], { study }, true);
    assert.equal((denied.at(-1) as { ok: boolean }).ok, false);
    assert.equal((await post({ message: "x", chat: "not-a-uuid" })).status, 400);
    assert.equal((await post({ message: "x", chat }, { origin: "http://evil.example" })).status, 403);
    assert.equal((await post({ message: "x", chat }, { "content-type": "text/plain" })).status, 415);
  } finally {
    delete process.env.EXWAS_STUDIO_CLAUDE_PATH;
    web.close();
    web.closeAllConnections();
  }
});
