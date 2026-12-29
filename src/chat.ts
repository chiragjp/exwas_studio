/**
 * The page's chat. Each message runs the local `claude` command (Claude Code) once, with the
 * studio's own MCP server as its only tools, so the chat uses the user's existing sign-in and
 * runs analyses exactly as any other client of the studio does.
 */
import { spawn } from "child_process";
import fs from "fs";
import os from "os";
import path from "path";
import { fileURLToPath } from "url";
import { rEnv, type StudioConfig } from "./config.js";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const SERVER = "studio";

/** What the chat may call: explore, analyse, read results, write the paper. Not the refresh or engine tools. */
export const CHAT_TOOLS = ["find_variable", "study_new", "study_list", "study_open", "study_status", "add_analysis", "run_step", "get_results", "compare_steps", "profile_ranges", "make_figure", "study_note", "wait_for_step", "show_plot", "make_example", "paper_methods", "paper_write", "paper_render"];

const PROMPT = `You are the research agent inside the exwas-studio web page. The user sees a volcano or Manhattan plot of the open study next to this chat. They give you a question or a request about associations; you decide which analyses answer it, run them, read the results, and report. You have only the studio's tools.

Each message starts with a <page> block written by the page: the open study, step and plot. "This plot", "this study" and "it" refer to that.

A direct request ("repeat this in women", "order by lead"): do exactly that, then report.

A question ("is the cadmium finding real?", "what explains this?"): work as an agent.
1. Look first: study_status and get_results. Reuse finished steps instead of repeating them.
2. Plan the 2 to 5 analyses that could change the answer, including at least one that could prove the finding wrong: replication across cycles, stratification, extra covariates, dose-response, other adjustment models, or the published evidence. Say the plan in one short list and record it with study_note before you run anything; the page shows your notes to the user. Do not wait for approval.
3. Run them with add_analysis; start independent steps together. Use wait_for_step for steps that run in the background, and never poll study_status.
4. After each result decide what follows from it: go on, change the plan (say why, and record it with study_note), or stop because the question is answered. Run at most 6 steps for one message, then report and say what you would do next.
5. Report the answer first, then the evidence for and against it, then what is still open. List every analysis you ran, also those that found nothing or failed. Do not keep searching until something is significant, and never present the best of several tries as if it were the only one.

Rules
- Do not ask permission. Ask a question only when the request could mean clearly different analyses.
- Look up codes with find_variable; never guess an NHANES code.
- Set prespecified to false unless the user says the analysis was planned before seeing results.
- Deaths are phenotypes: find_variable "mortality" lists death from any cause and from single causes (MORT_ALL, MORT_HEART, MORT_CANCER, ...). Their results are hazard ratios: report hazard_ratio with its interval and n_deaths, never the log value. Two checks matter most for them: a sensitivity step with exclude_first_years 2 (sick people can have altered exposures) and one adjusting for smoking (cotinine LBXCOT, or SMQ020), which the default models leave out.
- To look up the literature for one variable, run evidence on a step that holds only that variable, with filter "all"; on a full scan it looks up every hit. The same step also returns CTD: curated chemical-disease links, interacting genes and enriched pathways. Use CTD for mechanism and plausibility only; it has no direction and no population, so it never supports or contradicts an association.
- Whether hits are one signal: make_figure(kind "manhattan", lead) returns the FDR hits most correlated with a lead; sensitivity steps with extra_covariates test it further.
- To ask the question the other way round - "the literature reports X for this outcome; what do these data say?" - add a literature_check step on a finished scan. It takes every published finding the atlas holds for the study's phenotype and reports this scan's own estimate for each, nulls included. A null there is a result worth reporting, not a gap, and it is the only way the studio shows a published finding these data do not reproduce. Never read a null as refuting the paper: say that these data do not reproduce it, and that populations and exposure contrasts differ.
- Use show_plot when a different plot helps the user see the point: another step, order by a variable, category view or volcano. The page opens a finished step by itself, so after several steps the plot is whichever finished last. Before your final report, call show_plot for the one step that best answers the question, and name that step first in the report. When no plot can show the answer (replication and evidence steps have none), say so.
- make_example packages one association so that others can re-run it. Report whether the numbers were reproduced.
- Every number must come from a tool result; name the step, e.g. (s03). Say "associated with", never causal language. Point out what weakens a finding: few cycles, high I2, not significant after FDR.
- If your reply was cut off (for example because the computer slept), read the results again and write the full report; never point to the journal instead.
- Write plainly and briefly: one short sentence before a batch of tool calls, a final report of at most about 150 words. Short lists are fine; no tables and no headings.

The paper
When the user asks for a paper, a draft or a section:
1. Call study_status and paper_render(list_tokens true). Fix what rigor_gaps lists with analyses first (a scan of every variable when the study only has the atlas seed, replication, a sensitivity or vibration step, and for deaths early deaths excluded and smoking adjusted). Say which you run.
2. Write title, abstract, introduction, results and discussion with paper_write. Leave methods out: it is generated from what ran. Every result is a token, never a typed number. The results section covers every analysis, null and failed ones included, and says which were exploratory.
3. The discussion states the limits: cross-sectional data (deaths excepted), confounding, single measurements, heterogeneity, multiple testing.
4. References: you cannot search the literature here. Cite only papers that an evidence step returned. Everywhere else write [citation needed: what the source must show]. Never write a reference from memory.
5. If a section already exists, change only what was asked; the earlier text is kept in paper/history.
6. Wait for scans that are still running, so the draft uses them. Then call paper_render. If unresolved_tokens is not empty, correct those sections and render again until it is. Take the number of open citations from citations_needed of the last render, never from memory. End by telling the user what still needs them: citations, remaining rigor gaps, and claims that rest on judgement. It is a draft for the author to check, not a finished paper.`;

export interface PageState {
  study?: string;
  step?: string;
  view?: string;
  rank_by?: string;
  lead?: string;
  model?: number;
  stratum?: string;
}

export type ChatEvent =
  | { type: "text"; text: string }
  /** What Claude is doing between visible events, so a long pause is never unexplained. */
  | { type: "status"; text: string }
  /** The model that answers, as Claude Code reports it. */
  | { type: "model"; model: string }
  /** `note` is the text of a study_note call: the plan, which the user should see. */
  | { type: "tool"; id: string; name: string; note?: string }
  | { type: "tool_done"; id: string; name: string; ok: boolean; error?: string; study?: string; step?: string; plot?: Record<string, unknown> }
  | { type: "done"; ok: boolean; error?: string };

export function findClaude(env: NodeJS.ProcessEnv = process.env): string | null {
  if (env.EXWAS_STUDIO_CLAUDE_PATH) return env.EXWAS_STUDIO_CLAUDE_PATH;
  // a server started in the background often has a short PATH, so look in the usual places too
  const dirs = [...(env.PATH ?? "").split(path.delimiter), path.join(os.homedir(), ".local", "bin"), path.join(os.homedir(), ".claude", "local"), "/opt/homebrew/bin", "/usr/local/bin"];
  for (const d of dirs) {
    if (!d) continue;
    const f = path.join(d, "claude");
    try {
      fs.accessSync(f, fs.constants.X_OK);
      if (fs.statSync(f).isFile()) return f;
    } catch {
      /* not here */
    }
  }
  return null;
}

/** The user's environment without the marks of an enclosing Claude Code session. */
function cleanEnv(): NodeJS.ProcessEnv {
  if (process.env.EXWAS_STUDIO_CHAT_KEEP_ENV) return { ...process.env };
  return Object.fromEntries(Object.entries(process.env).filter(([k]) => k !== "CLAUDECODE" && !k.startsWith("CLAUDE_CODE_")));
}

/** Turns the CLI's stream-json lines into the few events the page needs. */
export class StreamReader {
  private names = new Map<string, { name: string; input: Record<string, unknown> }>();
  private streamed = false;
  private phase = "";
  finished = false;

  read(line: string): ChatEvent[] {
    let m: any;
    try {
      m = JSON.parse(line);
    } catch {
      return [];
    }
    const out: ChatEvent[] = [];
    if (m.type === "stream_event") {
      const e = m.event;
      const phase = e?.type === "message_start" ? "Thinking" : e?.type === "content_block_start" && e.content_block?.type === "tool_use" ? "Preparing the next step" : "";
      if (phase && phase !== this.phase) out.push({ type: "status", text: (this.phase = phase) });
      if (e?.type === "content_block_start" && e.content_block?.type === "text" && this.streamed) out.push({ type: "text", text: "\n\n" });
      if (e?.type === "content_block_delta" && e.delta?.type === "text_delta") {
        this.streamed = true;
        out.push({ type: "text", text: e.delta.text });
      }
    } else if (m.type === "system" && m.subtype === "init" && typeof m.model === "string") {
      out.push({ type: "model", model: m.model });
    } else if (m.type === "system" && m.subtype === "api_retry") {
      this.phase = "";
      out.push({ type: "status", text: `Claude is not answering${m.error_status ? ` (error ${m.error_status})` : ""}; retrying${m.attempt ? `, attempt ${m.attempt}${m.max_retries ? ` of ${m.max_retries}` : ""}` : ""}` });
    } else if (m.type === "assistant") {
      for (const b of m.message?.content ?? []) {
        if (b.type !== "tool_use") continue;
        const name = String(b.name).replace(`mcp__${SERVER}__`, "");
        this.names.set(b.id, { name, input: b.input ?? {} });
        this.phase = "";
        out.push({ type: "tool", id: b.id, name, ...(name === "study_note" && typeof b.input?.text === "string" ? { note: b.input.text } : {}) });
      }
    } else if (m.type === "user") {
      for (const b of Array.isArray(m.message?.content) ? m.message.content : []) {
        if (b.type !== "tool_result") continue;
        const call = this.names.get(b.tool_use_id);
        if (!call) continue;
        const text = typeof b.content === "string" ? b.content : (b.content ?? []).map((c: any) => c.text ?? "").join("");
        const ev: ChatEvent = { type: "tool_done", id: b.tool_use_id, name: call.name, ok: !b.is_error };
        if (b.is_error) ev.error = text.slice(0, 400);
        else {
          let r: any = {};
          try {
            r = JSON.parse(text);
          } catch {
            /* long results may be cut; the ids below are then missing */
          }
          if (["study_new", "study_open", "study_status", "profile_ranges"].includes(call.name) && typeof r.study === "string") ev.study = r.study;
          if (["add_analysis", "run_step", "wait_for_step"].includes(call.name) && typeof r.step === "string") ev.step = r.step;
          if (call.name === "show_plot") ev.plot = r;
        }
        out.push(ev);
      }
    } else if (m.type === "result") {
      this.finished = true;
      if (m.is_error || (m.subtype && m.subtype !== "success")) out.push({ type: "done", ok: false, error: String(m.result ?? m.errors?.join("; ") ?? m.subtype) });
      else {
        if (!this.streamed && m.result) out.push({ type: "text", text: String(m.result) });
        out.push({ type: "done", ok: true });
      }
    }
    return out;
  }
}

/** Runs one message. Returns a function that stops it. */
export function runChat(cfg: StudioConfig, opts: { message: string; chat: string; resume: boolean; page: PageState }, emit: (e: ChatEvent) => void): () => void {
  const claude = findClaude();
  if (!claude) {
    emit({ type: "done", ok: false, error: "The chat needs Claude Code on this computer. Install it from https://claude.com/claude-code, run `claude` once to sign in, then restart this page. If it is already installed, set EXWAS_STUDIO_CLAUDE_PATH to its location." });
    return () => {};
  }
  const studioEnv = Object.fromEntries(Object.entries(rEnv(cfg)).filter(([k, v]) => v !== undefined && /^(EXWAS_STUDIO_|EXPOSOMEQL_DATA_DIR$|NHANESPEWAS_PATH$|RSCRIPT_PATH$)/.test(k))) as Record<string, string>;
  const mcp = {
    mcpServers: {
      [SERVER]: {
        command: process.execPath,
        args: [path.join(HERE, "cli.js"), "serve"],
        env: { ...studioEnv, RSCRIPT_PATH: cfg.rscript, EXWAS_STUDIO_HOME: cfg.studiesDir, EXWAS_STUDIO_WEB: "1", EXWAS_STUDIO_QUESTION: opts.message.slice(0, 500), ...(opts.page.study ? { EXWAS_STUDIO_OPEN_STUDY: opts.page.study } : {}) },
      },
    },
  };
  const args = [
    "-p", "--output-format", "stream-json", "--verbose", "--include-partial-messages",
    "--tools", "", "--strict-mcp-config", "--mcp-config", JSON.stringify(mcp),
    "--allowedTools", CHAT_TOOLS.map((t) => `mcp__${SERVER}__${t}`).join(","),
    "--permission-mode", "dontAsk", "--setting-sources", "", "--disable-slash-commands",
    "--system-prompt", PROMPT,
    ...(process.env.EXWAS_STUDIO_CHAT_MODEL ? ["--model", process.env.EXWAS_STUDIO_CHAT_MODEL] : []),
    opts.resume ? "--resume" : "--session-id", opts.chat,
  ];
  fs.mkdirSync(cfg.studiesDir, { recursive: true });
  const child = spawn(claude, args, { cwd: cfg.studiesDir, env: { ...cleanEnv(), MCP_TOOL_TIMEOUT: "1800000" }, stdio: ["pipe", "pipe", "pipe"] });
  // Keeps an idle Mac awake while the agent works. It cannot stop the sleep of a closed lid
  // or the maintenance sleep on battery; the page then says that the computer slept.
  if (process.platform === "darwin" && child.pid) spawn("/usr/bin/caffeinate", ["-i", "-w", String(child.pid)], { stdio: "ignore" }).on("error", () => {});
  const reader = new StreamReader();
  let buf = "", err = "", over = false;
  const finish = (e: ChatEvent) => {
    if (over) return;
    over = true;
    emit(e);
  };
  child.stdout.setEncoding("utf8");
  child.stdout.on("data", (d: string) => {
    buf += d;
    const lines = buf.split("\n");
    buf = lines.pop()!;
    for (const l of lines) for (const e of reader.read(l)) e.type === "done" ? finish(e.ok ? e : { ...e, error: explain(e.error ?? "") }) : emit(e);
  });
  child.stderr.on("data", (d) => (err = (err + d).slice(-2000)));
  child.on("error", (e) => finish({ type: "done", ok: false, error: `Could not start ${claude}: ${e.message}` }));
  child.on("close", (code) => finish({ type: "done", ok: false, error: explain(err.trim() || `Claude Code stopped (exit ${code}).`) }));
  child.stdin.on("error", () => {});
  child.stdin.end(`<page>${JSON.stringify(opts.page)}</page>\n\n${opts.message}`);
  return () => {
    over = true;
    child.kill("SIGTERM");
  };
}

function explain(e: string): string {
  return /not logged in|\/login|invalid api key|authentication/i.test(e) ? `Claude Code is not signed in on this computer. Run \`claude\` in a terminal, sign in, and send the message again. (${e.slice(0, 200)})` : e;
}
