/**
 * A local web page over the studies: pick a study and a step, look at its
 * volcano and Manhattan plots, re-anchor the Manhattan on any variable.
 * Listens on 127.0.0.1 only. It serves files and runs R for this machine's user,
 * so requests must be addressed to localhost and come from the page itself.
 */
import fs from "fs";
import http from "http";
import path from "path";
import { fileURLToPath } from "url";
import type { StudioConfig } from "./config.js";
import { runChat, type PageState } from "./chat.js";
import { EXAMPLE_STEPS, makeExample } from "./example.js";
import { renderManuscript } from "./paper.js";
import { loadMeta, modelsIn } from "./results.js";
import { syncStudy } from "./runner.js";
import { Studio } from "./studio.js";
import type { Step } from "./study.js";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const PLOTTABLE = new Set(["atlas_seed", "scan", "stratified", "sensitivity", "dose_response", "vibration"]);

class HttpError extends Error {
  constructor(public status: number, message: string) {
    super(message);
  }
}

function oneOf<T extends string>(v: string | null, allowed: readonly T[], name: string): T | undefined {
  if (v === null || v === "") return undefined;
  if (!allowed.includes(v as T)) throw new HttpError(400, `${name} must be one of ${allowed.join(", ")}`);
  return v as T;
}

function readBody(req: http.IncomingMessage, max = 40_000): Promise<string> {
  return new Promise((resolve, reject) => {
    let body = "";
    req.setEncoding("utf8");
    req.on("data", (d: string) => {
      body += d;
      if (body.length > max) reject(new HttpError(413, "message too long"));
    });
    req.on("end", () => resolve(body));
    req.on("error", reject);
  });
}

/** What a step analysed, for the line above its plot. */
function about(s: Step) {
  const p = s.params as Record<string, any>;
  const targets = Array.isArray(p.targets) ? p.targets.length : 0;
  return { asked: s.asked ?? null, created_at: s.created_at, criteria: p.criteria || null, extra_covariates: p.extra_covariates ?? [], exclude_first_years: p.exclude_first_years ?? null, series: p.series ?? null, n_targets: targets || null, targets_from: p.targets_from?.step_id ?? null };
}

const UUID = /^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i;

export function createWebServer(cfg: StudioConfig): http.Server {
  const studio = new Studio(cfg);
  // One R job per distinct request at a time: a second click waits for the first.
  const inFlight = new Map<string, Promise<unknown>>();
  const once = <T>(key: string, job: () => Promise<T>): Promise<T> => {
    const running = inFlight.get(key) as Promise<T> | undefined;
    if (running) return running;
    const p = job().finally(() => inFlight.delete(key));
    inFlight.set(key, p);
    return p;
  };
  const load = (id: string) => {
    if (!studio.store.list().some((m) => m.id === id)) throw new HttpError(404, `no study ${id}`);
    return syncStudy(studio.store, studio.store.load(id));
  };

  async function api(req: http.IncomingMessage, url: URL): Promise<unknown> {
    const parts = url.pathname.split("/").filter(Boolean).map(decodeURIComponent).slice(1);
    const q = url.searchParams;
    if (req.method === "GET" && parts[0] === "variables") {
      const kind = oneOf(q.get("kind"), ["phenotype", "exposure"] as const, "kind");
      return studio.findVariable(q.get("q") ?? "", kind, 12);
    }
    if (parts[0] !== "studies") throw new HttpError(404, "not found");
    if (parts.length === 1) {
      if (req.method === "POST") {
        const anchorType = oneOf(q.get("kind"), ["phenotype", "exposure"] as const, "kind");
        const variable = q.get("variable");
        if (!anchorType || !variable) throw new HttpError(400, "kind and variable are required");
        const { m } = await once(`new ${anchorType} ${variable}`, () => studio.newStudy({ anchorType, variable }));
        return { id: m.id };
      }
      return studio.store.list().filter((m) => m.anchor.type !== "profile").map((m) => ({ id: m.id, title: m.title, anchor: m.anchor, population: m.population.label, created_at: m.created_at }));
    }
    const m = load(parts[1]);
    if (parts.length === 2) {
      return {
        id: m.id, title: m.title, anchor: m.anchor, population: m.population, primary_model: m.primary_model,
        steps: m.steps.filter((s) => PLOTTABLE.has(s.type)).map((s) => {
          const rows = loadMeta(studio.store, m, s);
          return { id: s.id, type: s.type, title: s.title, ...about(s), models: modelsIn(rows), strata: [...new Set(rows.map((r) => r.stratum).filter(Boolean))], status: studio.store.lastRun(s)?.status ?? "not run" };
        }).filter((s) => s.models.length),
        // steps with results but no plot (replication, evidence): the chat can still cite them
        unplotted: m.steps.filter((s) => !PLOTTABLE.has(s.type)).map((s) => ({ id: s.id, type: s.type, title: s.title })),
        running: m.steps.filter((s) => studio.store.lastRun(s)?.status === "running").map((s) => ({ id: s.id, title: s.title })),
        failed: m.steps.filter((s) => studio.store.lastRun(s)?.status === "failed").map((s) => ({ id: s.id, title: s.title, error: studio.store.lastRun(s)?.error ?? "see log.txt" })),
      };
    }
    if (parts.length === 3 && parts[2] === "paper") {
      const r = renderManuscript(studio.store, m);
      return { text: r.text, file: r.file, written: r.written, unresolved: r.unresolved, gaps: r.rigor.filter((x) => !x.ok) };
    }
    if (parts.length === 4 && parts[3] === "example") {
      if (req.method !== "POST") throw new HttpError(405, "method not allowed");
      const step = studio.store.getStep(m, parts[2]);
      const variable = q.get("variable") ?? "";
      const model = Number(q.get("model"));
      if (!EXAMPLE_STEPS.includes(step.type)) throw new HttpError(400, `a ${step.type} step has no single association to re-run`);
      if (!/^[A-Za-z0-9_]+$/.test(variable)) throw new HttpError(400, "variable must be a variable code");
      if (!(Number.isInteger(model) && model >= 1 && model <= 9)) throw new HttpError(400, "model must be 1 to 9");
      return once(JSON.stringify(["example", m.id, step.id, variable, model]), () => makeExample(studio.store, m, step, variable, model));
    }
    if (parts.length === 4 && parts[3] === "manhattan") {
      const step = studio.store.getStep(m, parts[2]);
      const model = q.get("model") ? Number(q.get("model")) : undefined;
      if (model !== undefined && !(Number.isInteger(model) && model >= 1 && model <= 9)) throw new HttpError(400, "model must be 1 to 9");
      const lead = q.get("lead") || undefined;
      if (lead && !/^[A-Za-z0-9_]+$/.test(lead)) throw new HttpError(400, "lead must be a variable code");
      const draw = req.method === "POST";
      const opts = { model, rankBy: oneOf(q.get("rank_by"), ["p", "r2"] as const, "rank_by"), order: oneOf(q.get("order"), ["correlation", "category"] as const, "order"), lead, stratum: q.get("stratum") || undefined, draw };
      const r = await once(JSON.stringify([m.id, step.id, opts]), () => studio.manhattan(m, step, opts));
      return draw ? { png: r.png, pdf: r.pdf } : r.data;
    }
    throw new HttpError(404, "not found");
  }

  /** One chat message; the reply streams back as one JSON event per line. */
  const busy = new Set<string>();
  async function chat(req: http.IncomingMessage, res: http.ServerResponse) {
    if (req.method !== "POST") throw new HttpError(405, "method not allowed");
    if (!/^application\/json/.test(req.headers["content-type"] ?? "")) throw new HttpError(415, "send JSON");
    let b: { message?: unknown; chat?: unknown; resume?: unknown; page?: Record<string, unknown> };
    try {
      b = JSON.parse(await readBody(req));
    } catch (e) {
      throw e instanceof HttpError ? e : new HttpError(400, "invalid JSON");
    }
    const id = String(b.chat ?? "");
    if (typeof b.message !== "string" || !b.message.trim()) throw new HttpError(400, "message is required");
    if (!UUID.test(id)) throw new HttpError(400, "chat must be a UUID");
    if (busy.has(id)) throw new HttpError(409, "still answering the last message");
    const page: PageState = {};
    for (const k of ["study", "step", "view", "rank_by", "lead", "stratum"] as const) if (typeof b.page?.[k] === "string") page[k] = (b.page[k] as string).slice(0, 200);
    if (typeof b.page?.model === "number") page.model = b.page.model;
    if (page.study) load(page.study);
    busy.add(id);
    res.writeHead(200, { "Content-Type": "application/x-ndjson", "Cache-Control": "no-store", "X-Content-Type-Options": "nosniff" });
    const stop = runChat(cfg, { message: b.message, chat: id, resume: b.resume === true, page }, (e) => {
      res.write(JSON.stringify(e) + "\n");
      if (e.type === "done") {
        busy.delete(id);
        res.end();
      }
    });
    res.on("close", () => {
      if (busy.delete(id)) stop();
    });
  }

  const server = http.createServer(async (req, res) => {
    const send = (status: number, type: string, body: string | Buffer) => {
      res.writeHead(status, { "Content-Type": type, "Cache-Control": "no-store", "X-Content-Type-Options": "nosniff", "X-Frame-Options": "DENY" });
      res.end(body);
    };
    try {
      const host = req.headers.host ?? "";
      if (!/^(localhost|127\.0\.0\.1)(:\d+)?$/.test(host)) throw new HttpError(403, "this server only answers to localhost");
      if (req.headers.origin && req.headers.origin !== `http://${host}`) throw new HttpError(403, "cross-origin request refused");
      if (req.headers["sec-fetch-site"] === "cross-site") throw new HttpError(403, "cross-site request refused");
      if (req.method !== "GET" && req.method !== "POST") throw new HttpError(405, "method not allowed");
      const url = new URL(req.url ?? "/", `http://${host}`);
      if (url.pathname === "/") return send(200, "text/html; charset=utf-8", fs.readFileSync(path.resolve(HERE, "..", "web", "index.html")));
      if (url.pathname === "/api/chat") return await chat(req, res);
      const dl = /^\/api\/studies\/([^/]+)\/(manuscript\.md|examples\/[a-z0-9_-]+\.tar\.gz)$/.exec(url.pathname);
      if (dl) {
        const m = load(decodeURIComponent(dl[1]));
        const file = path.join(studio.store.dir(m.id), dl[2] === "manuscript.md" ? "paper" : "", dl[2]);
        if (!fs.existsSync(file)) throw new HttpError(404, "not found");
        res.setHeader("Content-Disposition", `attachment; filename="${dl[2] === "manuscript.md" ? `${m.id}-manuscript.md` : path.basename(file)}"`);
        return send(200, dl[2] === "manuscript.md" ? "text/markdown; charset=utf-8" : "application/gzip", fs.readFileSync(file));
      }
      if (!url.pathname.startsWith("/api/")) throw new HttpError(404, "not found");
      send(200, "application/json", JSON.stringify(await api(req, url)));
    } catch (e) {
      send(e instanceof HttpError ? e.status : 500, "application/json", JSON.stringify({ error: (e as Error).message }));
    }
  });
  server.requestTimeout = 0; // the first correlation of a large scan takes a while
  return server;
}
