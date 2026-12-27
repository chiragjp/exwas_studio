#!/usr/bin/env node
/**
 * exwas-studio CLI
 *
 *   exwas-studio serve                  MCP server on stdio (for Claude Desktop / Claude Code)
 *   exwas-studio web [--port=8787]      local page to explore studies' volcano and Manhattan plots
 *   exwas-studio status [study]         list studies, or show one
 *   exwas-studio refresh [study|--all] [--check] [--force]
 *                                       re-run steps whose data changed (cron-friendly)
 *   exwas-studio run <study> <step>     re-run one step and wait
 *   exwas-studio render <study>         re-render paper/manuscript.md
 *   exwas-studio upgrade-engine [study|--all]
 *                                       re-pin the current R engine (then refresh)
 *   exwas-studio doctor                 show configuration and data discovery
 */
import { StdioServerTransport } from "@modelcontextprotocol/sdk/server/stdio.js";
import { loadConfig } from "./config.js";
import { dataFingerprint } from "./fingerprint.js";
import { renderManuscript } from "./paper.js";
import { startRun, syncStudy } from "./runner.js";
import { createServer, studyStatus } from "./server.js";
import { Studio } from "./studio.js";
import { createWebServer } from "./web.js";

async function main() {
  const [cmd = "serve", ...rest] = process.argv.slice(2);
  const flags = new Set(rest.filter((a) => a.startsWith("--")));
  const args = rest.filter((a) => !a.startsWith("--"));
  const cfg = loadConfig();

  if (cmd === "serve") {
    const server = createServer(cfg);
    await server.connect(new StdioServerTransport());
    console.error(`[exwas-studio] serving on stdio; studies in ${cfg.studiesDir}`);
    return;
  }

  if (cmd === "web") {
    const port = Number(rest.find((a) => a.startsWith("--port="))?.slice(7) ?? 8787);
    if (!Number.isInteger(port) || port < 1 || port > 65535) throw new Error("--port must be a port number");
    const server = createWebServer(cfg);
    await new Promise<void>((resolve, reject) => {
      server.once("error", (e: NodeJS.ErrnoException) => reject(e.code === "EADDRINUSE" ? new Error(`port ${port} is in use; try --port=${port + 1}`) : e));
      server.listen(port, "127.0.0.1", resolve);
    });
    console.error(`[exwas-studio] http://localhost:${port} (studies in ${cfg.studiesDir}; Ctrl-C to stop)`);
    return;
  }

  const studio = new Studio(cfg);
  const out = (o: unknown) => console.log(typeof o === "string" ? o : JSON.stringify(o, null, 2));

  switch (cmd) {
    case "doctor":
      out({ config: cfg, data: dataFingerprint(cfg) });
      break;
    case "status":
      if (args[0]) out(studyStatus(studio, studio.study(args[0])));
      else out(studio.store.list().map((m) => ({ id: m.id, title: m.title, steps: m.steps.length })));
      break;
    case "refresh": {
      const ids = flags.has("--all") || !args[0] ? studio.store.list().map((m) => m.id) : [args[0]];
      let failed = false;
      for (const id of ids) {
        const m = syncStudy(studio.store, studio.store.load(id));
        const report = await studio.refresh(m, { checkOnly: flags.has("--check"), force: flags.has("--force"), log: (s) => console.error(`[exwas-studio] ${s}`) });
        failed = failed || report.some((r) => r.action.startsWith("re-run failed"));
        out({ study: id, steps: report.map((r) => ({ step: r.step, action: r.action, reasons: r.reasons, fdr_hits: r.comparison ? `${r.comparison.fdr_hits_a} -> ${r.comparison.fdr_hits_b}` : undefined })) });
      }
      process.exitCode = failed ? 1 : 0;
      break;
    }
    case "run": {
      const [id, stepId] = args;
      if (!id || !stepId) throw new Error("usage: exwas-studio run <study> <step>");
      const m = syncStudy(studio.store, studio.store.load(id));
      const step = studio.store.getStep(m, stepId);
      await startRun(studio.store, m, step, { reason: "rerun", wait: true });
      out(studio.store.lastRun(step));
      break;
    }
    case "upgrade-engine": {
      const ids = flags.has("--all") || !args[0] ? studio.store.list().map((m) => m.id) : [args[0]];
      for (const id of ids) out({ study: id, ...studio.upgradeEngine(studio.store.load(id)) });
      break;
    }
    case "render": {
      const m = studio.study(args[0]);
      out(renderManuscript(studio.store, m));
      break;
    }
    default:
      throw new Error(`unknown command ${cmd}; try serve, web, status, refresh, run, render, doctor`);
  }
}

main().catch((e) => {
  console.error(`[exwas-studio] ${(e as Error).message}`);
  process.exit(1);
});
