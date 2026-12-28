#!/usr/bin/env node
// Stands in for the `claude` command in tests: starts the MCP server it is given, calls the
// tools that the message lists as JSON ([["tool", {args}], ...]), and answers in the
// stream-json format. No model and no network.
import { Client } from "@modelcontextprotocol/sdk/client/index.js";
import { StdioClientTransport } from "@modelcontextprotocol/sdk/client/stdio.js";

const arg = (k) => process.argv[process.argv.indexOf(k) + 1];
const out = (o) => process.stdout.write(JSON.stringify(o) + "\n");
const say = (text) => {
  out({ type: "stream_event", event: { type: "content_block_start", content_block: { type: "text", text: "" } } });
  for (const t of text.match(/.{1,12}/gs)) out({ type: "stream_event", event: { type: "content_block_delta", delta: { type: "text_delta", text: t } } });
  out({ type: "assistant", message: { content: [{ type: "text", text }] } });
};
let input = "";
for await (const d of process.stdin) input += d;
const [server, conf] = Object.entries(JSON.parse(arg("--mcp-config")).mcpServers)[0];
const allowed = arg("--allowedTools").split(",");
const client = new Client({ name: "fake-claude", version: "0" });
await client.connect(new StdioClientTransport({ ...conf, stderr: "ignore" }));
const listed = (await client.listTools()).tools.map((t) => t.name);
out({ type: "system", subtype: "init", model: "claude-test", tools: listed });
const calls = JSON.parse(input.slice(input.indexOf("</page>") + 7));
let n = 0;
for (const [name, args] of calls) {
  if (!allowed.includes(`mcp__${server}__${name}`)) throw new Error(`${name} is not allowed`);
  const id = `toolu_${process.pid}_${n++}`;
  out({ type: "assistant", message: { content: [{ type: "tool_use", id, name: `mcp__${server}__${name}`, input: args }] } });
  const r = await client.callTool({ name, arguments: args }, undefined, { timeout: 600_000 });
  out({ type: "user", message: { content: [{ type: "tool_result", tool_use_id: id, content: r.content, is_error: r.isError ?? false }] } });
}
await client.close();
say(`Made **${n}** calls (${process.argv.includes("--resume") ? "resumed" : "new"}):\n- done with \`${server}\``);
out({ type: "result", subtype: "success", is_error: false, result: "ok" });
