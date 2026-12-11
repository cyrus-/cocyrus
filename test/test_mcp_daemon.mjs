#!/usr/bin/env node
// Automated end-to-end daemon & MCP regression test suite.
// Run via: make test-daemon  (or: node test/test_mcp_daemon.mjs)

import { spawn } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const ROOT = path.resolve(HERE, "..");
const requireSync = createRequire(path.join(ROOT, "sync", "package.json"));
const { Repo } = requireSync("@automerge/automerge-repo");
const { BrowserWebSocketClientAdapter } = requireSync(
  "@automerge/automerge-repo-network-websocket"
);

function assert(cond, msg) {
  if (!cond) throw new Error("ASSERT FAILED: " + msg);
}

async function waitFor(fn, { timeoutMs = 8000, intervalMs = 60, label = "condition" } = {}) {
  const deadline = Date.now() + timeoutMs;
  let lastErr = null;
  while (Date.now() < deadline) {
    try {
      const v = await fn();
      if (v) return v;
    } catch (e) {
      lastErr = e;
    }
    await new Promise((r) => setTimeout(r, intervalMs));
  }
  throw new Error(
    `Timed out waiting for ${label}` + (lastErr ? `: ${lastErr.message}` : "")
  );
}

function startDaemon({ dataDir, port, authToken = "", extraEnv = {} }) {
  const proc = spawn(process.execPath, [path.join(ROOT, "sync", "run_daemon.mjs")], {
    cwd: ROOT,
    env: {
      ...process.env,
      COCYRUS_DATA_DIR: dataDir,
      COCYRUS_PORT: String(port),
      COCYRUS_HOST: "127.0.0.1",
      COCYRUS_AUTH_TOKEN: authToken,
      COCYRUS_GIT_ENABLED: "false",
      COCYRUS_EMBED_ENABLED: "false",
      COCYRUS_MCP_TIMING_LOG: "1",
      ...extraEnv,
    },
    stdio: ["ignore", "pipe", "pipe"],
  });
  let logs = "";
  proc.stdout.on("data", (d) => (logs += d.toString()));
  proc.stderr.on("data", (d) => (logs += d.toString()));
  return {
    proc,
    getLogs: () => logs,
    async stop() {
      proc.kill("SIGTERM");
      await new Promise((r) => setTimeout(r, 350));
    },
  };
}

async function waitDaemonReady(baseUrl) {
  await waitFor(
    async () => {
      const r = await fetch(`${baseUrl}/.well-known/oauth-protected-resource`);
      return r.status === 200;
    },
    { timeoutMs: 12000, intervalMs: 100, label: "daemon startup" }
  );
}

function makeClient(baseUrl, authToken) {
  async function rpc(method, params, { traceId, extraHeaders = {} } = {}) {
    const headers = { "Content-Type": "application/json", ...extraHeaders };
    if (authToken) headers["Authorization"] = `Bearer ${authToken}`;
    if (traceId) headers["X-Trace-Id"] = traceId;
    const r = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers,
      body: JSON.stringify({ jsonrpc: "2.0", id: 1, method, params }),
    });
    const j = await r.json();
    return {
      status: r.status,
      traceId: r.headers.get("x-trace-id"),
      serverTiming: r.headers.get("server-timing"),
      body: j,
    };
  }

  async function tool(name, args = {}, opts = {}) {
    const res = await rpc("tools/call", { name, arguments: args }, opts);
    const out = res.body.result;
    const text = out?.content?.[0]?.text ?? "";
    let json = null;
    try {
      json = JSON.parse(text);
    } catch {}
    return {
      isError: Boolean(out?.isError),
      text,
      json,
      traceId: res.traceId,
      serverTiming: res.serverTiming,
    };
  }

  return { rpc, tool };
}

async function connectAutomergePeer(wsUrl, docUrl) {
  const adapter = new BrowserWebSocketClientAdapter(wsUrl);
  const repo = new Repo({ network: [adapter] });
  const handle = repo.find(docUrl);
  await handle.whenReady();
  return {
    repo,
    handle,
    close() {
      try {
        adapter.disconnect();
      } catch {}
    },
  };
}

// ---------------------------------------------------------------------------
// PR #12 tests: Multi-writer cache/index consistency + Timing + Compact guide
// ---------------------------------------------------------------------------
async function testMultiWriterAndTiming() {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "cocyrus-test-pr12-"));
  const port = 4312;
  const baseUrl = `http://127.0.0.1:${port}`;
  // Disable auth for WS peer test so Automerge WebSocket client connects directly
  const daemon = startDaemon({ dataDir: tmpDir, port, authToken: "" });
  const { rpc, tool } = makeClient(baseUrl, "");
  let peer1 = null;
  let peer2 = null;

  try {
    await waitDaemonReady(baseUrl);

    // 1. Check #8: compact initialize instructions + full cocyrus://guide
    const init = await rpc(
      "initialize",
      {
        protocolVersion: "2025-03-26",
        capabilities: {},
        clientInfo: { name: "regression-test", version: "1.0" },
      },
      { traceId: "tr-init-12" }
    );
    const instrLen = init.body.result.instructions.length;
    const guide = await rpc("resources/read", { uri: "cocyrus://guide" });
    const guideLen = guide.body.result.contents[0].text.length;
    assert(instrLen < 900, `Expected compact instructions <900 chars, got ${instrLen}`);
    assert(guideLen > instrLen, "cocyrus://guide should carry full playbooks");
    assert(init.traceId === "tr-init-12", "X-Trace-Id echoed");
    assert(
      init.serverTiming && init.serverTiming.includes("total;dur="),
      "Server-Timing header emitted"
    );

    // 2. Warm cache & create two test blocks via MCP
    const ov = await tool("get_workspace_overview", { include_timing: true }, { traceId: "tr-warm" });
    assert(!ov.isError && ov.json._timing?.trace_id === "tr-warm", "_timing breakdown returned");

    const created = await tool("create_blocks", {
      page: "Sync Regression Page",
      blocks: [
        { content: "InitialAlphaToken SECRET_DO_NOT_LOG" },
        { content: "UnrelatedKeeperToken" },
      ],
      reason: "Seed multi-writer sync test",
    });
    assert(!created.isError && created.json.created_block_ids.length === 2, "seed blocks created");
    const [blkTarget, blkUnrelated] = created.json.created_block_ids;

    // Warm search index
    const s0 = await tool("search", { query: "InitialAlphaToken", mode: "keyword" });
    assert(s0.json.results.some((r) => r.blockId === blkTarget), "initial block searchable");

    // 3. Peer 1 (simulating browser tab) edits blkTarget via Automerge WebSocket
    const cfg = await (await fetch(`${baseUrl}/api/config`)).json();
    peer1 = await connectAutomergePeer(`ws://127.0.0.1:${port}/sync`, cfg.docUrl);
    await waitFor(() => peer1.handle.docSync()?.blocks?.[blkTarget], {
      label: "peer1 initial sync",
    });

    peer1.handle.change((d) => {
      d.blocks[blkTarget].content = "BrowserEditedBetaToken";
      d.blocks[blkTarget].updated_at = Date.now();
    });

    // Verify daemon cache & search index both pick up Peer 1's edit and drop old text
    await waitFor(
      async () => {
        const g = await tool("get_block", { block_id: blkTarget });
        return g.json?.content === "BrowserEditedBetaToken";
      },
      { label: "MCP reading peer1 edit" }
    );
    const sNew1 = await tool("search", { query: "BrowserEditedBetaToken", mode: "keyword" });
    assert(sNew1.json.results.some((r) => r.blockId === blkTarget), "new browser text matches in search");
    const sOld1 = await tool("search", { query: "InitialAlphaToken", mode: "keyword" });
    assert(sOld1.json.results.length === 0, "old text no longer matches after browser edit");

    // 4. Edit via MCP and verify Peer 1 sees the change over Automerge WS
    const mcpUpd = await tool("update_block", {
      block_id: blkTarget,
      content: "McpEditedGammaToken",
      reason: "MCP edit back to browser",
    });
    assert(!mcpUpd.isError, "MCP update succeeded");
    await waitFor(
      () => peer1.handle.docSync()?.blocks?.[blkTarget]?.content === "McpEditedGammaToken",
      { label: "peer1 receiving MCP edit" }
    );

    // 5. Connect Peer 2 (second Automerge peer) and edit unrelated block
    peer2 = await connectAutomergePeer(`ws://127.0.0.1:${port}/sync`, cfg.docUrl);
    await waitFor(() => peer2.handle.docSync()?.blocks?.[blkUnrelated], {
      label: "peer2 initial sync",
    });
    peer2.handle.change((d) => {
      d.blocks[blkUnrelated].content = "Peer2EditedDeltaToken";
      d.blocks[blkUnrelated].updated_at = Date.now();
    });

    await waitFor(
      async () => {
        const g = await tool("get_block", { block_id: blkUnrelated });
        return g.json?.content === "Peer2EditedDeltaToken";
      },
      { label: "MCP reading peer2 edit" }
    );
    // Verify Peer 1 also got Peer 2's edit, MCP's edit survived, and old texts don't match
    await waitFor(
      () => peer1.handle.docSync()?.blocks?.[blkUnrelated]?.content === "Peer2EditedDeltaToken",
      { label: "peer1 receiving peer2 edit" }
    );
    const gTargetFinal = await tool("get_block", { block_id: blkTarget });
    assert(gTargetFinal.json.content === "McpEditedGammaToken", "MCP edit survived peer2 sync");

    const sGamma = await tool("search", { query: "McpEditedGammaToken", mode: "keyword" });
    const sDelta = await tool("search", { query: "Peer2EditedDeltaToken", mode: "keyword" });
    const sStaleBeta = await tool("search", { query: "BrowserEditedBetaToken", mode: "keyword" });
    const sStaleUnrel = await tool("search", { query: "UnrelatedKeeperToken", mode: "keyword" });
    assert(sGamma.json.results.some((r) => r.blockId === blkTarget), "Gamma matches");
    assert(sDelta.json.results.some((r) => r.blockId === blkUnrelated), "Delta matches");
    assert(sStaleBeta.json.results.length === 0, "stale Beta no longer matches");
    assert(sStaleUnrel.json.results.length === 0, "stale UnrelatedKeeperToken no longer matches");

    // 6. Verify zero note/query content leaked into daemon timing logs
    const logs = daemon.getLogs();
    assert(!logs.includes("SECRET_DO_NOT_LOG"), "note text must never appear in timing logs");
    assert(!logs.includes("McpEditedGammaToken"), "updated text must never appear in timing logs");
    assert(logs.includes("trace=tr-warm"), "trace_id logged in timing lines");

    console.log("[PASS] PR #12: multi-writer sync (Peer1 <-> MCP <-> Peer2), timing headers, zero-PII logs, compact instructions");
  } finally {
    if (peer1) peer1.close();
    if (peer2) peer2.close();
    await daemon.stop();
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

async function main() {
  await testMultiWriterAndTiming();
  console.log("ALL MCP DAEMON REGRESSION TESTS PASSED!");
  process.exit(0);
}

main().catch((err) => {
  console.error("TEST SUITE FAILED:", err);
  process.exit(1);
});
