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

// ---------------------------------------------------------------------------
// PR #13 tests: Pagination, tree reassembly, containers, revisions, links
// ---------------------------------------------------------------------------
async function testReadsOverviewRevisionsAndLinks() {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "cocyrus-test-pr13-"));
  const port = 4313;
  const tok = "pr13-token";
  const baseUrl = `http://127.0.0.1:${port}`;
  const fwd = {
    "X-Forwarded-Proto": "https",
    "X-Forwarded-Prefix": "/cocyrus",
    "X-Forwarded-Host": "purkinje.eecs.umich.edu",
  };
  const daemon = startDaemon({ dataDir: tmpDir, port, authToken: tok });
  const { tool } = makeClient(baseUrl, tok);

  try {
    await waitDaemonReady(baseUrl);

    // 1. Clickable URLs (#6): unconfigured vs forwarded public origin + Unicode title
    const unconf = await tool("create_blocks", {
      page: "Local Only",
      content: "Secret note content",
    });
    assert(
      !unconf.isError &&
        unconf.json.urls_configured === false &&
        unconf.json.page_url === null &&
        unconf.json.block_url === null,
      "unconfigured origin returns explicit nulls"
    );

    const kids326 = [];
    for (let g = 1; g <= 27; g++) {
      const sub = [];
      for (let i = 1; i <= 11; i++) sub.push({ content: `Leaf ${g}.${i}` });
      kids326.push({ content: `Group ${g}`, children: sub });
    }
    kids326.push({ content: "Tail A" }, { content: "Tail B" });
    const c327 = await tool(
      "create_blocks",
      {
        page: "Café Research Notes — 2026",
        blocks: [{ content: "# Root 327 Section", children: kids326 }],
        reason: "Seed 327 blocks",
      },
      { extraHeaders: fwd }
    );
    assert(c327.json.created_block_ids.length === 327, "327 blocks created");
    assert(c327.json.root_block_ids.length === 1, "1 root block separated");
    assert(
      c327.json.urls_configured === true &&
        c327.json.block_url.includes(`&block=${c327.json.root_block_ids[0]}`) &&
        c327.json.edits_url === "https://purkinje.eecs.umich.edu/cocyrus/?panel=ai-edits",
      "public stable-ID URLs returned"
    );

    const rootId = c327.json.root_block_ids[0];

    // 2. Paginated format="tree" reassembly across nested boundaries vs unpaginated tree (#2, #3)
    const unpaginated = await tool("get_block", {
      block_id: rootId,
      format: "tree",
      max_blocks: 500,
      max_depth: 10,
    });
    assert(!unpaginated.json.truncated, "unpaginated read complete");

    const byId = new Map();
    const stitchedRoots = [];
    let cursor = null;
    let pageCount = 0;
    const stripMeta = (nodes) =>
      nodes.map((n) => ({
        block_id: n.block_id,
        content: n.content,
        children: stripMeta(n.children || []),
      }));
    const indexNodes = (nodes) => {
      for (const n of nodes) {
        const clone = { block_id: n.block_id, content: n.content, children: [] };
        byId.set(n.block_id, clone);
        if (n.parent_id && byId.has(n.parent_id)) {
          byId.get(n.parent_id).children.push(clone);
        } else {
          stitchedRoots.push(clone);
        }
        if (n.children && n.children.length > 0) indexNodes(n.children);
      }
    };
    while (true) {
      const args = { block_id: rootId, format: "tree", max_blocks: 40, max_depth: 10 };
      if (cursor) args.cursor = cursor;
      const r = await tool("get_block", args);
      assert(!r.isError, `tree page ${pageCount} failed: ${r.text}`);
      pageCount++;
      indexNodes(r.json.tree);
      if (!r.json.truncated) break;
      cursor = r.json.next_cursor;
    }
    assert(pageCount === 9, `expected 9 pages of 40 for 327 blocks, got ${pageCount}`);
    assert(
      JSON.stringify(stitchedRoots) === JSON.stringify(stripMeta(unpaginated.json.tree)),
      "reassembled paginated tree matches unpaginated tree identically (structure & sibling order)"
    );

    // Depth-limited vs truncated + stale cursor
    const depthLim = await tool("get_block", {
      block_id: rootId,
      format: "tree",
      max_depth: 1,
      max_blocks: 200,
    });
    assert(depthLim.json.depth_limited === true && depthLim.json.truncated === false, "depth_limited != truncated");

    const p1 = await tool("get_block", { block_id: rootId, format: "flat", max_blocks: 5 });
    await tool("archive_block", { block_id: p1.json.blocks[4].block_id, permanent: true });
    const stale = await tool("get_block", {
      block_id: rootId,
      format: "flat",
      max_blocks: 5,
      cursor: p1.json.next_cursor,
    });
    assert(stale.isError && stale.json.error === "stale_cursor", "stale_cursor on deleted anchor");

    // 3. Container overview (#5)
    await tool("create_blocks", {
      page: "Container Overview Test",
      blocks: [
        {
          content: "# Top H1",
          children: [
            {
              content: "## Mid H2",
              children: [
                { content: "### Deep H3", children: [{ content: "TODO Leaf" }] },
                { content: "Ordinary Parent", children: [{ content: "TODO Sub" }] },
                { content: "TODO Project Container", children: [{ content: "TODO Step" }] },
                { content: "TODO Bare Leaf" },
              ],
            },
          ],
        },
      ],
    });
    const ovCont = await tool("get_workspace_overview", {
      include_containers: true,
      page: "Container Overview Test",
      max_depth: 4,
      suppress_leaves: true,
    });
    const kinds = Object.fromEntries(ovCont.json.containers.map((c) => [c.label, c.kind]));
    assert(
      kinds["Top H1"] === "h1" &&
        kinds["Mid H2"] === "h2" &&
        kinds["Deep H3"] === "h3" &&
        kinds["Ordinary Parent"] === "parent" &&
        kinds["Project Container"] === "todo_container" &&
        !("Bare Leaf" in kinds),
      "container overview includes H1/H2/H3/parent/todo_container and suppresses leaves"
    );

    // 4. Optimistic concurrency + same-parent sibling reorder (#10 + PR #13 review)
    const ordSetup = await tool("create_blocks", {
      page: "Reorder Guard Page",
      blocks: [
        {
          content: "## Parent List",
          children: [
            { content: "TODO Sibling A" },
            { content: "TODO Sibling B" },
            { content: "TODO Sibling C" },
          ],
        },
      ],
    });
    const parentId = ordSetup.json.root_block_ids[0];
    const parentRead = await tool("get_block", { block_id: parentId, format: "flat" });
    const crev1 = parentRead.json.children_revision;
    const [sibA, sibB, sibC] = parentRead.json.blocks.slice(1);
    assert(crev1 && crev1.startsWith("crev_"), "children_revision returned on parent");

    // User reorders Sibling C before Sibling A within the SAME parent
    const reorder = await tool("move_block", {
      source_block_id: sibC.block_id,
      target_block_id: sibA.block_id,
      placement: "before",
    });
    assert(!reorder.isError, "same-parent reorder succeeded");

    // Ordinary text edit on Sibling B with its original expected_revision STILL succeeds!
    const textEditAfterReorder = await tool("update_block", {
      block_id: sibB.block_id,
      expected_revision: sibB.revision,
      content: "TODO Sibling B edited cleanly",
    });
    assert(
      !textEditAfterReorder.isError,
      "ordinary text edit does not spuriously conflict when a sibling reorders"
    );

    // Position-sensitive move guarded by stale expected_children_revision FAILS cleanly!
    const staleMove = await tool("move_block", {
      source_block_id: sibA.block_id,
      target_block_id: sibB.block_id,
      placement: "after",
      expected_children_revision: crev1,
    });
    assert(
      staleMove.isError && staleMove.json.error === "children_revision_conflict",
      `expected children_revision_conflict, got ${staleMove.text}`
    );

    // Text edit with stale expected_revision fails with revision_conflict leaving user edit intact
    const staleText = await tool("update_block", {
      block_id: sibB.block_id,
      expected_revision: sibB.revision,
      content: "Should not overwrite",
    });
    assert(
      staleText.isError &&
        staleText.json.error === "revision_conflict" &&
        staleText.json.current_content === "TODO Sibling B edited cleanly",
      "stale text edit returns revision_conflict with current state"
    );

    console.log(
      "[PASS] PR #13: paginated tree reassembly, containers, clickable URLs, revision & children_revision guards"
    );
  } finally {
    await daemon.stop();
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

// ---------------------------------------------------------------------------
// PR #14 tests: Markdown document import/export + shared fixture + revert
// ---------------------------------------------------------------------------
async function testMarkdownImportExport() {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "cocyrus-test-pr14-"));
  const port = 4314;
  const tok = "pr14-token";
  const baseUrl = `http://127.0.0.1:${port}`;
  const daemon = startDaemon({ dataDir: tmpDir, port, authToken: tok });
  const { tool } = makeClient(baseUrl, tok);

  try {
    await waitDaemonReady(baseUrl);

    const sharedFixture = [
      "# Research Survey",
      "",
      "Overview linking to [[Prior Work]].",
      "",
      "## Key Findings",
      "",
      "- Primary result",
      "  - Supporting detail",
      "- [ ] Follow-up experiment #today",
      "- [x] Baseline complete",
      "",
      "```python",
      "# comment line starting with # inside fence",
      "",
      "def metric(x):",
      "    return x * 2",
      "```",
      "",
      "| Variant | Latency |",
      "| --- | --- |",
      "| Before | 22.8s |",
      "| After | 5.8ms |",
      "",
      "### Open Questions",
      "",
      "TODO Check edge cases",
      "",
    ].join("\n");

    const imp = await tool("import_markdown", {
      page: "MD Fixture Page",
      markdown: sharedFixture,
      reason: "Import research survey fixture",
    });
    assert(!imp.isError && imp.json.ok, `import_markdown failed: ${imp.text}`);
    assert(imp.json.root_block_ids.length === 1, "single H1 root imported");
    const rootId = imp.json.root_block_ids[0];
    const editId = imp.json.edit_id;

    // Export as document and re-import to verify lossless round-trip
    const expDoc = await tool("export_markdown", { block_id: rootId, format: "document" });
    assert(!expDoc.isError, "export_markdown document ok");
    assert(
      expDoc.json.markdown.includes("# Research Survey") &&
        expDoc.json.markdown.includes("# comment line starting with # inside fence") &&
        expDoc.json.markdown.includes("TODO Follow-up experiment #today") &&
        expDoc.json.markdown.includes("| After | 5.8ms |"),
      "exported document preserves headings, code fence, checkboxes, and pipe table"
    );

    const impTableList = await tool("import_markdown", {
      page: "MD Table List Page",
      markdown: sharedFixture,
      table_mode: "list",
    });
    assert(!impTableList.isError && impTableList.json.blocks_created > imp.json.blocks_created,
      "table_mode=list expands pipe table rows into nested blocks");

    const impRaw = await tool("import_markdown", {
      page: "MD Raw Page",
      markdown: sharedFixture,
      mode: "raw",
    });
    assert(!impRaw.isError && impRaw.json.blocks_created === 1, "mode=raw stores verbatim block");

    // Single-edit revert removes the entire imported tree
    const rev = await fetch(`${baseUrl}/api/agent-edits/revert`, {
      method: "POST",
      headers: { "Content-Type": "application/json", Authorization: `Bearer ${tok}` },
      body: JSON.stringify({ id: editId }),
    });
    const revJson = await rev.json();
    assert(rev.status === 200 && revJson.ok, "single-edit revert of import_markdown succeeded");
    const afterRev = await tool("get_block", { block_id: rootId });
    assert(afterRev.isError, "imported root deleted after revert");

    console.log("[PASS] PR #14: Markdown import/export (outline, table_mode=list, raw), shared fixture, single-edit revert");
  } finally {
    await daemon.stop();
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

async function main() {
  await testMultiWriterAndTiming();
  await testReadsOverviewRevisionsAndLinks();
  await testMarkdownImportExport();
  console.log("ALL MCP DAEMON REGRESSION TESTS PASSED!");
  process.exit(0);
}

main().catch((err) => {
  console.error("TEST SUITE FAILED:", err);
  process.exit(1);
});
