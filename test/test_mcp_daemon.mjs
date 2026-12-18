#!/usr/bin/env node
// Automated end-to-end daemon & MCP regression test suite.
// Run via: make test-daemon  (or: node test/test_mcp_daemon.mjs)

import { spawn } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { createRequire } from "node:module";
import { DatabaseSync } from "node:sqlite";
import { fileURLToPath } from "node:url";
import {
  htmlToCleanText,
  stripQuotedReply,
  buildRfc2822Message,
  pickReplyFromAlias,
  parsePubsubPushBody,
  isPrimaryInboxLabels,
} from "../sync/gmail_client.mjs";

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
      if (proc.exitCode !== null || proc.signalCode !== null) return;
      const exited = new Promise((resolve) => proc.once("exit", resolve));
      proc.kill("SIGTERM");
      await Promise.race([
        exited,
        new Promise((resolve) => setTimeout(resolve, 6000)),
      ]);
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
      structuredContent: out?.structuredContent ?? null,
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
  const { rpc, tool } = makeClient(baseUrl, tok);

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
  const { rpc, tool } = makeClient(baseUrl, tok);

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

// ---------------------------------------------------------------------------
// PR #15 tests: apply_edits + safe undo/rescue, two-phase idempotency, find_related
// ---------------------------------------------------------------------------
async function testAtomicEditsIdempotencyAndRelated() {
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "cocyrus-test-pr15-"));
  const port = 4315;
  const tok = "pr15-token";
  const baseUrl = `http://127.0.0.1:${port}`;
  let daemon = startDaemon({ dataDir: tmpDir, port, authToken: tok });
  const { rpc, tool } = makeClient(baseUrl, tok);

  async function postRevert(id, force = false) {
    const r = await fetch(`${baseUrl}/api/agent-edits/revert`, {
      method: "POST",
      headers: { "Content-Type": "application/json", Authorization: `Bearer ${tok}` },
      body: JSON.stringify(force ? { id, force: true } : { id }),
    });
    return { status: r.status, json: await r.json() };
  }

  try {
    await waitDaemonReady(baseUrl);

    // --- 1. apply_edits: dry_run, atomic cycle rollback, clean revert ---
    const seed = await tool("create_blocks", {
      page: "Triage Board",
      blocks: [
        { content: "TODO Task Alpha" },
        { content: "TODO Task Beta" },
        { content: "TODO Task Gamma" },
      ],
    });
    assert(!seed.isError, `seed create failed: ${seed.text}`);
    const [tAlpha, tBeta, tGamma] = seed.json.root_block_ids;
    const triagePageId = seed.json.page_id;

    const beforeDry = await tool("get_page", { page: triagePageId, format: "flat" });
    const dry = await tool("apply_edits", {
      dry_run: true,
      reason: "Dry run grouping",
      operations: [
        { op: "create_block", temp_id: "grp", page: triagePageId, content: "## Sprint Group" },
        { op: "move_block", source_block_id: tAlpha, target_block_id: "grp", placement: "inside" },
      ],
    });
    assert(!dry.isError && dry.json.dry_run === true && dry.json.ok, `dry_run failed: ${dry.text}`);
    const afterDry = await tool("get_page", { page: triagePageId, format: "flat" });
    assert(
      afterDry.json.blocks.length === beforeDry.json.blocks.length,
      `dry_run must not mutate workspace: before=${beforeDry.json.blocks.length} after=${afterDry.json.blocks.length}`
    );

    // Atomic rollback on cycle_detected at failed_index 1 (op 0 update must be rolled back)
    const nested = await tool("create_blocks", {
      page: "Cycle Test",
      blocks: [{ content: "Parent", children: [{ content: "Child" }] }],
    });
    const cycParent = nested.json.root_block_ids[0];
    const cycPage = await tool("get_block", { block_id: cycParent, format: "flat" });
    const cycChild = cycPage.json.blocks[1].block_id;
    const cycFail = await tool("apply_edits", {
      reason: "Should fail atomically on cycle",
      operations: [
        { op: "update_block", block_id: cycParent, content: "Mutated Before Failure" },
        { op: "move_block", source_block_id: cycParent, target_block_id: cycChild, placement: "inside" },
      ],
    });
    assert(
      cycFail.isError &&
        cycFail.json.error === "cycle_detected" &&
        cycFail.json.failed_index === 1,
      `expected cycle_detected at failed_index 1, got ${cycFail.text}`
    );
    const cycAfter = await tool("get_block", { block_id: cycParent });
    assert(
      cycAfter.json.content === "Parent",
      `atomic rollback must undo op 0 when op 1 fails: ${cycAfter.text}`
    );

    // Clean apply_edits + clean single-click revert restores exact order & content
    const grpEdit = await tool("apply_edits", {
      reason: "Group Alpha and Beta",
      operations: [
        { op: "create_block", temp_id: "grp", page: triagePageId, content: "## Sprint 1" },
        { op: "move_block", source_block_id: tAlpha, target_block_id: "grp", placement: "inside" },
        { op: "move_block", source_block_id: tBeta, target_block_id: "grp", placement: "inside" },
        { op: "update_block", block_id: tAlpha, content: "TODO Task Alpha #sprint1" },
      ],
    });
    assert(!grpEdit.isError && grpEdit.json.ok, `apply_edits failed: ${grpEdit.text}`);
    const grpId = grpEdit.json.id_map.grp;
    assert(grpId && grpEdit.json.edit_id, "id_map and edit_id returned");

    const cleanRev = await postRevert(grpEdit.json.edit_id, false);
    assert(cleanRev.status === 200 && cleanRev.json.ok, `clean revert failed: ${JSON.stringify(cleanRev)}`);
    const afterCleanRev = await tool("get_page", { page: triagePageId, format: "flat" });
    const alphaAfterClean = afterCleanRev.json.blocks.find((b) => b.block_id === tAlpha);
    assert(
      afterCleanRev.json.blocks.map((b) => b.block_id).join(",") ===
        beforeDry.json.blocks.map((b) => b.block_id).join(",") &&
        alphaAfterClean &&
        alphaAfterClean.content === "TODO Task Alpha",
      `clean revert restores original sibling order, content, and deletes container: ${afterCleanRev.text}`
    );

    // --- 2. Safe undo preserving later human edits & untracked human children (#9) ---
    const grpEdit2 = await tool("apply_edits", {
      reason: "Group Alpha and Beta (v2)",
      operations: [
        { op: "create_block", temp_id: "grp2", page: triagePageId, content: "## Sprint 2" },
        { op: "move_block", source_block_id: tAlpha, target_block_id: "grp2", placement: "inside" },
        { op: "move_block", source_block_id: tBeta, target_block_id: "grp2", placement: "inside" },
        { op: "update_block", block_id: tAlpha, content: "TODO Task Alpha #sprint2" },
      ],
    });
    assert(!grpEdit2.isError, `grpEdit2 failed: ${grpEdit2.text}`);
    const grp2Id = grpEdit2.json.id_map.grp2;

    // Simulate human adding 2 new tasks inside the agent-created container AND editing tAlpha
    const humanAdds = await tool("create_blocks", {
      parent_block_id: grp2Id,
      blocks: [{ content: "TODO Human Task 1" }, { content: "TODO Human Task 2" }],
    });
    assert(!humanAdds.isError, "human adds inside grp2 ok");
    const [humanTask1, humanTask2] = humanAdds.json.root_block_ids;
    const humanEdit = await tool("update_block", {
      block_id: tAlpha,
      content: "TODO Task Alpha (human refined wording)",
    });
    assert(!humanEdit.isError, "human edit ok");

    // Default safe revert (force=false) MUST refuse with HTTP 409 and preserve everything!
    const blockedRev = await postRevert(grpEdit2.json.edit_id, false);
    assert(
      blockedRev.status === 409 && blockedRev.json.error === "revert_conflict",
      `expected 409 revert_conflict, got ${JSON.stringify(blockedRev)}`
    );
    const conflictKinds = blockedRev.json.conflicts.map((c) => c.kind);
    assert(
      conflictKinds.includes("untracked_children") &&
        conflictKinds.includes("modified_after_edit"),
      `expected both untracked_children and modified_after_edit, got ${JSON.stringify(blockedRev.json.conflicts)}`
    );
    const untrackedConflict = blockedRev.json.conflicts.find(
      (c) => c.kind === "untracked_children"
    );
    assert(untrackedConflict.child_count === 2, "untracked_children reports 2 human tasks");

    // Verify zero mutations occurred on 409
    const checkIntactAlpha = await tool("get_block", { block_id: tAlpha });
    const checkIntactH1 = await tool("get_block", { block_id: humanTask1 });
    assert(
      checkIntactAlpha.json.content === "TODO Task Alpha (human refined wording)" &&
        !checkIntactH1.isError,
      "409 revert_conflict must leave human edits and human-added children untouched"
    );

    // Retry with force=true: removes grp2, restores moved tasks, AND RESCUES human tasks!
    const forcedRev = await postRevert(grpEdit2.json.edit_id, true);
    assert(forcedRev.status === 200 && forcedRev.json.ok, `forced revert failed: ${JSON.stringify(forcedRev)}`);
    assert(
      forcedRev.json.message.includes("rescued 2"),
      `expected rescued count in message, got ${forcedRev.json.message}`
    );
    const grp2Gone = await tool("get_block", { block_id: grp2Id });
    assert(grp2Gone.isError, "created container grp2 removed after forced revert");
    const h1Alive = await tool("get_block", { block_id: humanTask1 });
    const h2Alive = await tool("get_block", { block_id: humanTask2 });
    assert(
      !h1Alive.isError && !h2Alive.isError,
      "human-added children MUST be rescued to parent, never deleted on forced revert!"
    );

    // Standalone update_block followed by human edit also returns 409 revert_conflict
    const singleUpd = await tool("update_block", {
      block_id: tGamma,
      content: "TODO Task Gamma (agent edit)",
    });
    await tool("update_block", {
      block_id: tGamma,
      content: "TODO Task Gamma (human override)",
    });
    const singleBlocked = await postRevert(singleUpd.json.edit_id, false);
    assert(
      singleBlocked.status === 409 &&
        singleBlocked.json.error === "revert_conflict" &&
        singleBlocked.json.conflicts.some((c) => c.kind === "modified_after_edit"),
      `expected 409 modified_after_edit on update_block revert, got ${JSON.stringify(singleBlocked)}`
    );
    const gammaCheck = await tool("get_block", { block_id: tGamma });
    assert(
      gammaCheck.json.content === "TODO Task Gamma (human override)",
      "human override on tGamma preserved"
    );

    // --- 3. Idempotency keys, concurrent coalescing, restart replay, & crash window (#7) ---
    const idemPayload = {
      page: "Idempotency Lab",
      blocks: [{ content: "Idempotent item one" }],
      idempotency_key: "key-alpha-1",
    };
    const firstWrite = await tool("create_blocks", idemPayload);
    assert(!firstWrite.isError && !firstWrite.json.idempotent_replay, "initial write ok");
    const replayWrite = await tool("create_blocks", idemPayload);
    assert(
      !replayWrite.isError &&
        replayWrite.json.idempotent_replay === true &&
        replayWrite.json.root_block_ids[0] === firstWrite.json.root_block_ids[0] &&
        replayWrite.json.edit_id === firstWrite.json.edit_id,
      `replay should return exact original receipt: ${replayWrite.text}`
    );

    // Payload mismatch with same key -> idempotency_conflict
    const mismatch = await tool("create_blocks", {
      page: "Idempotency Lab",
      blocks: [{ content: "DIFFERENT content" }],
      idempotency_key: "key-alpha-1",
    });
    assert(
      mismatch.isError && mismatch.json.error === "idempotency_conflict",
      `expected idempotency_conflict, got ${mismatch.text}`
    );

    // Concurrent in-flight coalescing
    const concPayload = {
      page: "Idempotency Lab",
      blocks: [{ content: "Concurrent item" }],
      idempotency_key: "key-concurrent-1",
    };
    const [c1, c2] = await Promise.all([
      tool("create_blocks", concPayload),
      tool("create_blocks", concPayload),
    ]);
    assert(
      !c1.isError &&
        !c2.isError &&
        c1.json.root_block_ids[0] === c2.json.root_block_ids[0],
      "concurrent calls with same idempotency_key must coalesce to a single block"
    );

    // Check 0600 permissions on mcp-idempotency.json
    const idemPath = path.join(tmpDir, "mcp-idempotency.json");
    const st = fs.statSync(idemPath);
    assert((st.mode & 0o777) === 0o600, `expected 0600 on mcp-idempotency.json, got ${(st.mode & 0o777).toString(8)}`);

    // --- 4. Setup find_related & deterministic semantic fixtures BEFORE restart ---
    const notesPage = await tool("create_blocks", {
      page: "Notes",
      blocks: [{ content: "Cat resting on a woven rug" }],
    });
    const seedBlockId = notesPage.json.root_block_ids[0];

    const refsPage = await tool("create_blocks", {
      page: "References Hub",
      blocks: [
        { content: "Explicit page link to [[Notes]]" },
        { content: `Explicit block ref ((${seedBlockId}))` },
        { content: "Unlinked mention: see Notes here" },
        { content: "False substring: check Footnotes appendix" },
        { content: "Archived mention of [[Notes]]" },
        { content: "Feline sleeping atop a textile mat" },
        { content: "Quarterly tax filing deadline" },
      ],
    });
    assert(!refsPage.isError, "refsPage create ok");
    const [
      blPageLinkId,
      blBlockRefId,
      unlinkedHitId,
      falseSubstrId,
      archivedBlId,
      paraphraseId,
      unrelatedId,
    ] = refsPage.json.root_block_ids;

    await tool("archive_block", { block_id: archivedBlId, archived: true });

    // Run search(group_by_page=true) & find_related BEFORE seeding vectors (verifies BM25 fallback & populates search.db)
    const groupedSearch = await tool("search", {
      query: "Notes",
      group_by_page: true,
      include_parent: true,
    });
    assert(
      !groupedSearch.isError &&
        Array.isArray(groupedSearch.json.grouped_by_page) &&
        groupedSearch.json.grouped_by_page.length >= 1,
      `search group_by_page failed: ${groupedSearch.text}`
    );

    const relFallback = await tool("find_related", {
      block_id: seedBlockId,
      include_semantic: true,
      include_unlinked_mentions: true,
      group_by_page: true,
    });
    assert(!relFallback.isError, `find_related failed: ${relFallback.text}`);
    assert(
      relFallback.json.semantic_mode_used === "keyword-fallback" &&
        typeof relFallback.json.semantic_fallback_reason === "string" &&
        relFallback.json.semantic_fallback_reason.length > 0,
      `expected keyword-fallback with reason before vector seed, got ${relFallback.text}`
    );

    // Check explicit_backlinks link_kind ("page_link" and "block_ref"), archived filter, and word-boundary unlinked_mentions
    const blById = new Map(relFallback.json.explicit_backlinks.map((h) => [h.block_id, h]));
    assert(
      blById.get(blPageLinkId)?.link_kind === "page_link" &&
        blById.get(blBlockRefId)?.link_kind === "block_ref" &&
        !blById.has(archivedBlId),
      `explicit_backlinks link_kind / archived filter mismatch: ${JSON.stringify(relFallback.json.explicit_backlinks)}`
    );
    const unlinkedIds = relFallback.json.unlinked_mentions.map((h) => h.block_id);
    assert(
      unlinkedIds.includes(unlinkedHitId) && !unlinkedIds.includes(falseSubstrId),
      `word-boundary unlinked_mentions failed (Notes should match 'see Notes here' and NOT 'Footnotes'): ${JSON.stringify(unlinkedIds)}`
    );
    assert(
      Array.isArray(relFallback.json.grouped_by_page) &&
        relFallback.json.grouped_by_page.length >= 1,
      "find_related returns grouped_by_page"
    );

    // Write a brand-new page immediately before SIGTERM (0ms delay) to verify
    // graceful shutdown flushes Automerge repo storage before exiting!
    const preStopWrite = await tool("create_blocks", {
      page: "Immediate Shutdown Durability",
      blocks: [{ content: "Must survive immediate SIGTERM without debounce loss" }],
    });
    assert(!preStopWrite.isError, `pre-stop create failed: ${preStopWrite.text}`);

    // Stop daemon to test:
    // (a) zero-delay graceful shutdown Automerge durability
    // (b) orderly restart idempotency replay
    // (c) crash-window "pending" -> idempotency_in_doubt
    // (d) deterministic Float32 semantic vector retrieval via search.db!
    await daemon.stop();
    const d1Logs = daemon.getLogs();

    // (b) Inject a simulated mid-crash "pending" record cloned from key-alpha-1 for fresh key "key-crashed"
    const idemStore = JSON.parse(fs.readFileSync(idemPath, "utf8"));
    const alphaRec = idemStore.records.find((r) => r.scopeKey.endsWith("\u0000key-alpha-1"));
    assert(alphaRec && alphaRec.status === "completed", "completed alpha record persisted");
    idemStore.records.unshift({
      ...alphaRec,
      scopeKey: alphaRec.scopeKey.replace(/\u0000key-alpha-1$/, "\u0000key-crashed"),
      status: "pending",
      receipt: null,
    });
    fs.writeFileSync(idemPath, JSON.stringify(idemStore, null, 2), { mode: 0o600 });

    // (c) Seed deterministic unit embeddings into search.db block_vecs
    const db = new DatabaseSync(path.join(tmpDir, "search.db"));
    const getHash = db.prepare("SELECT content_hash FROM block_meta WHERE block_id = ?");
    const upsertVec = db.prepare(
      "INSERT OR REPLACE INTO block_vecs (block_id, model, content_hash, dims, vec) VALUES (?, ?, ?, ?, ?)"
    );
    const modelName = "Xenova/bge-small-en-v1.5";
    const seedVec = (bid, arr) => {
      const row = getHash.get(bid);
      assert(row && row.content_hash, `block_meta missing for ${bid}`);
      const f32 = new Float32Array(arr);
      upsertVec.run(bid, modelName, row.content_hash, f32.length, Buffer.from(f32.buffer));
    };
    seedVec(seedBlockId, [1.0, 0.0, 0.0, 0.0]);
    seedVec(paraphraseId, [0.98, 0.199, 0.0, 0.0]); // dot = 0.98, zero lexical overlap!
    seedVec(unrelatedId, [0.0, 0.0, 1.0, 0.0]); // dot = 0.0
    db.close();

    // Restart daemon on same tmpDir
    daemon = startDaemon({ dataDir: tmpDir, port, authToken: tok });
    await waitDaemonReady(baseUrl);

    // Verify immediate pre-SIGTERM write survived graceful restart
    const durabilityPage = await tool("get_page", {
      page: "Immediate Shutdown Durability",
      format: "flat",
    });
    assert(
      !durabilityPage.isError &&
        durabilityPage.json.blocks.some((b) =>
          b.content.includes("Must survive immediate SIGTERM")
        ),
      `pre-SIGTERM write was lost on restart: ${durabilityPage.text}\n--- DAEMON 1 LOGS ---\n${d1Logs}\n--- DAEMON 2 LOGS ---\n${daemon.getLogs()}`
    );

    // Verify orderly restart replay for key-alpha-1
    const afterRestartReplay = await tool("create_blocks", idemPayload);
    assert(
      !afterRestartReplay.isError &&
        afterRestartReplay.json.idempotent_replay === true &&
        afterRestartReplay.json.root_block_ids[0] === firstWrite.json.root_block_ids[0],
      `restart replay failed: ${afterRestartReplay.text}`
    );

    // Verify simulated crash-window "pending" record returns idempotency_in_doubt without duplicating!
    const idemLabBefore = await tool("get_page", { page: "Idempotency Lab", format: "flat" });
    const inDoubt = await tool("create_blocks", {
      ...idemPayload,
      idempotency_key: "key-crashed",
    });
    assert(
      inDoubt.isError && inDoubt.json.error === "idempotency_in_doubt",
      `expected idempotency_in_doubt on stale pending record, got ${inDoubt.text}`
    );
    const idemLabAfter = await tool("get_page", { page: "Idempotency Lab", format: "flat" });
    assert(
      idemLabAfter.json.blocks.length === idemLabBefore.json.blocks.length,
      "idempotency_in_doubt must not create duplicate blocks"
    );

    // Verify deterministic semantic retrieval ranks zero-lexical-overlap paraphrase via cosine similarity!
    const relSemantic = await tool("find_related", {
      block_id: seedBlockId,
      include_semantic: true,
      limit: 10,
    });
    assert(!relSemantic.isError, `semantic find_related failed: ${relSemantic.text}`);
    assert(
      relSemantic.json.semantic_mode_used === "semantic" &&
        relSemantic.json.semantic_fallback_reason === null,
      `expected semantic_mode_used=semantic with null fallbackReason, got ${relSemantic.text}`
    );
    const semHits = relSemantic.json.semantic_matches;
    assert(
      semHits.length === 1 &&
        semHits[0].block_id === paraphraseId &&
        semHits[0].match_type === "semantic" &&
        semHits[0].score >= 0.95,
      `expected zero-lexical-overlap paraphrase ranked with score >= 0.95, got ${JSON.stringify(semHits)}`
    );

    console.log(
      "[PASS] PR #15: apply_edits + safe conflict/rescue undo, two-phase crash-safe idempotency, find_related + deterministic semantic retrieval"
    );
  } finally {
    await daemon.stop();
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

// ---------------------------------------------------------------------------
// Gmail integration tests: HTML/quote/MIME helpers, mail API routes, MCP draft
// ---------------------------------------------------------------------------
async function testGmailIntegration() {
  // 1. Pure JS Gmail helper assertions
  const cleanHtml = htmlToCleanText(
    '<html><head><style>.x{color:red}</style></head><body><p>Hello <b>Cyrus</b>, see <a href="https://example.com/paper">the draft</a>.</p><div class="gmail_quote">Old quoted history</div></body></html>'
  );
  assert(
    cleanHtml.includes("Hello Cyrus") &&
      cleanHtml.includes("[the draft](https://example.com/paper)") &&
      !cleanHtml.includes("color:red") &&
      !cleanHtml.includes("Old quoted history"),
    `htmlToCleanText unexpected output: ${cleanHtml}`
  );

  const stripped = stripQuotedReply(
    "This coming Wednesday, let's continue our discussion on a few faculty\ncandidates, with the goal of having a few Zoom invites out soon. I've\nassigned an initial batch of candidates to various folks.\n\nAll the best,\n- Ang\n\nOn Sun, Dec 13, 2026 at 2:00 PM Alice <alice@umich.edu> wrote:\n> Can we meet Thursday?\n> Thanks!"
  );
  assert(
    stripped ===
      "This coming Wednesday, let's continue our discussion on a few faculty candidates, with the goal of having a few Zoom invites out soon. I've assigned an initial batch of candidates to various folks.\n\nAll the best,\n- Ang",
    `stripQuotedReply + unwrap failed: ${JSON.stringify(stripped)}`
  );

  const rfc = buildRfc2822Message({
    from: '"Cyrus Omar" <comar@umich.edu>',
    to: "alice@umich.edu",
    cc: "bob@umich.edu",
    subject: "Re: Café & Paper",
    body: "See you soon!",
    inReplyTo: "<orig@umich.edu>",
    references: "<orig@umich.edu>",
  });
  assert(
    rfc.includes('From: "Cyrus Omar" <comar@umich.edu>') &&
      rfc.includes("Subject: =?UTF-8?B?") &&
      rfc.includes("In-Reply-To: <orig@umich.edu>") &&
      rfc.includes('Content-Type: text/plain; charset="UTF-8"'),
    `buildRfc2822Message missing expected headers: ${rfc}`
  );

  // Smart Reply From alias matching (subdomain list vs personal gmail)
  const testSendAs = [
    { email: "cyology@gmail.com", isPrimary: true, isDefault: false },
    { email: "comar@umich.edu", isPrimary: false, isDefault: true },
    { email: "cyrus.omar@gmail.com", isPrimary: false, isDefault: false },
  ];
  assert(
    pickReplyFromAlias({
      sendAs: testSendAs,
      primaryEmail: "cyology@gmail.com",
      from: "Ang Chen <angchen@umich.edu>",
      to: "systems-faculty@eecs.umich.edu",
      deliveredTo: "cyology@gmail.com",
    }) === "comar@umich.edu",
    "eecs.umich.edu list forwarded to gmail should pick comar@umich.edu"
  );
  assert(
    pickReplyFromAlias({
      sendAs: testSendAs,
      primaryEmail: "cyology@gmail.com",
      from: "Friend <friend@gmail.com>",
      to: "cyology@gmail.com",
      deliveredTo: "cyology@gmail.com",
    }) === "cyology@gmail.com",
    "personal email to cyology@gmail.com should reply from cyology@gmail.com"
  );
  assert(
    pickReplyFromAlias({
      sendAs: testSendAs,
      primaryEmail: "cyology@gmail.com",
      from: "Recruiter <recruiter@company.com>",
      to: "cyrus.omar@gmail.com",
      deliveredTo: "cyology@gmail.com",
    }) === "cyrus.omar@gmail.com",
    "email addressed to secondary gmail alias should reply from that alias"
  );
  assert(
    pickReplyFromAlias({
      sendAs: testSendAs,
      primaryEmail: "cyology@gmail.com",
      from: "Colleague <bob@umich.edu>",
      to: "cyology@gmail.com",
      deliveredTo: "cyology@gmail.com",
    }) === "cyology@gmail.com",
    "email explicitly addressed to cyology@gmail.com should keep cyology@gmail.com even if sender is @umich.edu"
  );
  assert(
    pickReplyFromAlias({
      sendAs: testSendAs,
      primaryEmail: "cyology@gmail.com",
      from: "Dean <dean@umich.edu>",
      to: "undisclosed-recipients:;",
      deliveredTo: "cyology@gmail.com",
    }) === "comar@umich.edu",
    "Bcc email from @umich.edu forwarded to gmail should pick comar@umich.edu"
  );

  const samplePush = parsePubsubPushBody(
    JSON.stringify({
      message: {
        data: Buffer.from(
          JSON.stringify({ emailAddress: "cyology@gmail.com", historyId: 987654 })
        ).toString("base64"),
        messageId: "msg-123",
      },
    })
  );
  assert(
    samplePush.emailAddress === "cyology@gmail.com" && samplePush.historyId === "987654",
    `unexpected parsePubsubPushBody: ${JSON.stringify(samplePush)}`
  );

  // Primary Inbox label classification (includes STARRED in Primary, excludes unstarred Updates/Promotions)
  assert(
    isPrimaryInboxLabels(["UNREAD", "CATEGORY_PERSONAL", "INBOX"]) === true,
    "CATEGORY_PERSONAL + INBOX should be Primary"
  );
  assert(
    isPrimaryInboxLabels(["UNREAD", "IMPORTANT", "STARRED", "CATEGORY_UPDATES", "INBOX"]) === true,
    "STARRED + CATEGORY_UPDATES + INBOX should be Primary (Gmail includes starred in Primary)"
  );
  assert(
    isPrimaryInboxLabels(["UNREAD", "CATEGORY_UPDATES", "INBOX"]) === false,
    "unstarred CATEGORY_UPDATES + INBOX should not be Primary"
  );
  assert(
    isPrimaryInboxLabels(["UNREAD", "INBOX"]) === true,
    "uncategorized INBOX message should be Primary"
  );
  assert(
    isPrimaryInboxLabels(["STARRED", "CATEGORY_PERSONAL"]) === false,
    "archived message without INBOX should not be Primary"
  );

  // 2. Live daemon mail routes + MCP create_email_draft
  const tmpDir = fs.mkdtempSync(path.join(os.tmpdir(), "cocyrus-test-gmail-"));
  const port = 4316;
  const tok = "gmail-token";
  const baseUrl = `http://127.0.0.1:${port}`;
  const daemon = startDaemon({ dataDir: tmpDir, port, authToken: tok });
  const { rpc, tool } = makeClient(baseUrl, tok);
  const authHdrs = {
    "Content-Type": "application/json",
    Authorization: `Bearer ${tok}`,
  };

  try {
    await waitDaemonReady(baseUrl);

    const st0 = await (await fetch(`${baseUrl}/api/mail/status`, { headers: authHdrs })).json();
    assert(st0.configured === false && st0.connected === false, `unexpected initial mail status: ${JSON.stringify(st0)}`);
    assert(st0.redirectUri.endsWith("/api/mail/oauth/callback"), `unexpected redirectUri: ${st0.redirectUri}`);
    assert(
      typeof st0.pushWebhookUrl === "string" &&
        st0.pushWebhookUrl.includes("/api/mail/push?token="),
      `missing pushWebhookUrl: ${JSON.stringify(st0)}`
    );

    // Push webhook rejects invalid token and accepts valid token (without session auth)
    const badPushResp = await fetch(`${baseUrl}/api/mail/push?token=wrong`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: "{}",
    });
    assert(badPushResp.status === 403, `expected 403 on bad push token, got ${badPushResp.status}`);

    const goodPushResp = await fetch(st0.pushWebhookUrl, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({
        message: {
          data: Buffer.from(
            JSON.stringify({ emailAddress: "cyology@gmail.com", historyId: "424242" })
          ).toString("base64"),
          messageId: "m-1",
        },
      }),
    });
    assert(goodPushResp.status === 200, `expected 200 on valid push token, got ${goodPushResp.status}`);

    // Push config rejects invalid topic syntax and accepts valid topic format
    const badTopicResp = await fetch(`${baseUrl}/api/mail/push/config`, {
      method: "POST",
      headers: authHdrs,
      body: JSON.stringify({ pubsubTopic: "not-a-valid-topic" }),
    });
    assert(badTopicResp.status === 400, `expected 400 on invalid topic, got ${badTopicResp.status}`);

    const goodTopicResp = await fetch(`${baseUrl}/api/mail/push/config`, {
      method: "POST",
      headers: authHdrs,
      body: JSON.stringify({ pubsubTopic: "projects/my-proj/topics/cocyrus-gmail-push" }),
    });
    assert(goodTopicResp.status === 200, `expected 200 saving valid topic, got ${goodTopicResp.status}`);
    const goodTopicJson = await goodTopicResp.json();
    assert(
      goodTopicJson.pubsubTopic === "projects/my-proj/topics/cocyrus-gmail-push",
      `topic not saved: ${JSON.stringify(goodTopicJson)}`
    );

    const cfgRes = await (
      await fetch(`${baseUrl}/api/mail/config`, {
        method: "POST",
        headers: authHdrs,
        body: JSON.stringify({
          clientId: "1234567890-test.apps.googleusercontent.com",
          clientSecret: "GOCSPX-test-secret",
        }),
      })
    ).json();
    assert(cfgRes.configured === true && !cfgRes.connected, "mail config saved");
    const oauthPath = path.join(tmpDir, "gmail-oauth.json");
    assert((fs.statSync(oauthPath).mode & 0o777) === 0o600, "gmail-oauth.json must be 0600");

    const oauthStart = await (
      await fetch(`${baseUrl}/api/mail/oauth/start`, {
        method: "POST",
        headers: authHdrs,
        body: "{}",
      })
    ).json();
    assert(
      oauthStart.ok &&
        oauthStart.authUrl.includes("accounts.google.com/o/oauth2/v2/auth") &&
        oauthStart.authUrl.includes("gmail.modify") &&
        oauthStart.authUrl.includes("gmail.settings.basic") &&
        oauthStart.authUrl.includes("access_type=offline"),
      `unexpected oauthStart: ${JSON.stringify(oauthStart)}`
    );

    // MCP create_email_draft creates a human-gated draft block on Inbox & exposes mail metadata on get_page
    const draft = await tool("create_email_draft", {
      to: "alice@umich.edu",
      cc: "bob@umich.edu",
      from: "comar@umich.edu",
      subject: "Follow-up on POPL submission",
      body: "Hi Alice,\n\nThanks for sending the draft!",
      reason: "Draft follow-up reply for user review",
    });
    assert(!draft.isError && draft.json.ok, `create_email_draft failed: ${draft.text}`);
    assert(
      draft.json.page_id === "p:inbox" &&
        draft.json.mail &&
        draft.json.mail.kind === "draft" &&
        draft.json.mail.to_addrs === "alice@umich.edu",
      `unexpected draft receipt: ${draft.text}`
    );

    const inboxRead = await tool("get_page", { page: "Inbox", format: "flat" });
    assert(!inboxRead.isError, `get_page Inbox failed: ${inboxRead.text}`);
    const draftBlk = inboxRead.json.blocks.find((b) => b.block_id === draft.json.block_id);
    assert(
      draftBlk && draftBlk.mail && draftBlk.mail.subject === "Follow-up on POPL submission",
      `Inbox flat read should include mail metadata: ${inboxRead.text}`
    );

    // Revert removes the AI-created draft cleanly
    const rev = await fetch(`${baseUrl}/api/agent-edits/revert`, {
      method: "POST",
      headers: authHdrs,
      body: JSON.stringify({ id: draft.json.edit_id }),
    });
    assert(rev.status === 200, "revert of create_email_draft succeeded");

    // 3. MCP App email draft resource, visibility metadata, UI token gating, Save/Send/Discard
    const initModern = await rpc("initialize", { protocolVersion: "2025-06-18" });
    assert(
      initModern.body.result?.protocolVersion === "2025-06-18",
      `expected 2025-06-18 protocol negotiation: ${JSON.stringify(initModern.body)}`
    );

    const toolsResp = await rpc("tools/list", {});
    const toolsList = toolsResp.body.result?.tools || [];
    const createToolDef = toolsList.find((t) => t.name === "create_email_draft");
    assert(
      createToolDef?._meta?.ui?.resourceUri === "ui://cocyrus/email-draft.html",
      `create_email_draft missing _meta.ui.resourceUri: ${JSON.stringify(createToolDef?._meta)}`
    );
    for (const appToolName of [
      "app_get_email_draft",
      "app_save_email_draft",
      "app_send_email_draft",
      "app_discard_email_draft",
    ]) {
      const def = toolsList.find((t) => t.name === appToolName);
      assert(
        Array.isArray(def?._meta?.ui?.visibility) &&
          def._meta.ui.visibility.length === 1 &&
          def._meta.ui.visibility[0] === "app",
        `${appToolName} must declare _meta.ui.visibility=["app"]: ${JSON.stringify(def?._meta)}`
      );
    }

    const resListResp = await rpc("resources/list", {});
    const resList = resListResp.body.result?.resources || [];
    const uiResMeta = resList.find((r) => r.uri === "ui://cocyrus/email-draft.html");
    assert(
      uiResMeta &&
        uiResMeta.mimeType === "text/html;profile=mcp-app" &&
        uiResMeta._meta?.["com.google.antigravity/ui"]?.scrollable === false,
      `resources/list missing email draft MCP App resource: ${JSON.stringify(uiResMeta)}`
    );

    const uiResRead = await rpc("resources/read", {
      uri: "ui://cocyrus/email-draft.html",
    });
    const uiContent = uiResRead.body.result?.contents?.[0];
    assert(
      uiContent &&
        uiContent.mimeType === "text/html;profile=mcp-app" &&
        typeof uiContent.text === "string" &&
        uiContent.text.includes("<!doctype html>") &&
        uiContent.text.includes("app_save_email_draft") &&
        uiContent.text.includes("app_send_email_draft"),
      `resources/read email draft HTML invalid: len=${uiContent?.text?.length}`
    );

    // Create a second draft and exercise structuredContent + app-only tools
    const draft2 = await tool("create_email_draft", {
      to: "carol@umich.edu",
      subject: "Quick check-in",
      body: "Hi Carol,\n\nAre we still on for Thursday?\n\nCheers,\nCyrus",
    });
    assert(!draft2.isError && draft2.json.ok, `draft2 failed: ${draft2.text}`);
    assert(
      !("ui_token" in draft2.json),
      "content text JSON must NOT leak ui_token to non-UI model clients"
    );
    const sc = draft2.structuredContent;
    assert(
      sc &&
        sc.status === "draft" &&
        sc.body.includes("Thursday") &&
        typeof sc.ui_token === "string" &&
        sc.ui_token.length === 64,
      `structuredContent missing expected draft fields/ui_token: ${JSON.stringify(sc)}`
    );

    // Live read via app_get_email_draft
    const live1 = await tool("app_get_email_draft", { block_id: sc.block_id });
    assert(
      !live1.isError &&
        live1.structuredContent?.status === "draft" &&
        live1.structuredContent?.body.includes("Thursday"),
      `app_get_email_draft failed: ${live1.text}`
    );

    // Reject bad ui_token on save/send/discard
    const badSave = await tool("app_save_email_draft", {
      block_id: sc.block_id,
      ui_token: "deadbeef",
      body: "tampered",
    });
    assert(badSave.isError, "app_save_email_draft must reject invalid ui_token");
    const badSend = await tool("app_send_email_draft", {
      block_id: sc.block_id,
      ui_token: "deadbeef",
    });
    assert(badSend.isError, "app_send_email_draft must reject invalid ui_token");
    const badDiscard = await tool("app_discard_email_draft", {
      block_id: sc.block_id,
      ui_token: "deadbeef",
    });
    assert(badDiscard.isError, "app_discard_email_draft must reject invalid ui_token");

    // Valid save updates live draft block (body + headers)
    const saved = await tool("app_save_email_draft", {
      block_id: sc.block_id,
      ui_token: sc.ui_token,
      to: "carol@umich.edu, dave@umich.edu",
      cc: "erin@umich.edu",
      subject: "Quick check-in (updated)",
      body: "Hi Carol and Dave,\n\nLet's meet Friday instead.\n\nCheers,\nCyrus",
    });
    assert(
      !saved.isError && saved.structuredContent?.ok === true,
      `app_save_email_draft failed: ${saved.text}`
    );

    const live2 = await tool("app_get_email_draft", { block_id: sc.block_id });
    assert(
      !live2.isError &&
        live2.structuredContent?.mail?.to_addrs === "carol@umich.edu, dave@umich.edu" &&
        live2.structuredContent?.mail?.cc_addrs === "erin@umich.edu" &&
        live2.structuredContent?.mail?.subject === "Quick check-in (updated)" &&
        live2.structuredContent?.body.includes("Friday instead"),
      `app_get_email_draft did not reflect saved edits: ${live2.text}`
    );

    // Valid send when Gmail is disconnected fails cleanly and preserves the draft
    const sendDisconnected = await tool("app_send_email_draft", {
      block_id: sc.block_id,
      ui_token: sc.ui_token,
    });
    assert(
      sendDisconnected.isError && sendDisconnected.text.includes("Gmail is not connected"),
      `expected Gmail not connected error: ${sendDisconnected.text}`
    );
    const stillThere = await tool("app_get_email_draft", { block_id: sc.block_id });
    assert(
      !stillThere.isError && stillThere.structuredContent?.status === "draft",
      "failed send must preserve the draft block"
    );

    // Valid discard removes the draft cleanly
    const disc = await tool("app_discard_email_draft", {
      block_id: sc.block_id,
      ui_token: sc.ui_token,
    });
    assert(
      !disc.isError && disc.structuredContent?.status === "discarded",
      `app_discard_email_draft failed: ${disc.text}`
    );
    const afterDisc = await tool("app_get_email_draft", { block_id: sc.block_id });
    assert(
      !afterDisc.isError && afterDisc.structuredContent?.status === "missing",
      `expected status=missing after discard: ${afterDisc.text}`
    );

    console.log(
      "[PASS] Gmail integration + MCP App email draft composer (resource, visibility, ui_token, save/send/discard)"
    );

    // 4. MCP App outline edit proposal (insert with before/after context, edit with child reconciliation, revert, discard)
    const propToolDef = toolsList.find((t) => t.name === "propose_outline_edit");
    assert(
      propToolDef?._meta?.ui?.resourceUri === "ui://cocyrus/outline-proposal.html",
      `propose_outline_edit missing _meta.ui.resourceUri: ${JSON.stringify(propToolDef?._meta)}`
    );
    for (const appToolName of [
      "app_get_outline_proposal",
      "app_apply_outline_proposal",
      "app_revert_outline_proposal",
      "app_discard_outline_proposal",
    ]) {
      const def = toolsList.find((t) => t.name === appToolName);
      assert(
        Array.isArray(def?._meta?.ui?.visibility) &&
          def._meta.ui.visibility.length === 1 &&
          def._meta.ui.visibility[0] === "app",
        `${appToolName} must declare _meta.ui.visibility=["app"]`
      );
    }

    const outlineResRead = await rpc("resources/read", {
      uri: "ui://cocyrus/outline-proposal.html",
    });
    const outlineHtml = outlineResRead.body.result?.contents?.[0];
    assert(
      outlineHtml &&
        outlineHtml.mimeType === "text/html;profile=mcp-app" &&
        typeof outlineHtml.text === "string" &&
        outlineHtml.text.includes("CocyrusOutlineApp") &&
        outlineHtml.text.includes("app_apply_outline_proposal"),
      `outline proposal resource HTML invalid: len=${outlineHtml?.text?.length}`
    );

    // Seed a parent heading with 2 sibling todos
    const seed = await tool("create_blocks", {
      page: "Outline Proposal Test",
      blocks: [
        {
          content: "## Sprint Tasks",
          children: [
            { content: "TODO First task" },
            { content: "TODO Second task", children: [{ content: "Existing subnote" }] },
          ],
        },
      ],
    });
    assert(!seed.isError, `seed failed: ${seed.text}`);
    const pageFlat0 = await tool("get_page", {
      page: "Outline Proposal Test",
      format: "flat",
    });
    const headingBlk = pageFlat0.json.blocks.find((b) => b.content === "## Sprint Tasks");
    const firstBlk = pageFlat0.json.blocks.find((b) => b.content === "TODO First task");
    const secondBlk = pageFlat0.json.blocks.find((b) => b.content === "TODO Second task");
    const subnoteBlk = pageFlat0.json.blocks.find((b) => b.content === "Existing subnote");
    assert(headingBlk && firstBlk && secondBlk && subnoteBlk, "seeded blocks found");

    // 4a. Insert proposal positioned AFTER firstBlk (between first and second)
    const propIns = await tool("propose_outline_edit", {
      after_block_id: firstBlk.block_id,
      blocks: [
        {
          content: "TODO Middle task #today",
          children: [{ content: "Proposed detail" }],
        },
      ],
      reason: "Insert new task between first and second",
    });
    assert(!propIns.isError && propIns.json.ok, `propose_outline_edit insert failed: ${propIns.text}`);
    assert(!("ui_token" in propIns.json), "propose_outline_edit content must NOT leak ui_token");
    const insSc = propIns.structuredContent;
    assert(
      insSc &&
        insSc.mode === "insert" &&
        insSc.parent_block_id === headingBlk.block_id &&
        insSc.siblings_before.length === 1 &&
        insSc.siblings_before[0].block_id === firstBlk.block_id &&
        insSc.siblings_after.length === 1 &&
        insSc.siblings_after[0].block_id === secondBlk.block_id &&
        typeof insSc.ui_token === "string" &&
        insSc.ui_token.length === 64,
      `unexpected insert structuredContent: ${JSON.stringify(insSc)}`
    );

    // Verify Doc was NOT mutated before Apply
    const pageFlatBeforeApply = await tool("get_page", {
      page: "Outline Proposal Test",
      format: "flat",
    });
    assert(
      !pageFlatBeforeApply.json.blocks.some((b) => b.content.includes("Middle task")),
      "propose_outline_edit must NOT mutate document before Apply"
    );

    // Reject bad ui_token
    const badApply = await tool("app_apply_outline_proposal", {
      proposal_id: insSc.proposal_id,
      ui_token: "badtoken",
      mode: "insert",
      page_id: insSc.page_id,
      parent_block_id: headingBlk.block_id,
      after_block_id: firstBlk.block_id,
      blocks: [{ content: "TODO Tampered" }],
    });
    assert(badApply.isError, "app_apply_outline_proposal must reject bad ui_token");

    // Apply user-edited version (inserted BEFORE firstBlk after user nudged up)
    const appliedIns = await tool("app_apply_outline_proposal", {
      proposal_id: insSc.proposal_id,
      ui_token: insSc.ui_token,
      mode: "insert",
      page_id: insSc.page_id,
      parent_block_id: headingBlk.block_id,
      position: "before",
      before_block_id: firstBlk.block_id,
      blocks: [
        {
          content: "TODO User-edited top task #today",
          children: [{ content: "User-edited child" }],
        },
      ],
      reason: insSc.reason,
    });
    assert(
      !appliedIns.isError && appliedIns.structuredContent?.status === "applied",
      `app_apply_outline_proposal insert failed: ${appliedIns.text}`
    );

    // Confirm exact placement (index 0 under headingBlk)
    const pageTreeAfterIns = await tool("get_page", {
      page: "Outline Proposal Test",
      format: "tree",
    });
    const headingTree = pageTreeAfterIns.json.tree.find(
      (b) => b.block_id === headingBlk.block_id
    );
    assert(
      headingTree.children[0].content === "TODO User-edited top task #today" &&
        headingTree.children[0].children[0].content === "User-edited child" &&
        headingTree.children[1].block_id === firstBlk.block_id,
      `unexpected tree order after insert apply: ${JSON.stringify(headingTree)}`
    );

    // Double-apply is rejected
    const dupApply = await tool("app_apply_outline_proposal", {
      proposal_id: insSc.proposal_id,
      ui_token: insSc.ui_token,
      mode: "insert",
      page_id: insSc.page_id,
      blocks: [{ content: "duplicate" }],
    });
    assert(dupApply.isError, "double-apply must fail");

    // Revert via app_revert_outline_proposal
    const reverted = await tool("app_revert_outline_proposal", {
      proposal_id: insSc.proposal_id,
      ui_token: insSc.ui_token,
      edit_id: appliedIns.structuredContent.edit_id,
    });
    assert(
      !reverted.isError && reverted.structuredContent?.status === "reverted",
      `app_revert_outline_proposal failed: ${reverted.text}`
    );
    const pageAfterRev = await tool("get_page", {
      page: "Outline Proposal Test",
      format: "flat",
    });
    assert(
      !pageAfterRev.json.blocks.some((b) => b.content.includes("User-edited top task")),
      "reverted proposal blocks should be removed"
    );

    // 4b. Edit proposal on existing secondBlk (preserves existing child ID + adds new child)
    const propEdit = await tool("propose_outline_edit", {
      block_id: secondBlk.block_id,
      todo_status: "DOING",
      add_tags: ["today"],
      reason: "Start second task today",
    });
    assert(!propEdit.isError, `propose_outline_edit edit failed: ${propEdit.text}`);
    const editSc = propEdit.structuredContent;
    assert(
      editSc.mode === "edit" &&
        editSc.proposed_block.content.includes("DOING Second task") &&
        editSc.proposed_block.content.includes("#today") &&
        editSc.proposed_block.children[0].block_id === subnoteBlk.block_id,
      `unexpected edit structuredContent: ${JSON.stringify(editSc)}`
    );

    const appliedEdit = await tool("app_apply_outline_proposal", {
      proposal_id: editSc.proposal_id,
      ui_token: editSc.ui_token,
      mode: "edit",
      target_block_id: secondBlk.block_id,
      edited_block: {
        block_id: secondBlk.block_id,
        content: "DOING Second task refined #today",
        children: [
          { block_id: subnoteBlk.block_id, content: "Updated existing subnote", children: [] },
          { content: "Newly added subnote", children: [] },
        ],
      },
      reason: "User refined edit",
    });
    assert(
      !appliedEdit.isError && appliedEdit.structuredContent?.status === "applied",
      `app_apply_outline_proposal edit failed: ${appliedEdit.text}`
    );

    const pageAfterEdit = await tool("get_page", {
      page: "Outline Proposal Test",
      format: "tree",
    });
    const headingAfterEdit = pageAfterEdit.json.tree.find(
      (b) => b.block_id === headingBlk.block_id
    );
    const updatedSecond = headingAfterEdit.children.find(
      (b) => b.block_id === secondBlk.block_id
    );
    assert(
      updatedSecond &&
        updatedSecond.content === "DOING Second task refined #today" &&
        updatedSecond.children.length === 2 &&
        updatedSecond.children[0].block_id === subnoteBlk.block_id &&
        updatedSecond.children[0].content === "Updated existing subnote" &&
        updatedSecond.children[1].content === "Newly added subnote",
      `edit reconciliation mismatch: ${JSON.stringify(updatedSecond)}`
    );

    // 4c. Discard proposal
    const propDisc = await tool("propose_outline_edit", {
      parent_block_id: headingBlk.block_id,
      content: "TODO Discarded item",
    });
    const discRes = await tool("app_discard_outline_proposal", {
      proposal_id: propDisc.structuredContent.proposal_id,
      ui_token: propDisc.structuredContent.ui_token,
    });
    assert(
      !discRes.isError && discRes.structuredContent?.status === "discarded",
      `app_discard_outline_proposal failed: ${discRes.text}`
    );
    const getDisc = await tool("app_get_outline_proposal", {
      proposal_id: propDisc.structuredContent.proposal_id,
    });
    assert(getDisc.structuredContent?.status === "discarded", "discarded status persisted");

    console.log(
      "[PASS] MCP App outline edit proposal (insert/placement, edit/reconcile, revert, discard, ui_token)"
    );

    // 5. MCP 2025-11-25 capabilities.tools.listChanged + GET /mcp SSE notifications/tools/list_changed + DELETE /mcp
    const initRespRaw = await fetch(`${baseUrl}/mcp`, {
      method: "POST",
      headers: authHdrs,
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 77,
        method: "initialize",
        params: { protocolVersion: "2025-11-25" },
      }),
    });
    const sessionId = initRespRaw.headers.get("mcp-session-id");
    const initJson = await initRespRaw.json();
    assert(
      initRespRaw.status === 200 &&
        sessionId &&
        sessionId.startsWith("mcps_") &&
        initJson.result?.protocolVersion === "2025-11-25" &&
        initJson.result?.capabilities?.tools?.listChanged === true,
      `expected listChanged=true and Mcp-Session-Id: sid=${sessionId} body=${JSON.stringify(initJson)}`
    );

    // GET /mcp without text/event-stream returns 406
    const badGet = await fetch(`${baseUrl}/mcp`, {
      method: "GET",
      headers: { Authorization: `Bearer ${tok}`, Accept: "application/json" },
    });
    assert(badGet.status === 406, `expected 406 for non-SSE GET /mcp, got ${badGet.status}`);

    // Open live SSE stream on GET /mcp and receive notifications/tools/list_changed
    const sseAbort = new AbortController();
    const sseResp = await fetch(`${baseUrl}/mcp`, {
      method: "GET",
      headers: {
        Authorization: `Bearer ${tok}`,
        Accept: "text/event-stream",
        "Mcp-Session-Id": sessionId,
      },
      signal: sseAbort.signal,
    });
    assert(
      sseResp.status === 200 &&
        (sseResp.headers.get("content-type") || "").includes("text/event-stream") &&
        sseResp.headers.get("x-accel-buffering") === "no",
      `unexpected SSE headers: status=${sseResp.status} ct=${sseResp.headers.get("content-type")}`
    );

    const sseReader = sseResp.body.getReader();
    const dec = new TextDecoder();
    let sseBuf = "";
    const readUntil = async (needle, timeoutMs = 4000) => {
      const deadline = Date.now() + timeoutMs;
      while (!sseBuf.includes(needle)) {
        const remaining = deadline - Date.now();
        if (remaining <= 0) {
          throw new Error(`Timed out waiting for "${needle}" in SSE buffer: ${sseBuf}`);
        }
        const chunk = await Promise.race([
          sseReader.read(),
          new Promise((_, rej) => setTimeout(() => rej(new Error("sse read timeout")), remaining)),
        ]);
        if (chunk.done) break;
        sseBuf += dec.decode(chunk.value, { stream: true });
      }
      return sseBuf;
    };

    await readUntil(": connected");
    const notifyRes = await fetch(`${baseUrl}/api/mcp/tools-changed`, {
      method: "POST",
      headers: authHdrs,
    });
    const notifyJson = await notifyRes.json();
    assert(
      notifyRes.status === 200 && notifyJson.ok && notifyJson.notifiedClients >= 1,
      `expected notifiedClients>=1: ${JSON.stringify(notifyJson)}`
    );
    await readUntil("notifications/tools/list_changed");
    assert(
      sseBuf.includes("event: message") &&
        sseBuf.includes('"method":"notifications/tools/list_changed"') &&
        sseBuf.includes(`id: ${notifyJson.toolsFingerprint}:`),
      `unexpected SSE notification payload: ${sseBuf}`
    );

    // DELETE /mcp terminates the session and closes its SSE stream
    const delRes = await fetch(`${baseUrl}/mcp`, {
      method: "DELETE",
      headers: { Authorization: `Bearer ${tok}`, "Mcp-Session-Id": sessionId },
    });
    const delJson = await delRes.json();
    assert(delRes.status === 200 && delJson.closed === true, `DELETE /mcp failed: ${JSON.stringify(delJson)}`);
    const endChunk = await sseReader.read();
    assert(endChunk.done === true, "SSE stream should close after DELETE /mcp");
    sseAbort.abort();

    // Reconnecting with a stale Last-Event-ID immediately emits notifications/tools/list_changed
    const staleAbort = new AbortController();
    const staleResp = await fetch(`${baseUrl}/mcp`, {
      method: "GET",
      headers: {
        Authorization: `Bearer ${tok}`,
        Accept: "text/event-stream",
        "Last-Event-ID": "0000000000000000:1",
      },
      signal: staleAbort.signal,
    });
    assert(staleResp.status === 200, `stale reconnect failed: ${staleResp.status}`);
    const staleReader = staleResp.body.getReader();
    let staleBuf = "";
    const staleDeadline = Date.now() + 4000;
    while (!staleBuf.includes("notifications/tools/list_changed") && Date.now() < staleDeadline) {
      const ch = await staleReader.read();
      if (ch.done) break;
      staleBuf += dec.decode(ch.value, { stream: true });
    }
    staleAbort.abort();
    assert(
      staleBuf.includes('"method":"notifications/tools/list_changed"'),
      `expected immediate catch-up notification on stale Last-Event-ID: ${staleBuf}`
    );

    console.log(
      "[PASS] MCP 2025-11-25 capabilities.tools.listChanged + GET/DELETE /mcp SSE notifications & Last-Event-ID catch-up"
    );
  } finally {
    await daemon.stop();
    fs.rmSync(tmpDir, { recursive: true, force: true });
  }
}

async function main() {
  await testMultiWriterAndTiming();
  await testReadsOverviewRevisionsAndLinks();
  await testMarkdownImportExport();
  await testAtomicEditsIdempotencyAndRelated();
  await testGmailIntegration();
  console.log("ALL MCP DAEMON REGRESSION TESTS PASSED!");
  process.exit(0);
}

main().catch((err) => {
  console.error("TEST SUITE FAILED:", err);
  process.exit(1);
});
