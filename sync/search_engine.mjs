// Hybrid local search & vector index for cocyrus daemon.
// Combines SQLite FTS5 (BM25 lexical search) + exact Float32Array cosine search
// over local ONNX embeddings (computed off-thread in embed_worker.mjs), fused via
// Reciprocal Rank Fusion (RRF). Zero external DB servers; single rebuildable file
// at <dataDir>/search.db.

import { DatabaseSync } from "node:sqlite";
import { Worker } from "node:worker_threads";
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const WORKER_FILE = path.join(HERE, "embed_worker.mjs");
const DEFAULT_MODEL =
  process.env.COCYRUS_EMBED_MODEL || "Xenova/bge-small-en-v1.5";
const EMBED_DISABLED =
  String(process.env.COCYRUS_EMBED_ENABLED || "true").toLowerCase() === "false";
const BATCH_SIZE = 24;

function buildFtsQueries(raw) {
  const cleaned = String(raw || "")
    .replace(/[^\p{L}\p{N}_]+/gu, " ")
    .trim();
  if (!cleaned) return { strict: null, loose: null, tokens: [] };
  const tokens = cleaned
    .split(/\s+/)
    .filter((t) => t.length > 0)
    .slice(0, 12);
  if (tokens.length === 0) return { strict: null, loose: null, tokens: [] };
  const quoted = tokens.map((t) => `"${t.replace(/"/g, '""')}"*`);
  return {
    strict: quoted.join(" AND "),
    loose: quoted.join(" OR "),
    tokens: tokens.map((t) => t.toLowerCase()),
  };
}

function dotProduct(a, b) {
  const len = a.length;
  if (len !== b.length) return -1;
  let sum = 0;
  for (let i = 0; i < len; i++) {
    sum += a[i] * b[i];
  }
  return sum;
}

export function createSearchEngine({ dataDir, logInfo, logErr }) {
  const dbPath = path.join(dataDir, "search.db");
  const cacheDir = path.join(dataDir, "models");
  fs.mkdirSync(cacheDir, { recursive: true });

  const db = new DatabaseSync(dbPath);
  db.exec(`
    PRAGMA journal_mode = WAL;
    PRAGMA synchronous = NORMAL;
    PRAGMA temp_store = MEMORY;

    CREATE TABLE IF NOT EXISTS block_meta (
      block_id TEXT PRIMARY KEY,
      fts_rowid INTEGER NOT NULL DEFAULT 0,
      page_id TEXT NOT NULL,
      page_title TEXT NOT NULL,
      page_kind TEXT NOT NULL,
      breadcrumb TEXT NOT NULL,
      content TEXT NOT NULL,
      embed_text TEXT NOT NULL,
      content_hash TEXT NOT NULL,
      todo_status TEXT NOT NULL,
      archived INTEGER NOT NULL,
      snoozed INTEGER NOT NULL,
      created_at REAL NOT NULL,
      updated_at REAL NOT NULL
    );

    CREATE VIRTUAL TABLE IF NOT EXISTS blocks_fts USING fts5(
      block_id UNINDEXED,
      page_title,
      breadcrumb,
      content,
      tokenize='porter unicode61'
    );

    CREATE TABLE IF NOT EXISTS block_vecs (
      block_id TEXT PRIMARY KEY,
      model TEXT NOT NULL,
      content_hash TEXT NOT NULL,
      dims INTEGER NOT NULL,
      vec BLOB NOT NULL
    );
  `);

  // Migrate older search.db created without fts_rowid column cleanly.
  const cols = db.prepare("PRAGMA table_info(block_meta)").all();
  if (!cols.some((c) => c.name === "fts_rowid")) {
    db.exec(`
      DROP TABLE IF EXISTS block_meta;
      DROP TABLE IF EXISTS blocks_fts;
      CREATE TABLE block_meta (
        block_id TEXT PRIMARY KEY,
        fts_rowid INTEGER NOT NULL DEFAULT 0,
        page_id TEXT NOT NULL,
        page_title TEXT NOT NULL,
        page_kind TEXT NOT NULL,
        breadcrumb TEXT NOT NULL,
        content TEXT NOT NULL,
        embed_text TEXT NOT NULL,
        content_hash TEXT NOT NULL,
        todo_status TEXT NOT NULL,
        archived INTEGER NOT NULL,
        snoozed INTEGER NOT NULL,
        created_at REAL NOT NULL,
        updated_at REAL NOT NULL
      );
      CREATE VIRTUAL TABLE blocks_fts USING fts5(
        block_id UNINDEXED,
        page_title,
        breadcrumb,
        content,
        tokenize='porter unicode61'
      );
    `);
  }

  // In-memory mirrors for O(1) incremental diffing & <5ms exact vector scan.
  const metaMap = new Map(); // blockId -> meta object
  const vecMap = new Map(); // blockId -> Float32Array
  const vecHashes = new Map(); // blockId -> contentHash
  const pendingEmbeds = new Map(); // blockId -> { id, hash, text }

  // Hydrate existing metadata & cached embeddings from SQLite on startup.
  for (const row of db.prepare("SELECT * FROM block_meta").all()) {
    metaMap.set(row.block_id, {
      blockId: row.block_id,
      ftsRowid: Number(row.fts_rowid) || 0,
      pageId: row.page_id,
      pageTitle: row.page_title,
      pageKind: row.page_kind,
      breadcrumb: row.breadcrumb,
      content: row.content,
      embedText: row.embed_text,
      contentHash: row.content_hash,
      todoStatus: row.todo_status,
      archived: row.archived === 1,
      snoozed: row.snoozed === 1,
      createdAt: row.created_at,
      updatedAt: row.updated_at,
    });
  }

  for (const row of db
    .prepare("SELECT block_id, content_hash, dims, vec FROM block_vecs WHERE model = ?")
    .all(DEFAULT_MODEL)) {
    const buf = row.vec;
    if (buf && buf.byteLength === row.dims * 4) {
      const f32 = new Float32Array(
        buf.buffer,
        buf.byteOffset,
        row.dims
      ).slice();
      vecMap.set(row.block_id, f32);
      vecHashes.set(row.block_id, row.content_hash);
    }
  }

  const stmtUpsertMeta = db.prepare(`
    INSERT INTO block_meta (
      block_id, fts_rowid, page_id, page_title, page_kind, breadcrumb, content, embed_text,
      content_hash, todo_status, archived, snoozed, created_at, updated_at
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
    ON CONFLICT(block_id) DO UPDATE SET
      fts_rowid=excluded.fts_rowid,
      page_id=excluded.page_id,
      page_title=excluded.page_title,
      page_kind=excluded.page_kind,
      breadcrumb=excluded.breadcrumb,
      content=excluded.content,
      embed_text=excluded.embed_text,
      content_hash=excluded.content_hash,
      todo_status=excluded.todo_status,
      archived=excluded.archived,
      snoozed=excluded.snoozed,
      created_at=excluded.created_at,
      updated_at=excluded.updated_at
  `);
  const stmtDeleteMeta = db.prepare("DELETE FROM block_meta WHERE block_id = ?");
  const stmtDeleteFtsByRowid = db.prepare("DELETE FROM blocks_fts WHERE rowid = ?");
  const stmtInsertFts = db.prepare(
    "INSERT INTO blocks_fts (block_id, page_title, breadcrumb, content) VALUES (?, ?, ?, ?)"
  );
  const stmtUpsertVec = db.prepare(`
    INSERT INTO block_vecs (block_id, model, content_hash, dims, vec)
    VALUES (?, ?, ?, ?, ?)
    ON CONFLICT(block_id) DO UPDATE SET
      model=excluded.model,
      content_hash=excluded.content_hash,
      dims=excluded.dims,
      vec=excluded.vec
  `);
  const stmtDeleteVec = db.prepare("DELETE FROM block_vecs WHERE block_id = ?");
  const stmtFtsSearch = db.prepare(`
    SELECT block_id, bm25(blocks_fts, 2.0, 1.5, 1.0) AS rank
    FROM blocks_fts
    WHERE blocks_fts MATCH ?
    ORDER BY rank
    LIMIT ?
  `);

  // Worker thread management for local ONNX embeddings.
  let worker = null;
  let modelReady = false;
  let modelError = EMBED_DISABLED ? "disabled via COCYRUS_EMBED_ENABLED=false" : null;
  let batchInFlight = false;
  let nextReqId = 1;
  const pendingQueryReqs = new Map(); // reqId -> { resolve, reject, timer }

  let closing = false;
  function pumpQueue() {
    if (closing || !worker || batchInFlight || pendingEmbeds.size === 0) return;
    const batch = [];
    for (const [id, item] of pendingEmbeds) {
      batch.push(item);
      pendingEmbeds.delete(id);
      if (batch.length >= BATCH_SIZE) break;
    }
    if (batch.length === 0) return;
    batchInFlight = true;
    const reqId = nextReqId++;
    worker.postMessage({ type: "embed_batch", reqId, items: batch });
  }

  function startWorker() {
    if (EMBED_DISABLED) return;
    try {
      worker = new Worker(WORKER_FILE, {
        workerData: { model: DEFAULT_MODEL, cacheDir },
      });
      worker.on("message", (msg) => {
        if (!msg || typeof msg !== "object") return;
        if (msg.type === "ready") {
          modelReady = true;
          modelError = null;
          if (logInfo) {
            logInfo(
              `Local embedding model ready (${msg.model}); ${vecMap.size} cached, ${pendingEmbeds.size} queued`
            );
          }
          pumpQueue();
        } else if (msg.type === "error") {
          modelError = msg.message || "embedding worker error";
          if (logErr) logErr(`Embedding worker init error: ${modelError}`);
        } else if (msg.type === "query_result") {
          const req = pendingQueryReqs.get(msg.reqId);
          if (req) {
            clearTimeout(req.timer);
            pendingQueryReqs.delete(msg.reqId);
            req.resolve(msg.vec);
          }
        } else if (msg.type === "batch_result") {
          batchInFlight = false;
          const results = Array.isArray(msg.results) ? msg.results : [];
          if (results.length > 0) {
            db.exec("BEGIN");
            try {
              for (const r of results) {
                const meta = metaMap.get(r.id);
                if (!meta || meta.contentHash !== r.hash) continue;
                const f32 =
                  r.vec instanceof Float32Array
                    ? r.vec
                    : new Float32Array(r.vec);
                vecMap.set(r.id, f32);
                vecHashes.set(r.id, r.hash);
                const bytes = new Uint8Array(
                  f32.buffer,
                  f32.byteOffset,
                  f32.byteLength
                );
                stmtUpsertVec.run(
                  r.id,
                  DEFAULT_MODEL,
                  r.hash,
                  f32.length,
                  bytes
                );
              }
              db.exec("COMMIT");
            } catch (e) {
              try {
                db.exec("ROLLBACK");
              } catch {}
              if (logErr) logErr(`Failed persisting embeddings: ${e.message}`);
            }
          }
          if (pendingEmbeds.size > 0) {
            setImmediate(pumpQueue);
          } else if (logInfo && results.length > 0) {
            logInfo(`Vector index up to date (${vecMap.size} blocks embedded)`);
          }
        } else if (msg.type === "req_error") {
          const req = pendingQueryReqs.get(msg.reqId);
          if (req) {
            clearTimeout(req.timer);
            pendingQueryReqs.delete(msg.reqId);
            req.reject(new Error(msg.message || "embed error"));
          } else {
            batchInFlight = false;
            modelError = msg.message || "embed batch error";
          }
        }
      });
      worker.on("error", (err) => {
        modelError = err?.message || String(err);
        batchInFlight = false;
        if (logErr) logErr(`Embedding worker error: ${modelError}`);
      });
      worker.on("exit", (code) => {
        batchInFlight = false;
        if (code !== 0) {
          modelError = `worker exited (${code})`;
        }
        worker = null;
      });
    } catch (err) {
      modelError = err?.message || String(err);
      if (logErr) logErr(`Failed starting embedding worker: ${modelError}`);
    }
  }

  startWorker();

  function embedQuery(text, timeoutMs = 5000) {
    if (!worker || !modelReady) return Promise.resolve(null);
    return new Promise((resolve) => {
      const reqId = nextReqId++;
      const timer = setTimeout(() => {
        pendingQueryReqs.delete(reqId);
        resolve(null);
      }, timeoutMs);
      pendingQueryReqs.set(reqId, {
        resolve: (vec) => resolve(vec),
        reject: () => resolve(null),
        timer,
      });
      worker.postMessage({ type: "embed_query", reqId, text });
    });
  }

  function syncBlocks(items) {
    const seen = new Set();
    let changed = 0;
    let removed = 0;

    db.exec("BEGIN");
    try {
      for (const it of items) {
        const id = it.blockId;
        seen.add(id);
        const prev = metaMap.get(id);
        const metaChanged =
          !prev ||
          prev.contentHash !== it.contentHash ||
          prev.todoStatus !== it.todoStatus ||
          prev.archived !== it.archived ||
          prev.snoozed !== it.snoozed ||
          prev.pageId !== it.pageId ||
          prev.pageKind !== it.pageKind ||
          prev.updatedAt !== it.updatedAt;

        if (metaChanged) {
          let ftsRowid = prev ? prev.ftsRowid : 0;
          if (!prev || prev.contentHash !== it.contentHash) {
            if (prev && prev.ftsRowid > 0) {
              stmtDeleteFtsByRowid.run(prev.ftsRowid);
            }
            const info = stmtInsertFts.run(
              id,
              it.pageTitle,
              it.breadcrumb,
              it.content
            );
            ftsRowid = Number(info.lastInsertRowid) || 0;
          }
          stmtUpsertMeta.run(
            id,
            ftsRowid,
            it.pageId,
            it.pageTitle,
            it.pageKind,
            it.breadcrumb,
            it.content,
            it.embedText,
            it.contentHash,
            it.todoStatus,
            it.archived ? 1 : 0,
            it.snoozed ? 1 : 0,
            it.createdAt,
            it.updatedAt
          );
          metaMap.set(id, { ...it, ftsRowid });
          changed++;
        }

        const embedText = it.embedText ? it.embedText.trim() : "";
        if (embedText.length >= 2 && vecHashes.get(id) !== it.contentHash) {
          pendingEmbeds.set(id, { id, hash: it.contentHash, text: embedText });
        } else if (embedText.length < 2 && vecMap.has(id)) {
          vecMap.delete(id);
          vecHashes.delete(id);
          pendingEmbeds.delete(id);
          stmtDeleteVec.run(id);
        }
      }

      for (const existingId of Array.from(metaMap.keys())) {
        if (!seen.has(existingId)) {
          const prev = metaMap.get(existingId);
          metaMap.delete(existingId);
          vecMap.delete(existingId);
          vecHashes.delete(existingId);
          pendingEmbeds.delete(existingId);
          stmtDeleteMeta.run(existingId);
          if (prev && prev.ftsRowid > 0) {
            stmtDeleteFtsByRowid.run(prev.ftsRowid);
          }
          stmtDeleteVec.run(existingId);
          removed++;
        }
      }
      db.exec("COMMIT");
    } catch (err) {
      try {
        db.exec("ROLLBACK");
      } catch {}
      if (logErr) logErr(`Search index sync failed: ${err.message}`);
    }

    if (pendingEmbeds.size > 0 && modelReady) {
      pumpQueue();
    }
    return { indexed: metaMap.size, changed, removed, pending: pendingEmbeds.size };
  }

  function passesFilters(meta, opts) {
    if (!meta) return false;
    if (!opts.includeArchived && meta.archived) return false;
    if (opts.pageId && meta.pageId !== opts.pageId) return false;
    if (opts.underLower) {
      const hay = (meta.pageTitle + " > " + meta.breadcrumb).toLowerCase();
      if (!hay.includes(opts.underLower)) return false;
    }
    if (opts.todoStatus === "open") {
      if (meta.todoStatus !== "TODO" && meta.todoStatus !== "DOING") return false;
    } else if (opts.todoStatus === "done") {
      if (meta.todoStatus !== "DONE") return false;
    } else if (opts.todoStatus === "any_todo") {
      if (!meta.todoStatus) return false;
    }
    return true;
  }

  async function searchHybrid(rawOpts) {
    const query = String(rawOpts?.query || "").trim();
    const limit = Math.max(1, Math.min(50, Number(rawOpts?.limit) || 15));
    const mode = rawOpts?.mode || "hybrid";
    const opts = {
      pageId: rawOpts?.pageId || null,
      underLower: rawOpts?.under ? String(rawOpts.under).trim().toLowerCase() : null,
      todoStatus: rawOpts?.todoStatus || "any",
      includeArchived: Boolean(rawOpts?.includeArchived),
    };

    if (!query) {
      return {
        modeUsed: "empty",
        totalIndexed: metaMap.size,
        totalEmbedded: vecMap.size,
        results: [],
      };
    }

    const candidateCap = Math.max(limit * 6, 80);
    const lexicalRanks = new Map(); // blockId -> 1-based rank

    // 1. Lexical BM25 search via SQLite FTS5
    if (mode !== "semantic") {
      const fts = buildFtsQueries(query);
      const collected = [];
      const seenLex = new Set();

      const runFts = (qStr) => {
        if (!qStr) return;
        try {
          const rows = stmtFtsSearch.all(qStr, candidateCap * 3);
          for (const r of rows) {
            if (seenLex.has(r.block_id)) continue;
            const m = metaMap.get(r.block_id);
            if (!passesFilters(m, opts)) continue;
            seenLex.add(r.block_id);
            collected.push(r.block_id);
            if (collected.length >= candidateCap) break;
          }
        } catch {
          // Ignore malformed FTS edge cases; substring fallback below covers them.
        }
      };

      runFts(fts.strict);
      if (collected.length < limit && fts.loose && fts.loose !== fts.strict) {
        runFts(fts.loose);
      }

      // Substring fallback (great for exact #tags, [[links]], IDs, symbols).
      if (collected.length < limit) {
        const qLower = query.toLowerCase();
        for (const [id, m] of metaMap) {
          if (seenLex.has(id) || !passesFilters(m, opts)) continue;
          const hay = (m.content + "\n" + m.breadcrumb + "\n" + m.pageTitle).toLowerCase();
          if (hay.includes(qLower)) {
            seenLex.add(id);
            collected.push(id);
            if (collected.length >= candidateCap) break;
          }
        }
      }

      collected.forEach((id, idx) => lexicalRanks.set(id, idx + 1));
    }

    // 2. Semantic exact cosine similarity via local ONNX embeddings
    const vectorRanks = new Map(); // blockId -> 1-based rank
    const vectorScores = new Map(); // blockId -> cosine similarity
    let usedVector = false;

    if (mode !== "keyword" && vecMap.size > 0 && modelReady) {
      const qVec = await embedQuery(query);
      if (qVec) {
        usedVector = true;
        const scored = [];
        for (const [id, vec] of vecMap) {
          const m = metaMap.get(id);
          if (!passesFilters(m, opts)) continue;
          const sim = dotProduct(qVec, vec);
          if (sim >= 0.42) {
            scored.push([id, sim]);
          }
        }
        scored.sort((a, b) => b[1] - a[1]);
        const topVec = scored.slice(0, candidateCap);
        topVec.forEach(([id, sim], idx) => {
          vectorRanks.set(id, idx + 1);
          vectorScores.set(id, sim);
        });
      }
    }

    // 3. Fuse via Reciprocal Rank Fusion (RRF) + exact substring boost
    const RRF_K = 60;
    const qLower = query.toLowerCase();
    const allIds = new Set([...lexicalRanks.keys(), ...vectorRanks.keys()]);
    const fused = [];

    for (const id of allIds) {
      const m = metaMap.get(id);
      if (!m) continue;
      const lr = lexicalRanks.get(id);
      const vr = vectorRanks.get(id);
      let score = 0;
      if (lr !== undefined) score += 1.0 / (RRF_K + lr);
      if (vr !== undefined) score += 1.0 / (RRF_K + vr);
      if (m.content.toLowerCase().includes(qLower)) score += 0.008;
      if (m.pageTitle.toLowerCase().includes(qLower)) score += 0.004;
      fused.push({
        blockId: id,
        pageId: m.pageId,
        pageTitle: m.pageTitle,
        pageKind: m.pageKind,
        breadcrumb: m.breadcrumb,
        content: m.content,
        todoStatus: m.todoStatus,
        archived: m.archived,
        snoozed: m.snoozed,
        score: Number(score.toFixed(5)),
        vectorScore: vectorScores.has(id)
          ? Number(vectorScores.get(id).toFixed(4))
          : null,
        lexicalRank: lr ?? null,
        vectorRank: vr ?? null,
      });
    }

    fused.sort((a, b) => b.score - a.score);
    const modeUsed =
      mode === "keyword"
        ? "keyword"
        : usedVector
          ? mode === "semantic"
            ? "semantic"
            : "hybrid"
          : "keyword-fallback";

    return {
      modeUsed,
      totalIndexed: metaMap.size,
      totalEmbedded: vecMap.size,
      pendingEmbeddings: pendingEmbeds.size,
      results: fused.slice(0, limit),
    };
  }

  async function searchSimilarByBlock(rawOpts) {
    const blockId = String(rawOpts?.blockId || "").trim();
    const seedText = String(rawOpts?.seedText || "").trim();
    const excludePageId = rawOpts?.excludePageId ? String(rawOpts.excludePageId) : null;
    const includeArchived = Boolean(rawOpts?.includeArchived);
    const limit = Math.max(1, Math.min(50, Number(rawOpts?.limit) || 15));

    let seedVec = blockId ? vecMap.get(blockId) || null : null;
    if (!seedVec && modelReady && seedText) {
      seedVec = await embedQuery(seedText);
    }

    if (seedVec && vecMap.size > 0) {
      const scored = [];
      for (const [id, vec] of vecMap) {
        if (blockId && id === blockId) continue;
        const m = metaMap.get(id);
        if (!m) continue;
        if (!includeArchived && m.archived) continue;
        if (excludePageId && m.pageId === excludePageId) continue;
        const sim = dotProduct(seedVec, vec);
        if (sim >= 0.42) {
          scored.push([id, sim, m]);
        }
      }
      scored.sort((a, b) => b[1] - a[1]);
      return {
        modeUsed: "semantic",
        fallbackReason: null,
        results: scored.slice(0, limit).map(([id, sim, m]) => ({
          blockId: id,
          pageId: m.pageId,
          pageTitle: m.pageTitle,
          pageKind: m.pageKind,
          breadcrumb: m.breadcrumb,
          content: m.content,
          todoStatus: m.todoStatus,
          archived: m.archived,
          snoozed: m.snoozed,
          score: Number(sim.toFixed(4)),
          vectorScore: Number(sim.toFixed(4)),
          matchType: "semantic",
        })),
      };
    }

    // Fallback: BM25 lexical similarity using the seed block's text when embeddings are unavailable
    const fallbackReason = modelError
      ? `Embeddings unavailable (${modelError}); fell back to BM25 lexical similarity.`
      : !modelReady
        ? "Embedding model still loading; fell back to BM25 lexical similarity."
        : "Seed block embedding unavailable; fell back to BM25 lexical similarity.";

    if (!seedText) {
      return { modeUsed: "keyword-fallback", fallbackReason, results: [] };
    }
    const kw = await searchHybrid({
      query: seedText,
      mode: "keyword",
      includeArchived,
      limit: Math.min(50, limit + 10),
    });
    const filtered = (kw.results || [])
      .filter((r) => (!blockId || r.blockId !== blockId) && (!excludePageId || r.pageId !== excludePageId))
      .slice(0, limit)
      .map((r) => ({ ...r, matchType: "keyword_fallback" }));
    return {
      modeUsed: "keyword-fallback",
      fallbackReason,
      results: filtered,
    };
  }

  function status() {
    return {
      dbPath,
      model: DEFAULT_MODEL,
      modelReady,
      modelError,
      indexedBlocks: metaMap.size,
      embeddedBlocks: vecMap.size,
      pendingEmbeddings: pendingEmbeds.size,
    };
  }

  function close() {
    closing = true;
    for (const req of pendingQueryReqs.values()) {
      clearTimeout(req.timer);
      req.resolve(null);
    }
    pendingQueryReqs.clear();
    if (worker) {
      try {
        // Avoid worker.terminate() mid-NAPI call in onnxruntime-node (which can abort);
        // unref lets process.exit(0) shut down cleanly without a core dump.
        worker.unref();
      } catch {}
      worker = null;
    }
    try {
      db.close();
    } catch {}
  }

  return { syncBlocks, searchHybrid, searchSimilarByBlock, status, close };
}
