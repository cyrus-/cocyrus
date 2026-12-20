import { next as Automerge } from "@automerge/automerge";
import { Repo } from "@automerge/automerge-repo";
import { NodeFSStorageAdapter } from "@automerge/automerge-repo-storage-nodefs";
import { NodeWSServerAdapter } from "@automerge/automerge-repo-network-websocket";
import { WebSocketServer } from "ws";
import chokidar from "chokidar";
import * as fs from "node:fs";
import * as path from "node:path";
import * as http from "node:http";
import * as os from "node:os";
import * as crypto from "node:crypto";
import { execFile } from "node:child_process";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { createSearchEngine } from "./search_engine.mjs";
import * as GeminiClient from "./gemini_client.mjs";
import { createGmailClient } from "./gmail_client.mjs";

const here = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(here, "..");

// Load optional ~/.cocyrus/daemon.env (0600) so macOS launchd and manual starts
// receive COCYRUS_AUTH_TOKEN / GEMINI_API_KEY just like Linux systemd EnvironmentFile.
try {
  const envFile =
    process.env.COCYRUS_ENV_FILE ||
    path.join(os.homedir(), ".cocyrus", "daemon.env");
  if (fs.existsSync(envFile)) {
    const lines = fs.readFileSync(envFile, "utf8").split(/\r?\n/);
    for (const rawLine of lines) {
      const line = rawLine.trim();
      if (!line || line.startsWith("#")) continue;
      const eq = line.indexOf("=");
      if (eq <= 0) continue;
      const k = line.slice(0, eq).trim();
      let v = line.slice(eq + 1).trim();
      if (
        (v.startsWith('"') && v.endsWith('"')) ||
        (v.startsWith("'") && v.endsWith("'"))
      ) {
        v = v.slice(1, -1);
      }
      if (k && !(k in process.env)) {
        process.env[k] = v;
      }
    }
  }
} catch {}

// Wrap NodeFSStorageAdapter with atomic temp-file+rename writes (preventing
// concurrent O_TRUNC races and partial-write corruption) and pending-op
// tracking so graceful shutdown drains in-flight throttled saves/compactions
// before flushing and exiting.
let atomicTmpSeq = 0;
const activeStorages = new Set();

class AtomicNodeFSStorageAdapter extends NodeFSStorageAdapter {
  constructor(baseDirectory) {
    super(baseDirectory);
    this._pending = new Set();
    activeStorages.add(this);
  }
  _track(promise) {
    this._pending.add(promise);
    const done = () => this._pending.delete(promise);
    promise.then(done, done);
    return promise;
  }
  save(keyArray, binary) {
    const p = (async () => {
      const key = path.join(...keyArray);
      this.cache[key] = binary;
      const filePath = this.getFilePath(keyArray);
      await fs.promises.mkdir(path.dirname(filePath), { recursive: true });
      const tmpPath = path.join(
        this.baseDirectory,
        `.tmp-${process.pid}-${++atomicTmpSeq}`
      );
      try {
        await fs.promises.writeFile(tmpPath, binary);
        await fs.promises.rename(tmpPath, filePath);
      } catch (err) {
        try {
          await fs.promises.unlink(tmpPath);
        } catch {}
        throw err;
      }
    })();
    return this._track(p);
  }
  remove(keyArray) {
    return this._track(super.remove(keyArray));
  }
  removeRange(keyPrefix) {
    return this._track(super.removeRange(keyPrefix));
  }
  async drain() {
    while (this._pending.size > 0) {
      await Promise.allSettled(Array.from(this._pending));
    }
  }
}

class SafeRepo extends Repo {
  async flush(documents) {
    for (const s of activeStorages) await s.drain();
    await super.flush(documents);
    for (const s of activeStorages) await s.drain();
  }
}

globalThis.AutomergeVendor = { Automerge, Repo: SafeRepo };
globalThis.CocyrusSearchEngine = { createSearchEngine };
globalThis.CocyrusGemini = GeminiClient;
globalThis.CocyrusGmail = { createGmailClient };
globalThis.CycommonNodeDeps = {
  repoRoot,
  daemonDir: here,
  NodeFSStorageAdapter: AtomicNodeFSStorageAdapter,
  NodeWSServerAdapter,
  WebSocketServer,
  chokidar,
  fs,
  path,
  http,
  os,
  crypto,
  execFile,
};

createRequire(import.meta.url)("./daemon.bc.js");
