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

const here = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(here, "..");

globalThis.AutomergeVendor = { Automerge, Repo };
globalThis.CocyrusSearchEngine = { createSearchEngine };
globalThis.CocyrusGemini = GeminiClient;
globalThis.CycommonNodeDeps = {
  repoRoot,
  NodeFSStorageAdapter,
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
