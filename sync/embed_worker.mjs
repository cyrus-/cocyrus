// Dedicated worker thread for local ONNX text embeddings (@huggingface/transformers).
// Keeps the main cocyrus daemon HTTP/WebSocket event loop 100% responsive even during
// initial 20k-block backfills.

import { parentPort, workerData } from "node:worker_threads";
import { env, pipeline } from "@huggingface/transformers";

const MODEL = workerData?.model || "Xenova/bge-small-en-v1.5";
const CACHE_DIR = workerData?.cacheDir;
const QUERY_PREFIX =
  "Represent this sentence for searching relevant passages: ";

if (CACHE_DIR) {
  env.cacheDir = CACHE_DIR;
}
env.allowLocalModels = true;

let extractorPromise = null;
let readyPosted = false;

async function getExtractor() {
  if (!extractorPromise) {
    extractorPromise = (async () => {
      const pipe = await pipeline("feature-extraction", MODEL, {
        dtype: "q8",
        session_options: {
          intraOpNumThreads: 4,
          interOpNumThreads: 1,
        },
      });
      if (!readyPosted) {
        readyPosted = true;
        parentPort.postMessage({ type: "ready", model: MODEL });
      }
      return pipe;
    })();
    extractorPromise.catch((err) => {
      const message = err?.message || String(err);
      parentPort.postMessage({ type: "error", message });
      extractorPromise = null;
    });
  }
  return extractorPromise;
}

// Start warming up the model immediately in the background.
getExtractor().catch(() => {});

function extractVectors(tensor, count) {
  const data = tensor.data;
  const dims =
    Array.isArray(tensor.dims) && tensor.dims.length >= 2
      ? tensor.dims[tensor.dims.length - 1]
      : Math.floor(data.length / Math.max(1, count));
  const out = [];
  for (let i = 0; i < count; i++) {
    const start = i * dims;
    out.push(new Float32Array(data.buffer, data.byteOffset + start * 4, dims).slice());
  }
  return { dims, vectors: out };
}

parentPort.on("message", async (msg) => {
  if (!msg || typeof msg !== "object") return;
  try {
    if (msg.type === "embed_query") {
      const pipe = await getExtractor();
      const input = QUERY_PREFIX + String(msg.text || "").slice(0, 1500);
      const tensor = await pipe(input, { pooling: "mean", normalize: true });
      const { dims, vectors } = extractVectors(tensor, 1);
      const vec = vectors[0];
      parentPort.postMessage(
        { type: "query_result", reqId: msg.reqId, dims, vec },
        [vec.buffer]
      );
    } else if (msg.type === "embed_batch") {
      const items = Array.isArray(msg.items) ? msg.items : [];
      if (items.length === 0) {
        parentPort.postMessage({
          type: "batch_result",
          reqId: msg.reqId,
          dims: 0,
          results: [],
        });
        return;
      }
      const pipe = await getExtractor();
      const texts = items.map((it) => String(it.text || "").slice(0, 1500));
      const tensor = await pipe(texts, { pooling: "mean", normalize: true });
      const { dims, vectors } = extractVectors(tensor, items.length);
      const results = [];
      const transfers = [];
      for (let i = 0; i < items.length; i++) {
        const vec = vectors[i];
        results.push({ id: items[i].id, hash: items[i].hash, vec });
        transfers.push(vec.buffer);
      }
      parentPort.postMessage(
        { type: "batch_result", reqId: msg.reqId, dims, results },
        transfers
      );
    }
  } catch (err) {
    parentPort.postMessage({
      type: "req_error",
      reqId: msg.reqId,
      message: err?.message || String(err),
    });
  }
});
