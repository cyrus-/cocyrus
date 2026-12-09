// Thin official @google/genai Interactions API wrapper for cocyrus daemon.
// Reads GEMINI_API_KEY from environment (never exposed to browser clients).

import { GoogleGenAI } from "@google/genai";

const DEFAULT_MODEL = process.env.COCYRUS_AI_MODEL || "gemini-3.5-flash-lite";
const DEFAULT_THINKING_LEVEL =
  process.env.COCYRUS_AI_THINKING_LEVEL || "minimal";

let cachedClient = null;
let cachedKey = null;

function getApiKey() {
  return (process.env.GEMINI_API_KEY || process.env.GOOGLE_API_KEY || "").trim();
}

function getClient() {
  const key = getApiKey();
  if (!key) return null;
  if (!cachedClient || cachedKey !== key) {
    cachedKey = key;
    cachedClient = new GoogleGenAI({ apiKey: key });
  }
  return cachedClient;
}

export function isConfigured() {
  return getApiKey().length > 0;
}

export function getModel() {
  return DEFAULT_MODEL;
}

export async function generateJson({
  systemInstruction,
  input,
  schema,
  model,
}) {
  const ai = getClient();
  if (!ai) {
    throw new Error(
      "GEMINI_API_KEY is not configured on the cocyrus daemon (~/.cocyrus/daemon.env)."
    );
  }
  const useModel = (model || DEFAULT_MODEL).trim();
  const req = {
    model: useModel,
    system_instruction: systemInstruction,
    input,
    store: false,
    response_format: {
      type: "text",
      mime_type: "application/json",
      schema,
    },
  };
  if (
    DEFAULT_THINKING_LEVEL &&
    useModel.includes("flash-lite")
  ) {
    req.generation_config = { thinking_level: DEFAULT_THINKING_LEVEL };
  }
  const interaction = await ai.interactions.create(req);
  const txt = interaction?.output_text;
  if (!txt || typeof txt !== "string") {
    throw new Error("Gemini returned an empty response");
  }
  return {
    model: useModel,
    text: txt,
  };
}
