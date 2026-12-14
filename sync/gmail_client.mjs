// Gmail REST API v1 client, OAuth 2.0 token manager, HTML/quote cleaner,
// and out-of-band HTML + attachment cache for the cocyrus daemon.
// Zero extra npm dependencies — uses Node's built-in fetch, fs, path, crypto.

import * as fs from "node:fs";
import * as path from "node:path";
import * as crypto from "node:crypto";

const GMAIL_API = "https://gmail.googleapis.com/gmail/v1/users/me";
const GOOGLE_AUTH_URL = "https://accounts.google.com/o/oauth2/v2/auth";
const GOOGLE_TOKEN_URL = "https://oauth2.googleapis.com/token";
const GMAIL_SCOPES = [
  "https://www.googleapis.com/auth/gmail.modify",
  "https://www.googleapis.com/auth/gmail.settings.basic",
].join(" ");
const SNOOZED_LABEL_NAME = "cocyrus/snoozed";
const MAX_CLEAN_BODY_CHARS = 6000;
const MAX_INBOX_SYNC_THREADS = Math.max(
  50,
  Number(process.env.COCYRUS_GMAIL_MAX_THREADS || 2000) || 2000
);
const PRIMARY_ONLY =
  String(process.env.COCYRUS_GMAIL_PRIMARY_ONLY || "true").toLowerCase() !== "false";

function base64UrlDecode(str) {
  if (!str) return Buffer.alloc(0);
  const norm = str.replace(/-/g, "+").replace(/_/g, "/");
  const pad = norm.length % 4 === 0 ? "" : "=".repeat(4 - (norm.length % 4));
  return Buffer.from(norm + pad, "base64");
}

function base64UrlEncode(buf) {
  const b = Buffer.isBuffer(buf) ? buf : Buffer.from(String(buf), "utf8");
  return b
    .toString("base64")
    .replace(/\+/g, "-")
    .replace(/\//g, "_")
    .replace(/=+$/g, "");
}

function writeFileAtomic(filePath, content, mode = 0o600) {
  fs.mkdirSync(path.dirname(filePath), { recursive: true });
  const tmp = `${filePath}.tmp.${process.pid}.${crypto.randomBytes(4).toString("hex")}`;
  fs.writeFileSync(tmp, content, { mode });
  fs.renameSync(tmp, filePath);
  try {
    fs.chmodSync(filePath, mode);
  } catch {}
}

function decodeHtmlEntities(s) {
  return s
    .replace(/&nbsp;/gi, " ")
    .replace(/&amp;/gi, "&")
    .replace(/&lt;/gi, "<")
    .replace(/&gt;/gi, ">")
    .replace(/&quot;/gi, '"')
    .replace(/&#39;|&apos;/gi, "'")
    .replace(/&mdash;/gi, "—")
    .replace(/&ndash;/gi, "–")
    .replace(/&hellip;/gi, "…")
    .replace(/&#(\d+);/g, (_, n) => {
      const code = Number(n);
      return Number.isFinite(code) && code > 0 ? String.fromCodePoint(code) : "";
    })
    .replace(/&#x([0-9a-f]+);/gi, (_, h) => {
      const code = parseInt(h, 16);
      return Number.isFinite(code) && code > 0 ? String.fromCodePoint(code) : "";
    });
}

export function htmlToCleanText(html) {
  if (!html) return "";
  let s = String(html);
  // Drop head, style, script, and quoted Gmail blocks (<div class="gmail_quote">...)
  s = s.replace(/<head\b[^>]*>[\s\S]*?<\/head>/gi, "");
  s = s.replace(/<style\b[^>]*>[\s\S]*?<\/style>/gi, "");
  s = s.replace(/<script\b[^>]*>[\s\S]*?<\/script>/gi, "");
  s = s.replace(/<!--[\s\S]*?-->/g, "");
  // Trim trailing gmail_quote / yahoo_quoted / blockquote reply history
  const quoteCut = s.search(/<div[^>]+class=["'][^"']*(?:gmail_quote|gmail_extra|yahoo_quoted)[^"']*["']/i);
  if (quoteCut > 40) {
    s = s.slice(0, quoteCut);
  }
  // Convert links cleanly to Markdown when label is readable and distinct from URL
  s = s.replace(
    /<a\b[^>]*href=["']([^"']+)["'][^>]*>([\s\S]*?)<\/a>/gi,
    (_, href, inner) => {
      const label = decodeHtmlEntities(inner.replace(/<[^>]+>/g, "")).replace(/\s+/g, " ").trim();
      const url = decodeHtmlEntities(href).trim();
      if (!url || url.startsWith("javascript:") || url.startsWith("mailto:")) {
        return label || url.replace(/^mailto:/i, "");
      }
      if (!label || label === url || label.length > 140) return url;
      return `[${label}](${url})`;
    }
  );
  // Preserve structural breaks
  s = s.replace(/<br\s*\/?>/gi, "\n");
  s = s.replace(/<\/(?:p|div|tr|h[1-6]|section|article|header|footer|blockquote)>/gi, "\n");
  s = s.replace(/<li\b[^>]*>/gi, "\n- ");
  s = s.replace(/<\/li>/gi, "");
  s = s.replace(/<\/(?:td|th)>/gi, " | ");
  // Strip remaining tags
  s = s.replace(/<[^>]+>/g, "");
  s = decodeHtmlEntities(s);
  return s;
}

export function unwrapPlainTextParagraphs(text) {
  if (!text) return "";
  const paragraphs = String(text).split(/\n{2,}/);
  const isStructuralStart = (line) => {
    if (!line) return true;
    if (/^[ \t]{2,}/.test(line)) return true;
    const t = line.trimStart();
    if (/^(?:[-*•–—>]|#{1,6}\s|\d+[.)]\s)/.test(t)) return true;
    if (/^[A-Za-z][A-Za-z0-9 _-]{1,22}:\s/.test(t)) return true;
    return false;
  };
  return paragraphs
    .map((para) => {
      const lines = para.split("\n");
      if (lines.length <= 1) return para.trim();
      let acc = lines[0].replace(/[ \t]+$/g, "");
      let prevLen = acc.length;
      let prevSoft = /[ \t]$/.test(lines[0]);
      for (let i = 1; i < lines.length; i++) {
        const rawCur = lines[i];
        const cur = rawCur.replace(/[ \t]+$/g, "");
        const curTrim = cur.trimStart();
        const prevEndsColon = acc.endsWith(":");
        const shouldJoin =
          curTrim.length > 0 &&
          !isStructuralStart(cur) &&
          !prevEndsColon &&
          (prevSoft || prevLen >= 52);
        if (shouldJoin) {
          acc += " " + curTrim;
          prevLen = curTrim.length;
        } else {
          acc += "\n" + cur;
          prevLen = cur.length;
        }
        prevSoft = /[ \t]$/.test(rawCur);
      }
      return acc.trim();
    })
    .filter((p) => p.length > 0)
    .join("\n\n");
}

export function stripQuotedReply(text) {
  if (!text) return "";
  const lines = String(text).replace(/\r\n?/g, "\n").split("\n");
  const out = [];
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const trimmed = line.trim();
    // Common quoted-reply headers: "On Mon, Dec 12, 2026 at 3:14 PM Alice <...> wrote:"
    if (
      i > 0 &&
      (/^On\s+.+wrote:\s*$/i.test(trimmed) ||
        (/^On\s+.{8,}$/i.test(trimmed) &&
          i + 1 < lines.length &&
          /wrote:\s*$/i.test(lines[i + 1].trim())) ||
        /^-{3,}\s*Original Message\s*-{3,}$/i.test(trimmed) ||
        /^-{3,}\s*Forwarded message\s*-{3,}$/i.test(trimmed) ||
        /^_{5,}$/.test(trimmed) && i + 1 < lines.length && /^From:\s/i.test(lines[i + 1].trim()))
    ) {
      break;
    }
    // Outlook-style "From: ... / Sent: ... / To: ..." block
    if (
      i > 0 &&
      /^From:\s.+/.test(trimmed) &&
      i + 1 < lines.length &&
      /^(?:Sent|Date):\s.+/.test(lines[i + 1].trim())
    ) {
      break;
    }
    out.push(line);
  }
  // Drop trailing purely-quoted ">" lines
  while (out.length > 0 && /^>/.test(out[out.length - 1].trim())) {
    out.pop();
  }
  // Collapse excessive blank lines, unwrap RFC 72-col hard wraps, and cap length
  let cleaned = unwrapPlainTextParagraphs(
    out.join("\n").replace(/\n{3,}/g, "\n\n").trim()
  );
  if (cleaned.length > MAX_CLEAN_BODY_CHARS) {
    cleaned =
      cleaned.slice(0, MAX_CLEAN_BODY_CHARS).trimEnd() +
      "\n\n… (truncated — open Original HTML to view full message)";
  }
  return cleaned;
}

const GENERIC_MAIL_DOMAINS = new Set([
  "gmail.com",
  "googlemail.com",
  "yahoo.com",
  "outlook.com",
  "hotmail.com",
  "live.com",
  "icloud.com",
  "me.com",
  "proton.me",
  "protonmail.com",
]);

function domainOfEmail(addr) {
  const s = String(addr || "").trim().toLowerCase();
  const at = s.lastIndexOf("@");
  return at >= 0 ? s.slice(at + 1) : "";
}

function domainMatchesHost(host, aliasDomain) {
  if (!host || !aliasDomain) return false;
  return host === aliasDomain || host.endsWith("." + aliasDomain);
}

export function pickReplyFromAlias({
  sendAs = [],
  primaryEmail = "",
  from = "",
  to = "",
  cc = "",
  deliveredTo = "",
  xOriginalTo = "",
  listId = "",
}) {
  const aliases = (Array.isArray(sendAs) ? sendAs : [])
    .filter((a) => a && a.email)
    .map((a) => ({
      email: String(a.email).trim(),
      lower: String(a.email).trim().toLowerCase(),
      domain: domainOfEmail(a.email),
      isPrimary: Boolean(a.isPrimary),
      isDefault: Boolean(a.isDefault),
    }));
  const primaryLower = String(primaryEmail || "").trim().toLowerCase();
  const nonPrimary = aliases.filter((a) => !a.isPrimary && a.lower !== primaryLower);

  // 1. Exact match against a non-primary alias in X-Original-To, To, Cc, Delivered-To
  const toCcOrig = [
    ...extractEmailAddresses(xOriginalTo),
    ...extractEmailAddresses(to),
    ...extractEmailAddresses(cc),
  ];
  const deliveredList = extractEmailAddresses(deliveredTo);
  for (const c of [...toCcOrig, ...deliveredList]) {
    const hit = nonPrimary.find((a) => a.lower === c);
    if (hit) return hit.email;
  }

  // 2. Organizational/custom domain match (including subdomains like eecs.umich.edu -> umich.edu)
  //    against recipient headers (X-Original-To, To, Cc, List-Id)
  const customDomainAliases = aliases.filter(
    (a) => a.domain && !GENERIC_MAIL_DOMAINS.has(a.domain)
  );
  if (customDomainAliases.length > 0) {
    const listLow = String(listId || "").toLowerCase();
    for (const a of customDomainAliases) {
      if (
        toCcOrig.some((addr) => domainMatchesHost(domainOfEmail(addr), a.domain)) ||
        (listLow && listLow.includes(a.domain))
      ) {
        return a.email;
      }
    }
  }

  // 3. Exact match against any alias (including primary) explicitly in To/Cc
  for (const c of toCcOrig) {
    const hit = aliases.find((a) => a.lower === c);
    if (hit) return hit.email;
  }

  // 4. Organizational/custom domain match against From (e.g., Bcc'd via org list)
  if (customDomainAliases.length > 0) {
    const fromAddrs = extractEmailAddresses(from);
    for (const a of customDomainAliases) {
      if (fromAddrs.some((addr) => domainMatchesHost(domainOfEmail(addr), a.domain))) {
        return a.email;
      }
    }
  }

  // 5. Exact match against any alias in Delivered-To
  for (const c of deliveredList) {
    const hit = aliases.find((a) => a.lower === c);
    if (hit) return hit.email;
  }

  // 6. Default Send-As alias fallback
  const def = aliases.find((a) => a.isDefault) || aliases[0];
  return (def && def.email) || primaryEmail || "";
}

function getHeader(headers, name) {
  if (!Array.isArray(headers)) return "";
  const target = name.toLowerCase();
  const h = headers.find((x) => x && String(x.name || "").toLowerCase() === target);
  return h ? String(h.value || "").trim() : "";
}

function extractEmailAddresses(headerVal) {
  if (!headerVal) return [];
  const matches = String(headerVal).match(/[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}/g);
  return matches ? matches.map((m) => m.toLowerCase()) : [];
}

function encodeRfc2047(str) {
  if (!str) return "";
  if (/^[\x20-\x7e]*$/.test(str)) return str;
  return `=?UTF-8?B?${Buffer.from(str, "utf8").toString("base64")}?=`;
}

function sanitizeHeaderVal(s) {
  return String(s || "").replace(/[\r\n]+/g, " ").trim();
}

export function buildRfc2822Message({
  from,
  to,
  cc,
  subject,
  body,
  inReplyTo,
  references,
}) {
  const headers = [];
  if (from) headers.push(`From: ${sanitizeHeaderVal(from)}`);
  headers.push(`To: ${sanitizeHeaderVal(to)}`);
  if (cc && cc.trim()) headers.push(`Cc: ${sanitizeHeaderVal(cc)}`);
  headers.push(`Subject: ${encodeRfc2047(sanitizeHeaderVal(subject))}`);
  if (inReplyTo && inReplyTo.trim()) {
    headers.push(`In-Reply-To: ${sanitizeHeaderVal(inReplyTo)}`);
  }
  if (references && references.trim()) {
    headers.push(`References: ${sanitizeHeaderVal(references)}`);
  }
  headers.push("MIME-Version: 1.0");
  headers.push('Content-Type: text/plain; charset="UTF-8"');
  headers.push("Content-Transfer-Encoding: base64");
  const bodyB64 = Buffer.from(String(body || ""), "utf8")
    .toString("base64")
    .replace(/.{76}/g, "$&\r\n");
  return headers.join("\r\n") + "\r\n\r\n" + bodyB64;
}

function walkMimeParts(part, acc) {
  if (!part) return;
  const mime = String(part.mimeType || "").toLowerCase();
  const filename = String(part.filename || "").trim();
  const body = part.body || {};

  if (filename && body.attachmentId) {
    acc.attachments.push({
      att_id: String(body.attachmentId),
      filename,
      mime_type: mime || "application/octet-stream",
      size: Number(body.size || 0),
    });
  } else if (mime === "text/plain" && body.data) {
    acc.plainParts.push(base64UrlDecode(body.data).toString("utf8"));
  } else if (mime === "text/html" && body.data) {
    acc.htmlParts.push(base64UrlDecode(body.data).toString("utf8"));
  }

  if (Array.isArray(part.parts)) {
    for (const child of part.parts) {
      walkMimeParts(child, acc);
    }
  }
}

export function isPrimaryInboxLabels(labels) {
  if (!Array.isArray(labels)) return false;
  if (!labels.includes("INBOX")) return false;
  if (!PRIMARY_ONLY) return true;
  if (labels.includes("CATEGORY_PERSONAL") || labels.includes("STARRED")) {
    return true;
  }
  const hasOtherCategory =
    labels.includes("CATEGORY_PROMOTIONS") ||
    labels.includes("CATEGORY_SOCIAL") ||
    labels.includes("CATEGORY_UPDATES") ||
    labels.includes("CATEGORY_FORUMS");
  return !hasOtherCategory;
}

export function parsePubsubPushBody(rawBody) {
  let outer;
  try {
    outer = typeof rawBody === "string" ? JSON.parse(rawBody) : rawBody;
  } catch {
    throw new Error("Invalid Pub/Sub JSON payload");
  }
  const b64 = outer && outer.message && outer.message.data;
  if (!b64 || typeof b64 !== "string") {
    throw new Error("Missing Pub/Sub message.data");
  }
  const decodedStr = base64UrlDecode(b64).toString("utf8");
  let inner;
  try {
    inner = JSON.parse(decodedStr);
  } catch {
    throw new Error("Invalid base64 Gmail push payload");
  }
  return {
    emailAddress: String((inner && inner.emailAddress) || "").trim(),
    historyId: String((inner && inner.historyId) || "").trim(),
    messageId: String((outer && outer.message && outer.message.messageId) || ""),
  };
}

export function createGmailClient({ dataDir, logInfo, logErr }) {
  const storePath = path.join(dataDir, "gmail-oauth.json");
  const cacheDir = path.join(dataDir, "mail-cache");
  fs.mkdirSync(cacheDir, { recursive: true });

  let state = {
    clientId: process.env.COCYRUS_GMAIL_CLIENT_ID || "",
    clientSecret: process.env.COCYRUS_GMAIL_CLIENT_SECRET || "",
    refreshToken: "",
    accessToken: "",
    accessTokenExpiresAt: 0,
    email: "",
    sendAs: [],
    historyId: "",
    lastSyncAt: 0,
    snoozedLabelId: "",
    totalInboxEstimate: 0,
    pubsubTopic: "",
    pushToken: "",
    watchExpiration: 0,
    lastPushAt: 0,
    watchError: "",
  };

  function loadStore() {
    try {
      if (fs.existsSync(storePath)) {
        const raw = JSON.parse(fs.readFileSync(storePath, "utf8"));
        if (raw && typeof raw === "object") {
          state = {
            ...state,
            ...raw,
            clientId: raw.clientId || process.env.COCYRUS_GMAIL_CLIENT_ID || "",
            clientSecret: raw.clientSecret || process.env.COCYRUS_GMAIL_CLIENT_SECRET || "",
          };
        }
      }
    } catch (err) {
      if (logErr) logErr(`Failed loading gmail-oauth.json: ${err.message}`);
    }
    if (!state.pushToken) {
      state.pushToken = crypto.randomBytes(24).toString("hex");
      if (fs.existsSync(storePath)) saveStore();
    }
  }

  function saveStore() {
    try {
      writeFileAtomic(storePath, JSON.stringify(state, null, 2) + "\n", 0o600);
    } catch (err) {
      if (logErr) logErr(`Failed saving gmail-oauth.json: ${err.message}`);
    }
  }

  loadStore();

  let refreshPromise = null;
  const oauthStates = new Map(); // state -> { redirectUri, createdAt }

  function isConfigured() {
    return Boolean(state.clientId && state.clientSecret);
  }

  function isConnected() {
    return Boolean(state.clientId && state.clientSecret && state.refreshToken);
  }

  function status() {
    if (!state.pushToken) {
      state.pushToken = crypto.randomBytes(24).toString("hex");
      saveStore();
    }
    const watchExpiration = Number(state.watchExpiration || 0);
    const watchActive = Boolean(
      isConnected() && state.pubsubTopic && watchExpiration > Date.now()
    );
    return {
      configured: isConfigured(),
      connected: isConnected(),
      hasClientId: Boolean(state.clientId),
      clientIdPreview: state.clientId
        ? state.clientId.slice(0, 12) + "…"
        : "",
      email: state.email || "",
      sendAs: Array.isArray(state.sendAs) ? state.sendAs : [],
      historyId: state.historyId || "",
      lastSyncAt: state.lastSyncAt || 0,
      totalInboxEstimate: state.totalInboxEstimate || 0,
      pubsubTopic: state.pubsubTopic || "",
      pushToken: state.pushToken || "",
      watchExpiration,
      watchActive,
      lastPushAt: Number(state.lastPushAt || 0),
      watchError: state.watchError || "",
    };
  }

  function savePushConfig({ pubsubTopic = "", regenerateToken = false } = {}) {
    const cleanTopic = String(pubsubTopic || "").trim();
    if (cleanTopic && !/^projects\/[^/\s]+\/topics\/[^/\s]+$/.test(cleanTopic)) {
      throw new Error(
        "Pub/Sub topic must have the format projects/<project-id>/topics/<topic-name>"
      );
    }
    state.pubsubTopic = cleanTopic;
    state.watchExpiration = 0;
    state.watchError = "";
    if (regenerateToken || !state.pushToken) {
      state.pushToken = crypto.randomBytes(24).toString("hex");
    }
    saveStore();
    return status();
  }

  function verifyPushToken(candidate) {
    if (!state.pushToken || typeof candidate !== "string" || !candidate) return false;
    const a = Buffer.from(state.pushToken, "utf8");
    const b = Buffer.from(candidate, "utf8");
    if (a.length !== b.length) return false;
    return crypto.timingSafeEqual(a, b);
  }

  function handlePushPayload(rawBody) {
    const parsed = parsePubsubPushBody(rawBody);
    if (
      state.email &&
      parsed.emailAddress &&
      parsed.emailAddress.toLowerCase() !== state.email.toLowerCase()
    ) {
      return { ignored: true, reason: "email mismatch", ...parsed };
    }
    state.lastPushAt = Date.now();
    saveStore();
    return { ignored: false, ...parsed };
  }

  function saveCredentials({ clientId, clientSecret }) {
    if (typeof clientId === "string" && clientId.trim()) {
      state.clientId = clientId.trim();
    }
    if (typeof clientSecret === "string" && clientSecret.trim()) {
      state.clientSecret = clientSecret.trim();
    }
    saveStore();
    return status();
  }

  function beginOAuth({ redirectUri }) {
    if (!isConfigured()) {
      throw new Error("Save Google OAuth Client ID and Client Secret first.");
    }
    const now = Date.now();
    for (const [k, v] of oauthStates) {
      if (now - v.createdAt > 15 * 60 * 1000) oauthStates.delete(k);
    }
    const st = crypto.randomBytes(24).toString("hex");
    oauthStates.set(st, { redirectUri, createdAt: now });
    const params = new URLSearchParams({
      client_id: state.clientId,
      redirect_uri: redirectUri,
      response_type: "code",
      scope: GMAIL_SCOPES,
      access_type: "offline",
      prompt: "consent",
      include_granted_scopes: "true",
      state: st,
    });
    return `${GOOGLE_AUTH_URL}?${params.toString()}`;
  }

  async function completeOAuth({ code, stateToken }) {
    const entry = oauthStates.get(stateToken);
    if (!entry) {
      throw new Error("Invalid or expired OAuth state parameter.");
    }
    oauthStates.delete(stateToken);
    const body = new URLSearchParams({
      code,
      client_id: state.clientId,
      client_secret: state.clientSecret,
      redirect_uri: entry.redirectUri,
      grant_type: "authorization_code",
    });
    const resp = await fetch(GOOGLE_TOKEN_URL, {
      method: "POST",
      headers: { "Content-Type": "application/x-www-form-urlencoded" },
      body: body.toString(),
    });
    const data = await resp.json();
    if (!resp.ok || data.error) {
      throw new Error(data.error_description || data.error || `Token exchange failed (${resp.status})`);
    }
    state.accessToken = data.access_token || "";
    state.accessTokenExpiresAt = Date.now() + Math.max(60, Number(data.expires_in || 3600)) * 1000;
    if (data.refresh_token) {
      state.refreshToken = data.refresh_token;
    }
    saveStore();

    // Hydrate profile, Send-As aliases, and snoozed label
    await refreshAccountMetadata();
    return status();
  }

  async function getAccessToken() {
    if (!isConnected()) throw new Error("Gmail is not connected.");
    if (state.accessToken && Date.now() < state.accessTokenExpiresAt - 60_000) {
      return state.accessToken;
    }
    if (refreshPromise) return refreshPromise;
    refreshPromise = (async () => {
      try {
        const body = new URLSearchParams({
          client_id: state.clientId,
          client_secret: state.clientSecret,
          refresh_token: state.refreshToken,
          grant_type: "refresh_token",
        });
        const resp = await fetch(GOOGLE_TOKEN_URL, {
          method: "POST",
          headers: { "Content-Type": "application/x-www-form-urlencoded" },
          body: body.toString(),
        });
        const data = await resp.json();
        if (!resp.ok || data.error) {
          throw new Error(
            data.error_description || data.error || `Token refresh failed (${resp.status})`
          );
        }
        state.accessToken = data.access_token;
        state.accessTokenExpiresAt =
          Date.now() + Math.max(60, Number(data.expires_in || 3600)) * 1000;
        saveStore();
        return state.accessToken;
      } finally {
        refreshPromise = null;
      }
    })();
    return refreshPromise;
  }

  let quotaPauseUntil = 0;

  function isQuotaError(statusCode, bodyText) {
    if (statusCode === 429) return true;
    if (statusCode === 403 && bodyText) {
      const low = bodyText.toLowerCase();
      return (
        low.includes("quota exceeded") ||
        low.includes("ratelimitexceeded") ||
        low.includes("userratelimitexceeded") ||
        low.includes("rate limit")
      );
    }
    return false;
  }

  async function gmailFetch(endpoint, opts = {}, attempt = 0) {
    if (quotaPauseUntil > Date.now()) {
      await new Promise((r) => setTimeout(r, quotaPauseUntil - Date.now()));
    }
    const token = await getAccessToken();
    const url = endpoint.startsWith("http") ? endpoint : `${GMAIL_API}${endpoint}`;
    const resp = await fetch(url, {
      ...opts,
      headers: {
        Authorization: `Bearer ${token}`,
        ...(opts.body ? { "Content-Type": "application/json" } : {}),
        ...(opts.headers || {}),
      },
    });
    if (resp.status === 401 && attempt === 0) {
      state.accessToken = "";
      state.accessTokenExpiresAt = 0;
      return gmailFetch(endpoint, opts, 1);
    }
    const text = await resp.text();
    let json = null;
    try {
      json = text ? JSON.parse(text) : null;
    } catch {}
    if (!resp.ok) {
      if (isQuotaError(resp.status, text) && attempt < 5) {
        const retryAfterHdr = Number(resp.headers.get("retry-after") || 0);
        const baseWait =
          retryAfterHdr > 0
            ? retryAfterHdr * 1000
            : Math.min(65_000, 12_000 * Math.pow(2, attempt));
        const waitMs = baseWait + Math.floor(Math.random() * 1500);
        quotaPauseUntil = Math.max(quotaPauseUntil, Date.now() + waitMs);
        if (logInfo) {
          logInfo(
            `Gmail quota limit hit (HTTP ${resp.status}), pausing ${Math.round(waitMs / 1000)}s (attempt ${attempt + 1}/5)`
          );
        }
        await new Promise((r) => setTimeout(r, waitMs));
        return gmailFetch(endpoint, opts, attempt + 1);
      }
      if (resp.status >= 500 && attempt < 4) {
        const waitMs = Math.min(8000, 400 * Math.pow(2, attempt) + Math.floor(Math.random() * 250));
        await new Promise((r) => setTimeout(r, waitMs));
        return gmailFetch(endpoint, opts, attempt + 1);
      }
      const err = new Error(
        (json && json.error && json.error.message) || text || `Gmail HTTP ${resp.status}`
      );
      err.status = resp.status;
      throw err;
    }
    return json;
  }

  async function startWatch() {
    if (!isConnected()) throw new Error("Gmail is not connected.");
    if (!state.pubsubTopic) throw new Error("No Google Cloud Pub/Sub topic configured.");
    try {
      const res = await gmailFetch("/watch", {
        method: "POST",
        body: JSON.stringify({
          topicName: state.pubsubTopic,
          labelIds: ["INBOX", "SENT"],
          labelFilterBehavior: "INCLUDE",
        }),
      });
      state.watchExpiration = Number((res && res.expiration) || 0);
      state.watchError = "";
      if (!state.historyId && res && res.historyId) {
        state.historyId = String(res.historyId);
      }
      saveStore();
      if (logInfo) {
        logInfo(
          `Gmail push watch active on ${state.pubsubTopic} (expires ${new Date(state.watchExpiration).toISOString()})`
        );
      }
      return status();
    } catch (err) {
      state.watchExpiration = 0;
      state.watchError = err.message || "Failed starting Gmail watch";
      saveStore();
      throw err;
    }
  }

  async function stopWatch() {
    if (isConnected()) {
      try {
        await gmailFetch("/stop", { method: "POST" });
      } catch (err) {
        if (logInfo) logInfo(`Gmail stopWatch ignored error: ${err.message}`);
      }
    }
    state.watchExpiration = 0;
    state.watchError = "";
    saveStore();
    return status();
  }

  async function refreshAccountMetadata() {
    const prof = await gmailFetch("/profile");
    state.email = prof.emailAddress || state.email;
    if (!state.historyId && prof.historyId) {
      state.historyId = String(prof.historyId);
    }
    // Fetch Send-As aliases (optional — fallback to primary email if scope unavailable)
    try {
      const sa = await gmailFetch("/settings/sendAs");
      const list = Array.isArray(sa.sendAs) ? sa.sendAs : [];
      state.sendAs = list
        .filter((x) => !x.verificationStatus || x.verificationStatus === "accepted")
        .map((x) => ({
          email: String(x.sendAsEmail || ""),
          displayName: String(x.displayName || ""),
          isDefault: Boolean(x.isDefault),
          isPrimary: Boolean(x.isPrimary),
          replyToAddress: String(x.replyToAddress || ""),
        }))
        .filter((x) => x.email);
    } catch (err) {
      if (logInfo) logInfo(`Send-As list fallback to primary email: ${err.message}`);
      if (state.email) {
        state.sendAs = [
          {
            email: state.email,
            displayName: "",
            isDefault: true,
            isPrimary: true,
            replyToAddress: "",
          },
        ];
      }
    }
    // Ensure cocyrus/snoozed label exists
    try {
      const labelsRes = await gmailFetch("/labels");
      const labels = Array.isArray(labelsRes.labels) ? labelsRes.labels : [];
      const found = labels.find(
        (l) => String(l.name || "").toLowerCase() === SNOOZED_LABEL_NAME.toLowerCase()
      );
      if (found) {
        state.snoozedLabelId = found.id;
      } else {
        const created = await gmailFetch("/labels", {
          method: "POST",
          body: JSON.stringify({
            name: SNOOZED_LABEL_NAME,
            labelListVisibility: "labelShow",
            messageListVisibility: "hide",
          }),
        });
        state.snoozedLabelId = created.id || "";
      }
    } catch (err) {
      if (logInfo) logInfo(`Could not ensure ${SNOOZED_LABEL_NAME} label: ${err.message}`);
    }
    saveStore();
  }

  function disconnect({ clearCredentials = false } = {}) {
    state.refreshToken = "";
    state.accessToken = "";
    state.accessTokenExpiresAt = 0;
    state.email = "";
    state.sendAs = [];
    state.historyId = "";
    state.lastSyncAt = 0;
    state.snoozedLabelId = "";
    state.totalInboxEstimate = 0;
    state.watchExpiration = 0;
    state.watchError = "";
    if (clearCredentials) {
      state.clientId = "";
      state.clientSecret = "";
      state.pubsubTopic = "";
    }
    saveStore();
    return status();
  }

  function pickDeliveredAlias(headers) {
    return pickReplyFromAlias({
      sendAs: state.sendAs,
      primaryEmail: state.email,
      from: getHeader(headers, "From"),
      to: getHeader(headers, "To"),
      cc: getHeader(headers, "Cc"),
      deliveredTo: getHeader(headers, "Delivered-To"),
      xOriginalTo: getHeader(headers, "X-Original-To"),
      listId: getHeader(headers, "List-Id"),
    });
  }

  function parseThread(rawThread) {
    const threadId = String(rawThread.id || "");
    const rawMsgs = Array.isArray(rawThread.messages) ? rawThread.messages : [];
    const parsedMsgs = [];
    let threadUnread = false;
    let threadInInbox = false;
    let threadSubject = "";
    let latestDateMs = 0;
    let latestFrom = "";
    let latestTo = "";
    let latestCc = "";
    let latestDeliveredTo = "";
    let latestMsgId = "";
    let latestRfcMsgId = "";
    let anyHtml = false;

    for (const m of rawMsgs) {
      const msgId = String(m.id || "");
      const labels = Array.isArray(m.labelIds) ? m.labelIds : [];
      if (labels.includes("TRASH") || labels.includes("SPAM") || labels.includes("DRAFT")) {
        continue;
      }
      const unread = labels.includes("UNREAD");
      const inInbox = isPrimaryInboxLabels(labels);
      if (unread) threadUnread = true;
      if (inInbox) threadInInbox = true;

      const payload = m.payload || {};
      const headers = payload.headers || [];
      const subject = getHeader(headers, "Subject") || "(No subject)";
      if (!threadSubject) threadSubject = subject;
      const from = getHeader(headers, "From");
      const to = getHeader(headers, "To");
      const cc = getHeader(headers, "Cc");
      const rfcMsgId = getHeader(headers, "Message-ID");
      const deliveredTo = pickDeliveredAlias(headers);
      const internalMs = Number(m.internalDate || 0);
      const headerDateMs = Date.parse(getHeader(headers, "Date") || "");
      const dateMs = internalMs > 0 ? internalMs : Number.isFinite(headerDateMs) ? headerDateMs : Date.now();

      const acc = { plainParts: [], htmlParts: [], attachments: [] };
      walkMimeParts(payload, acc);

      const rawHtml = acc.htmlParts.join("\n").trim();
      let hasHtml = false;
      if (rawHtml) {
        hasHtml = true;
        anyHtml = true;
        try {
          const htmlFile = path.join(cacheDir, `${msgId.replace(/[^a-zA-Z0-9_-]/g, "")}.html`);
          if (!fs.existsSync(htmlFile)) {
            writeFileAtomic(htmlFile, rawHtml, 0o600);
          }
        } catch {}
      }

      const rawPlain = acc.plainParts.join("\n").trim();
      const baseText = rawPlain || (rawHtml ? htmlToCleanText(rawHtml) : String(m.snippet || ""));
      const cleanBody = stripQuotedReply(baseText) || String(m.snippet || "").trim();

      if (dateMs >= latestDateMs) {
        latestDateMs = dateMs;
        latestFrom = from;
        latestTo = to;
        latestCc = cc;
        latestDeliveredTo = deliveredTo;
        latestMsgId = msgId;
        latestRfcMsgId = rfcMsgId;
      }

      parsedMsgs.push({
        messageId: msgId,
        rfcMessageId: rfcMsgId,
        subject,
        from,
        to,
        cc,
        deliveredTo,
        dateMs,
        unread,
        inInbox,
        hasHtml,
        body: cleanBody,
        attachments: acc.attachments,
      });
    }

    parsedMsgs.sort((a, b) => a.dateMs - b.dateMs);

    return {
      threadId,
      historyId: String(rawThread.historyId || ""),
      subject: threadSubject || "(No subject)",
      from: latestFrom,
      to: latestTo,
      cc: latestCc,
      deliveredTo: latestDeliveredTo,
      dateMs: latestDateMs,
      unread: threadUnread,
      inInbox: threadInInbox,
      hasHtml: anyHtml,
      latestMessageId: latestMsgId,
      latestRfcMessageId: latestRfcMsgId,
      messageCount: parsedMsgs.length,
      messages: parsedMsgs,
    };
  }

  async function listAllInboxThreadIds() {
    if (!state.email || !Array.isArray(state.sendAs) || state.sendAs.length === 0) {
      try {
        await refreshAccountMetadata();
      } catch (err) {
        if (logInfo) logInfo(`Account metadata refresh skipped: ${err.message}`);
      }
    }
    const ids = [];
    let pageToken = "";
    let resultSizeEstimate = 0;
    do {
      const qs = new URLSearchParams({
        maxResults: "500",
      });
      if (PRIMARY_ONLY) {
        qs.set("q", "in:inbox category:primary");
      } else {
        qs.set("labelIds", "INBOX");
      }
      if (pageToken) qs.set("pageToken", pageToken);
      const res = await gmailFetch(`/threads?${qs.toString()}`);
      if (res.resultSizeEstimate && resultSizeEstimate === 0) {
        resultSizeEstimate = Number(res.resultSizeEstimate);
      }
      if (Array.isArray(res.threads)) {
        for (const t of res.threads) {
          if (t && t.id) {
            ids.push(String(t.id));
            if (ids.length >= MAX_INBOX_SYNC_THREADS) break;
          }
        }
      }
      pageToken =
        ids.length >= MAX_INBOX_SYNC_THREADS ? "" : res.nextPageToken || "";
    } while (pageToken);
    state.totalInboxEstimate = ids.length || resultSizeEstimate;
    saveStore();
    return ids;
  }

  async function fetchThread(threadId) {
    const raw = await gmailFetch(`/threads/${encodeURIComponent(threadId)}?format=full`);
    return parseThread(raw);
  }

  async function fetchThreadsBatch(
    threadIds,
    { concurrency = 3, batchSize = 25, minIntervalMs = 110, onBatch } = {}
  ) {
    const all = [];
    let idx = 0;
    let failedCount = 0;
    let pendingBatch = [];
    let nextSlotAt = 0;

    async function paceRequest() {
      if (minIntervalMs <= 0) return;
      const now = Date.now();
      const target = Math.max(now, nextSlotAt);
      nextSlotAt = target + minIntervalMs;
      const wait = target - now;
      if (wait > 0) await new Promise((r) => setTimeout(r, wait));
    }

    async function flushBatch() {
      if (pendingBatch.length === 0) return;
      const chunk = pendingBatch;
      pendingBatch = [];
      if (onBatch) await onBatch(chunk);
    }

    async function worker() {
      while (idx < threadIds.length) {
        const myIdx = idx++;
        const tid = threadIds[myIdx];
        try {
          await paceRequest();
          const parsed = await fetchThread(tid);
          all.push(parsed);
          pendingBatch.push(parsed);
          if (pendingBatch.length >= batchSize) {
            await flushBatch();
          }
        } catch (err) {
          if (err && err.status === 404) {
            // Thread deleted in Gmail between list and fetch
            continue;
          }
          failedCount++;
          if (logErr) logErr(`Failed fetching thread ${tid}: ${err.message}`);
        }
      }
    }

    const workers = [];
    for (let i = 0; i < Math.min(concurrency, Math.max(1, threadIds.length)); i++) {
      workers.push(worker());
    }
    await Promise.all(workers);
    await flushBatch();
    return { fetchedCount: all.length, failedCount };
  }

  async function getCurrentProfileHistoryId() {
    const prof = await gmailFetch("/profile");
    if (prof.emailAddress) state.email = prof.emailAddress;
    return String(prof.historyId || "");
  }

  function recordSyncComplete(historyId) {
    if (historyId) state.historyId = String(historyId);
    state.lastSyncAt = Date.now();
    saveStore();
  }

  async function fetchHistoryDelta() {
    if (!state.historyId) {
      return { needFullSync: true, threadIds: [], historyId: "" };
    }
    const touched = new Set();
    let pageToken = "";
    let latestHistoryId = state.historyId;
    try {
      do {
        const qs = new URLSearchParams({
          startHistoryId: state.historyId,
          maxResults: "500",
        });
        for (const ht of ["messageAdded", "messageDeleted", "labelAdded", "labelRemoved"]) {
          qs.append("historyTypes", ht);
        }
        if (pageToken) qs.set("pageToken", pageToken);
        const res = await gmailFetch(`/history?${qs.toString()}`);
        if (res.historyId) latestHistoryId = String(res.historyId);
        if (Array.isArray(res.history)) {
          for (const h of res.history) {
            for (const key of [
              "messagesAdded",
              "messagesDeleted",
              "labelsAdded",
              "labelsRemoved",
            ]) {
              const arr = h[key];
              if (Array.isArray(arr)) {
                for (const item of arr) {
                  const tid = item && item.message && item.message.threadId;
                  if (tid) touched.add(String(tid));
                }
              }
            }
          }
        }
        pageToken = res.nextPageToken || "";
      } while (pageToken);
      return {
        needFullSync: false,
        threadIds: Array.from(touched),
        historyId: latestHistoryId,
      };
    } catch (err) {
      if (err && err.status === 404) {
        return { needFullSync: true, threadIds: [], historyId: "" };
      }
      throw err;
    }
  }

  async function modifyThreadLabels(threadId, { addLabelIds = [], removeLabelIds = [] }) {
    const body = {};
    if (addLabelIds.length > 0) body.addLabelIds = addLabelIds;
    if (removeLabelIds.length > 0) body.removeLabelIds = removeLabelIds;
    if (Object.keys(body).length === 0) return;
    await gmailFetch(`/threads/${encodeURIComponent(threadId)}/modify`, {
      method: "POST",
      body: JSON.stringify(body),
    });
  }

  async function archiveThread(threadId) {
    await modifyThreadLabels(threadId, { removeLabelIds: ["INBOX"] });
  }

  async function unarchiveThread(threadId) {
    const removeLabelIds = state.snoozedLabelId ? [state.snoozedLabelId] : [];
    await modifyThreadLabels(threadId, { addLabelIds: ["INBOX"], removeLabelIds });
  }

  async function snoozeThread(threadId) {
    const addLabelIds = state.snoozedLabelId ? [state.snoozedLabelId] : [];
    await modifyThreadLabels(threadId, { removeLabelIds: ["INBOX"], addLabelIds });
  }

  async function setThreadUnread(threadId, unread) {
    if (unread) {
      await modifyThreadLabels(threadId, { addLabelIds: ["UNREAD"] });
    } else {
      await modifyThreadLabels(threadId, { removeLabelIds: ["UNREAD"] });
    }
  }

  function formatFromWithSendAs(fromEmail) {
    const target = String(fromEmail || "").trim().toLowerCase();
    const list = state.sendAs || [];
    const match =
      list.find((a) => a.email.toLowerCase() === target) ||
      list.find((a) => a.isDefault) ||
      list[0];
    if (!match) return fromEmail || state.email || "";
    if (match.displayName) {
      const dn = match.displayName.replace(/"/g, '\\"');
      return `"${dn}" <${match.email}>`;
    }
    return match.email;
  }

  async function sendEmail({
    from,
    to,
    cc,
    subject,
    body,
    threadId,
    inReplyTo,
    references,
  }) {
    if (!to || !String(to).trim()) {
      throw new Error("Recipient (To) is required.");
    }
    const formattedFrom = formatFromWithSendAs(from);
    const rfc = buildRfc2822Message({
      from: formattedFrom,
      to,
      cc,
      subject: subject || "(No subject)",
      body: body || "",
      inReplyTo,
      references,
    });
    const payload = { raw: base64UrlEncode(rfc) };
    if (threadId && String(threadId).trim()) {
      payload.threadId = String(threadId).trim();
    }
    const sent = await gmailFetch("/messages/send", {
      method: "POST",
      body: JSON.stringify(payload),
    });
    let updatedThread = null;
    if (sent && sent.threadId) {
      try {
        updatedThread = await fetchThread(sent.threadId);
      } catch {}
    }
    return {
      messageId: String((sent && sent.id) || ""),
      threadId: String((sent && sent.threadId) || threadId || ""),
      thread: updatedThread,
    };
  }

  async function getMessageHtml(messageId) {
    const safeId = String(messageId || "").replace(/[^a-zA-Z0-9_-]/g, "");
    if (!safeId) throw new Error("Invalid messageId");
    const htmlFile = path.join(cacheDir, `${safeId}.html`);
    if (fs.existsSync(htmlFile)) {
      return fs.readFileSync(htmlFile, "utf8");
    }
    // Cache miss: fetch message directly from Gmail
    const raw = await gmailFetch(`/messages/${encodeURIComponent(safeId)}?format=full`);
    const acc = { plainParts: [], htmlParts: [], attachments: [] };
    walkMimeParts(raw.payload || {}, acc);
    const html = acc.htmlParts.join("\n").trim();
    if (html) {
      try {
        writeFileAtomic(htmlFile, html, 0o600);
      } catch {}
      return html;
    }
    const plain = acc.plainParts.join("\n");
    const esc = plain
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;");
    return `<!doctype html><html><body style="font-family:system-ui,sans-serif;white-space:pre-wrap;padding:16px;line-height:1.5">${esc}</body></html>`;
  }

  async function getAttachment(messageId, attachmentId) {
    const res = await gmailFetch(
      `/messages/${encodeURIComponent(messageId)}/attachments/${encodeURIComponent(attachmentId)}`
    );
    return base64UrlDecode(res.data || "");
  }

  return {
    status,
    isConfigured,
    isConnected,
    saveCredentials,
    savePushConfig,
    verifyPushToken,
    handlePushPayload,
    startWatch,
    stopWatch,
    beginOAuth,
    completeOAuth,
    disconnect,
    refreshAccountMetadata,
    listAllInboxThreadIds,
    fetchThread,
    fetchThreadsBatch,
    getCurrentProfileHistoryId,
    recordSyncComplete,
    fetchHistoryDelta,
    archiveThread,
    unarchiveThread,
    snoozeThread,
    setThreadUnread,
    sendEmail,
    getMessageHtml,
    getAttachment,
  };
}
