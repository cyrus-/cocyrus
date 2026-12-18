import {
  App,
  applyDocumentTheme,
  applyHostStyleVariables,
} from "@modelcontextprotocol/ext-apps";

const UNDO_SEND_SECONDS = 5;
const AUTOSAVE_DEBOUNCE_MS = 1200;

const ICON_MAIL = `<svg class="ed-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="5" width="18" height="14" rx="2"/><path d="m3 7 9 6 9-6"/></svg>`;
const ICON_REPLY = `<svg class="ed-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><polyline points="9 17 4 12 9 7"/><path d="M20 18v-2a4 4 0 0 0-4-4H4"/></svg>`;
const ICON_SEND = `<svg width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><line x1="22" y1="2" x2="11" y2="13"/><polygon points="22 2 15 22 11 13 2 9 22 2"/></svg>`;
const ICON_EXTERNAL = `<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6"/><polyline points="15 3 21 3 21 9"/><line x1="10" y1="14" x2="21" y2="3"/></svg>`;

const state = {
  phase: "loading", // loading | draft | sending | sent | discarded | missing
  blockId: "",
  uiToken: "",
  blockUrl: null,
  threadUrl: null,
  gmailConnected: true,
  gmailEmail: "",
  sendAs: [],
  threadContext: null,
  mailThreadId: "",
  // Editable fields
  from: "",
  to: "",
  cc: "",
  subject: "",
  body: "",
  showCc: false,
  fieldsExpanded: null, // null => auto (collapsed for replies, expanded for new emails)
  // Last saved snapshot (to detect dirty state)
  saved: { from: "", to: "", cc: "", subject: "", body: "" },
  saving: false,
  lastSavedAt: null,
  sentAt: null,
  error: "",
  confirmDiscard: false,
  countdownSec: 0,
  countdownTimer: null,
  autosaveTimer: null,
  hydratedLive: false,
  hostCaps: {},
};

const app = new App({ name: "Cocyrus Email Draft", version: "1.0.0" }, {});
const root = document.getElementById("root");

function isDirty() {
  return (
    state.from !== state.saved.from ||
    state.to !== state.saved.to ||
    state.cc !== state.saved.cc ||
    state.subject !== state.saved.subject ||
    state.body !== state.saved.body
  );
}

function snapshotSaved() {
  state.saved = {
    from: state.from,
    to: state.to,
    cc: state.cc,
    subject: state.subject,
    body: state.body,
  };
}

function formatTime(ts) {
  if (!ts) return "";
  try {
    return new Date(ts).toLocaleTimeString([], {
      hour: "numeric",
      minute: "2-digit",
    });
  } catch {
    return "";
  }
}

function parseToolPayload(result) {
  if (!result) return null;
  if (result.structuredContent && typeof result.structuredContent === "object") {
    return result.structuredContent;
  }
  const text = result.content?.[0]?.text;
  if (typeof text === "string") {
    try {
      return JSON.parse(text);
    } catch {
      return { error: text };
    }
  }
  return null;
}

function errorMessageFromResult(result, fallback) {
  const payload = parseToolPayload(result);
  if (payload && typeof payload === "object") {
    if (typeof payload.error === "string" && payload.error) return payload.error;
    if (typeof payload.message === "string" && payload.message) return payload.message;
  }
  const text = result?.content?.[0]?.text;
  if (typeof text === "string" && text.trim()) return text.trim();
  return fallback;
}

function escapeHtml(s) {
  return String(s ?? "")
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function isReplyDraft() {
  return Boolean(
    (state.threadContext && state.threadContext.thread_id) || state.mailThreadId
  );
}

function isFieldsExpanded() {
  if (state.fieldsExpanded !== null) return state.fieldsExpanded;
  return !isReplyDraft();
}

function shortRecipientLabel(raw) {
  const parts = String(raw || "")
    .split(",")
    .map((s) => s.trim())
    .filter(Boolean);
  if (parts.length === 0) return "(no recipient)";
  const first = parts[0];
  let name = first;
  const lt = first.indexOf("<");
  if (lt > 0) {
    const pre = first.slice(0, lt).trim().replace(/^"|"$/g, "");
    if (pre) name = pre;
  }
  return parts.length > 1 ? `${name} +${parts.length - 1}` : name;
}

function normalizeAliases() {
  const seen = new Set();
  const list = [];
  for (const raw of state.sendAs || []) {
    const email = String(raw?.email || "").trim();
    if (!email) continue;
    const key = email.toLowerCase();
    if (seen.has(key)) continue;
    seen.add(key);
    list.push({
      email,
      displayName: String(raw?.displayName || "").trim(),
      isDefault: Boolean(raw?.isDefault),
    });
  }
  if (state.gmailEmail && !seen.has(state.gmailEmail.toLowerCase())) {
    seen.add(state.gmailEmail.toLowerCase());
    list.push({ email: state.gmailEmail, displayName: "", isDefault: list.length === 0 });
  }
  if (state.from && !seen.has(state.from.toLowerCase())) {
    seen.add(state.from.toLowerCase());
    list.unshift({ email: state.from, displayName: "", isDefault: false });
  }
  return list;
}

function applyPayload(data, { fromLive = false } = {}) {
  if (!data || typeof data !== "object") return;
  if (data.block_id) state.blockId = String(data.block_id);
  if (data.ui_token) state.uiToken = String(data.ui_token);
  if (typeof data.block_url === "string" && data.block_url) {
    state.blockUrl = data.block_url;
  }
  if (typeof data.gmail_connected === "boolean") {
    state.gmailConnected = data.gmail_connected;
  }
  if (typeof data.gmail_email === "string") {
    state.gmailEmail = data.gmail_email;
  }
  if (Array.isArray(data.send_as)) {
    state.sendAs = data.send_as;
  }
  if (data.thread_context && typeof data.thread_context === "object") {
    state.threadContext = data.thread_context;
    if (data.thread_context.thread_url) {
      state.threadUrl = data.thread_context.thread_url;
    }
  }
  if (data.mail && typeof data.mail.thread_id === "string" && data.mail.thread_id) {
    state.mailThreadId = data.mail.thread_id;
  }
  if (typeof data.thread_url === "string" && data.thread_url) {
    state.threadUrl = data.thread_url;
  }

  const status = String(data.status || "draft");
  if (status === "sent") {
    state.phase = "sent";
    state.sentAt = data.sent_at || Date.now();
    if (typeof data.from_addr === "string") state.from = data.from_addr;
    if (typeof data.to_addrs === "string") state.to = data.to_addrs;
    if (typeof data.cc_addrs === "string") state.cc = data.cc_addrs;
    if (typeof data.subject === "string") state.subject = data.subject;
    if (typeof data.body === "string") state.body = data.body;
    if (state.cc) state.showCc = true;
    snapshotSaved();
    return;
  }
  if (status === "discarded") {
    state.phase = "discarded";
    return;
  }
  if (status === "missing") {
    state.phase = "missing";
    return;
  }

  // Only overwrite fields if not currently edited by the user
  if (!fromLive || !isDirty()) {
    const mail = data.mail || {};
    state.from =
      typeof mail.from_addr === "string"
        ? mail.from_addr
        : typeof data.from === "string"
          ? data.from
          : state.from;
    state.to =
      typeof mail.to_addrs === "string"
        ? mail.to_addrs
        : typeof data.to === "string"
          ? data.to
          : state.to;
    state.cc =
      typeof mail.cc_addrs === "string"
        ? mail.cc_addrs
        : typeof data.cc === "string"
          ? data.cc
          : state.cc;
    state.subject =
      typeof mail.subject === "string"
        ? mail.subject
        : typeof data.subject === "string"
          ? data.subject
          : state.subject;
    if (typeof data.body === "string") {
      state.body = data.body;
    }
    if (!state.from) {
      const aliases = normalizeAliases();
      const def = aliases.find((a) => a.isDefault) || aliases[0];
      if (def) state.from = def.email;
    }
    if (state.cc.trim()) state.showCc = true;
    snapshotSaved();
  }
  if (state.phase === "loading") {
    state.phase = "draft";
  }
}

function autoSizeTextarea() {
  const ta = root.querySelector(".ed-textarea");
  if (!ta) return;
  ta.style.height = "auto";
  ta.style.height = Math.max(120, ta.scrollHeight) + "px";
}

function clearAutosave() {
  if (state.autosaveTimer) {
    clearTimeout(state.autosaveTimer);
    state.autosaveTimer = null;
  }
}

function clearCountdown() {
  if (state.countdownTimer) {
    clearInterval(state.countdownTimer);
    state.countdownTimer = null;
  }
  state.countdownSec = 0;
}

function scheduleAutosave() {
  clearAutosave();
  if (state.phase !== "draft" || !state.blockId) return;
  state.autosaveTimer = setTimeout(() => {
    state.autosaveTimer = null;
    if (state.phase === "draft" && isDirty() && !state.saving) {
      void saveDraft({ explicit: false });
    }
  }, AUTOSAVE_DEBOUNCE_MS);
}

async function pushModelContext(label, text) {
  if (!state.hostCaps?.updateModelContext) return;
  try {
    await app.updateModelContext({
      content: [
        {
          type: "text",
          text,
          _meta: { "com.google.antigravity/ui": { label } },
        },
      ],
    });
  } catch {
    // Optional host capability; ignore errors silently
  }
}

async function saveDraft({ explicit = true } = {}) {
  clearAutosave();
  if (!state.blockId || state.phase !== "draft") return false;
  if (state.saving) return false;
  state.saving = true;
  state.error = "";
  const sentSnapshot = {
    from: state.from,
    to: state.to,
    cc: state.cc,
    subject: state.subject,
    body: state.body,
  };
  updateStatusUI();
  try {
    const res = await app.callServerTool({
      name: "app_save_email_draft",
      arguments: {
        block_id: state.blockId,
        ui_token: state.uiToken,
        ...sentSnapshot,
      },
    });
    if (res.isError) {
      state.error = errorMessageFromResult(res, "Could not save draft.");
      return false;
    }
    const payload = parseToolPayload(res);
    state.saved = sentSnapshot;
    state.lastSavedAt = (payload && payload.saved_at) || Date.now();
    if (explicit) {
      await pushModelContext(
        "Edited email draft",
        `User saved edits to email draft (${state.blockId}):\nFrom: ${sentSnapshot.from}\nTo: ${sentSnapshot.to}${sentSnapshot.cc ? `\nCc: ${sentSnapshot.cc}` : ""}\nSubject: ${sentSnapshot.subject}\n\n${sentSnapshot.body}`
      );
    }
    return true;
  } catch (err) {
    state.error = err?.message || "Failed to save draft.";
    return false;
  } finally {
    state.saving = false;
    updateStatusUI();
    if (state.phase === "draft" && isDirty() && !state.error) {
      scheduleAutosave();
    }
  }
}

function beginSendCountdown() {
  if (state.phase !== "draft" || !state.gmailConnected) return;
  if (!state.to.trim()) {
    state.fieldsExpanded = true;
    state.error = "Please enter a recipient in the To field before sending.";
    render();
    const toEl = root.querySelector("#ed-to");
    if (toEl) toEl.focus();
    return;
  }
  clearAutosave();
  state.error = "";
  state.confirmDiscard = false;
  state.phase = "sending";
  state.countdownSec = UNDO_SEND_SECONDS;
  render();

  state.countdownTimer = setInterval(() => {
    state.countdownSec -= 1;
    if (state.countdownSec <= 0) {
      clearCountdown();
      void executeSend();
    } else {
      updateCountdownLabel();
    }
  }, 1000);
}

function cancelSendCountdown() {
  clearCountdown();
  if (state.phase === "sending") {
    state.phase = "draft";
    render();
  }
}

async function executeSend() {
  clearCountdown();
  clearAutosave();
  state.phase = "sending";
  state.countdownSec = 0;
  state.error = "";
  render();
  try {
    const res = await app.callServerTool({
      name: "app_send_email_draft",
      arguments: {
        block_id: state.blockId,
        ui_token: state.uiToken,
        from: state.from,
        to: state.to,
        cc: state.cc,
        subject: state.subject,
        body: state.body,
      },
    });
    if (res.isError) {
      state.phase = "draft";
      state.error = errorMessageFromResult(res, "Failed to send email.");
      render();
      return;
    }
    const payload = parseToolPayload(res);
    snapshotSaved();
    state.phase = "sent";
    state.sentAt = (payload && payload.sent_at) || Date.now();
    if (payload && payload.thread_url) {
      state.threadUrl = payload.thread_url;
    }
    render();
    await pushModelContext(
      "Email sent",
      `User sent the email via Gmail:\nFrom: ${state.from}\nTo: ${state.to}${state.cc ? `\nCc: ${state.cc}` : ""}\nSubject: ${state.subject}\n\n${state.body}`
    );
  } catch (err) {
    state.phase = "draft";
    state.error = err?.message || "Failed to send email.";
    render();
  }
}

async function discardDraft() {
  clearAutosave();
  clearCountdown();
  if (!state.blockId) return;
  state.error = "";
  try {
    const res = await app.callServerTool({
      name: "app_discard_email_draft",
      arguments: {
        block_id: state.blockId,
        ui_token: state.uiToken,
      },
    });
    if (res.isError) {
      state.error = errorMessageFromResult(res, "Failed to discard draft.");
      state.confirmDiscard = false;
      render();
      return;
    }
    state.phase = "discarded";
    state.confirmDiscard = false;
    render();
    await pushModelContext(
      "Discarded email draft",
      `User discarded email draft (${state.blockId}) to ${state.to || "(no recipient)"}.`
    );
  } catch (err) {
    state.error = err?.message || "Failed to discard draft.";
    state.confirmDiscard = false;
    render();
  }
}

async function hydrateFromServer() {
  if (!state.blockId || state.hydratedLive) return;
  state.hydratedLive = true;
  try {
    const res = await app.callServerTool({
      name: "app_get_email_draft",
      arguments: { block_id: state.blockId },
    });
    if (!res.isError) {
      const payload = parseToolPayload(res);
      if (payload) {
        const wasFocusedInEditor = Boolean(
          document.activeElement &&
            root.contains(document.activeElement) &&
            /^(INPUT|TEXTAREA|SELECT)$/.test(document.activeElement.tagName)
        );
        const prevPhase = state.phase;
        applyPayload(payload, { fromLive: true });
        if (wasFocusedInEditor && prevPhase === "draft" && state.phase === "draft") {
          updateStatusUI();
        } else {
          render();
        }
      }
    }
  } catch {
    // Non-fatal: we already have initial tool result
  }
}

function buildBannerHtml() {
  if (state.error) {
    return `<div class="ed-banner is-error"><span>${escapeHtml(state.error)}</span></div>`;
  }
  if (state.phase === "sent") {
    const t = formatTime(state.sentAt);
    return `<div class="ed-banner is-success"><span>Email sent via Gmail${t ? ` at ${escapeHtml(t)}` : ""}.</span></div>`;
  }
  if (state.phase === "discarded") {
    return `<div class="ed-banner is-info"><span>Draft discarded and removed from Cocyrus.</span></div>`;
  }
  if (state.phase === "missing") {
    return `<div class="ed-banner is-info"><span>This draft is no longer in Cocyrus (already sent or discarded).</span></div>`;
  }
  if (!state.gmailConnected) {
    return `<div class="ed-banner is-info"><span>Gmail is not connected in Cocyrus — edits save to Cocyrus, connect Gmail to send.</span></div>`;
  }
  return "";
}

function updateCountdownLabel() {
  const el = root.querySelector(".ed-countdown-text");
  if (el) {
    el.textContent =
      state.countdownSec > 0
        ? `Sending in ${state.countdownSec}s…`
        : "Sending…";
  }
}

function updateStatusUI() {
  const badge = root.querySelector(".ed-badge");
  const statusEl = root.querySelector(".ed-status-text");
  const saveBtn = root.querySelector("#ed-save-btn");

  if (badge) {
    badge.className = "ed-badge";
    if (state.phase === "sent") {
      badge.classList.add("is-sent");
      badge.textContent = "Sent";
    } else if (state.phase === "discarded") {
      badge.classList.add("is-discarded");
      badge.textContent = "Discarded";
    } else if (state.phase === "missing") {
      badge.classList.add("is-discarded");
      badge.textContent = "Closed";
    } else if (state.saving) {
      badge.textContent = "Saving…";
    } else if (isDirty()) {
      badge.classList.add("is-dirty");
      badge.textContent = "Unsaved";
    } else if (state.lastSavedAt) {
      badge.classList.add("is-saved");
      badge.textContent = "Saved";
    } else {
      badge.textContent = "Draft";
    }
  }

  if (statusEl && state.phase === "draft") {
    if (state.saving) {
      statusEl.textContent = "Saving to Cocyrus…";
    } else if (isDirty()) {
      statusEl.textContent = "Unsaved changes";
    } else if (state.lastSavedAt) {
      statusEl.textContent = `Saved to Cocyrus · ${formatTime(state.lastSavedAt)}`;
    } else {
      statusEl.textContent = "Saved in Cocyrus Inbox";
    }
  }

  if (saveBtn) {
    saveBtn.disabled = state.saving || !isDirty();
    saveBtn.textContent = state.saving ? "Saving…" : isDirty() ? "Save" : "Saved";
  }

  const bannerSlot = root.querySelector("#ed-banner-slot");
  if (bannerSlot) {
    bannerSlot.innerHTML = buildBannerHtml();
  }
}

function render() {
  const prevActive = document.activeElement;
  const focusRestore =
    prevActive &&
    root.contains(prevActive) &&
    prevActive.id &&
    /^(INPUT|TEXTAREA|SELECT)$/.test(prevActive.tagName)
      ? {
          id: prevActive.id,
          start: typeof prevActive.selectionStart === "number" ? prevActive.selectionStart : null,
          end: typeof prevActive.selectionEnd === "number" ? prevActive.selectionEnd : null,
        }
      : null;

  if (state.phase === "loading") {
    root.innerHTML = `<div class="ed-shell"><div class="ed-card"><div class="ed-loading">Preparing email draft…</div></div></div>`;
    return;
  }

  const isReply = isReplyDraft();
  const expanded = isFieldsExpanded();
  const readOnly = state.phase !== "draft";
  const aliases = normalizeAliases();
  const showFromRow = aliases.length > 1 || Boolean(state.from);
  const openUrl =
    state.phase === "sent"
      ? state.threadUrl || state.blockUrl
      : state.blockUrl || state.threadUrl;
  const openLabel =
    state.phase === "sent" && state.threadUrl ? "Open thread" : "Open in Cocyrus";

  let badgeClass = "ed-badge";
  let badgeText = "Draft";
  if (state.phase === "sent") {
    badgeClass += " is-sent";
    badgeText = "Sent";
  } else if (state.phase === "discarded") {
    badgeClass += " is-discarded";
    badgeText = "Discarded";
  } else if (state.phase === "missing") {
    badgeClass += " is-discarded";
    badgeText = "Closed";
  } else if (state.saving) {
    badgeText = "Saving…";
  } else if (isDirty()) {
    badgeClass += " is-dirty";
    badgeText = "Unsaved";
  } else if (state.lastSavedAt) {
    badgeClass += " is-saved";
    badgeText = "Saved";
  }

  const fromOptionsHtml = aliases
    .map((a) => {
      const label = a.displayName ? `${a.displayName} <${a.email}>` : a.email;
      const sel =
        a.email.toLowerCase() === state.from.toLowerCase() ? " selected" : "";
      return `<option value="${escapeHtml(a.email)}"${sel}>${escapeHtml(label)}</option>`;
    })
    .join("");

  const bannerHtml = buildBannerHtml();

  let footerHtml = "";
  if (state.phase === "sending") {
    const sendingNow = state.countdownSec <= 0;
    footerHtml = `
      <div class="ed-countdown-bar">
        <span class="ed-countdown-label">
          <span class="ed-countdown-dot"></span>
          <span class="ed-countdown-text">${sendingNow ? "Sending…" : `Sending in ${state.countdownSec}s…`}</span>
        </span>
        <div class="ed-footer-right">
          ${sendingNow ? "" : `<button type="button" class="ed-btn ed-btn-ghost" id="ed-send-now-btn">Send now</button>`}
          ${sendingNow ? "" : `<button type="button" class="ed-btn" id="ed-cancel-send-btn">Cancel</button>`}
        </div>
      </div>`;
  } else if (state.phase === "draft") {
    const statusText = state.saving
      ? "Saving to Cocyrus…"
      : isDirty()
        ? "Unsaved changes"
        : state.lastSavedAt
          ? `Saved to Cocyrus · ${formatTime(state.lastSavedAt)}`
          : "Saved in Cocyrus Inbox";
    const discardBtn = state.confirmDiscard
      ? `<button type="button" class="ed-btn ed-btn-danger-confirm" id="ed-discard-confirm-btn">Discard draft?</button>
         <button type="button" class="ed-btn ed-btn-ghost" id="ed-discard-cancel-btn">Keep</button>`
      : `<button type="button" class="ed-btn ed-btn-danger-ghost" id="ed-discard-btn">Discard</button>`;
    footerHtml = `
      <div class="ed-footer-left">
        ${discardBtn}
        <span class="ed-status-text">${escapeHtml(statusText)}</span>
      </div>
      <div class="ed-footer-right">
        <button type="button" class="ed-btn" id="ed-save-btn" title="Save draft to Cocyrus (⌘S)" ${state.saving || !isDirty() ? "disabled" : ""}>${state.saving ? "Saving…" : isDirty() ? "Save" : "Saved"}</button>
        <button type="button" class="ed-btn ed-btn-primary" id="ed-send-btn" title="Send email via Gmail (⌘↵)" ${!state.gmailConnected ? "disabled" : ""}>${ICON_SEND}<span>Send</span></button>
      </div>`;
  }

  const ccCount = state.cc
    .split(",")
    .map((s) => s.trim())
    .filter(Boolean).length;
  const summaryTo = shortRecipientLabel(state.to);
  const summaryParts = [];
  if (ccCount > 0) summaryParts.push(`Cc ${shortRecipientLabel(state.cc)}`);
  if (state.subject.trim()) summaryParts.push(state.subject.trim());

  const envelopeHtml = expanded
    ? `<div class="ed-fields">
          ${
            showFromRow
              ? `<div class="ed-row">
                  <label class="ed-label" for="ed-from">From</label>
                  <select id="ed-from" class="ed-select" ${readOnly ? "disabled" : ""}>${fromOptionsHtml}</select>
                </div>`
              : ""
          }
          <div class="ed-row">
            <label class="ed-label" for="ed-to">To</label>
            <input id="ed-to" class="ed-input" type="text" value="${escapeHtml(state.to)}" placeholder="recipient@example.com" ${readOnly ? "disabled" : ""} />
            ${
              !state.showCc && !readOnly
                ? `<button type="button" class="ed-cc-toggle" id="ed-show-cc">+ Cc</button>`
                : ""
            }
          </div>
          ${
            state.showCc
              ? `<div class="ed-row">
                  <label class="ed-label" for="ed-cc">Cc</label>
                  <input id="ed-cc" class="ed-input" type="text" value="${escapeHtml(state.cc)}" placeholder="cc@example.com" ${readOnly ? "disabled" : ""} />
                </div>`
              : ""
          }
          <div class="ed-row">
            <label class="ed-label" for="ed-subject">Subject</label>
            <input id="ed-subject" class="ed-input ed-subject-input" type="text" value="${escapeHtml(state.subject)}" placeholder="(No subject)" ${readOnly ? "disabled" : ""} />
          </div>
        </div>`
    : `<button type="button" class="ed-envelope-summary" id="ed-toggle-fields" title="Click to edit From, To, Cc, and Subject">
        <span class="ed-envelope-summary-main">
          <span class="ed-envelope-to">${escapeHtml(summaryTo)}</span>
          ${
            summaryParts.length > 0
              ? `<span class="ed-envelope-sep">·</span><span class="ed-envelope-meta">${escapeHtml(summaryParts.join(" · "))}</span>`
              : ""
          }
        </span>
        <span class="ed-envelope-summary-right">
          ${state.from ? `<span>${escapeHtml(state.from)}</span>` : ""}
          <span class="ed-chev">▾</span>
        </span>
      </button>`;

  root.innerHTML = `
    <div class="ed-shell">
      <div class="ed-card">
        <div class="ed-header">
          <div class="ed-header-left">
            ${isReply ? ICON_REPLY : ICON_MAIL}
            <span class="ed-title">${isReply ? "Reply draft" : "Email draft"}</span>
            <span class="${badgeClass}">${escapeHtml(badgeText)}</span>
          </div>
          <div class="ed-header-right">
            ${
              expanded
                ? `<button type="button" class="ed-link-btn" id="ed-toggle-fields" title="Collapse From, To, and Subject">Headers <span class="ed-chev">▴</span></button>`
                : ""
            }
            ${
              openUrl && state.hostCaps?.openLinks
                ? `<button type="button" class="ed-link-btn" id="ed-open-btn">${escapeHtml(openLabel)} ${ICON_EXTERNAL}</button>`
                : ""
            }
          </div>
        </div>
        ${envelopeHtml}
        <div class="ed-body-wrap">
          <textarea id="ed-body" class="ed-textarea" placeholder="Write your message…" ${readOnly ? "disabled" : ""}>${escapeHtml(state.body)}</textarea>
        </div>
        <div id="ed-banner-slot">${bannerHtml}</div>
        ${footerHtml ? `<div class="ed-footer">${footerHtml}</div>` : ""}
      </div>
    </div>
  `;

  bindEvents();
  autoSizeTextarea();

  if (focusRestore) {
    const el = root.querySelector(`#${focusRestore.id}`);
    if (el && !el.disabled) {
      el.focus();
      if (
        focusRestore.start !== null &&
        focusRestore.end !== null &&
        typeof el.setSelectionRange === "function"
      ) {
        try {
          el.setSelectionRange(focusRestore.start, focusRestore.end);
        } catch {}
      }
    }
  }
}

function bindEvents() {
  const toggleFieldsBtn = root.querySelector("#ed-toggle-fields");
  if (toggleFieldsBtn) {
    toggleFieldsBtn.addEventListener("click", () => {
      state.fieldsExpanded = !isFieldsExpanded();
      render();
    });
  }

  const fromEl = root.querySelector("#ed-from");
  if (fromEl) {
    fromEl.addEventListener("change", (e) => {
      state.from = e.target.value;
      state.confirmDiscard = false;
      updateStatusUI();
      scheduleAutosave();
    });
  }

  const toEl = root.querySelector("#ed-to");
  if (toEl) {
    toEl.addEventListener("input", (e) => {
      state.to = e.target.value;
      state.error = "";
      state.confirmDiscard = false;
      updateStatusUI();
      scheduleAutosave();
    });
  }

  const ccEl = root.querySelector("#ed-cc");
  if (ccEl) {
    ccEl.addEventListener("input", (e) => {
      state.cc = e.target.value;
      state.confirmDiscard = false;
      updateStatusUI();
      scheduleAutosave();
    });
  }

  const showCcBtn = root.querySelector("#ed-show-cc");
  if (showCcBtn) {
    showCcBtn.addEventListener("click", () => {
      state.showCc = true;
      render();
      const input = root.querySelector("#ed-cc");
      if (input) input.focus();
    });
  }

  const subjectEl = root.querySelector("#ed-subject");
  if (subjectEl) {
    subjectEl.addEventListener("input", (e) => {
      state.subject = e.target.value;
      state.confirmDiscard = false;
      updateStatusUI();
      scheduleAutosave();
    });
  }

  const bodyEl = root.querySelector("#ed-body");
  if (bodyEl) {
    bodyEl.addEventListener("input", (e) => {
      state.body = e.target.value;
      state.confirmDiscard = false;
      autoSizeTextarea();
      updateStatusUI();
      scheduleAutosave();
    });
  }

  const saveBtn = root.querySelector("#ed-save-btn");
  if (saveBtn) {
    saveBtn.addEventListener("click", () => {
      void saveDraft({ explicit: true });
    });
  }

  const sendBtn = root.querySelector("#ed-send-btn");
  if (sendBtn) {
    sendBtn.addEventListener("click", () => {
      beginSendCountdown();
    });
  }

  const sendNowBtn = root.querySelector("#ed-send-now-btn");
  if (sendNowBtn) {
    sendNowBtn.addEventListener("click", () => {
      void executeSend();
    });
  }

  const cancelSendBtn = root.querySelector("#ed-cancel-send-btn");
  if (cancelSendBtn) {
    cancelSendBtn.addEventListener("click", () => {
      cancelSendCountdown();
    });
  }

  const discardBtn = root.querySelector("#ed-discard-btn");
  if (discardBtn) {
    discardBtn.addEventListener("click", () => {
      state.confirmDiscard = true;
      render();
    });
  }

  const discardConfirmBtn = root.querySelector("#ed-discard-confirm-btn");
  if (discardConfirmBtn) {
    discardConfirmBtn.addEventListener("click", () => {
      void discardDraft();
    });
  }

  const discardCancelBtn = root.querySelector("#ed-discard-cancel-btn");
  if (discardCancelBtn) {
    discardCancelBtn.addEventListener("click", () => {
      state.confirmDiscard = false;
      render();
    });
  }

  const openBtn = root.querySelector("#ed-open-btn");
  if (openBtn) {
    openBtn.addEventListener("click", () => {
      const url =
        state.phase === "sent"
          ? state.threadUrl || state.blockUrl
          : state.blockUrl || state.threadUrl;
      if (url && state.hostCaps?.openLinks) {
        void app.openLink({ url });
      }
    });
  }
}

document.addEventListener("keydown", (e) => {
  if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === "s") {
    if (state.phase === "draft") {
      e.preventDefault();
      if (isDirty()) void saveDraft({ explicit: true });
    }
  } else if ((e.metaKey || e.ctrlKey) && e.key === "Enter") {
    if (state.phase === "draft" && state.gmailConnected) {
      e.preventDefault();
      beginSendCountdown();
    }
  } else if (e.key === "Escape") {
    if (state.phase === "sending" && state.countdownSec > 0) {
      e.preventDefault();
      cancelSendCountdown();
    } else if (state.confirmDiscard) {
      e.preventDefault();
      state.confirmDiscard = false;
      render();
    }
  }
});

// Register MCP App handlers BEFORE connect()
app.ontoolinput = ({ arguments: args }) => {
  if (args && typeof args === "object" && state.phase === "loading") {
    if (typeof args.thread_block_id === "string" && args.thread_block_id.trim()) {
      state.mailThreadId = args.thread_block_id.trim();
    }
    if (typeof args.to === "string") state.to = args.to;
    if (typeof args.cc === "string") {
      state.cc = args.cc;
      if (args.cc.trim()) state.showCc = true;
    }
    if (typeof args.from === "string") state.from = args.from;
    if (typeof args.subject === "string") state.subject = args.subject;
    if (typeof args.body === "string") state.body = args.body;
    render();
  }
};

app.ontoolresult = (result) => {
  if (result?.isError) {
    state.phase = "missing";
    state.error = errorMessageFromResult(result, "Could not create email draft.");
    render();
    return;
  }
  const payload = parseToolPayload(result);
  if (payload) {
    applyPayload(payload, { fromLive: false });
    render();
    void hydrateFromServer();
  }
};

app.ontoolcancelled = () => {
  clearAutosave();
  clearCountdown();
  if (state.phase === "loading") {
    state.phase = "missing";
    state.error = "Draft creation was cancelled.";
    render();
  }
};

app.onhostcontextchanged = (ctx) => {
  if (ctx?.theme) applyDocumentTheme(ctx.theme);
  if (ctx?.styles?.variables) applyHostStyleVariables(ctx.styles.variables);
};

async function init() {
  render();
  await app.connect();
  state.hostCaps = app.getHostCapabilities() || {};
  const ctx = app.getHostContext();
  if (ctx?.theme) applyDocumentTheme(ctx.theme);
  if (ctx?.styles?.variables) applyHostStyleVariables(ctx.styles.variables);
  if (state.phase !== "loading") {
    render();
  }
}

void init();
