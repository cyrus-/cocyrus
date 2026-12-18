import {
  App,
  applyDocumentTheme,
  applyHostStyleVariables,
} from "@modelcontextprotocol/ext-apps";

const ICON_OUTLINE = `<svg class="op-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><line x1="8" y1="6" x2="21" y2="6"/><line x1="8" y1="12" x2="21" y2="12"/><line x1="8" y1="18" x2="21" y2="18"/><circle cx="4" cy="6" r="1.2" fill="currentColor"/><circle cx="4" cy="12" r="1.2" fill="currentColor"/><circle cx="4" cy="18" r="1.2" fill="currentColor"/></svg>`;
const ICON_EDIT = `<svg class="op-icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M12 20h9"/><path d="M16.5 3.5a2.121 2.121 0 0 1 3 3L7 19l-4 1 1-4Z"/></svg>`;
const ICON_CHECK = `<svg width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"><polyline points="20 6 9 17 4 12"/></svg>`;
const ICON_EXTERNAL = `<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6"/><polyline points="15 3 21 3 21 9"/><line x1="10" y1="14" x2="21" y2="3"/></svg>`;

const state = {
  phase: "loading", // loading | pending | applying | applied | discarded | reverted | error
  proposal: null,
  proposalId: "",
  uiToken: "",
  editId: "",
  appliedUrl: null,
  error: "",
  editorState: null,
  mounted: false,
  hydrated: false,
  hostCaps: {},
};

const app = new App({ name: "Cocyrus Outline Proposal", version: "1.0.0" }, {});
const root = document.getElementById("root");

function escapeHtml(s) {
  return String(s ?? "")
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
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

function formatOutlineSummary(nodes, depth = 0) {
  if (!Array.isArray(nodes)) return "";
  const lines = [];
  for (const n of nodes) {
    lines.push(`${"  ".repeat(depth)}- ${n.content || ""}`);
    if (Array.isArray(n.children) && n.children.length > 0) {
      lines.push(formatOutlineSummary(n.children, depth + 1));
    }
  }
  return lines.join("\n");
}

function readEditorState() {
  if (!window.CocyrusOutlineApp) return null;
  try {
    return JSON.parse(window.CocyrusOutlineApp.getState());
  } catch {
    return null;
  }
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
  } catch {}
}

function buildBannerHtml() {
  if (state.error) {
    return `<div class="op-banner is-error"><span>${escapeHtml(state.error)}</span></div>`;
  }
  if (state.phase === "applied") {
    return `<div class="op-banner is-success"><span>Applied to Cocyrus.</span></div>`;
  }
  if (state.phase === "reverted") {
    return `<div class="op-banner is-info"><span>Undone — reverted from Cocyrus.</span></div>`;
  }
  if (state.phase === "discarded") {
    return `<div class="op-banner is-info"><span>Proposal discarded (Cocyrus was not modified).</span></div>`;
  }
  return "";
}

function updateChrome() {
  const es = readEditorState() || state.editorState;
  state.editorState = es;

  const placementEl = root.querySelector("#op-placement");
  if (placementEl && es?.placement_label) {
    placementEl.textContent = es.placement_label;
  }

  const upBtn = root.querySelector("#op-move-up");
  if (upBtn) {
    upBtn.disabled = state.phase !== "pending" || !es?.can_move_up;
  }
  const downBtn = root.querySelector("#op-move-down");
  if (downBtn) {
    downBtn.disabled = state.phase !== "pending" || !es?.can_move_down;
  }

  const badgeSlot = root.querySelector("#op-badge-slot");
  if (badgeSlot) {
    if (state.phase === "applied") {
      badgeSlot.innerHTML = `<span class="op-badge is-applied">Applied</span>`;
    } else if (state.phase === "discarded") {
      badgeSlot.innerHTML = `<span class="op-badge is-discarded">Discarded</span>`;
    } else if (state.phase === "reverted") {
      badgeSlot.innerHTML = `<span class="op-badge is-discarded">Undone</span>`;
    } else {
      badgeSlot.innerHTML = "";
    }
  }

  const bannerSlot = root.querySelector("#op-banner-slot");
  if (bannerSlot) {
    bannerSlot.innerHTML = buildBannerHtml();
  }

  const openBtn = root.querySelector("#op-open-btn");
  if (openBtn) {
    const url = state.appliedUrl || state.proposal?.block_url || state.proposal?.page_url;
    openBtn.style.display = url && state.hostCaps?.openLinks ? "" : "none";
    openBtn.dataset.url = url || "";
  }

  const footerSlot = root.querySelector("#op-footer-slot");
  if (footerSlot) {
    if (state.phase === "pending" || state.phase === "applying") {
      const busy = state.phase === "applying";
      footerSlot.innerHTML = `
        <div class="op-footer">
          <div class="op-footer-left">
            <button type="button" class="op-btn op-btn-danger-ghost" id="op-discard-btn" ${busy ? "disabled" : ""}>Discard</button>
            <button type="button" class="op-btn op-btn-ghost" id="op-reset-btn" title="Reset edits back to proposed outline" ${busy ? "disabled" : ""}>Reset</button>
          </div>
          <div class="op-footer-right">
            <span class="op-hint">Enter: new · Tab: indent · ⌘↵: TODO</span>
            <button type="button" class="op-btn op-btn-primary" id="op-apply-btn" ${busy ? "disabled" : ""}>${ICON_CHECK}<span>${busy ? "Applying…" : "Apply"}</span></button>
          </div>
        </div>`;
      bindFooterEvents();
    } else if (state.phase === "applied" && state.editId) {
      footerSlot.innerHTML = `
        <div class="op-footer">
          <div class="op-footer-left">
            <button type="button" class="op-btn" id="op-undo-btn">Undo</button>
          </div>
          <div class="op-footer-right">
            ${
              state.appliedUrl && state.hostCaps?.openLinks
                ? `<button type="button" class="op-btn" id="op-open-applied-btn">Open in Cocyrus ${ICON_EXTERNAL}</button>`
                : ""
            }
          </div>
        </div>`;
      bindFooterEvents();
    } else {
      footerSlot.innerHTML = "";
    }
  }
}

async function applyProposal() {
  if (state.phase !== "pending" || !state.proposalId) return;
  const es = readEditorState();
  if (!es) return;

  state.phase = "applying";
  state.error = "";
  if (window.CocyrusOutlineApp) window.CocyrusOutlineApp.setReadOnly(true);
  updateChrome();

  try {
    const args = {
      proposal_id: state.proposalId,
      ui_token: state.uiToken,
      mode: es.mode,
      page_id: es.page_id,
      position: es.position,
      reason: state.proposal?.reason || "",
    };
    if (es.parent_block_id) args.parent_block_id = es.parent_block_id;
    if (es.before_block_id) args.before_block_id = es.before_block_id;
    if (es.after_block_id) args.after_block_id = es.after_block_id;
    if (es.mode === "edit") {
      args.target_block_id = es.target_block_id;
      args.edited_block = es.edited_block;
      args.children_truncated = Boolean(es.children_truncated);
    } else {
      args.blocks = es.blocks;
    }

    const res = await app.callServerTool({
      name: "app_apply_outline_proposal",
      arguments: args,
    });
    if (res.isError) {
      state.phase = "pending";
      state.error = errorMessageFromResult(res, "Failed to apply edit to Cocyrus.");
      if (window.CocyrusOutlineApp) window.CocyrusOutlineApp.setReadOnly(false);
      updateChrome();
      return;
    }
    const payload = parseToolPayload(res) || {};
    state.phase = "applied";
    state.editId = payload.edit_id || "";
    state.appliedUrl = payload.block_url || payload.page_url || state.proposal?.page_url || null;
    updateChrome();

    const outlineText =
      es.mode === "edit"
        ? formatOutlineSummary([es.edited_block])
        : formatOutlineSummary(es.blocks);
    await pushModelContext(
      "Applied Cocyrus edit",
      `User applied ${es.mode === "edit" ? "outline edit" : "outline addition"} to ${state.proposal?.breadcrumb || state.proposal?.page_title || es.page_id} (${es.placement_label}):\n${outlineText}`
    );
  } catch (err) {
    state.phase = "pending";
    state.error = err?.message || "Failed to apply edit.";
    if (window.CocyrusOutlineApp) window.CocyrusOutlineApp.setReadOnly(false);
    updateChrome();
  }
}

async function discardProposal() {
  if (state.phase !== "pending" || !state.proposalId) return;
  state.error = "";
  try {
    const res = await app.callServerTool({
      name: "app_discard_outline_proposal",
      arguments: {
        proposal_id: state.proposalId,
        ui_token: state.uiToken,
      },
    });
    if (res.isError) {
      state.error = errorMessageFromResult(res, "Failed to discard proposal.");
      updateChrome();
      return;
    }
    state.phase = "discarded";
    if (window.CocyrusOutlineApp) window.CocyrusOutlineApp.setReadOnly(true);
    updateChrome();
    await pushModelContext(
      "Discarded Cocyrus edit",
      `User discarded proposed ${state.proposal?.mode === "edit" ? "edit" : "addition"} on ${state.proposal?.breadcrumb || state.proposal?.page_title || "Cocyrus"}.`
    );
  } catch (err) {
    state.error = err?.message || "Failed to discard proposal.";
    updateChrome();
  }
}

async function undoApplied() {
  if (state.phase !== "applied" || !state.editId) return;
  state.error = "";
  try {
    const res = await app.callServerTool({
      name: "app_revert_outline_proposal",
      arguments: {
        proposal_id: state.proposalId,
        ui_token: state.uiToken,
        edit_id: state.editId,
      },
    });
    if (res.isError) {
      state.error = errorMessageFromResult(res, "Could not undo edit.");
      updateChrome();
      return;
    }
    state.phase = "reverted";
    updateChrome();
    await pushModelContext(
      "Undid Cocyrus edit",
      `User undid the previously applied Cocyrus edit (${state.editId}).`
    );
  } catch (err) {
    state.error = err?.message || "Could not undo edit.";
    updateChrome();
  }
}

function bindFooterEvents() {
  const applyBtn = root.querySelector("#op-apply-btn");
  if (applyBtn) {
    applyBtn.addEventListener("click", () => void applyProposal());
  }
  const discardBtn = root.querySelector("#op-discard-btn");
  if (discardBtn) {
    discardBtn.addEventListener("click", () => void discardProposal());
  }
  const resetBtn = root.querySelector("#op-reset-btn");
  if (resetBtn) {
    resetBtn.addEventListener("click", () => {
      if (window.CocyrusOutlineApp) {
        window.CocyrusOutlineApp.reset();
        updateChrome();
      }
    });
  }
  const undoBtn = root.querySelector("#op-undo-btn");
  if (undoBtn) {
    undoBtn.addEventListener("click", () => void undoApplied());
  }
  const openAppliedBtn = root.querySelector("#op-open-applied-btn");
  if (openAppliedBtn) {
    openAppliedBtn.addEventListener("click", () => {
      if (state.appliedUrl && state.hostCaps?.openLinks) {
        void app.openLink({ url: state.appliedUrl });
      }
    });
  }
}

function mountShell() {
  if (!state.proposal) {
    root.innerHTML = `<div class="op-shell"><div class="op-card"><div class="op-loading">${state.error ? escapeHtml(state.error) : "Preparing outline preview…"}</div></div></div>`;
    return;
  }

  const p = state.proposal;
  const isEdit = p.mode === "edit";
  const crumb = p.breadcrumb || p.page_title || "";
  const openUrl = state.appliedUrl || p.block_url || p.page_url;
  const truncNote =
    isEdit && p.children_truncated
      ? `<div class="op-note">${p.truncated_child_count} existing nested child blocks are preserved intact and not shown here.</div>`
      : "";

  root.innerHTML = `
    <div class="op-shell">
      <div class="op-card">
        <div class="op-header">
          <div class="op-header-left">
            ${isEdit ? ICON_EDIT : ICON_OUTLINE}
            <span class="op-title">${isEdit ? "Proposed edit" : "Proposed addition"}</span>
            ${crumb ? `<span class="op-crumb" title="${escapeHtml(crumb)}">${escapeHtml(crumb)}</span>` : ""}
            <span id="op-badge-slot"></span>
          </div>
          <div class="op-header-right">
            <button type="button" class="op-link-btn" id="op-open-btn" style="${openUrl && state.hostCaps?.openLinks ? "" : "display:none"}" data-url="${escapeHtml(openUrl || "")}">Open ${ICON_EXTERNAL}</button>
          </div>
        </div>
        <div class="op-meta-bar">
          <div class="op-meta-left">
            <span class="op-placement-pill" id="op-placement"></span>
            ${p.reason ? `<span class="op-reason" title="${escapeHtml(p.reason)}">${escapeHtml(p.reason)}</span>` : ""}
          </div>
          <div class="op-nudge-group">
            <button type="button" class="op-nudge-btn" id="op-move-up" title="Move proposal up above previous item">↑ Up</button>
            <button type="button" class="op-nudge-btn" id="op-move-down" title="Move proposal down below next item">↓ Down</button>
          </div>
        </div>
        <div class="op-canvas">
          <div id="op-tree-host"></div>
          <div id="op-popup-host" class="op-popup-host"></div>
        </div>
        ${truncNote}
        <div id="op-banner-slot"></div>
        <div id="op-footer-slot"></div>
      </div>
    </div>
  `;

  const openBtn = root.querySelector("#op-open-btn");
  if (openBtn) {
    openBtn.addEventListener("click", () => {
      const url = openBtn.dataset.url;
      if (url && state.hostCaps?.openLinks) {
        void app.openLink({ url });
      }
    });
  }
  const upBtn = root.querySelector("#op-move-up");
  if (upBtn) {
    upBtn.addEventListener("click", () => {
      if (window.CocyrusOutlineApp) {
        window.CocyrusOutlineApp.moveUp();
        updateChrome();
      }
    });
  }
  const downBtn = root.querySelector("#op-move-down");
  if (downBtn) {
    downBtn.addEventListener("click", () => {
      if (window.CocyrusOutlineApp) {
        window.CocyrusOutlineApp.moveDown();
        updateChrome();
      }
    });
  }

  const treeHost = root.querySelector("#op-tree-host");
  const popupHost = root.querySelector("#op-popup-host");
  if (window.CocyrusOutlineApp && treeHost && popupHost) {
    const initialJson = window.CocyrusOutlineApp.mount(
      treeHost,
      popupHost,
      JSON.stringify(p),
      () => updateChrome()
    );
    try {
      state.editorState = JSON.parse(initialJson);
    } catch {}
    state.mounted = true;
    if (state.phase !== "pending") {
      window.CocyrusOutlineApp.setReadOnly(true);
    }
  }
  updateChrome();
}

async function hydrateStatus() {
  if (!state.proposalId || state.hydrated) return;
  state.hydrated = true;
  try {
    const res = await app.callServerTool({
      name: "app_get_outline_proposal",
      arguments: { proposal_id: state.proposalId },
    });
    if (!res.isError) {
      const payload = parseToolPayload(res);
      if (payload && payload.status && payload.status !== "pending") {
        state.phase = payload.status;
        if (payload.edit_id) state.editId = payload.edit_id;
        if (payload.block_url) state.appliedUrl = payload.block_url;
        if (window.CocyrusOutlineApp) {
          window.CocyrusOutlineApp.setReadOnly(true);
        }
        updateChrome();
      }
    }
  } catch {}
}

// Register MCP App handlers BEFORE connect()
app.ontoolinput = () => {
  if (state.phase === "loading") {
    mountShell();
  }
};

app.ontoolresult = (result) => {
  if (result?.isError) {
    state.phase = "error";
    state.error = errorMessageFromResult(result, "Could not prepare outline edit proposal.");
    mountShell();
    return;
  }
  const payload = parseToolPayload(result);
  if (payload && payload.proposal_id) {
    state.proposal = payload;
    state.proposalId = String(payload.proposal_id);
    state.uiToken = String(payload.ui_token || "");
    state.phase = payload.status || "pending";
    if (payload.edit_id) state.editId = String(payload.edit_id);
    if (payload.applied_url) state.appliedUrl = String(payload.applied_url);
    mountShell();
    void hydrateStatus();
  }
};

app.ontoolcancelled = () => {
  if (state.phase === "loading") {
    state.phase = "error";
    state.error = "Outline proposal cancelled.";
    mountShell();
  }
};

app.onhostcontextchanged = (ctx) => {
  if (ctx?.theme) applyDocumentTheme(ctx.theme);
  if (ctx?.styles?.variables) applyHostStyleVariables(ctx.styles.variables);
};

async function init() {
  mountShell();
  await app.connect();
  state.hostCaps = app.getHostCapabilities() || {};
  const ctx = app.getHostContext();
  if (ctx?.theme) applyDocumentTheme(ctx.theme);
  if (ctx?.styles?.variables) applyHostStyleVariables(ctx.styles.variables);
  updateChrome();
}

void init();
