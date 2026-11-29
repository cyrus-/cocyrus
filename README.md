# cocyrus

A local-first personal outliner built in **OCaml / `js_of_ocaml`**, designed around a daily dashboard, integrated Pomodoro timers, and a zero-scroll split-pane workflow for long-term todos.

Built as Phase 1 (local-first, `localStorage` + JSON export/import) with a CRDT-ready data model designed to plug in **Automerge** for multi-device sync in Phase 2.

---

## Key Features

- **Daily Note Dashboard (`Today`)**
  - Opens directly to today's date with Prev / Today / Next navigation and an interactive mini-calendar showing dates with notes.
  - Live progress bar (`done / total`) and daily Pomodoro tally.
  - **Editable Daily Routine Templates** (`Templates` view): edit `Daily Template` (or create new templates like `Weekly Review Template`) in the exact same outliner. New days auto-apply your Daily Template (toggleable).
- **Side-by-Side `Long-Term Todos` Pane** (no more scrolling to the bottom of your daily note!)
  - Minimal, resizable right split pane (`⌘\` to toggle) pinned to `Long-Term Todos` right beside your Daily Note.
  - Mark any task for today with one click (**`+ Today`** / `#today`), or tag with any custom tags (`#admin`, `#reading`, `#cocyrus`, etc.).
  - **Shift+Click** any `[[Page Link]]` to open additional reference pages as tabs in the right sidebar.
- **General Live Query Embeds (`{{query: ...}}` / `{{embed: ...}}`)**
  - Place `{{query: #today !#admin}}`, `{{query: #today #admin}}`, `{{query: #cocyrus todo}}`, or `{{query: from:[[Long-Term Todos]] under:"Active Projects" todo}}` under any heading in your `Daily Template` (or any page).
  - Matching blocks render live inline with synchronized checkboxes, Pomodoro timers, and jump-to-source links.
- **First-Class Pomodoro Timers**
  - Put `{{pomo:25}}` (or `{{pomo:15}}`, `{{pomo:50}}`, `{{[[POMO]]}}`) in any block, type `/pomo`, or click the hover timer icon on any block.
  - Persistent top **Pomodoro Focus Dock** with circular progress ring, `Focus / Short Break / Long Break` modes, `+5m`, Reset, Finish & Log, browser tab countdown (`24:37 · Task — cocyrus`), and a gentle synthesized Web Audio chime (with mute toggle).
  - Tracks completed pomodoros (`×N`) per block and per day.
- **Roam & Logseq-Inspired Outliner**
  - **WYSIWYG-by-Default Editing + Right-Click Raw Mode**: left-clicking any block (including live-embedded query items) edits seamlessly inline while keeping checkboxes, heading styles, live Pomodoro pills, hidden `#today`, and formatted links/text rendered cleanly; **right-click** any block (or press `⌘E`) to drop into raw Markdown/Roam syntax editing whenever you want full control.
  - **Drag & Drop & Multi-Block Selection**: drag any bullet dot (or TODO checkbox handle) to reorder or nest blocks within a page or across panes; drag-select across block boundaries (or `Shift+↑/↓`) to multi-select items for batch TODO toggling, `#today`, indent/outdent, copy, or delete.
  - Bullet zooming (click any bullet dot + breadcrumb trail to zoom back out), collapsible subtrees, `[[Wiki Links]]`, `#tags`, `((block refs))`, **Linked References (Backlinks)** on every page, `⌘K` Quick Switcher & full-graph search, Undo/Redo, Warm Paper Light & Pine-Teal Dark themes, and JSON / Markdown export.

---

## Quick Start

Requires an opam switch with `ocaml >= 5.1`, `dune`, `js_of_ocaml`, `js_of_ocaml-ppx`, `yojson`, and `alcotest` (e.g., your `hazel-jsoo6` switch).

```bash
# Run core unit tests (pure OCaml, runs natively)
make test

# Build the js_of_ocaml app (generates web/cocyrus.js)
make build
# Or minified release build:
make release

# Serve locally at http://localhost:8765
make serve
```

Then open [http://localhost:8765](http://localhost:8765).

---

## Keyboard Shortcuts & Inline Syntax

| Shortcut / Syntax | Action |
|---|---|
| Left-click block | Edit inline in WYSIWYG mode (preserves headings, checkbox, Pomodoro, links & hidden `#today`) |
| Right-click block / `⌘E` | Drop into raw syntax editor (click `RAW` badge or press `⌘E` to return to WYSIWYG) |
| `⌘B` / `⌘I` | Bold / Italic in WYSIWYG mode |
| `Enter` / `Shift+Enter` | Split block / newline within same block |
| `Tab` / `Shift+Tab` | Indent / outdent block |
| Drag bullet / checkbox | Reorder, nest, or move block(s) across panes |
| Drag across blocks / `Shift+↑/↓` | Multi-select consecutive blocks for batch actions |
| `Alt + ↑ / ↓` | Move block up / down among siblings |
| `⌘Enter` / `Ctrl+Enter` | Toggle `TODO` ↔ `DONE` |
| `⌘.` / `Ctrl+.` | Collapse / expand block children |
| `⌘Shift+P` | Attach & start a Pomodoro timer on the active block |
| `{{query: ...}}` | General live filtered block embed (`#tag`, `!#tag`, `todo`, `done`, `!done`, `from:[[Page]]`, `under:"Heading"`, `has:pomo`) |
| `/` | Open floating Slash Command menu (`/query`, `/todo`, `/today-tag`, `/pomo`, `/h2`, `/now`, `/today`, `/todos`) |
| `[[` | Open page link autocomplete (`Shift+Click` links to open in right sidebar) |
| `⌘K` / `Ctrl+K` | Quick Switcher & full-graph search |
| `⌘\` / `Ctrl+\` | Toggle right `Long-Term Todos` split pane |
| `⌘Z` / `⌘Shift+Z` | Undo / Redo |
| `?` | Keyboard shortcuts reference |

Recognized todo formats: `TODO ` / `DOING ` / `DONE `, Roam `{{[[TODO]]}}` / `{{[[DONE]]}}`, and Markdown `[ ] ` / `[x] `.

---

## Architecture & Phase 2 (Automerge Sync) Plan

```
src/
├── core/                  # Pure OCaml library (cocyrus.core), zero browser deps
│   ├── id.ml              # Stable globally unique block & page IDs
│   ├── date.ml            # Calendar math & mini-calendar grids
│   ├── syntax.ml          # Roam/Logseq inline parser (todos, pomos, links, tags, refs)
│   ├── query.ml           # General live {{query: ...}} / {{embed: ...}} parser & evaluator
│   ├── doc.ml             # Flat CRDT-friendly entity store (pages map + blocks map)
│   ├── ops.ml             # Pure outliner tree mutations, drag-drop & template cloning
│   ├── codec.ml           # Yojson snapshot codec
│   └── seed.ml            # Initial workspace seed
└── web/                   # js_of_ocaml UI
    ├── state.ml           # UI state, actions & Pomodoro runtime
    ├── storage.ml         # localStorage persistence (Phase 2 Automerge boundary)
    ├── outliner_view.ml   # Recursive outliner tree, live query embeds, drag-drop & popups
    ├── render_inline.ml   # Rich resting block renderer (checkboxes, inline pomos, live refs)
    ├── sidebar_view.ml    # Left rail (mini calendar, pinned) & minimal Long-Term Todos pane
    ├── main_pane_view.ml  # Daily dashboard, Pages index, Templates studio, Backlinks
    ├── pomo_bar.ml        # Persistent top Pomodoro dock + zero-jank 1s ticker
    ├── modal_view.ml      # Cmd+K palette, shortcuts sheet, toasts
    ├── audio.ml           # Web Audio API completion chime
    └── main.ml            # Bootstrap & event wiring
```

### Plugging in Automerge (Phase 2)

1. **Flat Entity Schema (`src/core/doc.ml`)**: Blocks are stored in a flat `block_id -> block` map with explicit ordered `children : block_id list` arrays—matching an Automerge document `{ pages: { [id]: Page }, blocks: { [id]: Block } }` so concurrent edits and moves across devices merge without clobbering subtrees.
2. **Explicit Operation Boundary (`src/core/ops.ml` & `src/web/storage.ml`)**: Every document mutation passes through `Ops`, making it straightforward to bind `@automerge/automerge` via `js_of_ocaml`, mirror mutations into `Automerge.change(...)`, persist binary snapshots to IndexedDB, and exchange incremental sync messages over a lightweight WebSocket relay.

---

## License

MIT — see [LICENSE](LICENSE).
