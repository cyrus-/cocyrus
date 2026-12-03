# cocyrus

A local-first personal outliner built in **OCaml / `js_of_ocaml`**, designed around a daily dashboard, integrated Pomodoro timers, a zero-scroll split-pane workflow for long-term todos, **Automerge CRDT persistence**, a **live bidirectional Markdown mirror** for AI agents and text editors, and automated private GitHub backups.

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
- **Automerge CRDT Sync, Bidirectional Markdown Mirror & Automatic Backups**
  - **100% OCaml Sync Daemon (`js_of_ocaml` → Node.js)**: only a few dozen lines of JS glue expose external npm packages (`@automerge/*`, `ws`, `chokidar`); all CRDT diffing, Markdown parsing/reconciliation, HTTP/WebSocket serving, and backup logic are written in OCaml.
  - **Bidirectional Filesystem Mirror (`~/cocyrus-data/pages/**/*.md`)**: every page is mirrored as clean 2-space indented Markdown (no inline ID comments). Local AI agents and editors can read or edit `Long-Term Todos.md` or `daily/YYYY-MM-DD.md` directly and changes sync live into Automerge and open browser tabs (~300ms) while preserving block IDs and Pomodoro history.
  - **Defense-in-Depth Persistence**: browser IndexedDB cache + daemon Automerge NodeFS store (`crdt/`) + atomic `snapshot.json` + daily rolling `.automerge` & `.json` backups (`backups/`) + periodic auto-commit & push to your own private GitHub backup repo.
  - **Strict Dev vs. Daily-Driver Isolation**: your daily-driver runs from an isolated deployed release bundle (`~/.cocyrus/{app,daemon}`) on `http://localhost:4242` backed by `~/cocyrus-data`, while `make serve` runs a dev sandbox on `http://localhost:8765` backed by isolated `localStorage` so experiments can never corrupt your real notes.
- **Roam & Logseq-Inspired Outliner**
  - **WYSIWYG-by-Default Editing + Right-Click Raw Mode**: left-clicking any block (including live-embedded query items) edits seamlessly inline while keeping checkboxes, heading styles, live Pomodoro pills, hidden `#today`, and formatted links/text rendered cleanly; **right-click** any block (or press `⌘E`) to drop into raw Markdown/Roam syntax editing whenever you want full control.
  - **Drag & Drop & Multi-Block Selection**: drag any bullet dot (or TODO checkbox handle) to reorder or nest blocks within a page or across panes; drag-select across block boundaries (or `Shift+↑/↓`) to multi-select items for batch TODO toggling, `#today`, indent/outdent, copy, or delete.
  - Bullet zooming, collapsible subtrees, `[[Wiki Links]]`, `#tags`, `((block refs))`, **Linked References (Backlinks)**, `⌘K` Quick Switcher & full-graph search, Undo/Redo, Warm Paper Light & Pine-Teal Dark themes, and JSON / Markdown export.

---

## Prerequisites

- **OCaml / opam**: `ocaml >= 5.1`, `dune`, `js_of_ocaml`, `js_of_ocaml-ppx`, `yojson`, `alcotest`
- **Node.js**: `>= 20` (for bundling the Automerge WASM vendor module and running the local sync daemon)

---

## Quick Start (Daily Driver on macOS or Linux)

### 1. Build, deploy, and install auto-start service (survives reboots)

```bash
git clone --recurse-submodules https://github.com/cyrus-/cocyrus.git
cd cocyrus

# Builds release bundle, runs OCaml test suite, copies stable app + daemon
# to ~/.cocyrus/, and installs a macOS launchd LaunchAgent (or Linux systemd --user unit)
make install-service
```

Open **[http://localhost:4242](http://localhost:4242)** — your daily driver is now running automatically on login/reboot, storing data in `~/cocyrus-data/`.

### 2. Connect a private GitHub backup repository (recommended)

The daemon automatically initializes a git repository in `~/cocyrus-data/` (tracking clean `pages/**/*.md`, `snapshot.json`, and `AGENTS.md` while ignoring machine-local `crdt/` and `backups/`). Point `origin` at your own **private** repo:

```bash
# Example using GitHub CLI (creates a PRIVATE repo under your account)
gh repo create cocyrus-data --private

cd ~/cocyrus-data
git remote add origin git@github.com:<your-username>/cocyrus-data.git
make backup-now
```

From then on, the daemon auto-commits local changes every 5 minutes and auto-pushes to `origin/main` every 15 minutes (or immediately whenever you click the green sync dot in the topbar or run `make backup-now`).

### 3. Setting up on a new machine (disaster recovery / migration)

Clone your private data repo into `~/cocyrus-data` **before** starting the service:

```bash
git clone git@github.com:<your-username>/cocyrus-data.git ~/cocyrus-data
git clone --recurse-submodules https://github.com/cyrus-/cocyrus.git ~/cocyrus
cd ~/cocyrus
make install-service
```

Because `crdt/` is absent on the new machine, the daemon automatically hydrates a fresh Automerge CRDT store from `~/cocyrus-data/snapshot.json` (or directly from `~/cocyrus-data/pages/**/*.md` if `snapshot.json` isn't present), preserving all pages, blocks, and Pomodoro counts.

### 4. Remote Always-On Linux Server & Android PWA

Because cocyrus compiles both its UI (`web/cocyrus.js`) and Node.js sync daemon (`sync/daemon.bc.js`) to JavaScript via `js_of_ocaml`, an always-on Linux server only needs **Node.js (>= 20)** (no OCaml/opam toolchain required on the server):

1. **Deploy from your dev machine:**
   ```bash
   make deploy-remote REMOTE=<your-server>
   ```
2. **Enable authentication** (required before exposing cocyrus publicly behind HTTPS):
   ```bash
   # On the remote server (chmod 600 — loaded via systemd EnvironmentFile):
   mkdir -p ~/.cocyrus && umask 077
   printf "COCYRUS_AUTH_TOKEN=%s\nCOCYRUS_COOKIE_SECURE=true\n" "$(openssl rand -hex 32)" > ~/.cocyrus/daemon.env
   ```
   When `COCYRUS_AUTH_TOKEN` is set, cocyrus enforces constant-time token auth + per-IP brute-force rate limiting on `POST /api/login`, sets an `HttpOnly; SameSite=Strict; Secure` session cookie (1-year TTL), and rejects all unauthenticated `/api/*` requests and WebSocket `/sync` upgrades with `401 Unauthorized`.
3. **Install the auto-start `systemd --user` service** (and enable `loginctl enable-linger $USER` so it runs across reboots):
   ```bash
   ssh <your-server> 'bash -s' < scripts/install-service.sh
   ```
4. **Place behind HTTPS (nginx + Let's Encrypt, or Caddy)** proxying to `http://127.0.0.1:4242` with `X-Forwarded-Proto https` and `X-Real-IP`, either at the root (`/` plus the WebSocket `/sync`) or under a path prefix. For a prefix, strip it in the proxy and pass it as `X-Forwarded-Prefix` (trusted from 127.0.0.1 only; used for the cookie `Path` and the reported `wsPath`). The client uses only page-relative URLs, so the same build works either way. [`deploy/nginx-purkinje.conf`](deploy/nginx-purkinje.conf) serves cocyrus at `/cocyrus/`; see [`deploy/README.md`](deploy/README.md) for the steps and the root service-worker kill switch.
5. **Install on Android:** open your `https://...` URL in Chrome on Android, unlock once with your access token, and tap **Install app** (Add to Home Screen):
   - Works offline via Service Worker (`sw.js`) + Automerge IndexedDB and CRDT-merges automatically on reconnect.
   - Narrow screens (`<= 680px`) switch cleanly full-height between `Today` and `Todos` with a sticky touch keyboard toolbar (`⇤`, `⇥`, `☑`, `^^`, `Today`, `↑/↓`, `Raw`, `Done`); unfolded foldables/tablets show the side-by-side split pane.
   - Hot-deploy UI updates anytime with `make deploy-web-remote REMOTE=<your-server>` — all connected desktop and Android clients automatically detect the new `buildVersion` and reload!

---

## Development Workflow (Safe Sandbox vs. Production)

```bash
# Run pure OCaml unit tests (core + Markdown bidirectional reconciler)
make test

# Start the isolated DEV sandbox at http://localhost:8765
# Uses browser localStorage ONLY — shows a "DEV" badge and cannot touch ~/cocyrus-data
make serve

# Fast hot-deploy for UI/web changes (does not restart daemon; all connected
# desktop & Android PWA clients automatically detect the new build and reload!)
make deploy-web

# Full deploy of tested release bundle (app + daemon) to ~/.cocyrus and restart daemon
make deploy-local

# Manual immediate backup & git push
make backup-now

# Import an exported cocyrus JSON file into the running daemon (saves a pre-import backup first)
make import-snapshot FILE=/path/to/cocyrus-export.json

# Import a Roam Research JSON export ("Export All -> JSON") natively in OCaml
# Handles 300MB+ exports in seconds, filters daily notes by SINCE, maps your daily routine
# to Daily Template, maps your main todo page to the pinned Long-Term Todos pane,
# preserves block UIDs, normalizes TODO/DONE/POMO/headings, and pushes straight into the daemon:
make import-roam \
  FILE=/path/to/roam-export.json \
  SINCE=2026-05-01 \
  DAILY_TEMPLATE="daily routine" \
  TODOS_PAGE="todos" \
  TODOS_TITLE="Long-Term Todos"

# Stop and remove the OS auto-start service (does NOT delete ~/cocyrus-data)
make uninstall-service
```

### Configuration Environment Variables

All paths and intervals are configurable (override in your shell or before running `make install-service`):

| Variable | Default | Description |
|---|---|---|
| `COCYRUS_HOST` | `127.0.0.1` | Bind address for the local daemon |
| `COCYRUS_PORT` | `4242` | Port for the daily-driver UI, API, and `/sync` WebSocket |
| `COCYRUS_DATA_DIR` | `~/cocyrus-data` | Directory containing `pages/`, `snapshot.json`, `crdt/`, `backups/` |
| `COCYRUS_HOME` | `~/.cocyrus` | Isolated stable runtime directory (`app/`, `daemon/`, `logs/`) |
| `COCYRUS_GIT_ENABLED` | `true` | Enable/disable periodic auto-commit & push in `COCYRUS_DATA_DIR` |
| `COCYRUS_GIT_COMMIT_SECS` | `300` | Auto-commit interval in seconds |
| `COCYRUS_GIT_PUSH_SECS` | `900` | Auto-push interval in seconds |
| `COCYRUS_AUTH_TOKEN` | *(empty)* | Optional secret token; enables cookie/Bearer auth & WS `/sync` gate |
| `COCYRUS_COOKIE_SECURE` | `false` | Force `; Secure` cookie flag (also auto-enabled via `X-Forwarded-Proto: https`) |
| `OPAM_SWITCH` | *(auto)* | Optional opam switch override |

---

## Data Directory Layout (`~/cocyrus-data`)

```
~/cocyrus-data/
├── AGENTS.md                 # Instructions for local AI agents editing your notes
├── snapshot.json             # Lossless atomic JSON snapshot (git-tracked)
├── pages/                    # Clean 2-space indented Markdown mirror (git-tracked, live-watched)
│   ├── Long-Term Todos.md
│   ├── daily/
│   │   └── 2026-11-29.md
│   └── templates/
│       └── Daily Template.md
├── crdt/                     # Automerge binary NodeFS storage (gitignored, auto-rebuilt on new machines)
├── backups/                  # Rolling daily .json + .automerge snapshots (gitignored)
└── .cocyrus-meta.json        # Local Automerge document URL pointer (gitignored)
```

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

## Architecture

Generic OCaml/jsoo + Automerge plumbing (Automerge Repo bindings, Node FFI, HTTP
helpers, token auth, static serving, WebSocket sync server, DOM builders,
service-worker registration, browser vendor bundling) lives in
[cycommon](https://github.com/cyrus-/cycommon), included as the git submodule
`vendor/cycommon` (`make` initializes it if missing). cocyrus keeps everything
specific to its document schema and UI.

```
vendor/cycommon/           # git submodule: shared libraries (cycommon.{pure,js,automerge,node,web})
src/
├── core/                  # Pure OCaml library (cocyrus.core), zero JS/browser deps
│   ├── id.ml              # Stable globally unique block & page IDs
│   ├── date.ml            # Calendar math & mini-calendar grids
│   ├── syntax.ml          # Roam/Logseq inline parser (todos, pomos, links, tags, refs)
│   ├── query.ml           # General live {{query: ...}} / {{embed: ...}} parser & evaluator
│   ├── doc.ml             # Flat CRDT-friendly entity store (pages map + blocks map)
│   ├── ops.ml             # Pure outliner tree mutations, drag-drop & template cloning
│   ├── markdown.ml        # Clean bidirectional Markdown exporter, parser & ID-preserving reconciler
│   ├── roam.ml            # Pure OCaml Roam Research JSON importer
│   ├── codec.ml           # Yojson snapshot codec
│   └── seed.ml            # Initial workspace seed
├── cli/                   # Native OCaml CLI tools (compiled via ocamlopt)
│   └── roam_import.ml     # Fast native Roam JSON -> cocyrus snapshot CLI (cocyrus-roam-import)
├── sync/                  # Shared OCaml Automerge CRDT FFI + minimal diff/splice engine
│   └── automerge_ffi.ml   # Doc <-> Automerge mapping: hydrate, canonicalize, fine-grained diff commits
├── daemon/                # OCaml Node.js sync daemon (compiled via js_of_ocaml -> sync/daemon.bc.js)
│   ├── node_ffi.ml        # cycommon Node_ffi + cocyrus log tag / today_date
│   └── daemon_main.ml     # Static server, /sync WS, /api/*, Markdown watcher, rolling & git backups
└── web/                   # js_of_ocaml browser UI
    ├── state.ml           # UI state, actions & Pomodoro runtime
    ├── storage.ml         # Auto-detects Prod (Automerge IndexedDB + WS) vs Dev (localStorage)
    ├── outliner_view.ml   # Recursive outliner tree, live query embeds, drag-drop & popups
    ├── render_inline.ml   # Rich resting block renderer (checkboxes, inline pomos, live refs)
    ├── sidebar_view.ml    # Left rail (mini calendar, pinned) & minimal Long-Term Todos pane
    ├── main_pane_view.ml  # Daily dashboard, Pages index, Templates studio, Backlinks
    ├── pomo_bar.ml        # Persistent top Pomodoro dock + sync indicator + 1s ticker
    ├── modal_view.ml      # Cmd+K palette, shortcuts sheet, toasts
    ├── audio.ml           # Web Audio API completion chime
    └── main.ml            # Bootstrap & event wiring
sync/                      # Minimal JS external-lib glue
├── build_vendor.mjs       # Bundles web/automerge_vendor.js + copies web/automerge.wasm (via cycommon/js)
└── run_daemon.mjs         # Exposes npm deps onto globalThis & boots sync/daemon.bc.js
scripts/
├── install-service.sh     # Generic macOS launchd / Linux systemd --user installer
└── uninstall-service.sh   # Clean service uninstaller
deploy/
├── nginx-purkinje.conf    # nginx site: cocyrus under /cocyrus/ (+ placeholder /mergemageddon/)
├── sw-root-killswitch.js  # Served at /sw.js to retire the pre-prefix root-scope service worker
└── README.md              # Ordered deploy + rollback steps for the move under /cocyrus/
```

---

## License

MIT — see [LICENSE](LICENSE).
