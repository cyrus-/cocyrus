# Honor OPAM_SWITCH if provided; otherwise prefer hazel-jsoo6 if present, else active switch.
OPAM_SWITCH ?= $(shell opam switch list -s 2>/dev/null | grep -qx hazel-jsoo6 && echo hazel-jsoo6)
PORT ?= 8765
DAEMON_PORT ?= 4242
COCYRUS_DATA_DIR ?= $(HOME)/cocyrus-data
COCYRUS_HOME ?= $(HOME)/.cocyrus
COCYRUS_APP_DIR ?= $(COCYRUS_HOME)/app
COCYRUS_DAEMON_DIR ?= $(COCYRUS_HOME)/daemon

ifneq ($(strip $(OPAM_SWITCH)),)
DUNE := opam exec --switch=$(OPAM_SWITCH) -- dune
else
DUNE := opam exec -- dune
endif

.PHONY: submodules sync-install vendor build release test test-daemon test-all serve daemon deploy-web deploy-local deploy-web-remote deploy-remote install-service uninstall-service backup-now import-snapshot import-roam clean

sync-install:
	cd sync && npm install

# cycommon (shared OCaml/jsoo + Automerge plumbing) is a git submodule
submodules:
	@if [ ! -f vendor/cycommon/dune-project ]; then git submodule update --init vendor/cycommon; fi

vendor: submodules
	@if [ ! -d sync/node_modules ]; then $(MAKE) sync-install; fi
	cd sync && npm run build-vendor

build: vendor
	$(DUNE) build
	node sync/build_mcp_apps.mjs

release: vendor
	$(DUNE) build --profile release
	node sync/build_mcp_apps.mjs

test: submodules
	$(DUNE) runtest

test-daemon: release
	node test/test_mcp_daemon.mjs

test-all: test test-daemon

# Dev sandbox server (isolated localStorage — cannot modify ~/cocyrus-data)
serve: build
	@echo "Serving cocyrus DEV sandbox at http://localhost:$(PORT)"
	python3 -m http.server $(PORT) --directory web

# Run the local Automerge sync daemon in the foreground
daemon: release
	COCYRUS_PORT=$(DAEMON_PORT) COCYRUS_DATA_DIR=$(COCYRUS_DATA_DIR) COCYRUS_APP_DIR=$(COCYRUS_APP_DIR) \
		node sync/run_daemon.mjs

# Fast hot-deploy for UI/web changes (does not restart daemon; all connected desktop & Android clients auto-reload!)
deploy-web: release
	@mkdir -p "$(COCYRUS_APP_DIR)"
	@cp web/index.html web/styles.css web/cocyrus.js web/automerge_vendor.js web/automerge.wasm \
	    web/manifest.webmanifest web/sw.js web/icon.svg web/icon-192.png web/icon-512.png "$(COCYRUS_APP_DIR)/"
	@echo "Hot-deployed web bundle to $(COCYRUS_APP_DIR) (connected clients will auto-reload)"

# Atomically deploy a tested, known-good release bundle (app + daemon) to ~/.cocyrus
# completely isolated from this dev checkout.
deploy-local: release test
	@mkdir -p "$(COCYRUS_APP_DIR)" "$(COCYRUS_DAEMON_DIR)"
	@cp web/index.html web/styles.css web/cocyrus.js web/automerge_vendor.js web/automerge.wasm \
	    web/manifest.webmanifest web/sw.js web/icon.svg web/icon-192.png web/icon-512.png "$(COCYRUS_APP_DIR)/"
	@NEED_NPM=0; \
	if [ ! -d "$(COCYRUS_DAEMON_DIR)/node_modules" ] || ! cmp -s sync/package-lock.json "$(COCYRUS_DAEMON_DIR)/package-lock.json"; then \
	  NEED_NPM=1; \
	fi; \
	cp sync/run_daemon.mjs sync/search_engine.mjs sync/embed_worker.mjs sync/gemini_client.mjs sync/gmail_client.mjs sync/daemon.bc.js sync/mcp_email_draft.html sync/mcp_outline_proposal.html sync/package.json sync/package-lock.json "$(COCYRUS_DAEMON_DIR)/"; \
	if [ "$$NEED_NPM" = "1" ]; then \
	  echo "Installing daemon runtime dependencies in $(COCYRUS_DAEMON_DIR)..."; \
	  (cd "$(COCYRUS_DAEMON_DIR)" && npm ci --omit=dev --silent); \
	fi
	@echo "Deployed stable cocyrus bundle to $(COCYRUS_HOME) (app + daemon)"
	@if [ "$$(uname -s)" = "Darwin" ] && launchctl print "gui/$$(id -u)/com.cocyrus.daemon" >/dev/null 2>&1; then \
	  launchctl kickstart -k "gui/$$(id -u)/com.cocyrus.daemon"; \
	  echo "Restarted com.cocyrus.daemon LaunchAgent"; \
	elif [ "$$(uname -s)" = "Linux" ] && systemctl --user is-active --quiet cocyrus.service 2>/dev/null; then \
	  systemctl --user restart cocyrus.service; \
	  echo "Restarted cocyrus.service"; \
	fi

# Fast hot-deploy UI/web changes to a remote Linux server (e.g. make deploy-web-remote REMOTE=myserver)
# Does NOT require OCaml on the remote host; all connected desktop & Android clients auto-reload!
SSH_OPTS ?= -o ClearAllForwardings=yes
deploy-web-remote: release
	@if [ -z "$(REMOTE)" ]; then echo "Usage: make deploy-web-remote REMOTE=<ssh-host>"; exit 1; fi
	@ssh $(SSH_OPTS) "$(REMOTE)" 'mkdir -p ~/.cocyrus/app'
	@rsync -az -e "ssh $(SSH_OPTS)" \
	  web/index.html web/styles.css web/cocyrus.js web/automerge_vendor.js web/automerge.wasm \
	  web/manifest.webmanifest web/sw.js web/icon.svg web/icon-192.png web/icon-512.png \
	  "$(REMOTE):~/.cocyrus/app/"
	@echo "Hot-deployed web bundle to $(REMOTE):~/.cocyrus/app (all connected clients will auto-reload)"

# Full deploy of tested release bundle (app + daemon) to a remote Linux server (no OCaml needed on remote!)
deploy-remote: release test
	@if [ -z "$(REMOTE)" ]; then echo "Usage: make deploy-remote REMOTE=<ssh-host>"; exit 1; fi
	@ssh $(SSH_OPTS) "$(REMOTE)" 'mkdir -p ~/.cocyrus/app ~/.cocyrus/daemon ~/.cocyrus/logs'
	@rsync -az -e "ssh $(SSH_OPTS)" \
	  web/index.html web/styles.css web/cocyrus.js web/automerge_vendor.js web/automerge.wasm \
	  web/manifest.webmanifest web/sw.js web/icon.svg web/icon-192.png web/icon-512.png \
	  "$(REMOTE):~/.cocyrus/app/"
	@rsync -az -e "ssh $(SSH_OPTS)" \
	  sync/run_daemon.mjs sync/search_engine.mjs sync/embed_worker.mjs sync/gemini_client.mjs sync/gmail_client.mjs sync/daemon.bc.js sync/mcp_email_draft.html sync/mcp_outline_proposal.html sync/package.json sync/package-lock.json \
	  "$(REMOTE):~/.cocyrus/daemon/"
	@ssh $(SSH_OPTS) "$(REMOTE)" 'cd ~/.cocyrus/daemon && if [ ! -d node_modules ] || [ package-lock.json -nt node_modules ]; then npm ci --omit=dev --silent && touch node_modules; fi && if systemctl --user is-active --quiet cocyrus.service 2>/dev/null; then systemctl --user restart cocyrus.service && echo "Restarted cocyrus.service on $(REMOTE)"; fi'
	@echo "Deployed full cocyrus bundle to $(REMOTE):~/.cocyrus"

# Deploy stable bundle and install OS auto-start service (macOS launchd / Linux systemd)
install-service: deploy-local
	bash scripts/install-service.sh

uninstall-service:
	bash scripts/uninstall-service.sh

backup-now:
	@curl -sf -X POST "http://127.0.0.1:$(DAEMON_PORT)/api/backup" && echo ""

import-snapshot:
	@if [ -z "$(FILE)" ]; then echo "Usage: make import-snapshot FILE=/path/to/cocyrus.json"; exit 1; fi
	@curl -sf -X POST -H "Content-Type: application/json" --data-binary "@$(FILE)" \
		"http://127.0.0.1:$(DAEMON_PORT)/api/import" && echo ""

# Convert a Roam Research JSON export (natively in OCaml, handles 300MB+ exports fast)
# and import it into the running daemon (or write to OUT=... if specified).
# Example:
#   make import-roam FILE=~/cocyrus-data/roam-export.json SINCE=2026-05-01 DAILY_TEMPLATE="daily routine" TODOS_PAGE="popcorn"
import-roam:
	@if [ -z "$(FILE)" ]; then \
	  echo "Usage: make import-roam FILE=/path/to/roam.json [SINCE=YYYY-MM-DD] [DAILY_TEMPLATE='daily routine'] [TODOS_PAGE='popcorn'] [TODOS_TITLE='Long-Term Todos']"; \
	  exit 1; \
	fi
	$(DUNE) build src/cli/roam_import.exe
	@TMP_OUT="$${OUT:-$$(mktemp /tmp/cocyrus-roam-XXXXXX.json)}"; \
	ARGS="--out $$TMP_OUT"; \
	if [ -n "$(SINCE)" ]; then ARGS="$$ARGS --since $(SINCE)"; fi; \
	if [ -n "$(DAILY_TEMPLATE)" ]; then ARGS="$$ARGS --daily-template '$(DAILY_TEMPLATE)'"; fi; \
	if [ -n "$(TODOS_PAGE)" ]; then ARGS="$$ARGS --todos-page '$(TODOS_PAGE)'"; fi; \
	if [ -n "$(TODOS_TITLE)" ]; then ARGS="$$ARGS --todos-title '$(TODOS_TITLE)'"; fi; \
	if [ -n "$(COLLAPSE_ABOVE)" ]; then ARGS="$$ARGS --collapse-above $(COLLAPSE_ABOVE)"; fi; \
	eval "_build/default/src/cli/roam_import.exe '$(FILE)' $$ARGS"; \
	if [ -z "$(OUT)" ]; then \
	  echo "Uploading converted snapshot to http://127.0.0.1:$(DAEMON_PORT)/api/import ..."; \
	  curl -sf -X POST -H "Content-Type: application/json" --data-binary "@$$TMP_OUT" \
	    "http://127.0.0.1:$(DAEMON_PORT)/api/import" && echo ""; \
	  rm -f "$$TMP_OUT"; \
	fi

clean:
	$(DUNE) clean
	rm -f web/cocyrus.js web/automerge_vendor.js web/automerge.wasm sync/daemon.bc.js sync/mcp_email_draft.html sync/mcp_outline_proposal.html sync/mcp_apps/outline_editor.bc.js
