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

.PHONY: sync-install vendor build release test serve daemon deploy-local install-service uninstall-service backup-now import-snapshot clean

sync-install:
	cd sync && npm install

vendor:
	@if [ ! -d sync/node_modules ]; then $(MAKE) sync-install; fi
	cd sync && npm run build-vendor

build: vendor
	$(DUNE) build

release: vendor
	$(DUNE) build --profile release

test:
	$(DUNE) runtest

# Dev sandbox server (isolated localStorage — cannot modify ~/cocyrus-data)
serve: build
	@echo "Serving cocyrus DEV sandbox at http://localhost:$(PORT)"
	python3 -m http.server $(PORT) --directory web

# Run the local Automerge sync daemon in the foreground
daemon: release
	COCYRUS_PORT=$(DAEMON_PORT) COCYRUS_DATA_DIR=$(COCYRUS_DATA_DIR) COCYRUS_APP_DIR=$(COCYRUS_APP_DIR) \
		node sync/run_daemon.mjs

# Atomically deploy a tested, known-good release bundle (app + daemon) to ~/.cocyrus
# completely isolated from this dev checkout.
deploy-local: release test
	@mkdir -p "$(COCYRUS_APP_DIR)" "$(COCYRUS_DAEMON_DIR)"
	@cp web/index.html web/styles.css web/cocyrus.js web/automerge_vendor.js web/automerge.wasm "$(COCYRUS_APP_DIR)/"
	@NEED_NPM=0; \
	if [ ! -d "$(COCYRUS_DAEMON_DIR)/node_modules" ] || ! cmp -s sync/package-lock.json "$(COCYRUS_DAEMON_DIR)/package-lock.json"; then \
	  NEED_NPM=1; \
	fi; \
	cp sync/run_daemon.mjs sync/daemon.bc.js sync/package.json sync/package-lock.json "$(COCYRUS_DAEMON_DIR)/"; \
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

clean:
	$(DUNE) clean
	rm -f web/cocyrus.js web/automerge_vendor.js web/automerge.wasm sync/daemon.bc.js
