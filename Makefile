OPAM_SWITCH ?= hazel-jsoo6
PORT ?= 8765

DUNE := opam exec --switch=$(OPAM_SWITCH) -- dune

.PHONY: build release test serve clean

build:
	$(DUNE) build

release:
	$(DUNE) build --profile release

test:
	$(DUNE) runtest

serve: build
	@echo "Serving cocyrus at http://localhost:$(PORT)"
	python3 -m http.server $(PORT) --directory web

clean:
	$(DUNE) clean
	rm -f web/cocyrus.js
