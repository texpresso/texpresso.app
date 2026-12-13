# TeXpresso: the usual tasks, from the top of the repository. Each one runs
# the tool of its directory (see README.md).

BUNDLE ?= tt2026

.PHONY: help ocaml driver format serve bundle prefetch test-packages deploy check-deploy

help:
	@echo "make ocaml                   the app written in OCaml: app/ocaml.js, ocaml-worker.js, ocaml-spell.js (ocaml/)"
	@echo "make driver                  the engines, linked with their driver (driver/)"
	@echo "make format                  the format of the local app, build/txetex.fmt"
	@echo "make serve                   the app on http://localhost:8000/beta/"
	@echo "make bundle [BUNDLE=tt2026]  the bundle, its format and prefetch lists (bundles/build.py)"
	@echo "make prefetch [BUNDLE=...]   the prefetch lists again (bundles/make-prefetch.py)"
	@echo "make test-packages           compile a document per package (tests/packages)"
	@echo "make deploy CONF=my.conf     deploy everything, checked first (deploy/deploy.sh release)"
	@echo "make check-deploy CONF=...   check a deployment"

ocaml:
	$(MAKE) -C ocaml

driver:
	$(MAKE) -C driver

format:
	$(MAKE) -C driver format

serve: ocaml
	$(MAKE) -C app

bundle:
	bundles/build.py $(BUNDLE)

prefetch:
	bundles/make-prefetch.py bundles/$(BUNDLE)

test-packages:
	tests/packages/run.sh

deploy:
	@test -n "$(CONF)" || { echo "make deploy CONF=path/to/my.conf (see deploy/deploy.conf.example)"; exit 2; }
	deploy/deploy.sh $(CONF) release

check-deploy:
	@test -n "$(CONF)" || { echo "make check-deploy CONF=path/to/my.conf"; exit 2; }
	deploy/deploy.sh $(CONF) check
