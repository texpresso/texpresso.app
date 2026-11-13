# The app in OCaml (src/): the scripts of the page and of its workers
#
#   make            build app/ocaml.js, app/ocaml-worker.js, app/ocaml-spell.js
#   make polycheck  list the polymorphic comparisons and hashes (tools/polycheck.ml)
#   make test       the tests of the pure modules (test/), native
#   make clean

.PHONY: all vscode polycheck test clean
all:
	dune build --profile release ./src/texpresso.bc.js ./src/engine_worker.bc.js ./src/spell_checker.bc.js
	install -m 644 _build/default/src/texpresso.bc.js ../app/ocaml.js
	install -m 644 _build/default/src/engine_worker.bc.js ../app/ocaml-worker.js
	install -m 644 _build/default/src/spell_checker.bc.js ../app/ocaml-spell.js

# The preview of the VS Code extension (an experiment, ../vscode)
vscode:
	dune build --profile release ./src/vscode/vscode_view.bc.js ./src/vscode/vscode_extension.bc.js ./src/engine_worker.bc.js
	mkdir -p ../vscode/media
	install -m 644 _build/default/src/vscode/vscode_view.bc.js ../vscode/media/view.js
	install -m 644 _build/default/src/vscode/vscode_extension.bc.js ../vscode/media/extension.js
	install -m 644 _build/default/src/engine_worker.bc.js ../app/ocaml-worker.js

# (the modules of the website, and of the libraries: shared/, ffi/*/)
LIBS = _build/default/src/shared/.texpresso_shared.objs/byte \
  _build/default/src/ffi/shared/.texpresso_ffi_shared.objs/byte \
  _build/default/src/ffi/web/.texpresso_ffi_web.objs/byte \
  _build/default/src/ffi/vscode/.texpresso_ffi_vscode.objs/byte
test:
	dune test test

polycheck:
	dune build ./src/texpresso.bc.js ./src/engine_worker.bc.js ./src/spell_checker.bc.js ./src/bench.bc.js \
	  ./src/vscode/vscode_view.bc.js ./src/vscode/vscode_extension.bc.js ./tools/polycheck.exe
	./_build/default/tools/polycheck.exe -I $$(ocamlfind query brr) -I _build/default/src/.texpresso.eobjs/byte \
	  $(foreach d,$(LIBS),-I $(d)) \
	  _build/default/src/.texpresso.eobjs/byte/*.cmt $(foreach d,$(LIBS),$(d)/*.cmt) \
	  _build/default/src/vscode/.vscode_view.eobjs/byte/*.cmt _build/default/src/vscode/.vscode_extension.eobjs/byte/*.cmt

clean:
	dune clean
	rm -f ../app/ocaml.js ../app/ocaml-worker.js ../app/ocaml-spell.js
