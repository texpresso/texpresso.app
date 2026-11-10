# The app in OCaml (src/): the scripts of the page and of its workers
#
#   make            build app/ocaml.js, app/ocaml-worker.js, app/ocaml-spell.js
#   make clean

.PHONY: all clean
all:
	dune build --profile release ./src/texpresso.bc.js ./src/engine_worker.bc.js ./src/spell_checker.bc.js
	install -m 644 _build/default/src/texpresso.bc.js ../app/ocaml.js
	install -m 644 _build/default/src/engine_worker.bc.js ../app/ocaml-worker.js
	install -m 644 _build/default/src/spell_checker.bc.js ../app/ocaml-spell.js

clean:
	dune clean
	rm -f ../app/ocaml.js ../app/ocaml-worker.js ../app/ocaml-spell.js
