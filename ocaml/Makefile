# The modules of the app ported to OCaml (src/): app/ocaml.js, the script
# the JavaScript modules re-export (see src/dune).
#
#   make            build app/ocaml.js
#   make clean

.PHONY: all clean
all:
	dune build --profile release ./src/texpresso.bc.js
	install -m 644 _build/default/src/texpresso.bc.js ../app/ocaml.js

clean:
	dune clean
	rm -f ../app/ocaml.js
