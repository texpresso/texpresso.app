# TeXstation

Structure of the repository:
- [bundle/](bundle/)
  The path where TeX data files are stored.
  They are not provided as part of the repository and can be initialized by
  invoking `bundle/init.sh` (which download a few GBs).
- [engine/](engine/)
  The C codebase to turn TeX files into DVI files and generate formats. 
  With native and wasm targets.
- [tests/](tests/)
  Tests for the different components.

## Initial setup

1. Clone the repository
2. Populate bundle:
   ``` sh
   bundle/init.sh
   ```
3. [Emscripten](https://emscripten.org/docs/getting_started/downloads.html): the WASM targets depend on having the `emcc`/`em++` compiler in the `PATH`.
4. **Building engine**
   ``` sh
   cd engine
   make # Show build options
   # Build (and remember options)
   make -j8 PROFILE=debug
   # Output in build/$(PROFILE)
   ```

For the part in ocaml, one needs to
```sh
opam switch create . 4.14.2 # optional step
opam install js_of_ocaml uutf brr vg sexplib0 ppx_sexp_conv
```
