#!/bin/sh
# The modules outside the bindings (src/ffi/*/) that use JavaScript
# directly (Jv, of_jv, to_jv, Js_of_ocaml; also open Jv, an alias of it,
# Obj.magic), with how many uses: see FFI.md.
#   ocaml/check-ffi.sh [-q]   (-q: the total only; exit 1 if any)
cd "$(dirname "$0")/src" || exit 2
total=0
for f in *.ml shared/*.ml vscode/*.ml; do
  n=$(grep -cE '\bJv\.|\b(of|to)_jv\b|Js_of_ocaml|\bopen!? *Jv\b|= *Jv\b|Obj\.magic' "$f")
  [ "$n" -gt 0 ] || continue
  total=$((total + n))
  [ "${1:-}" = -q ] || printf '%5d %s\n' "$n" "$f"
done | sort -rn
total=$(cat *.ml shared/*.ml vscode/*.ml | grep -cE '\bJv\.|\b(of|to)_jv\b|Js_of_ocaml|\bopen!? *Jv\b|= *Jv\b|Obj\.magic')
echo "total: $total lines"
[ "$total" -eq 0 ]
