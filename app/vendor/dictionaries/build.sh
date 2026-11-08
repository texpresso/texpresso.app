#!/bin/sh
# Fetch the Hunspell dictionaries of TeXpresso's spell checker (see
# ui/hunspell.js and spell-worker.js) from nixpkgs' hunspellDicts, as
# CODE.aff and CODE.dic with their licenses (CODE.license), and write
# index.json, the list the settings show. Requires nix. A dictionary that
# nixpkgs does not have is left out, with a warning.
set -e
cd -- "$(dirname "$0")"
# nixpkgs attribute | language code | name shown
list='en_US|en-US|English (US)
en_GB-ise|en-GB|English (UK)
en_CA|en-CA|English (Canada)
en_AU|en-AU|English (Australia)
fr-moderne|fr|French
de_DE|de-DE|German
de_CH|de-CH|German (Swiss)
es_ES|es|Spanish
it_IT|it|Italian
pt_PT|pt-PT|Portuguese
pt_BR|pt-BR|Portuguese (Brazil)
nl_NL|nl|Dutch
sv_SE|sv|Swedish
da_DK|da|Danish
nb_NO|nb|Norwegian (Bokmål)
pl_PL|pl|Polish
cs_CZ|cs|Czech
ru_RU|ru|Russian
uk_UA|uk|Ukrainian'
rm -f ./*.aff ./*.dic ./*.license index.json
echo '[' > index.json.tmp
first=1
echo "$list" | while IFS='|' read -r attr code name; do
  if ! out=$(nix build --no-link --print-out-paths "nixpkgs#hunspellDicts.$attr" 2>/dev/null); then
    echo "warning: no hunspellDicts.$attr" >&2
    continue
  fi
  aff=$(find "$out" -name '*.aff' | sort | head -n 1)
  dic=${aff%.aff}.dic
  if [ -z "$aff" ] || [ ! -f "$dic" ]; then
    echo "warning: hunspellDicts.$attr has no .aff and .dic" >&2
    continue
  fi
  cp "$aff" "$code.aff"
  cp "$dic" "$code.dic"
  chmod 644 "$code.aff" "$code.dic"
  # the license nixpkgs gives, and the documentation of the dictionary
  {
    echo "From nixpkgs hunspellDicts.$attr (${out#/nix/store/*-})."
    printf 'License: '
    nix eval --raw "nixpkgs#hunspellDicts.$attr.meta.license" \
      --apply 'l: let ls = if builtins.isList l then l else [ l ]; in
               builtins.concatStringsSep " or " (map (x: x.spdxId or x.fullName or "?") ls)' 2>/dev/null || printf '?'
    echo
    find "$out/share/doc" -type f 2>/dev/null | sort | while read -r f; do
      printf '\n==> %s\n' "${f##*/}"; cat "$f"
    done
  } > "$code.license"
  [ "$first" = 1 ] || echo ',' >> index.json.tmp
  first=0
  printf '  { "file": "%s", "code": "%s", "name": "%s" }' "$code" "$code" "$name" >> index.json.tmp
done
echo >> index.json.tmp
echo ']' >> index.json.tmp
mv index.json.tmp index.json
ls -la
