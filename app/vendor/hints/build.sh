#!/bin/sh
# Write the tables of the hints of the editor (ocaml/src/hints.ml):
#
# - packages.json, the TeX Live package of the files of a bundle that are
#   not named after it ({ "pgf": ["tikz.code.tex", ...] }), from
#   bundles/NAME.dirs (bundles/build.py): the documentation of a command
#   is that of the package of the file defining it;
# - hints.lst, the files whose commands and environments are described:
#   FILE.json, { "commands": { "frac": ["{num}{den}", "A fraction."] },
#   "environments": { ... } } (a description, or its arguments and its
#   description), for the file the engine says defines them (\frac in
#   latex.ltx.json, \text in amstext.sty.json, not amsmath.sty.json). The
#   commands of LaTeX and its classes are in latex.ltx.json, the primitives
#   of the engines in primitives.json. Written by hand, as are:
# - local.json, the file describing the commands the engine does not have
#   at the place of the hint, defined only within an environment (\draw
#   in a tikzpicture: in tikz.code.tex.json);
# - packages.desc.json, what the packages and classes are, for the
#   completion of \usepackage and \documentclass:
#   { "packages": { "amsmath": "..." }, "classes": { ... } };
# - providers.json, the packages defining each command, the most used
#   first ({ "mathbb": ["amssymb", "amsfonts"] }), suggested where it is
#   undefined: made by asking the engine what each package of the sample of
#   ../usage adds to an article, for the commands that sample uses or
#   that are described here;
# - symbols.json, the character of each math symbol (\\alpha: α), from
#   unicode-math's table in the bundle.
#
#   build.sh [BUNDLE]   (default tt2026)
set -e
cd -- "$(dirname "$0")"
bundle=${1:-tt2026}
dirs=../../../bundles/$bundle.dirs
[ -f "$dirs" ] || { echo "$0: no $dirs: run bundles/build.py $bundle" >&2; exit 1; }
python3 - "$dirs" <<'PY'
import collections, json, re, sys
packages = collections.defaultdict(list)
for line in open(sys.argv[1]):
    name, folder = line.rstrip('\n').split('\t')
    parts = folder.split('/')
    # texlive/tex/FORMAT/PACKAGE/...: the files of macros
    if len(parts) < 4 or parts[1] != 'tex' or not re.search(r'\.(sty|cls|code\.tex|ltx|def)$', name):
        continue
    if parts[3] != name.rsplit('.', 1)[0]:
        packages[parts[3]].append(name)
with open('packages.json', 'w') as f:
    json.dump({p: sorted(set(n)) for p, n in sorted(packages.items())}, f, separators=(',', ':'))
    f.write('\n')
print(len(packages), 'packages')
PY
# The symbols of the math commands, from unicode-math's table
table=../../../bundles/$bundle/unicode-math-table.tex
[ -f "$table" ] || { echo "$0: no $table" >&2; exit 1; }
python3 - "$table" <<'PY'
import json, re, sys
symbols = {}
for m in re.finditer(r'\\UnicodeMathSymbol\{"([0-9A-F]+)\}\{\\(\w+)\s*\}\{\\(\w+)\}\{([^}]*)\}', open(sys.argv[1]).read()):
    char, name, kind, comment = chr(int(m[1], 16)), m[2], m[3], m[4]
    if kind.endswith('accent') or kind.endswith('accentwide'):
        continue
    names = [name] + re.findall(r'/(\w+)', comment)
    # Greek: \mupalpha is \alpha (upright: the letter itself)
    if name.startswith('mup') and re.fullmatch(r'(var)?[a-zA-Z]+', name[3:]) and 0x370 <= ord(char) < 0x400:
        names = [name[3:]]
    elif re.match(r'(mup|mit|mbf|msans|mtt|mscr|mfrak|Bbb|mbb)', name):
        continue
    for n in names:
        symbols.setdefault(n, char)
# LaTeX's names that the table has under others
for n, c in {'emptyset': '∅', 'ldots': '…', 'dots': '…', 'cdots': '⋯', 'vdots': '⋮', 'ddots': '⋱', 'hbar': 'ℏ',
             'circ': '∘', 'square': '□', 'Box': '□', 'lbrace': '{', 'rbrace': '}', 'colon': ':', 'iff': '⟺',
             'implies': '⟹', 'impliedby': '⟸', 'gets': '←', 'land': '∧', 'lor': '∨'}.items():
    symbols.setdefault(n, c)
with open('symbols.json', 'w') as f:
    json.dump(dict(sorted(symbols.items())), f, ensure_ascii=False, separators=(',', ':'))
    f.write('\n')
print(len(symbols), 'symbols')
PY
ls -- *.json | grep -v -x -e packages.json -e local.json -e packages.desc.json -e providers.json -e symbols.json | sed 's/\.json$//' > hints.lst
echo "$(wc -l < hints.lst) files described"
