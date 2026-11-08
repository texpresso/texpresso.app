#!/bin/sh
# Write usage.json, how often LaTeX documents use each package, class,
# environment and command, from a sample of documents: the completion of
# the editor ranks its options by it (ui/complete.js). The sample was the
# sources of 328 arXiv papers of October 2026, up to 15 of each of 27
# categories of math, computer science, physics, statistics, biology,
# economics and engineering, picked at random (their .tex files, a
# folder per paper).
#
#   build.sh DIR...   (a folder per document)
#
# A name counts once per document (the share of the documents using it),
# out of the comments; only the names used by 1% of the documents are kept.
set -e
cd -- "$(dirname "$0")"
exec python3 - "$@" <<'PY'
import json, os, re, sys

COMMENT = re.compile(rb'(?<!\\)%[^\n]*')
PACKAGE = re.compile(rb'\\(?:usepackage|RequirePackage)\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}')
CLASS = re.compile(rb'\\documentclass\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}')
ENVIRONMENT = re.compile(rb'\\begin\s*\{([^}\s]+)\}')
COMMAND = re.compile(rb'\\([A-Za-z]+)')

counts = {kind: {} for kind in ('packages', 'classes', 'environments', 'commands')}
documents = 0
for folder in sys.argv[1:]:
    names = {kind: set() for kind in counts}
    for root, _, files in os.walk(folder):
        for f in files:
            if not f.lower().endswith(('.tex', '.ltx')):
                continue
            text = COMMENT.sub(b'', open(os.path.join(root, f), 'rb').read())
            for m in PACKAGE.finditer(text):
                names['packages'].update(p.strip() for p in m[1].split(b',') if p.strip())
            names['classes'].update(m[1].strip() for m in CLASS.finditer(text))
            names['environments'].update(m[1] for m in ENVIRONMENT.finditer(text))
            names['commands'].update(m[1] for m in COMMAND.finditer(text))
    if not names['classes'] and not names['commands']:
        continue
    documents += 1
    for kind, found in names.items():
        for n in found:
            try:
                n = n.decode()
            except UnicodeDecodeError:
                continue
            if re.fullmatch(r'[\w@*.:-]+', n):
                counts[kind][n] = counts[kind].get(n, 0) + 1

least = max(2, documents // 100)
out = {'documents': documents}
for kind, c in counts.items():
    out[kind] = dict(sorted(((n, k) for n, k in c.items() if k >= least), key=lambda e: (-e[1], e[0])))
with open('usage.json', 'w') as f:
    json.dump(out, f, separators=(',', ':'))
    f.write('\n')
print(documents, 'documents,', ', '.join(f'{len(out[k])} {k}' for k in counts))
PY
