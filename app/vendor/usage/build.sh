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
# The commands and environments are counted in text (commands,
# environments) and in math (math, mathEnvironments) apart: in $…$, \[…\],
# \(…\), the math environments, out of \text{…} and the like (as
# mathMode of ui/complete.js reads them).
set -e
cd -- "$(dirname "$0")"
exec python3 - "$@" <<'PY'
import json, os, re, sys

COMMENT = re.compile(rb'(?<!\\)%[^\n]*')
PACKAGE = re.compile(rb'\\(?:usepackage|RequirePackage)\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}')
CLASS = re.compile(rb'\\documentclass\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}')

MATH_ENVIRONMENTS = {e + s for e in ('equation', 'align', 'gather', 'multline', 'flalign', 'alignat', 'eqnarray',
                                     'math', 'displaymath', 'dmath', 'IEEEeqnarray') for s in ('', '*')}
TEXT_ARGUMENT = {'text', 'textrm', 'textbf', 'textit', 'textsf', 'texttt', 'textup', 'textnormal', 'mbox', 'hbox',
                 'intertext', 'shortintertext', 'tag'}
TOKEN = re.compile(r'\\(?:(begin|end)\s*\{([^{}\s]*)\}|([A-Za-z]+)|(.))|(\$\$?)|([{}])', re.S)

# The commands and environments of a text, each in text or math
def modes(text):
    stack = [('text', -1, None)]  # (mode, depth of its group, its delimiter)
    depth, pending = 0, None
    for m in TOKEN.finditer(text):
        mode = stack[-1][0]
        env, name, cs, symbol, dollar, brace = m[2], m[1], m[3], m[4], m[5], m[6]
        if brace == '{':
            depth += 1
            if pending: stack.append((pending, depth, None))
        elif brace == '}':
            if len(stack) > 1 and stack[-1][1] == depth: stack.pop()
            depth -= 1
        pending = None
        if name == 'begin':
            yield 'environment', env, mode
            if env in MATH_ENVIRONMENTS and mode == 'text': stack.append(('math', -1, 'env:' + env))
        elif name == 'end':
            if stack[-1][2] == 'env:' + env: stack.pop()
        elif cs:
            yield 'command', cs, mode
            if cs in TEXT_ARGUMENT and mode == 'math': pending = 'text'
            elif cs == 'ensuremath' and mode == 'text': pending = 'math'
        elif symbol in ('(', '['):
            stack.append(('math', -1, symbol))
        elif symbol in (')', ']'):
            if stack[-1][2] == {')': '(', ']': '['}[symbol]: stack.pop()
        elif dollar:
            if stack[-1][2] == dollar: stack.pop()
            elif mode == 'text': stack.append(('math', -1, dollar))

counts = {kind: {} for kind in ('packages', 'classes', 'environments', 'commands', 'mathEnvironments', 'math')}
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
            for kind, name, mode in modes(text.decode('latin-1')):
                names[(kind + 's') if mode == 'text' else 'math' if kind == 'command' else 'mathEnvironments'].add(name.encode('latin-1'))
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
