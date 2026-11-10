#!/bin/sh
# Write usage.json, how often LaTeX documents use each package, class,
# environment and command, from a sample of documents: the completion of
# the editor ranks its options by it (ocaml/src/complete.ml). The sample was the
# sources of 328 arXiv papers of October 2026, up to 15 of each of 27
# categories of math, computer science, physics, statistics, biology,
# economics and engineering, picked at random (their .tex files, a
# folder per paper).
#
#   build.sh DIR...   (a folder per document)
#
# A name counts once per document (the share of the documents using it),
# out of the comments; only the names used by 1% of the documents are kept.
# The commands and environments are counted where they are, as
# ocaml/src/complete.ml reads it at the cursor:
#   - in text in the preamble (preamble), in text in the body (commands,
#     environments), in math (math, mathEnvironments): in $…$, \[…\], \(…\),
#     the math environments, out of \text{…} and the like;
#   - in an environment (inEnvironment: { ENV: { commands, environments
#     } }), and after a command (after: { PREV: { NAME: lift } }; PREV: the
#     command before at the same level of braces and in the same math or
#     text, begin{ENV} or end{ENV}):
#     the lift of each name there, how much more often it is used there
#     than anywhere (its share of the names there over its share of all),
#     counting each use. Only the names of lift 3 at least, used there by
#     3 documents at least (5 after a command), 1% of the names there at
#     least.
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

# The commands and environments of a text, each with its context: its
# mode (text, math), region (preamble, body), the innermost environment
# around it and the command before it at its level of braces
def contexts(text):
    stack = [('text', -1, None)]  # (mode, depth of its group, its delimiter)
    depth, pending = 0, None
    region = 'preamble' if re.search(r'\\documentclass\b', text) else 'body'
    environments = []
    last = {0: None}  # depth → the command before
    for m in TOKEN.finditer(text):
        mode = stack[-1][0]
        env, name, cs, symbol, dollar, brace = m[2], m[1], m[3], m[4], m[5], m[6]
        if brace == '{':
            depth += 1
            last[depth] = None
            if pending: stack.append((pending, depth, None))
        elif brace == '}':
            if len(stack) > 1 and stack[-1][1] == depth: stack.pop()
            last.pop(depth, None)
            depth = max(0, depth - 1)
            last.setdefault(depth, None)
        pending = None
        around = environments[-1] if environments else None
        if name == 'begin':
            yield 'environment', env, mode, region, around, last[depth]
            last[depth] = 'begin{%s}' % env
            if env == 'document': region = 'body'
            environments.append(env)
            if env in MATH_ENVIRONMENTS and mode == 'text': stack.append(('math', -1, 'env:' + env))
        elif name == 'end':
            last[depth] = 'end{%s}' % env
            if env in environments:
                while environments.pop() != env: pass
            if stack[-1][2] == 'env:' + env: stack.pop()
        elif cs:
            yield 'command', cs, mode, region, around, last[depth]
            last[depth] = cs
            if cs in TEXT_ARGUMENT and mode == 'math': pending = 'text'
            elif cs == 'ensuremath' and mode == 'text': pending = 'math'
        elif symbol in ('(', '['):
            stack.append(('math', -1, symbol))
            last[depth] = None
        elif symbol in (')', ']'):
            if stack[-1][2] == {')': '(', ']': '['}[symbol]: stack.pop()
            last[depth] = None
        elif dollar:
            if stack[-1][2] == dollar: stack.pop()
            elif mode == 'text': stack.append(('math', -1, dollar))
            last[depth] = None

NAME = re.compile(r'[\w@*.:-]+')
TABLES = ('packages', 'classes', 'preamble', 'commands', 'environments', 'math', 'mathEnvironments')
counts = {kind: {} for kind in TABLES}
anywhere = {'commands': {}, 'environments': {}}  # in any context
# The uses in contexts: (ENV or PREV, kind, name) → uses, documents; the
# uses of all names in ENV or after PREV; the uses of each name
uses, users, total, overall = {}, {}, {}, {}
documents = 0
def count(table, key):
    table[key] = table.get(key, 0) + 1
for folder in sys.argv[1:]:
    names = {kind: set() for kind in TABLES}
    seen = {'commands': set(), 'environments': set()}
    used = set()
    for root, _, files in os.walk(folder):
        for f in files:
            if not f.lower().endswith(('.tex', '.ltx')):
                continue
            raw = COMMENT.sub(b'', open(os.path.join(root, f), 'rb').read())
            for m in PACKAGE.finditer(raw):
                names['packages'].update(p.strip().decode('latin-1') for p in m[1].split(b',') if p.strip())
            names['classes'].update(m[1].strip().decode('latin-1') for m in CLASS.finditer(raw))
            for kind, name, mode, region, env, prev in contexts(raw.decode('latin-1')):
                if not NAME.fullmatch(name):
                    continue
                plural = kind + 's'
                if mode == 'math':
                    names['math' if kind == 'command' else 'mathEnvironments'].add(name)
                elif region == 'preamble' and kind == 'command':
                    names['preamble'].add(name)
                else:
                    names[plural].add(name)
                seen[plural].add(name)
                count(overall, (plural, name))
                count(overall, plural)
                for key in (('in', env, plural, name) if env and env != 'document' else None,
                            ('after', prev, plural, name) if prev and kind == 'command' else None):
                    if key:
                        count(uses, key)
                        count(total, key[:2] + (plural,))
                        used.add(key)
    if not names['classes'] and not names['commands']:
        continue
    documents += 1
    for kind, found in names.items():
        for n in found:
            count(counts[kind], n)
    for kind, found in seen.items():
        for n in found:
            count(anywhere[kind], n)
    for key in used: count(users, key)

least = max(2, documents // 100)
out = {'documents': documents}
for kind, c in counts.items():
    out[kind] = dict(sorted(((n, k) for n, k in c.items() if k >= least), key=lambda e: (-e[1], e[0])))

# The contexts: the names used there much more than elsewhere
out['inEnvironment'], out['after'] = {}, {}
for key, k in uses.items():
    where, ctx, kind, name = key
    n = total[(where, ctx, kind)]
    lift = (k / n) / (overall[(kind, name)] / overall[kind])
    if lift >= 3 and users[key] >= (3 if where == 'in' else 5) and k >= 0.01 * n:
        if where == 'in':
            out['inEnvironment'].setdefault(ctx, {}).setdefault(kind, {})[name] = round(lift, 1)
        else:
            out['after'].setdefault(ctx, {})[name] = round(lift, 1)
out['inEnvironment'] = {e: {k: dict(sorted(v.items(), key=lambda x: -x[1])) for k, v in t.items()}
                        for e, t in sorted(out['inEnvironment'].items())}
out['after'] = {p: dict(sorted(v.items(), key=lambda x: -x[1])) for p, v in sorted(out['after'].items())}
with open('usage.json', 'w') as f:
    json.dump(out, f, separators=(',', ':'))
    f.write('\n')
print(documents, 'documents,', ', '.join(f'{len(out[k])} {k}' for k in counts) + ',',
      sum(len(v.get('commands', {})) + len(v.get('environments', {})) for v in out['inEnvironment'].values()), 'in environments,',
      sum(len(v) for v in out['after'].values()), 'after commands')
PY
