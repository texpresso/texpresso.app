#!/usr/bin/env python3
# The data of app/minted.js, the latexminted of the app, from the Pygments of
# the bundle and the languages of highlight.js:
#
#   deploy/minted-data.py PYGMENTS_DIR HIGHLIGHT_DIR
#
# PYGMENTS_DIR: where the wheel of Pygments of the bundle is unpacked
# (texmf-dist/scripts/minted/pygments-*.whl); HIGHLIGHT_DIR: the package
# @highlightjs/cdn-assets, whose highlight.min.js, languages/*.min.js and
# LICENSE are copied to app/vendor/highlight.
#
# Writes app/minted/styles.json, the style definitions of every Pygments
# style as latexminted writes them (commandprefix PYG), with those of our
# own (deploy/pygments-style-NAME.py: ssr, of ssrmint), and
# app/minted/lexers.json: for each name of a Pygments lexer, the names of
# highlight.js languages to try, in order; and the language files, with
# those highlight.js lacks (deploy/highlight-LANG.js: Lean, ssr of
# ssrmint), which are also lexer names.
import importlib.util, json, os, shutil, sys

pygments_dir, highlight_dir = sys.argv[1:3]
sys.path.insert(0, pygments_dir)
import pygments, pygments.style
from pygments.styles import get_all_styles, get_style_by_name
from pygments.formatters import LatexFormatter
from pygments.lexers import get_all_lexers

app = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'app')
os.makedirs(os.path.join(app, 'minted'), exist_ok=True)

deploy = os.path.dirname(os.path.abspath(__file__))
styles = {s: LatexFormatter(style=get_style_by_name(s), commandprefix='PYG').get_style_defs().lstrip()
          for s in sorted(get_all_styles())}
# Our own styles: the Style class of deploy/pygments-style-NAME.py
for f in sorted(os.listdir(deploy)):
    if f.startswith('pygments-style-') and f.endswith('.py'):
        spec = importlib.util.spec_from_file_location(f[:-3].replace('-', '_'), os.path.join(deploy, f))
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        style = next(v for v in vars(module).values()
                     if isinstance(v, type) and issubclass(v, pygments.style.Style) and v is not pygments.style.Style)
        styles[f[len('pygments-style-'):-3]] = LatexFormatter(style=style, commandprefix='PYG').get_style_defs().lstrip()

# Pygments names whose highlight.js language has another name
manual = {
    'text': 'plaintext', 'output': 'plaintext', 'teraterm': 'plaintext',
    'pycon': 'python-repl', 'python2': 'python', 'py2': 'python', 'ipython': 'python', 'ipython3': 'python',
    'console': 'shell', 'shell-session': 'shell', 'doscon': 'dos', 'ps1con': 'powershell',
    'tex': 'latex', 'html+php': 'php', 'html+django': 'django', 'html+jinja': 'django', 'jinja': 'django',
    'objective-c': 'objectivec', 'objective-c++': 'objectivec', 'c++': 'cpp', 'c#': 'csharp', 'f#': 'fsharp',
    'jsonld': 'json', 'json-object': 'json', 'docker': 'dockerfile', 'make': 'makefile',
    'gas': 'x86asm', 'nasm': 'x86asm', 'tsql': 'sql', 'mysql': 'sql', 'sqlite3': 'sql',
    'postgresql': 'pgsql', 'psql': 'pgsql', 'plpgsql': 'pgsql', 'vb.net': 'vbnet',
    'ts': 'typescript', 'tsx': 'typescript', 'jsx': 'javascript', 'agda': 'haskell', 'idris': 'haskell',
    'lean4': 'lean',
}
# The languages of our own, deploy/highlight-LANG.js
own = sorted(f[len('highlight-'):-len('.js')] for f in os.listdir(deploy)
             if f.startswith('highlight-') and f.endswith('.js'))
lexers = {}
for name, aliases, _, _ in get_all_lexers():
    candidates = []
    for a in list(aliases) + [name.lower()]:
        for c in (manual.get(a), a):
            if c and c not in candidates:
                candidates.append(c)
    for a in aliases:
        lexers[a] = candidates
# (ours are lexers too: ssr is not a lexer of Pygments, but of ssrmint)
for l in own:
    lexers.setdefault(l, [l])

languages = sorted(set(f[:-len('.min.js')] for f in os.listdir(os.path.join(highlight_dir, 'languages'))
                       if f.endswith('.min.js')) | set(own))
with open(os.path.join(app, 'minted', 'styles.json'), 'w') as f:
    json.dump(styles, f, sort_keys=True)
with open(os.path.join(app, 'minted', 'lexers.json'), 'w') as f:
    json.dump({'pygments': pygments.__version__, 'lexers': lexers, 'languages': languages}, f, sort_keys=True)

vendor = os.path.join(app, 'vendor', 'highlight')
os.makedirs(os.path.join(vendor, 'languages'), exist_ok=True)
shutil.copy(os.path.join(highlight_dir, 'highlight.min.js'), vendor)
shutil.copy(os.path.join(highlight_dir, 'LICENSE'), vendor)
for l in languages:
    if l in own:
        shutil.copy(os.path.join(deploy, f'highlight-{l}.js'), os.path.join(vendor, 'languages', l + '.min.js'))
    else:
        shutil.copy(os.path.join(highlight_dir, 'languages', l + '.min.js'), os.path.join(vendor, 'languages'))
print(f'Pygments {pygments.__version__}: {len(styles)} styles, {len(lexers)} lexer names; '
      f'highlight.js: {len(languages)} languages')
