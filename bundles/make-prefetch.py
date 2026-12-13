#!/usr/bin/env python3
"""Make the prefetch lists of a bundle: what to download together.

Usage: make-prefetch.py BUNDLE [CORPUS]

  BUNDLE  the bundle directory (e.g. tt2026); writes BUNDLE.deps
  CORPUS  documents to learn the startup set from: a directory with a
          tex.lst of main files, one per line (default: $CORPUS, else
          tests/engine if there). Without, the startup set is only what
          the renderer needs, and BUNDLE.usage counts no document

TeX asks for bundle files one at a time, each a round trip. The app
downloads ahead instead (see worker.js):

- For each package and class, the files a document loading only it reads
  (beyond plain article): compiled here with the native engine.
- At startup, the files read by at least SHARE of the documents of CORPUS
  (mostly fonts, whose sizes depend on the document), in the order they
  are first needed.

The renderer needs files TeX does not read: pdftex.map, and the Type 1
font (and encoding) of each TFM font, found as renderer/fonts.js does.
They are added to the lists.

BUNDLE.deps: one line per list, `NAME FILE...`; NAME `*` is the startup
set. Lines starting with # are comments.

BUNDLE.usage: how many documents of CORPUS read each file (with what the
renderer needs), `COUNT NAME` lines, after `# documents N`: what
make-packs.py packs together.

The engine is build/driver/retcon/dxetex-bin.exe (READ_TRACE set: it
prints the files it reads) with the format FORMAT (default
build/txetex.fmt), made from BUNDLE by that engine (see build.py).
It runs in build/prefetch; the whole takes a few minutes.
"""

import os, re, shutil, subprocess, sys
from collections import Counter
from concurrent.futures import ThreadPoolExecutor

SHARE = 0.2
REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
EXE = os.path.join(REPO, 'build/driver/retcon/dxetex-bin.exe')
FORMAT = os.environ.get('FORMAT') or os.path.join(REPO, 'build/txetex.fmt')
WORK = os.path.join(REPO, 'build/prefetch')

BODY = '\\begin{document}\nText \\textbf{bold} \\emph{it} $x^2+\\alpha$\n\\end{document}\n'
READ = re.compile(r'^read \d+ bytes of \.\./bundle/(.*)$', re.M)


def compile_reads(directory, name, timeout=60):
    """Bundle files read compiling directory/name, in order, once each."""
    try:
        # The reads are on stdout. Not with stderr: a line written there can
        # land in the middle of one of them, which is then lost
        r = subprocess.run([EXE, FORMAT, name], cwd=directory, timeout=timeout,
                           env={**os.environ, 'READ_TRACE': '1'},
                           stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
        log = r.stdout.decode('utf-8', 'replace')
    except subprocess.TimeoutExpired as e:
        log = (e.stdout or b'').decode('utf-8', 'replace')
    return list(dict.fromkeys(READ.findall(log)))


def package_reads(name):
    """Files read by a document loading only name (.sty or .cls), or plain article."""
    d = os.path.join(WORK, 'packages', name or 'article')
    os.makedirs(d, exist_ok=True)
    if name and name.endswith('.cls'):
        head = f'\\documentclass{{{name[:-4]}}}\n'
    else:
        head = '\\documentclass{article}\n' + (f'\\usepackage{{{name[:-4]}}}\n' if name else '')
    with open(os.path.join(d, 't.tex'), 'w') as f:
        f.write(head + BODY)
    reads = compile_reads(d, 't.tex', timeout=30)
    shutil.rmtree(d, ignore_errors=True)
    return name, reads


def corpus_reads(corpus):
    """Files read by each document of the corpus, compiled in a copy."""
    mains = [l.strip() for l in open(os.path.join(corpus, 'tex.lst')) if l.strip()]
    copy = os.path.join(WORK, 'corpus')
    shutil.rmtree(copy, ignore_errors=True)
    for top in sorted({m.split('/')[0] for m in mains}):
        # Links to the sources: the engine writes its outputs next to them
        shutil.copytree(os.path.join(corpus, top), os.path.join(copy, top),
                        copy_function=os.symlink)
    os.symlink(os.path.join(WORK, 'bundle'), os.path.join(copy, 'bundle'))
    with ThreadPoolExecutor(os.cpu_count()) as pool:
        result = list(pool.map(lambda m: compile_reads(os.path.join(copy, os.path.dirname(m)),
                                                       os.path.basename(m), timeout=300), mains))
    shutil.rmtree(copy, ignore_errors=True)
    return result


def font_map(bundle):
    """pdftex.map as renderer/fonts.js reads it: tfm name -> [font file, encoding]."""
    result = {}
    with open(os.path.join(bundle, 'pdftex.map'), encoding='latin1') as f:
        for line in f:
            line = line.rstrip('\n')
            if not line or line[0] in '%#*;':
                continue
            fields = re.findall(r'"[^"]*"|\S+', line)
            files = [re.sub(r'^<[<\[]?', '', x) for x in fields[1:] if x[0] == '<']
            entry = [next((x for x in files if not x.lower().endswith('.enc')), None),
                     next((x for x in files if x.lower().endswith('.enc')), None)]
            result.setdefault(fields[0], entry)
    return result


def default_corpus():
    corpus = os.environ.get('CORPUS') or os.path.join(REPO, 'tests/engine')
    return corpus if os.path.exists(os.path.join(corpus, 'tex.lst')) else None


def main(bundle, corpus=None):
    corpus = corpus or default_corpus()
    bundle = os.path.abspath(bundle.rstrip('/'))
    names = set(os.listdir(bundle))
    os.makedirs(WORK, exist_ok=True)
    link = os.path.join(WORK, 'bundle')
    if os.path.lexists(link):
        os.remove(link)
    os.symlink(bundle, link)
    os.makedirs(os.path.join(WORK, 'packages'), exist_ok=True)
    # The engine looks in ../bundle: relative, the link survives moving WORK
    up = os.path.join(WORK, 'packages', 'bundle')
    if os.path.lexists(up):
        os.remove(up)
    os.symlink(os.path.join('..', 'bundle'), up)

    fonts = font_map(bundle)
    def with_renderer(files):
        """files, with what the renderer needs to draw their TFM fonts."""
        out = list(files)
        for f in files:
            if f.endswith('.tfm'):
                file, enc = fonts.get(f[:-4], [None, None])
                out += [x for x in (file or f[:-4] + '.pfb', enc) if x and x in names]
        return list(dict.fromkeys(out))

    packages = sorted(n for n in names if n.endswith(('.sty', '.cls')))
    print(f'compiling {len(packages)} packages and classes', flush=True)
    with ThreadPoolExecutor(os.cpu_count()) as pool:
        _, base = package_reads(None)
        # Nothing read: the engine does not run (another engine's format?)
        if not base:
            sys.exit(f'{EXE} {FORMAT}: a plain article reads no file of the bundle: '
                     'is the format that of this engine?')
        reads = dict(pool.map(package_reads, packages, chunksize=8))
    lists = {}
    for name, files in reads.items():
        own = [f for f in files if f != name and (name.endswith('.cls') or f not in base)]
        if own:
            lists[name] = with_renderer(own)

    if corpus:
        print(f'compiling the documents of {corpus}', flush=True)
        docs = [r for r in corpus_reads(corpus) if r]
    else:
        print('no corpus (CORPUS): a startup set of what the renderer needs only', flush=True)
        docs = []
    use, place = Counter(), Counter()
    for r in docs:
        for i, f in enumerate(r):
            use[f] += 1
            place[f] += i / len(r)
    startup = sorted((f for f, c in use.items() if c >= SHARE * len(docs)),
                     key=lambda f: place[f] / use[f])
    startup = with_renderer(['pdftex.map'] + startup)
    usage = Counter(f for r in docs for f in with_renderer(r))
    with open(bundle + '.usage', 'w') as f:
        f.write(f'# Usage of {os.path.basename(bundle)}, made by make-prefetch.py\n# documents {len(docs)}\n')
        for name, count in sorted(usage.items(), key=lambda x: (-x[1], x[0])):
            f.write(f'{count} {name}\n')

    out = bundle + '.deps'
    with open(out, 'w') as f:
        f.write(f'# Prefetch lists of {os.path.basename(bundle)}, made by make-prefetch.py\n'
                f'# from {len(packages)} packages and {len(docs)} documents\n')
        f.write(' '.join(['*'] + startup) + '\n')
        for name in sorted(lists):
            f.write(' '.join([name] + lists[name]) + '\n')
    print(f'{out}: {len(lists)} lists, startup set of {len(startup)} files '
          f'({sum(os.path.getsize(os.path.join(bundle, x)) for x in startup) / 1e6:.1f} MB)')


if __name__ == '__main__':
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    main(*sys.argv[1:])
