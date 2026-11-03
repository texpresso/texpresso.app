#!/usr/bin/env python3
"""Make a flat bundle from a TeX Live texmf tree, following a tectonic
bundle spec (bundle.toml, include/, patches/).

Usage: make-bundle.py [--dirs-only] SPEC TEXMF OUT

  SPEC   directory of the tectonic spec, e.g. texlive2024-0312
  TEXMF  the extracted texlive-YYYYMMDD-texmf directory, which replaces the
         tarball named by the spec
  OUT    the bundle directory to write (must not exist)

Tectonic bundles keep the tree and a search path; this bundle is flat, as
the engine looks files up by name: each name keeps the file the search
path would find first.

- Files matching the global or the input `ignore` patterns are dropped.
- The inputs are searched in the spec's order (include, then texlive).
  Within texlive, a file is reachable only below a `search_order` entry
  (kpathsea syntax: braces, `//` for the subdirectories); others are
  dropped. Ties under one entry go to the shallower path, then the first
  in byte order.
- The patches (first line: the path, maybe with braces; then a diff) are
  applied with patch(1) to the files kept.
- SHA256SUM holds a digest of the names and contents, as in the previous
  bundle; OUT.lst lists the names.
- OUT.dirs says where each file comes from: NAME, a tab, its directory in
  its input (e.g. texlive/fonts/tfm/public/lm). deploy.sh packs small
  files of a directory together. --dirs-only writes it alone, for a bundle
  made before.
"""

import hashlib, os, re, shutil, subprocess, sys, tomllib
from concurrent.futures import ThreadPoolExecutor


def braces(pattern):
    """Expand {a,b} alternatives, in order."""
    m = re.search(r'\{([^{}]*)\}', pattern)
    if not m:
        return [pattern]
    return [x for alt in m.group(1).split(',')
            for x in braces(pattern[:m.start()] + alt + pattern[m.end():])]


def walk(root):
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames.sort()
        for name in sorted(filenames):
            full = os.path.join(dirpath, name)
            if os.path.isfile(full):
                yield os.path.relpath(full, root), full


def matcher(patterns):
    rs = [re.compile(p) for p in patterns]
    return lambda path: any(r.fullmatch(path) for r in rs)


def rank_in(entries, rel):
    """Index of the first search entry that reaches rel, or None."""
    d = os.path.dirname(rel)
    for i, (prefix, deep) in enumerate(entries):
        if d == prefix or (deep and (prefix == '' or d.startswith(prefix + '/'))):
            return i
    return None


def entries_of(search):
    result = []
    for s in search:
        for e in braces(s):
            deep = e.endswith('//')
            result.append((e.rstrip('/'), deep))
    return result


def sha256(path):
    h = hashlib.sha256()
    with open(path, 'rb') as f:
        while chunk := f.read(1 << 20):
            h.update(chunk)
    return h.hexdigest()


def write_dirs(chosen, out):
    with open(out.rstrip('/') + '.dirs', 'w') as f:
        for base in sorted(chosen, key=str.encode):
            _, rel, _, name = chosen[base]
            f.write(f'{base}\t{name}/{os.path.dirname(rel)}\n')


def main(spec, texmf, out, dirs_only=False):
    with open(os.path.join(spec, 'bundle.toml'), 'rb') as f:
        conf = tomllib.load(f)
    bundle, inputs = conf['bundle'], conf['inputs']
    ignored_everywhere = matcher(bundle.get('ignore', []))

    # name -> (rank, path in input, full path, input)
    chosen, dropped, unreachable, shadowed = {}, 0, 0, 0
    for group, item in enumerate(bundle['search_order']):
        if item == '/':
            continue  # no files at the root of the spec
        name = item['input']
        inp = inputs[name]
        src = inp['source']
        if 'dir' in src:
            root = os.path.join(spec, src['dir']['path'])
        else:  # the tarball, already extracted
            sub = src['tarball']['root_dir'].split('/', 1)[1]
            root = os.path.join(texmf, sub)
        ignored = matcher(inp.get('ignore', []))
        entries = entries_of(inp['search_order']) if 'search_order' in inp else None
        for rel, full in walk(root):
            if ignored(rel) or ignored_everywhere('/' + rel):
                dropped += 1
                continue
            if entries is None:
                entry = 0
            else:
                entry = rank_in(entries, rel)
                if entry is None:
                    unreachable += 1
                    continue
            rank = (group, entry, rel.count('/'), rel.encode())
            base = os.path.basename(rel)
            old = chosen.get(base)
            if old is None or rank < old[0]:
                shadowed += old is not None
                chosen[base] = (rank, rel, full, name)
            else:
                shadowed += 1

    # The patches, for the files kept
    patches = {}
    for name, inp in inputs.items():
        if 'patch_dir' not in inp:
            continue
        pdir = os.path.join(spec, inp['patch_dir'])
        for p in sorted(os.listdir(pdir)):
            with open(os.path.join(pdir, p)) as f:
                target, diff = f.read().split('\n', 1)
            targets = set(braces(target.strip()))
            hits = [base for base, (_, rel, _, n) in chosen.items()
                    if n == name and rel in targets]
            if not hits:
                sys.exit(f'{p}: no kept file among {sorted(targets)}')
            for base in hits:
                patches[base] = (p, diff)

    write_dirs(chosen, out)
    if dirs_only:
        return
    os.makedirs(out)
    def copy(base):
        _, rel, full, _ = chosen[base]
        dst = os.path.join(out, base)
        if base in patches:
            p, diff = patches[base]
            r = subprocess.run(['patch', '-s', '-o', dst, full], input=diff,
                               text=True, capture_output=True)
            if r.returncode:
                raise RuntimeError(f'{p} on {rel}: {r.stdout}{r.stderr}')
        else:
            shutil.copyfile(full, dst)
        digest = sha256(dst)
        os.chmod(dst, 0o444)
        os.utime(dst, (0, 0))
        return base, digest

    with ThreadPoolExecutor(16) as pool:
        digests = dict(pool.map(copy, chosen, chunksize=256))

    names = sorted(digests, key=str.encode)
    h = hashlib.sha256()
    for base in names:
        h.update(f'{base}\0{digests[base]}\n'.encode())
    with open(os.path.join(out, 'SHA256SUM'), 'w') as f:
        f.write(h.hexdigest())
    os.chmod(os.path.join(out, 'SHA256SUM'), 0o444)
    names = sorted(names + ['SHA256SUM'], key=str.encode)
    with open(out.rstrip('/') + '.lst', 'w') as f:
        f.write(''.join(n + '\n' for n in names))

    print(f'{len(digests)} files ({len(patches)} patched); '
          f'{dropped} ignored, {unreachable} outside the search path, '
          f'{shadowed} shadowed by an earlier file of the same name')
    for base, (p, _) in sorted(patches.items()):
        print(f'  patched {base} ({p}, from {chosen[base][1]})')


if __name__ == '__main__':
    args = [a for a in sys.argv[1:] if a != '--dirs-only']
    if len(args) != 3:
        sys.exit(__doc__)
    main(*args, dirs_only='--dirs-only' in sys.argv)
