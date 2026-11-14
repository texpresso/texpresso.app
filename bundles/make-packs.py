#!/usr/bin/env python3
"""Pack a bundle's files: fewer downloads for a document.

Usage: make-packs.py BUNDLE [FOLDER]

  BUNDLE  the bundle directory (e.g. tt2026), with BUNDLE.lst, BUNDLE.dirs,
          BUNDLE.deps and BUNDLE.usage (make-prefetch.py)
  FOLDER  where the list says the packs are, relative to the address of the
          files (default: ../NAME.packs, next to the bundle)

Writes BUNDLE.packs/, the packs, and BUNDLE.packed.lst, the list of the
bundle with them (see list in ocaml/src/prefetch.mli): the files not packed
by name, then '@FOLDER', then for each pack '=PACK' and 'NAME OFFSET LENGTH'
lines. A pack is the sha256 of the rest (hex, on a line), then its files.

A document makes a request per file it reads that is not in a pack, and per
pack. What goes in the packs:

- the core: the files under HOT_MAX read by at least CORE of the documents
  (BUNDLE.usage: those of tests/engine, with what the renderer needs), in
  packs of up to HOT_PACK, by band of use (read by 2^k to 2^(k+1)
  documents), the most read first: a document reads most of a band;
- the small files (under SMALL) of the startup set (BUNDLE.deps), in packs
  of up to PACK, in its order;
- the other small files, in packs of up to PACK, by directory of TeX Live
  (BUNDLE.dirs) and extension: those of a package together.

Measured on the papers of tests/engine (packs made from half of them, used
by the other half), medians: 118 requests a paper without packs, 28 with
them, for 0.8 MB more downloaded (brotli -q 11, the packs compressed
whole; 1.4 MB at 90%).
"""

import hashlib, math, os, sys

CORE = 0.25
HOT_MAX, HOT_PACK = 512 << 10, 8 << 20
SMALL, PACK = 16 << 10, 64 << 10


def main(bundle, folder=None):
    bundle = os.path.abspath(bundle.rstrip('/'))
    name = os.path.basename(bundle)
    folder = folder or f'../{name}.packs'
    names = [l.rstrip('\n') for l in open(bundle + '.lst') if l.strip()]
    size = {n: os.path.getsize(os.path.join(bundle, n)) for n in names}
    dirs = dict(l.rstrip('\n').split('\t', 1) for l in open(bundle + '.dirs'))
    startup = next(l.split()[1:] for l in open(bundle + '.deps') if l.startswith('* '))
    docs, use = 0, {}
    for l in open(bundle + '.usage'):
        if l.startswith('# documents '):
            docs = int(l.split()[2])
        elif l.strip() and not l.startswith('#'):
            count, n = l.split()
            use[n] = int(count)
    if not docs:
        sys.exit(f'{bundle}.usage: no "# documents N" line')
    by_dir = lambda n: (dirs.get(n, ''), os.path.splitext(n)[1], n)

    core = [n for n in names if use.get(n, 0) >= CORE * docs and size[n] < HOT_MAX]
    band = lambda n: int(math.log2(use[n]))
    groups = [(sorted((n for n in core if band(n) == b), key=by_dir), HOT_PACK)
              for b in sorted({band(n) for n in core}, reverse=True)]
    packed = set(core)
    first = [n for n in dict.fromkeys(startup) if n in size and size[n] < SMALL and n not in packed]
    packed |= set(first)
    rest = sorted((n for n in names if size[n] < SMALL and n not in packed), key=by_dir)
    groups += [(first, PACK), (rest, PACK)]

    packs = []
    for files, limit in groups:
        cur, total = [], 0
        for n in files:
            if cur and total + size[n] > limit:
                packs.append(cur)
                cur, total = [], 0
            cur.append(n)
            total += size[n]
        if cur:
            packs.append(cur)

    out = bundle + '.packs'
    os.makedirs(out, exist_ok=True)
    for old in os.listdir(out):
        os.remove(os.path.join(out, old))
    in_packs = {n for p in packs for n in p}
    # (no comment first: a first '#' line says how the files are stored)
    lines = [n for n in names if n not in in_packs]
    lines.append('@' + folder)
    width = len(str(len(packs)))
    for i, files in enumerate(packs):
        pack = f'{i:0{width}d}'
        data = b''.join(open(os.path.join(bundle, n), 'rb').read() for n in files)
        with open(os.path.join(out, pack), 'wb') as f:
            f.write(hashlib.sha256(data).hexdigest().encode() + b'\n' + data)
        lines.append('=' + pack)
        at = 0
        for n in files:
            lines.append(f'{n} {at} {size[n]}')
            at += size[n]
    with open(bundle + '.packed.lst', 'w') as f:
        f.write('\n'.join(lines) + '\n')
    core_size = sum(size[n] for n in core)
    print(f'{out}: {len(packs)} packs of {len(in_packs)} files ({len(names) - len(in_packs)} alone); '
          f'core: {len(core)} files, {core_size / 1e6:.1f} MB, {len(groups) - 2} bands')


if __name__ == '__main__':
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    main(*sys.argv[1:])
