#!/usr/bin/env python3
"""Pack a bundle's files: fewer downloads for a document.

Usage:
  make-packs.py packs BUNDLE LIST OUT FOLDER
      Writes the packs of the directory BUNDLE in OUT, and prints the
      section to add to LIST, the list of the bundle, saying which files
      are in which pack: '@FOLDER', then a line per pack (see list in
      ocaml/src/shared/prefetch.mli). FOLDER: where OUT is, relative to
      the address of the files (deploy.sh: packs/NAME/vREV, under files/).
  make-packs.py local BUNDLE
      For the app served locally: the packs in BUNDLE.packs/, and
      BUNDLE.packed.lst, the list of the bundle (BUNDLE.lst) with them.

Next to BUNDLE: BUNDLE.dirs (build.py), BUNDLE.deps and BUNDLE.usage
(make-prefetch.py).

The section is small (the list is read before TeX starts): pack N (from
0, in the order of the lines) is the file N~h of FOLDER, and its line is
=' and the numbers of its files in the list (their order of first
appearance, from 0), in increasing order: the first one, then the
difference with the one before, separated by spaces. A pack starts, as the
files stored as FILE~h, with the sha256 of the rest (64 hex digits, on a
line); then the lengths of its files, in the order of their names (bytes),
separated by spaces, on a line; then the files, in that order. (So a pack
does not depend on the list: made before the list of a deployment, it
stays as it is.)

A document makes a request per file it reads that is not in a pack, and per
pack. What goes in the packs:

- the core: the files under HOT_MAX read by at least CORE of the documents
  (BUNDLE.usage: those of the corpus of make-prefetch.py, with what the
  renderer needs; no core without a corpus), in
  packs of up to HOT_PACK, by band of use (read by 2^k to 2^(k+1)
  documents), the most read first: a document reads most of a band;
- the small files (under SMALL) of the startup set (BUNDLE.deps), in packs
  of up to PACK, in its order;
- the other small files, in packs of up to PACK, by directory of TeX Live
  (BUNDLE.dirs) and extension: those of a package together.

Measured on 218 arXiv papers (packs made from half of them, used
by the other half), medians: 118 requests a paper without packs, 28 with
them, for 0.8 MB more downloaded (brotli -q 11, the packs compressed
whole; 1.4 MB at 90%). The tour of the app: 12 requests instead of 170.
"""

import hashlib, math, os, sys

CORE = 0.25
HOT_MAX, HOT_PACK = 512 << 10, 8 << 20
SMALL, PACK = 16 << 10, 64 << 10


def plan(bundle):
    """The files of the bundle (sorted), and the packs: lists of names"""
    names = sorted((e.name for e in os.scandir(bundle) if e.is_file() and e.name != 'SHA256SUM'),
                   key=str.encode)
    size = {n: os.path.getsize(os.path.join(bundle, n)) for n in names}
    dirs = dict(l.rstrip('\n').split('\t', 1) for l in open(bundle + '.dirs') if '\t' in l)
    startup = next((l.split()[1:] for l in open(bundle + '.deps') if l.startswith('* ')), [])
    docs, use = None, {}
    for l in open(bundle + '.usage'):
        if l.startswith('# documents '):
            docs = int(l.split()[2])
        elif l.strip() and not l.startswith('#'):
            count, n = l.split()
            use[n] = int(count)
    if docs is None:
        sys.exit(f'{bundle}.usage: no "# documents N" line')
    by_dir = lambda n: (dirs.get(n, ''), os.path.splitext(n)[1], n)

    core = [n for n in names if docs and use.get(n, 0) >= CORE * docs and size[n] < HOT_MAX]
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
    core_size = sum(size[n] for n in core)
    print(f'{os.path.basename(bundle)}: {len(packs)} packs of {sum(map(len, packs))} files '
          f'({len(names) - sum(map(len, packs))} alone); core: {len(core)} files, '
          f'{core_size / 1e6:.1f} MB, {len(groups) - 2} bands', file=sys.stderr)
    return names, packs


def list_names(path):
    """The names of a list, in their order of first appearance"""
    names = {}
    for line in open(path, encoding='utf-8'):
        line = line.rstrip('\n')
        if not line or line[0] in '#@':
            continue
        if line[0] == '=':
            break
        names.setdefault(line, len(names))
    return names


def write_packs(bundle, packs, index, out):
    """The packs into out (those of the same contents kept), and the lines
    of the list"""
    os.makedirs(out, exist_ok=True)
    lines = []
    for k, files in enumerate(packs):
        files = sorted(files, key=str.encode)
        data = [open(os.path.join(bundle, n), 'rb').read() for n in files]
        body = ' '.join(str(len(d)) for d in data).encode() + b'\n' + b''.join(data)
        content = hashlib.sha256(body).hexdigest().encode() + b'\n' + body
        path = os.path.join(out, f'{k}~h')
        if not (os.path.exists(path) and open(path, 'rb').read() == content):
            with open(path + '.tmp', 'wb') as f:
                f.write(content)
            os.replace(path + '.tmp', path)
        prev, deltas = 0, []
        for i in sorted(index[n] for n in files):
            deltas.append(str(i - prev))
            prev = i
        lines.append('=' + ' '.join(deltas))
    # (packs of an earlier run beyond these)
    for old in os.listdir(out):
        k = old[:-2] if old.endswith('~h') else None
        if k is None or not k.isdigit() or int(k) >= len(packs):
            os.remove(os.path.join(out, old))
    return lines


def main(args):
    if len(args) == 5 and args[0] == 'packs':
        bundle, listing, out, folder = os.path.abspath(args[1].rstrip('/')), args[2], args[3], args[4]
        _, packs = plan(bundle)
        index = list_names(listing)
        missing = [n for p in packs for n in p if n not in index]
        if missing:
            sys.exit(f'{listing}: does not list {missing[0]} ({len(missing)} files of the bundle)')
        sys.stdout.write('\n'.join(['@' + folder] + write_packs(bundle, packs, index, out)) + '\n')
    elif len(args) == 2 and args[0] == 'local':
        bundle = os.path.abspath(args[1].rstrip('/'))
        name = os.path.basename(bundle)
        _, packs = plan(bundle)
        index = list_names(bundle + '.lst')
        lines = open(bundle + '.lst', encoding='utf-8').read().rstrip('\n').split('\n')
        lines += [f'@../{name}.packs'] + write_packs(bundle, packs, index, bundle + '.packs')
        with open(bundle + '.packed.lst', 'w') as f:
            f.write('\n'.join(lines) + '\n')
    else:
        sys.exit(__doc__)


if __name__ == '__main__':
    main(sys.argv[1:])
