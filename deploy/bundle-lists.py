#!/usr/bin/env python3
"""The lists deploy.sh uploads with a bundle, so that each file is stored
once in the bucket, in the folder of the first bundle that had it.

Usage:
  bundle-lists.py sums BUNDLE OUT
      OUT: 'SHA256  NAME' per file of the directory BUNDLE, sorted by name,
      checked against BUNDLE/SHA256SUM (see make-bundle.py). Skipped when
      OUT was made from this bundle already.
  bundle-lists.py list NAME SUMS [LIST SUMS]...
      Prints the list of the bundle NAME (e.g. tt2026/v1, a revision of
      tt2026), whose files SUMS has. The LIST SUMS pairs are those of the
      bundles before it, as in the bucket: a file of one of them with the
      same name and contents stays in its folder. The list is:
          # NAME SHA256SUM ~h
          @FOLDER
          FILE...
      where FOLDER is the bundle storing the files after it, under files/,
      each as FILE~h: the file, with its sha256 on a first line (~h, the
      SUFFIX of the header). deploy.sh then adds the packs, if any
      (bundles/make-packs.py): an '@packs/NAME' line, then a '=' line per
      pack; the files stay listed in their folders too. The format is
      described in deploy/BUNDLES.md.

The bundles of a bucket form a chain: a list, once uploaded, does not
change, and the folders it names are never removed while it is served.
"""

import hashlib, os, sys

# How deploy.sh stores the files: FILE~h, with their sha256 first
SUFFIX = '~h'


def read_sums(path):
    """name → sha256, in the order of the file"""
    sums = {}
    with open(path, encoding='utf-8') as f:
        for line in f:
            sha, name = line.rstrip('\n').split('  ', 1)
            sums[name] = sha
    return sums


def digest(sums):
    """The SHA256SUM of these files (make-bundle.py)"""
    h = hashlib.sha256()
    for name in sorted(sums, key=str.encode):
        h.update(f'{name}\0{sums[name]}\n'.encode())
    return h.hexdigest()


def sums(bundle, out):
    expected = open(os.path.join(bundle, 'SHA256SUM')).read().strip()
    key = out + '.key'
    if os.path.exists(out) and os.path.exists(key) and open(key).read() == expected:
        return
    print(f'hashing the files of {bundle}...', file=sys.stderr, flush=True)
    result = {}
    for entry in os.scandir(bundle):
        if entry.name == 'SHA256SUM' or not entry.is_file():
            continue
        h = hashlib.sha256()
        with open(entry.path, 'rb') as f:
            while chunk := f.read(1 << 20):
                h.update(chunk)
        result[entry.name] = h.hexdigest()
    if digest(result) != expected:
        sys.exit(f'{bundle}: its files do not match its SHA256SUM: changed since make-bundle.py made it?')
    with open(out + '.tmp', 'w', encoding='utf-8') as f:
        for name in sorted(result, key=str.encode):
            f.write(f'{result[name]}  {name}\n')
    os.replace(out + '.tmp', out)
    with open(key, 'w') as f:
        f.write(expected)


def read_list(path):
    """name → folder (the packs left out)"""
    folders, folder, packs = {}, None, False
    with open(path, encoding='utf-8') as f:
        for line in f:
            line = line.rstrip('\n')
            if not line or line[0] == '#':
                continue
            if line[0] == '@':
                folder, packs = line[1:], False
            elif line[0] == '=':
                packs = True
            elif not packs:
                folders[line] = folder
    return folders


def make_list(name, sums_path, earlier):
    own = read_sums(sums_path)
    # (file, sha256) → folder, from the bundles before
    stored = {}
    for list_path, earlier_sums in zip(earlier[::2], earlier[1::2]):
        folders = read_list(list_path)
        for file, sha in read_sums(earlier_sums).items():
            if file in folders:
                stored[file, sha] = folders[file]
    groups = {}
    for file, sha in own.items():
        groups.setdefault(stored.get((file, sha), name), []).append(file)
    out = sys.stdout
    out.write(f'# {name} {digest(own)} {SUFFIX}\n')
    for folder in sorted(groups, key=lambda f: (f != name, f)):
        out.write(f'@{folder}\n')
        for file in sorted(groups[folder], key=str.encode):
            out.write(file + '\n')
    shared = len(own) - len(groups.get(name, []))
    print(f'{name}: {len(own)} files, {len(own) - shared} stored in files/{name}, {shared} in earlier folders',
          file=sys.stderr)


def main(args):
    if len(args) == 3 and args[0] == 'sums':
        sums(args[1], args[2])
    elif len(args) >= 3 and args[0] == 'list' and len(args) % 2 == 1:
        make_list(args[1], args[2], args[3:])
    else:
        sys.exit(__doc__)


if __name__ == '__main__':
    main(sys.argv[1:])
