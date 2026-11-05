#!/usr/bin/env python3
"""Get the TeX Live archive of a bundle and build the bundle, its format and
its prefetch lists, as bundles.toml describes it: made from a TeX Live
archive and a spec (texlive), or a bundle tectonic published (tectonic).

Usage: bundles/build.py [--download] [--force] NAME

  NAME        a bundle of bundles.toml, e.g. tt2026
  --download  download the archive when it is missing (several GB)
  --force     build the bundle again even if it exists

Each step is skipped when its result is there:
  1. the archive (TEXLIVE.tar.xz, or TECTONIC.tar), checked against its
     sha256; without it, this prints where to download it
  2. extracted (TEXLIVE/; a tectonic bundle is extracted in 3)
  3. the bundle (NAME/, NAME.lst), by make-bundle.py, or the files of the
     tectonic bundle, checked against the expected SHA256SUM; and NAME.dirs,
     the directory of each file in TeX Live (a tectonic bundle has none:
     those of other bundles' .dirs, for the same names), which deploy.sh
     packs small files by
  4. the format of the local app, by make -C engine: build/txetex.fmt for
     its default bundle (app/config.js), build/txetex-NAME.fmt for the
     others; deploy/deploy.sh makes its own formats, one per bundle
  5. the prefetch lists (NAME.deps), by make-prefetch.py, with a format of
     its engine (build/prefetch-NAME.fmt)

The local app reads NAME/, NAME.lst and NAME.deps where they are (see
app/config.js).

Files are made in bundles/, or in TEXLIVE_DIR for the
archive and its extracted tree.
"""

import hashlib, os, re, shutil, subprocess, sys, tomllib

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)


def say(text):
    print(f'\n== {text}', flush=True)


def run(*cmd, **kw):
    print('$', ' '.join(cmd), flush=True)
    subprocess.run(cmd, check=True, **kw)


def sha256(path):
    h = hashlib.sha256()
    with open(path, 'rb') as f:
        while chunk := f.read(1 << 22):
            h.update(chunk)
    return h.hexdigest()


def checked(path, expected):
    """Whether path has the expected sha256; remembered next to it, by size
    and date, as hashing takes a while."""
    st = os.stat(path)
    mark = f'{expected} {st.st_size} {st.st_mtime_ns}'
    stamp = path + '.checked'
    if os.path.exists(stamp) and open(stamp).read() == mark:
        return True
    print(f'checking {os.path.basename(path)} ({st.st_size / 1e9:.1f} GB)...', flush=True)
    if sha256(path) != expected:
        return False
    with open(stamp, 'w') as f:
        f.write(mark)
    return True


def flat_bundle(tarball, out):
    """The files of a tectonic bundle, as make-bundle.py writes a bundle: a
    flat directory, read-only files dated 1970, SHA256SUM (its own digest,
    replacing tectonic's) and OUT.lst"""
    part = out + '.part'
    if os.path.exists(part):
        shutil.rmtree(part)
    os.makedirs(part)
    run('tar', 'xf', tarball, '-C', part)
    digests = {}
    for entry in os.scandir(part):
        if not entry.is_file(follow_symlinks=False):
            sys.exit(f'{tarball}: {entry.name} is not a file: not a flat bundle')
        if entry.name == 'SHA256SUM':
            os.remove(entry.path)
            continue
        # Some files of tectonic's archives are not readable
        os.chmod(entry.path, 0o444)
        digests[entry.name] = sha256(entry.path)
        os.utime(entry.path, (0, 0))
    names = sorted(digests, key=str.encode)
    h = hashlib.sha256()
    for base in names:
        h.update(f'{base}\0{digests[base]}\n'.encode())
    with open(os.path.join(part, 'SHA256SUM'), 'w') as f:
        f.write(h.hexdigest())
    os.chmod(os.path.join(part, 'SHA256SUM'), 0o444)
    with open(out + '.lst', 'w') as f:
        f.write(''.join(n + '\n' for n in sorted(names + ['SHA256SUM'], key=str.encode)))
    os.rename(part, out)
    print(f'{len(names)} files')


def borrowed_dirs(bundle):
    """NAME.dirs of a bundle without directories: those that other bundles
    give the same names"""
    known = {}
    for other in sorted(os.listdir(HERE)):
        if other.endswith('.dirs') and other != os.path.basename(bundle) + '.dirs':
            for line in open(os.path.join(HERE, other)):
                name, _, d = line.rstrip('\n').partition('\t')
                known.setdefault(name, d)
    names = sorted((n for n in os.listdir(bundle) if n != 'SHA256SUM'), key=str.encode)
    with open(bundle + '.dirs', 'w') as f:
        for n in names:
            f.write(f'{n}\t{known.get(n, "")}\n')
    print(f'directories of {sum(n in known for n in names)} of {len(names)} files, from other bundles')


def default_bundle():
    """The bundle of new projects of the local app"""
    m = re.search(r"defaultBundle: '([^']*)'", open(os.path.join(REPO, 'app', 'config.js')).read())
    return m and m.group(1)


def main(args):
    download = '--download' in args
    force = '--force' in args
    names = [a for a in args if not a.startswith('--')]
    if len(names) != 1:
        sys.exit(__doc__)
    with open(os.path.join(HERE, 'bundles.toml'), 'rb') as f:
        bundles = tomllib.load(f)
    name = names[0]
    if name not in bundles:
        sys.exit(f'{name}: not in bundles.toml ({", ".join(bundles)})')
    b = bundles[name]
    texlive_dir = os.environ.get('TEXLIVE_DIR', HERE)
    tectonic = b.get('tectonic')
    if tectonic:
        archive, tree = os.path.join(texlive_dir, tectonic + '.tar'), None
    else:
        archive = os.path.join(texlive_dir, b['texlive'] + '.tar.xz')
        tree = os.path.join(texlive_dir, b['texlive'])
    bundle = os.path.join(HERE, name)

    say(f'archive {archive}')
    if not os.path.exists(archive):
        if not download:
            print(f'missing; download it (about {b["size_gb"]} GB) from one of\n' +
                  ''.join(f'  {u}\n' for u in b['urls']) +
                  f'into {texlive_dir}, or run again with --download')
            sys.exit(1)
        part = archive + '.part'
        for url in b['urls']:
            # -C -: an interrupted download resumes
            if subprocess.run(['curl', '-fL', '-C', '-', '-o', part, url]).returncode == 0:
                os.rename(part, archive)
                break
        else:
            sys.exit('download failed from every address')
    if not checked(archive, b['sha256']):
        sys.exit(f'{archive}: sha256 differs from bundles.toml: a different or damaged archive')
    print('ok')

    if tree:
        say(f'extracted {tree}')
        if not os.path.isdir(os.path.join(tree, 'texmf-dist')):
            run('tar', 'xf', archive, '-C', texlive_dir)
        print('ok')

    made = False
    say(f'bundle {bundle}')
    if force and os.path.exists(bundle):
        shutil.rmtree(bundle)
    if not os.path.exists(os.path.join(bundle, 'SHA256SUM')):
        if os.path.exists(bundle):
            shutil.rmtree(bundle)  # unfinished
        if tectonic:
            flat_bundle(archive, bundle)
        else:
            run(sys.executable, os.path.join(HERE, 'make-bundle.py'),
                os.path.join(HERE, b['spec']), tree, bundle)
        made = True
    if made or not os.path.exists(bundle + '.dirs'):
        say(f'directories {name}.dirs')
        if tectonic:
            borrowed_dirs(bundle)
        else:
            run(sys.executable, os.path.join(HERE, 'make-bundle.py'), '--dirs-only',
                os.path.join(HERE, b['spec']), tree, bundle)
    digest = open(os.path.join(bundle, 'SHA256SUM')).read().strip()
    if digest != b.get('bundle_sha256', digest):
        print(f'warning: SHA256SUM {digest} differs from bundles.toml {b["bundle_sha256"]}:\n'
              f'  make-bundle.py, the spec or the archive changed; update bundles.toml if intended')
    else:
        print(f'ok, SHA256SUM {digest[:16]}')

    fmt = 'build/txetex.fmt' if name == default_bundle() else f'build/txetex-{name}.fmt'
    say(f'format {fmt}')
    if made or not os.path.exists(os.path.join(REPO, fmt)):
        if os.path.exists(os.path.join(REPO, fmt)):
            os.remove(os.path.join(REPO, fmt))
        run('make', '-C', os.path.join(REPO, 'engine'), f'../{fmt}', f'FORMAT=../{fmt}',
            f'BUNDLE=../bundles/{name}')
    else:
        print('there (remove it to make it again)')

    say(f'prefetch lists {name}.deps')
    if made or not os.path.exists(bundle + '.deps'):
        # make-prefetch.py runs the release engine, which reads its own formats
        # only: one made by it, for the prefetch lists
        pfmt = f'build/prefetch-{name}.fmt'
        if os.path.exists(os.path.join(REPO, pfmt)):
            os.remove(os.path.join(REPO, pfmt))
        run('make', '-C', os.path.join(REPO, 'engine'), f'../{pfmt}', f'FORMAT=../{pfmt}',
            f'BUNDLE=../bundles/{name}', 'FORMAT_ENGINE=../build/engine/release/dxetex-bin.exe')
        run(sys.executable, os.path.join(HERE, 'make-prefetch.py'), bundle,
            env={**os.environ, 'FORMAT': os.path.join(REPO, pfmt)})
    else:
        print('there')


if __name__ == '__main__':
    main(sys.argv[1:])
