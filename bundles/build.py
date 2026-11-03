#!/usr/bin/env python3
"""Get the TeX Live archive of a bundle and build the bundle, its format and
its prefetch lists, as bundles.toml describes it.

Usage: bundles/build.py [--download] [--force] NAME

  NAME        a bundle of bundles.toml, e.g. bundle-2026
  --download  download the archive when it is missing (several GB)
  --force     build the bundle again even if it exists

Each step is skipped when its result is there:
  1. the archive (TEXLIVE.tar.xz), checked against its sha256; without it,
     this prints where to download it
  2. extracted (TEXLIVE/)
  3. the bundle (NAME/, NAME.lst), by engine/host/make-bundle.py, checked
     against the expected SHA256SUM
  4. the format engine/host/txetex.fmt, by make -C engine format
  5. the prefetch lists (NAME.deps), by engine/host/make-prefetch.py
  6. the lists the local app reads: engine/host/bundle.lst, bundle.deps

Files are made at the top of the repository, or in TEXLIVE_DIR for the
archive and its extracted tree.
"""

import hashlib, os, shutil, subprocess, sys, tomllib

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
HOST = os.path.join(REPO, 'engine', 'host')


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
    texlive_dir = os.environ.get('TEXLIVE_DIR', REPO)
    archive = os.path.join(texlive_dir, b['texlive'] + '.tar.xz')
    tree = os.path.join(texlive_dir, b['texlive'])
    bundle = os.path.join(REPO, name)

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
        run(sys.executable, os.path.join(HOST, 'make-bundle.py'),
            os.path.join(HERE, b['spec']), tree, bundle)
        made = True
    digest = open(os.path.join(bundle, 'SHA256SUM')).read().strip()
    if digest != b.get('bundle_sha256', digest):
        print(f'warning: SHA256SUM {digest} differs from bundles.toml {b["bundle_sha256"]}:\n'
              f'  make-bundle.py, the spec or the archive changed; update bundles.toml if intended')
    else:
        print(f'ok, SHA256SUM {digest[:16]}')

    say('format engine/host/txetex.fmt')
    if made or not os.path.exists(os.path.join(HOST, 'txetex.fmt')):
        run('make', '-C', os.path.join(REPO, 'engine'), 'format', f'BUNDLE=../{name}')
    else:
        print('there (make -C engine format to make it again)')

    say(f'prefetch lists {name}.deps')
    if made or not os.path.exists(bundle + '.deps'):
        run(sys.executable, os.path.join(HOST, 'make-prefetch.py'), bundle)
    else:
        print('there')

    say('lists of the local app')
    shutil.copyfile(bundle + '.lst', os.path.join(HOST, 'bundle.lst'))
    shutil.copyfile(bundle + '.deps', os.path.join(HOST, 'bundle.deps'))
    print(f'engine/host/bundle.lst and bundle.deps from {name}')


if __name__ == '__main__':
    main(sys.argv[1:])
