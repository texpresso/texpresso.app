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
  2. extracted (TEXLIVE/; a tectonic bundle is extracted in 3); with tlnet,
     updated to that snapshot of TeX Live's updates (TEXLIVE+tlnet-DATE/):
     the packages changed since tlnet_base, the snapshot the archive was
     made at, replace theirs (their runfiles: the bundle reads no others),
     each checked against the package database, itself pinned by sha256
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

from concurrent.futures import ThreadPoolExecutor
import hashlib, lzma, os, random, re, shutil, subprocess, sys, tempfile, tomllib

# Dated copies of tlnet, the repository of TeX Live's updates (tlmgr)
TLNET = 'https://texlive.info/tlnet-archive/'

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


def tlpdb(texlive_dir, url, date, expected, download):
    """The packages of TeX Live's package database of the tlnet snapshot of
    date (YYYY/MM/DD): name → {revision, containerchecksum, relocated,
    runfiles, docfiles, srcfiles...}, the files under texmf-dist/"""
    path = os.path.join(texlive_dir, 'tlnet', date.replace('/', '-') + '.tlpdb.xz')
    if not os.path.exists(path):
        if not download:
            sys.exit(f'{path} missing: run again with --download')
        os.makedirs(os.path.dirname(path), exist_ok=True)
        run('curl', '-fsSL', '-o', path + '.part', f'{url}{date}/tlnet/tlpkg/texlive.tlpdb.xz')
        os.rename(path + '.part', path)
    if sha256(path) != expected:
        sys.exit(f'{path}: sha256 differs from bundles.toml: another snapshot, or damaged')
    packages, cur, key = {}, None, None
    for line in lzma.open(path, 'rt', encoding='utf-8'):
        line = line.rstrip('\n')
        if not line:
            cur = None
            continue
        if line.startswith(' '):
            f = line.split(' ')[1].replace('RELOC/', 'texmf-dist/', 1)
            if key and f.startswith('texmf-dist/'):
                cur[key].append(f)
            continue
        k, _, v = line.partition(' ')
        if k == 'name':
            cur = packages[v] = {'runfiles': [], 'docfiles': [], 'srcfiles': []}
        key = k if k in ('runfiles', 'docfiles', 'srcfiles') else None
        if cur is not None and k in ('revision', 'containerchecksum', 'containersize', 'relocated'):
            cur[k] = v
    return packages


def platform_or_infrastructure(name):
    """A package of programs for one platform (NAME.x86_64-linux...), or of
    the installer: not in the texmf tree"""
    return name.startswith('00texlive') or ('.' in name and name != 'texlive.infra')


def updated_tree(b, tree, texlive_dir, download):
    """The tree of the archive updated to the tlnet snapshot of the bundle:
    hard links to its files, the packages changed since tlnet_base (the
    snapshot the archive was made at) replaced. Their containers are cached
    in TEXLIVE_DIR/tlnet/archive, by revision."""
    url = b.get('tlnet_url', TLNET)
    out = f'{tree}+tlnet-{b["tlnet"].replace("/", "")}'
    stamp = os.path.join(out, 'tlnet')
    mark = f'{b["texlive"]} {b["tlnet_base"]} {b["tlnet_base_sha256"]} {b["tlnet"]} {b["tlnet_sha256"]}\n'
    if os.path.exists(stamp) and open(stamp).read() == mark:
        return out
    old = tlpdb(texlive_dir, url, b['tlnet_base'], b['tlnet_base_sha256'], download)
    new = tlpdb(texlive_dir, url, b['tlnet'], b['tlnet_sha256'], download)
    names = lambda db: [n for n in db if not platform_or_infrastructure(n)]
    changed = [n for n in names(new) if new[n]['runfiles']
               and (n not in old or old[n].get('revision') != new[n].get('revision'))]
    gone = [n for n in names(old) if n not in new]
    # (a file of a package kept is kept, if a package changed had it too)
    kept = {f for n in names(new) if n not in changed for k in ('runfiles', 'docfiles', 'srcfiles') for f in new[n][k]}
    remove = {f for n in changed + gone if n in old for k in ('runfiles', 'docfiles', 'srcfiles')
              for f in old[n][k]} - kept
    print(f'{len(changed)} packages changed or new ({sum(n not in old for n in changed)} new), '
          f'{len(gone)} removed since {b["tlnet_base"]}')

    cache = os.path.join(texlive_dir, 'tlnet', 'archive')
    os.makedirs(cache, exist_ok=True)
    container = lambda n: os.path.join(cache, f'{n}.r{new[n]["revision"]}.tar.xz')
    missing = [n for n in changed if not os.path.exists(container(n))]
    if missing:
        size = sum(int(new[n].get('containersize', 0)) for n in missing)
        if not download:
            sys.exit(f'{len(missing)} packages to download ({size / 1e6:.0f} MB): run again with --download')
        print(f'downloading {len(missing)} packages ({size / 1e6:.0f} MB)', flush=True)
    def fetch(n):
        part = container(n) + '.part'
        subprocess.run(['curl', '-fsSL', '-o', part, f'{url}{b["tlnet"]}/tlnet/archive/{n}.tar.xz'], check=True)
        if hashlib.sha512(open(part, 'rb').read()).hexdigest() != new[n]['containerchecksum']:
            return n
        os.rename(part, container(n))
    # (8 at a time)
    with ThreadPoolExecutor(8) as pool:
        for i, bad in enumerate(pool.map(fetch, missing)):
            if bad:
                sys.exit(f'{bad}: its checksum differs from the package database')
            if (i + 1) % 200 == 0:
                print(f'  {i + 1}', flush=True)

    # The archive is the base snapshot: a sample of the packages not changed
    # since are the same in it
    same = sorted(n for n in names(new) if n in old and n not in changed and new[n]['runfiles'])
    sample = random.Random(b['tlnet']).sample(same, min(10, len(same)))
    with tempfile.TemporaryDirectory() as d:
        for n in sample:
            subprocess.run(f'curl -fsSL {url}{b["tlnet"]}/tlnet/archive/{n}.tar.xz | tar xJ -C {d} --exclude tlpkg',
                           shell=True, check=True)
            if new[n].get('relocated') == '1':
                os.makedirs(os.path.join(d, 'texmf-dist'), exist_ok=True)
                for entry in os.listdir(d):
                    if entry != 'texmf-dist':
                        subprocess.run(['cp', '-r', os.path.join(d, entry), os.path.join(d, 'texmf-dist')], check=True)
                        shutil.rmtree(os.path.join(d, entry))
        r = subprocess.run(['diff', '-rq', os.path.join(d, 'texmf-dist'), os.path.join(tree, 'texmf-dist')],
                           capture_output=True, text=True)
        differ = [l for l in r.stdout.splitlines() if not l.startswith('Only in ' + os.path.join(tree, 'texmf-dist'))]
        compared = sum(len(files) for _, _, files in os.walk(os.path.join(d, 'texmf-dist')))
        if differ or not compared:
            sys.exit(f'the archive is not the snapshot {b["tlnet_base"]}:\n' + '\n'.join(differ[:10]))
    print(f'the archive has the {compared} files of {len(sample)} packages sampled: ok')

    part = out + '.part'
    if os.path.exists(part):
        shutil.rmtree(part)
    if os.path.exists(out):
        shutil.rmtree(out)
    os.makedirs(part)
    run('cp', '-al', os.path.join(tree, 'texmf-dist'), os.path.join(part, 'texmf-dist'))
    for f in remove:
        try:
            os.remove(os.path.join(part, f))
        except FileNotFoundError:
            pass
    for n in changed:
        # (a relocated package: its paths from texmf-dist)
        where = os.path.join(part, 'texmf-dist') if new[n].get('relocated') == '1' else part
        # its files removed first: those of the archive's tree, hard links,
        # are not written
        listed = subprocess.run(['tar', 'tJf', container(n), '--exclude', 'tlpkg'],
                                capture_output=True, text=True, check=True).stdout.splitlines()
        for f in listed:
            p = os.path.join(where, f)
            if not f.endswith('/') and os.path.lexists(p) and not os.path.isdir(p):
                os.remove(p)
        subprocess.run(['tar', 'xJf', container(n), '-C', where, '--exclude', 'tlpkg'], check=True)
    with open(os.path.join(part, 'tlnet'), 'w') as f:
        f.write(mark)
    os.rename(part, out)
    print(f'{len(remove)} files removed, {len(changed)} packages unpacked')
    return out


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
        if b.get('tlnet'):
            say(f'updated to tlnet {b["tlnet"]}')
            tree = updated_tree(b, tree, texlive_dir, download)
            print(f'ok, {tree}')

    made = False
    say(f'bundle {bundle}')
    if force and os.path.exists(bundle):
        shutil.rmtree(bundle)
    # (made from another input: another revision)
    source = os.path.basename(tree) if tree else tectonic
    made_from = bundle + '.source'
    # (none: made before NAME.source, from the archive itself)
    before = open(made_from).read() if os.path.exists(made_from) else (b.get('texlive') or tectonic)
    if os.path.exists(bundle) and before != source:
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
        with open(made_from, 'w') as f:
            f.write(source)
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
