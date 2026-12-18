# Bundles

The TeX files the engine reads, from a TeX Live release:

    bundles/build.py tt2026             # prints where to get the archive
    bundles/build.py --download tt2026  # or downloads it (5 GB)

`bundles.toml` pins each bundle, made one of two ways:
- `tt2026`: a TeX Live texmf archive (by its sha256) and the tectonic spec
  (`specs/`, from
  [tectonic-texlive-bundles](https://github.com/tectonic-typesetting/tectonic-texlive-bundles))
  saying which files to keep, in which order, and the patches;
- the same, updated to TeX Live's updates of a day (`tlnet`, `tt2026`
  from revision 3): a release's archive is made once, while packages keep
  changing in tlnet, the repository of `tlmgr update`, until the next
  release. [texlive.info](https://texlive.info/tlnet-archive/) keeps a copy
  of tlnet of each day; the script takes its package database (pinned by
  sha256), and the packages changed since the archive was made
  (`tlnet_base`, the first day of the release) replace theirs in a copy of
  its tree (hard links, `TEXLIVE+tlnet-DATE/`). Only their runfiles, the
  bundle reads no others: about 600 MB to download instead of 5 GB, kept
  in `bundles/tlnet/archive` for the next snapshot. A newer day is a new
  revision;
- `tt2022`: a bundle tectonic published (`tlextras-2022.0r0.tar`, its
  `default_bundle_v33`), used as it is.

The script checks the archive, extracts it, and makes in `bundles/`:

- `NAME/`, the flat bundle, and `NAME.lst` its names
  (`bundles/make-bundle.py`): the same `SHA256SUM` each time;
- the format of the local app (`make -C driver`): `build/txetex.fmt` for
  its default bundle, `build/txetex-NAME.fmt` for the others
  (`deploy/deploy.sh` makes its own, one per bundle);
- `NAME.deps`, the prefetch lists, and `NAME.usage`, how many documents
  of a corpus read each file (`bundles/make-prefetch.py`, `CORPUS`: a
  directory of documents with a `tex.lst`; without, no startup set nor core
  packs, the per-package lists only): what
  `deploy.sh` makes the packs of the bundle from (`bundles/make-packs.py`,
  fewer downloads). `bundles/make-packs.py local NAME` makes them for the
  local app (`NAME.packs/`, `NAME.packed.lst`: point `app/config.js` to
  it).

The local app reads them there (`app/config.js`); `deploy/deploy.sh`
uploads them in the format of `deploy/BUNDLES.md`.

A bundle's name is that of its files in the app, in the bucket and in the
projects using it. Once deployed, a bundle's revision does not change: a
fix is the next `revision` in `bundles.toml`, a new TeX Live a new name.
None of these is in git. Each step is skipped when its result is there;
`--force` builds the bundle again.

The archives, and the extracted TeX Live tree, go in `bundles/` too, or in
`TEXLIVE_DIR`.
