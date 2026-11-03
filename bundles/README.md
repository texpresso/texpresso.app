# Bundles

The TeX files the engine reads, from a TeX Live release:

    bundles/build.py tt2026             # prints where to get the archive
    bundles/build.py --download tt2026  # or downloads it (5 GB)

`bundles.toml` pins each bundle, made one of two ways:
- `tt2026`: a TeX Live texmf archive (by its sha256) and the tectonic spec
  (`specs/`, from
  [tectonic-texlive-bundles](https://github.com/tectonic-typesetting/tectonic-texlive-bundles))
  saying which files to keep, in which order, and the patches;
- `tt2022`: a bundle tectonic published (`tlextras-2022.0r0.tar`, its
  `default_bundle_v33`), used as it is.

The script checks the archive, extracts it, and makes in `bundles/`:

- `NAME/`, the flat bundle, and `NAME.lst` its names
  (`bundles/make-bundle.py`): the same `SHA256SUM` each time;
- the format of the local app (`make -C engine`): `build/txetex.fmt` for
  its default bundle, `build/txetex-NAME.fmt` for the others
  (`deploy/deploy.sh` makes its own, one per bundle);
- `NAME.deps`, the prefetch lists (`bundles/make-prefetch.py`).

The local app reads them there (`app/config.js`).

A bundle's name is that of its files in the app, in the bucket and in the
projects using it. Once deployed, a bundle's revision does not change: a
fix is the next `revision` in `bundles.toml`, a new TeX Live a new name.
None of these is in git. Each step is skipped when its result is there;
`--force` builds the bundle again.

The archives, and the extracted TeX Live tree, go in `bundles/` too, or in
`TEXLIVE_DIR`.
