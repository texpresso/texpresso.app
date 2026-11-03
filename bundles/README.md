# Bundles

The TeX files the engine reads, from a TeX Live release:

    bundles/build.py bundle-2026             # prints where to get the archive
    bundles/build.py --download bundle-2026  # or downloads it (5 GB)

`bundles.toml` pins each bundle: the TeX Live texmf archive (by its sha256)
and the tectonic spec (`specs/`, from
[tectonic-texlive-bundles](https://github.com/tectonic-typesetting/tectonic-texlive-bundles))
saying which files to keep, in which order, and the patches. The script
checks the archive, extracts it, and makes at the top of the repository:

- `bundle-2026/`, the flat bundle, and `bundle-2026.lst` its names
  (`engine/host/make-bundle.py`): the same `SHA256SUM` each time;
- the format `engine/host/txetex.fmt` (`make -C engine format`);
- `bundle-2026.deps`, the prefetch lists (`engine/host/make-prefetch.py`);
- `engine/host/bundle.lst` and `bundle.deps`, read by the local app.

None of these is in git. Each step is skipped when its result is there;
`--force` builds the bundle again.
