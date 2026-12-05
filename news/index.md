# Changelog

## tsdrtools 0.2.0

### Breaking changes

- `tsd_package_prepare()` is replaced by
  [`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md),
  which writes a CRAN-like repository packed as `.tar.gz` instead of a
  flat `.zip`. `path` is now required.
- `tsd_package_install()` is replaced by
  [`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md),
  which installs through
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
  instead of calling `R CMD INSTALL` directly. Bundles made by earlier
  versions cannot be installed.
- The stringi workaround is removed; stringi now ships its ICU data in
  the source package.
- [`get_dependency_tree()`](https://capro.dev/tsdrtools/reference/get_dependency_tree.md)
  loses its internal `i` argument and no longer returns core packages.

### New features

- Bundles always include cli and rlang, and tsdrtools when the
  repository provides it, so tsdrtools can be installed offline from any
  bundle with base R.
- `bundle_packages(type = "binary")` bundles pre-built packages.
- [`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
  skips packages that are already installed at the bundled version or
  newer, works on Windows, and returns a `tsdrtools_install` object with
  the build log of every failed package.
- [`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
  and
  [`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
  list packages that declare system requirements (system libraries,
  compilers), so they can be arranged on the offline machine before
  installing.
- Dependencies now include `LinkingTo`, needed to build packages from
  source.
- Packages from any CRAN-like repository (CRAN, Bioconductor,
  R-universe, local mirrors) can be bundled.

### Bug fixes

- Printing a `tsdrtools_install` object lists every succeeded and failed
  package, not just the first of each, and uses the singular for one.
- [`get_dependency_tree()`](https://capro.dev/tsdrtools/reference/get_dependency_tree.md)
  reads the repository index once instead of once per dependency.
- Installing no longer writes log files next to the bundle, which failed
  with “Permission denied” in read-only import folders such as TSD’s
  ([\#3](https://github.com/capro-uio/tsdrtools/issues/3)).
- Bundles are packed and unpacked with R’s internal tar, so no zip or
  tar program is needed on either computer
  ([\#3](https://github.com/capro-uio/tsdrtools/issues/3)).
- The stringi ICU data workaround is gone; stringi ships its ICU data
  ([\#7](https://github.com/capro-uio/tsdrtools/issues/7)).

## tsdrtools 0.1.02

- New checks if install is complete by capture.output
- workaround for stringi package

## tsdrtools 0.1.01

- Added a `NEWS.md` file to track changes to the package.
- Installs are no longer checked by `installed.packages`but by catching
  errors during install
