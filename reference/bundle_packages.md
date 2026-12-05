# Bundle packages for an offline computer

Downloads `packages` and every package they need into a bundle: a small,
CRAN-like repository packed into one `.tar.gz` file. Move that file to
the offline computer however you normally move files there (for TSD, the
import portal) and install from it with
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md).

## Usage

``` r
bundle_packages(
  packages,
  path,
  repos = getOption("repos"),
  type = c("source", "binary"),
  archive = TRUE,
  verbose = TRUE,
  ...
)
```

## Arguments

- packages:

  Character vector of packages to bundle.

- path:

  Directory to create the bundle in. It must not exist yet, or be empty.
  The archive is written next to it, as `<path>.tar.gz`, and its name is
  what the bundle will be called on the offline computer.

- repos:

  URLs of the CRAN-like repositories to download from, such as a CRAN
  mirror, Bioconductor or R-universe. Defaults to `getOption("repos")`,
  using the Posit cloud CRAN mirror if no mirror is set.

- type:

  `"source"`, the default, works on any computer that can build
  packages. `"binary"` needs no compilers on the offline computer, but
  it must run the same operating system and R minor version (for example
  4.5) as the computer that made the bundle. Linux has no binary
  packages on CRAN, so use `"source"` there.

- archive:

  Pack the bundle into a `.tar.gz`? Set to `FALSE` to keep only the
  directory.

- verbose:

  Print progress and notices? Set to `FALSE` for silent use in scripts.

- ...:

  Further arguments to
  [`utils::download.packages()`](https://rdrr.io/r/utils/download.packages.html),
  except `destdir`, `available`, `repos`, `type` and `quiet`, which are
  set here.

## Value

The path to the archive, or to the bundle directory when
`archive = FALSE`, invisibly.

## What goes into a bundle

Dependencies are followed recursively through `Depends`, `Imports` and
`LinkingTo`, the last of which source builds need for C and C++ headers.
Packages that ship with R itself (see
[`core_pkgs()`](https://capro.dev/tsdrtools/reference/core_pkgs.md)) are
left out. Use
[`get_dependency_tree()`](https://capro.dev/tsdrtools/reference/get_dependency_tree.md)
to preview the list.

The bundle always includes cli and rlang, and tsdrtools itself when
`repos` provides it. That means the first step on the offline computer
needs only base R:

    untar("mybundle.tar.gz", tar = "internal")
    install.packages(
      "tsdrtools",
      repos = "file:///full/path/to/mybundle",
      type = "source"
    )

## System requirements

Some packages need software that R cannot install, such as system
libraries or compilers. With `verbose = TRUE`, every bundled package
that declares such requirements is listed, so you can arrange them on
the offline computer before you get there: ask its administrators to
install them, or load them as environment modules on HPC systems.

## See also

Other bundling:
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)

## Examples

``` r
# \donttest{
# on a computer with internet access
bundle <- bundle_packages(
  "glue",
  path = tempfile("glue-bundle-"),
  repos = "https://cloud.r-project.org"
)
#> Downloading 3 packages to /tmp/Rtmpphlr1y/glue-bundle-1be7777eb65b.
#> ✔ Bundle created at /tmp/Rtmpphlr1y/glue-bundle-1be7777eb65b.tar.gz.
#> ℹ Move it to the offline machine and run `install_bundle()`.
bundle
#> [1] "/tmp/Rtmpphlr1y/glue-bundle-1be7777eb65b.tar.gz"

# several packages, from CRAN and Bioconductor
bundle_packages(
  c("glue", "BiocGenerics"),
  path = tempfile("analysis-bundle-"),
  repos = c(
    CRAN = "https://cloud.r-project.org",
    BioCsoft = "https://bioconductor.org/packages/release/bioc"
  ),
  verbose = FALSE
)
# }
```
