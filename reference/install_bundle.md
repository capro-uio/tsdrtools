# Install packages from a bundle

Installs the packages in a bundle made by
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md),
without any internet connection. R works out the install order. Packages
already installed at the bundled version or newer are skipped, so
installing the same bundle twice is harmless.

## Usage

``` r
install_bundle(path, lib = .libPaths()[1], verbose = TRUE, ...)
```

## Arguments

- path:

  Path to a bundle archive (`.tar.gz`) or an unpacked bundle directory.

- lib:

  Library directory to install to. Defaults to the first library on
  [`.libPaths()`](https://rdrr.io/r/base/libPaths.html). On HPC systems,
  a project library that compute nodes can reach is often a better
  choice than your home directory.

- verbose:

  Print progress and notices? Set to `FALSE` for silent use in scripts.

- ...:

  Further arguments to
  [`utils::install.packages()`](https://rdrr.io/r/utils/install.packages.html),
  such as `Ncpus` to build several packages in parallel, or
  `INSTALL_opts` and `configure.vars` for packages that need build
  settings. `lib`, `repos`, `type`, `available`, `keep_outputs` and
  `quiet` are set here.

## Value

A
[tsdrtools_install](https://capro.dev/tsdrtools/reference/tsdrtools_install.md)
object with the status of each package, and the build log of each
package that failed to build from source.

## Details

Installation carries on past packages that fail. Afterwards, print the
result for a summary and pass it to
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md) to
read why each failure happened. Build logs are kept for source bundles;
binary installs rarely fail, and leave no log when they do. With
`verbose = TRUE`, packages that declare system requirements are listed
before installing, since those are the usual cause.

## See also

Other bundling:
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)

## Examples

``` r
# \donttest{
bundle <- bundle_packages(
  "glue",
  path = tempfile("glue-bundle-"),
  repos = "https://cloud.r-project.org",
  verbose = FALSE
)

# on the offline computer
lib <- file.path(tempdir(), "library")
dir.create(lib)
result <- install_bundle(bundle, lib = lib)
#> All bundled packages are already installed.
result
#> # Offline installation status
#> # Installation succeeded for 0 packages: 
#> # Installation *failed* for 0 packages: 
error_logs(result)
# }
```
