# Preview the dependencies of a package

Lists every package needed to install `package`, following dependencies
recursively through the repositories' source packages. These are the
dependencies
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
downloads alongside `package` (plus cli, rlang and tsdrtools, which
every bundle carries), so it answers "how big will this bundle be?"
before you make it.

## Usage

``` r
get_dependency_tree(
  package,
  type = c("Depends", "Imports", "LinkingTo"),
  repos = getOption("repos"),
  verbose = TRUE,
  ...
)
```

## Arguments

- package:

  Name of the package.

- type:

  Which kinds of dependency to follow, any of `"Depends"`, `"Imports"`,
  `"LinkingTo"`, `"Suggests"` and `"Enhances"`. The default matches what
  installing a package requires.

- repos:

  URLs of the CRAN-like repositories to download from, such as a CRAN
  mirror, Bioconductor or R-universe. Defaults to `getOption("repos")`,
  using the Posit cloud CRAN mirror if no mirror is set.

- verbose:

  Print progress and notices? Set to `FALSE` for silent use in scripts.

- ...:

  Further arguments to
  [`utils::available.packages()`](https://rdrr.io/r/utils/available.packages.html),
  except `repos` and `type`.

## Value

The dependencies, excluding
[`core_pkgs()`](https://capro.dev/tsdrtools/reference/core_pkgs.md), as
a character vector, invisibly.

## Details

With `verbose = TRUE` the dependencies print as a tree. A package that
appears more than once is expanded the first time only, and marked with
`*` after that.

## See also

Other dependencies:
[`core_pkgs()`](https://capro.dev/tsdrtools/reference/core_pkgs.md)

## Examples

``` r
# \donttest{
get_dependency_tree("glue", repos = "https://cloud.r-project.org")
#> glue

deps <- get_dependency_tree(
  "ggplot2",
  repos = "https://cloud.r-project.org",
  verbose = FALSE
)
length(deps)
#> [1] 16
# }
```
