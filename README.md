
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tsdrtools <img src='man/figures/logo.png' align="right" height="138.5" />

<!-- badges: start -->

[![R build
status](https://github.com/capro-uio/tsdrtools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/capro-uio/tsdrtools/actions)
[![Codecov test
coverage](https://codecov.io/gh/capro-uio/tsdrtools/branch/master/graph/badge.svg)](https://app.codecov.io/gh/capro-uio/tsdrtools?branch=master)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![CRAN
status](https://www.r-pkg.org/badges/version/tsdrtools)](https://CRAN.R-project.org/package=tsdrtools)
<!-- badges: end -->

The goal of tsdrtools is to make it easier for R users of TSD to install
packages that fail install using the TSD mini-CRAN. Certain R-packages
require compilation outside of TSD before they can be installed, and as
such can be burdensom for some users to administer. While the package is
developed with the offline TSD server in mind, it works for any offline
or air-gapped computer.

Since packages often have a myriad of dependencies, this process can
become increasingly cumbersome, as all these extra packages also need to
be obtained, which again might require special compilation.

In the two step procedure here, a package is downloaded together with
all its dependencies into a bundle (a small CRAN-like repository in one
`.tar.gz` file), moved to the offline computer, and installed there.

## Installation

``` r
install.packages("tsdrtools")
```

Every bundle also contains tsdrtools and its dependency cli, so on the
offline computer you can install it with base R from any bundle you
bring in:

``` r
untar("dplyr-bundle.tar.gz")
install.packages("tsdrtools", repos = "file:///full/path/to/dplyr-bundle", type = "source")
```

## Example

This package contains two main functions:

1.  `bundle_packages()` is used on a computer with internet access to
    download a package and its dependencies into a bundle.
2.  `install_bundle()` is used on the offline computer, once the bundle
    is moved there, to install everything in it.

``` r
library(tsdrtools)

# with internet access
bundle_packages("dplyr", path = "dplyr-bundle")

# on the offline computer
status <- install_bundle("dplyr-bundle.tar.gz")
status
error_logs(status)
```

Use `type = "binary"` in `bundle_packages()` to bundle pre-built
packages when the offline computer has no compilers, as long as it runs
the same operating system and R version.

## Limitations

Packages must come from CRAN-like repositories, such as CRAN,
Bioconductor or R-universe; pass several to the `repos` argument.
Packages only available on GitHub are not supported.

## Bug reports

Report bugs using [github
issues](https://github.com/capro-uio/tsdrtools/issues)

## Code of Conduct

Please note that the tsdrtools project is released with a [Contributor
Code of
Conduct](https://contributor-covenant.org/version/2/0/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
