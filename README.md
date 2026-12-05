
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tsdrtools <img src='man/figures/logo.png' align="right" height="138.5" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/capro-uio/tsdrtools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/capro-uio/tsdrtools/actions/workflows/R-CMD-check.yaml)
[![airgap](https://github.com/capro-uio/tsdrtools/actions/workflows/airgap.yaml/badge.svg)](https://github.com/capro-uio/tsdrtools/actions/workflows/airgap.yaml)
[![Codecov test
coverage](https://codecov.io/gh/capro-uio/tsdrtools/branch/master/graph/badge.svg)](https://app.codecov.io/gh/capro-uio/tsdrtools?branch=master)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![CRAN
status](https://img.shields.io/cran/v/tsdrtools)](https://CRAN.R-project.org/package=tsdrtools)
<!-- badges: end -->

tsdrtools installs R packages on computers that cannot reach the
internet.

On a computer that can, `bundle_packages()` downloads the packages you
ask for, and every package they depend on, into a single `.tar.gz` file.
You carry that file across to the offline computer, and
`install_bundle()` installs everything in it, in the right order, and
reports what failed and why.

It was written for
[TSD](https://www.uio.no/english/services/it/research/sensitive-data/),
the University of Oslo’s platform for sensitive data, and works on any
offline or air-gapped computer.

## Installation

On the computer with internet access:

``` r
install.packages("tsdrtools")
```

Every bundle carries tsdrtools’ only dependencies, cli and rlang, and
tsdrtools itself once it is on CRAN, so on the offline computer you
install it from the first bundle you bring across, using base R:

``` r
untar("analysis-bundle.tar.gz", tar = "internal")
install.packages(
  "tsdrtools",
  repos = "file:///full/path/to/analysis-bundle",
  type = "source"
)
```

For a bundle made with `type = "binary"`, use `type = "binary"` here
too.

## Usage

``` r
library(tsdrtools)

# on the computer with internet access
bundle_packages(c("dplyr", "xml2"), path = "analysis-bundle")

# on the offline computer
result <- install_bundle("analysis-bundle.tar.gz")
result
error_logs(result)
```

Some packages need system software that R cannot install, such as system
libraries or compilers. `bundle_packages()` lists them when you make the
bundle, so you can arrange them on the offline computer before you
arrive: ask its administrators, or load them as environment modules on
HPC systems.

Packages can come from any CRAN-like repository: CRAN, Bioconductor,
R-universe, or your organisation’s own mirror.

## Learn more

- `vignette("tsdrtools")` walks through the whole workflow, including
  binary bundles and other repositories.\
- `vignette("troubleshooting")` covers installs that fail.\
- `vignette("tsd")` covers what is specific to TSD, and
  `vignette("slurm-setup")` covers using packages in TSD’s cluster jobs.

## TSD resources

tsdrtools is not made or supported by TSD, but USIT’s own documentation
is the place to start for anything about TSD itself:

- [Services for Sensitive Data
  (TSD)](https://www.uio.no/english/services/it/research/sensitive-data/),
  the service’s home page.\
- [Installing and using R in
  TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/software/r/using-R.html),
  including the CRAN and Bioconductor mirrors inside TSD.\
- [Importing data to
  TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/export-and-import/import.html),
  which is how a bundle gets in.\
- [UiO HPC documentation](https://docs.hpc.uio.no/), for running R on
  the Colossus cluster.\
- [TSD help
  pages](https://www.uio.no/english/services/it/research/sensitive-data/help/),
  for everything else.

## Getting help

Report bugs and ask questions in [GitHub
issues](https://github.com/capro-uio/tsdrtools/issues). For a failed
install, include the output of `error_logs()` and `sessionInfo()`.

## Code of Conduct

Please note that the tsdrtools project is released with a [Contributor
Code of
Conduct](https://contributor-covenant.org/version/2/0/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
