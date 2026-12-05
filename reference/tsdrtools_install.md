# Installation results

[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
returns a `tsdrtools_install` object: a list holding the status of every
package it tried to install (`success`, a `tsdrtools_status` data frame)
and the build log of each package that failed (`error_logs`, an
`install_error` list). Printing it gives a short summary;
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md)
prints the logs.

## Usage

``` r
tsdrtools_install(success, error_logs)

as_tsdrtools_install(x)

is_tsdrtools_install(x)
```

## Arguments

- success:

  A data frame with columns `success`, `pkg` and `version`, such as a
  `tsdrtools_status`.

- error_logs:

  A named list of character vectors, one per failed package.

- x:

  An object.

## Value

`tsdrtools_install()` and `as_tsdrtools_install()` return a
`tsdrtools_install` object. `is_tsdrtools_install()` returns `TRUE` or
`FALSE`.

## Details

You rarely need to build one yourself. The constructors are exported so
results can be saved, reloaded and inspected later.

## See also

Other installation results:
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md),
[`install_error()`](https://capro.dev/tsdrtools/reference/install_error.md),
[`tsdrtools_status()`](https://capro.dev/tsdrtools/reference/tsdrtools_status.md)

## Examples

``` r
result <- tsdrtools_install(
  tsdrtools_status(
    success = c("success", "failed"),
    pkg = c("glue", "xml2"),
    version = c("1.8.0", "1.3.6")
  ),
  error_logs = list(xml2 = c("checking for libxml-2.0... no", "ERROR"))
)
result
#> # Offline installation status
#> # Installation succeeded for 1 package: glue
#> # Installation *failed* for 1 package: xml2

as.data.frame(result)
#>   success  pkg version
#> 1 success glue   1.8.0
#> 2  failed xml2   1.3.6
is_tsdrtools_install(result)
#> [1] TRUE
```
