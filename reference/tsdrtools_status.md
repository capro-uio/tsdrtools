# Installation status table

A data frame with one row per package
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
tried to install, found in the `success` element of a
[tsdrtools_install](https://capro.dev/tsdrtools/reference/tsdrtools_install.md)
object.

## Usage

``` r
tsdrtools_status(success, pkg, version)

as_tsdrtools_status(x)

is_tsdrtools_status(x)

is.tsdrtools_status(x)
```

## Arguments

- success:

  Character vector of `"success"` or `"failed"`.

- pkg:

  Character vector of package names.

- version:

  Character vector of the package versions in the bundle.

- x:

  An object. For `as_tsdrtools_status()`, a list or data frame with
  `success`, `pkg` and `version` elements.

## Value

`tsdrtools_status()` and `as_tsdrtools_status()` return a
`tsdrtools_status` data frame. `is_tsdrtools_status()` returns `TRUE` or
`FALSE`.

## See also

Other installation results:
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md),
[`install_error()`](https://capro.dev/tsdrtools/reference/install_error.md),
[`tsdrtools_install()`](https://capro.dev/tsdrtools/reference/tsdrtools_install.md)

## Examples

``` r
status <- tsdrtools_status(
  success = c("success", "failed"),
  pkg = c("glue", "xml2"),
  version = c("1.8.0", "1.3.6")
)
status[status$success == "failed", ]
#>   success  pkg version
#> 2  failed xml2   1.3.6
```
