# Installation error logs

A named list with the build log of each package that failed to install,
found in the `error_logs` element of a
[tsdrtools_install](https://capro.dev/tsdrtools/reference/tsdrtools_install.md)
object. Use
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md) to
print them with headings.

## Usage

``` r
install_error(x)

as_install_error(x)

is_install_error(x)

is.install_error(x)
```

## Arguments

- x:

  For `install_error()` and `as_install_error()`, a named list of
  character vectors, one per package. Otherwise any object.

## Value

`install_error()` and `as_install_error()` return an `install_error`
object. `is_install_error()` returns `TRUE` or `FALSE`.

## See also

Other installation results:
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md),
[`tsdrtools_install()`](https://capro.dev/tsdrtools/reference/tsdrtools_install.md),
[`tsdrtools_status()`](https://capro.dev/tsdrtools/reference/tsdrtools_status.md)

## Examples

``` r
logs <- install_error(
  list(xml2 = c("checking for libxml-2.0... no", "ERROR"))
)
logs
#> checking for libxml-2.0... no
#> ERROR
is_install_error(logs)
#> [1] TRUE
```
