# Print the build logs of failed installs

When a package fails to install, the reason is in its build log: a
missing system library, a compiler that is not on the path, a dependency
that is too old. `error_logs()` prints those logs under a heading per
package, so you can read them or pass them on to whoever administers the
offline machine.

## Usage

``` r
error_logs(x, package = NULL)
```

## Arguments

- x:

  A
  [tsdrtools_install](https://capro.dev/tsdrtools/reference/tsdrtools_install.md)
  object, as returned by
  [`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md).

- package:

  Names of the packages whose logs to print. `NULL`, the default, prints
  all of them.

## Value

The selected logs as an
[install_error](https://capro.dev/tsdrtools/reference/install_error.md)
object, invisibly.

## See also

Other installation results:
[`install_error()`](https://capro.dev/tsdrtools/reference/install_error.md),
[`tsdrtools_install()`](https://capro.dev/tsdrtools/reference/tsdrtools_install.md),
[`tsdrtools_status()`](https://capro.dev/tsdrtools/reference/tsdrtools_status.md)

## Examples

``` r
result <- tsdrtools_install(
  tsdrtools_status("failed", "xml2", "1.3.6"),
  list(xml2 = c(
    "checking for libxml-2.0... no",
    "ERROR: configuration failed"
  ))
)
error_logs(result)
#> 
#> ── xml2 ──
#> 
#> checking for libxml-2.0... no
#> ERROR: configuration failed

# keep a copy to send to IT
log_file <- tempfile(fileext = ".txt")
writeLines(unlist(error_logs(result, "xml2")), log_file)
#> 
#> ── xml2 ──
#> 
#> checking for libxml-2.0... no
#> ERROR: configuration failed
```
