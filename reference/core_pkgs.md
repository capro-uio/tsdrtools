# Packages that ship with R

Lists the base packages every R installation has, such as utils and
stats.
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
and
[`get_dependency_tree()`](https://capro.dev/tsdrtools/reference/get_dependency_tree.md)
leave these out, since they cannot be installed separately.

## Usage

``` r
core_pkgs()
```

## Value

Character vector of package names.

## See also

Other dependencies:
[`get_dependency_tree()`](https://capro.dev/tsdrtools/reference/get_dependency_tree.md)

## Examples

``` r
core_pkgs()
#>  [1] "base"      "compiler"  "datasets"  "grDevices" "graphics"  "grid"     
#>  [7] "methods"   "parallel"  "splines"   "stats"     "stats4"    "tcltk"    
#> [13] "tools"     "utils"    
```
