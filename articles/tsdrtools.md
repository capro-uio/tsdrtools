# Get started with tsdrtools

You are working on a computer that cannot reach the internet. Maybe it
holds sensitive data, maybe it sits behind a firewall on purpose, maybe
it is a lab machine nobody ever connected. You need dplyr, so you type
`install.packages("dplyr")`, and R tries to contact CRAN and gives up.

Copying the dplyr tarball over does not get you far either. dplyr needs
a dozen other packages, those need more, and you only find out which
ones as each install fails.

tsdrtools does the fetching on a computer that *does* have internet
access, and hands you a single file to carry across.

## How it works

There are two computers in this story, and one file moves between them.

On the **online computer**,
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
works out every package you need, downloads them, and packs them into a
*bundle*: a `.tar.gz` file that contains a small CRAN-like repository.

You move the bundle to the **offline computer** the way you move any
other file there. That might be a USB stick, a file import portal, or a
data diode.

On the offline computer,
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
installs from the bundle as if it were CRAN. R works out the install
order, and you get back a report of what succeeded and what failed.

Nothing else crosses the gap, and nothing on the offline computer tries
to go online.

## Make a bundle

On the online computer, install tsdrtools and bundle the packages you
want:

``` r

install.packages("tsdrtools")
library(tsdrtools)

bundle_packages(c("dplyr", "xml2"), path = "analysis-bundle")
```

    Downloading 16 packages to analysis-bundle.
    ✔ Bundle created at /home/me/analysis-bundle.tar.gz.
    ℹ Move it to the offline machine and run `install_bundle()`.
    ! 1 package needs system software:
    • xml2: libxml2: libxml2-dev (deb), libxml2-devel (rpm)
    ℹ Before installing, make it available on the offline machine by:
    • asking its administrators to install it, or
    • loading it as an environment module (`module load`) on HPC.

That last notice is worth reading now rather than later. Some packages
need software R cannot install, such as system libraries or compilers.
If the offline computer lacks them, those packages fail to install.
Finding out *before* you cross the gap means you can ask for them while
the bundle is in transit.

To see what will go into a bundle without downloading anything, preview
the dependency tree:

``` r

get_dependency_tree("xml2")
```

    xml2
      cli
      rlang

## Install tsdrtools on the offline computer

You need tsdrtools on the offline computer too, and you cannot download
it there. Every bundle includes tsdrtools’ only dependencies, cli and
rlang, and tsdrtools itself once it is on CRAN. So the first time,
unpack the bundle and install tsdrtools from it with base R:

``` r

untar("analysis-bundle.tar.gz", tar = "internal")
install.packages(
  "tsdrtools",
  repos = "file:///full/path/to/analysis-bundle",
  type = "source"
)
```

`tar = "internal"` uses R’s own unpacker, so it works even where the
system `tar` program is missing or cannot read the import folder. The
`file://` address must be a full path. `type = "source"` matters on
Windows and macOS, where R otherwise looks for binary packages that are
not in the bundle. For a binary bundle, use `type = "binary"` instead.

You only do this once per computer.

## Install the bundle

Now install everything in the bundle:

``` r

library(tsdrtools)
result <- install_bundle("analysis-bundle.tar.gz")
```

Packages already installed at the bundled version or newer are skipped,
so running it twice is harmless. A package that fails does not stop the
others.

Print the result for a summary:

``` r

result
#> # Offline installation status
#> # Installation succeeded for 3 packages: cli, rlang, glue
#> # Installation *failed* for 1 package: xml2
```

For each failure, the build log says why:

``` r

error_logs(result)
#> 
#> ── xml2 ──
#> 
#> * installing *source* package 'xml2' ...
#> Package libxml-2.0 was not found in the pkg-config search path.
#> ERROR: configuration failed for package 'xml2'
```

Here xml2 could not find libxml2, exactly what the notice warned about
at bundle time. Once the library is in place, run
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
again, and only the failed package is retried.
[`vignette("troubleshooting")`](https://capro.dev/tsdrtools/articles/troubleshooting.md)
walks through the common failures and what to do about each.

## Source or binary?

By default a bundle holds *source* packages, which the offline computer
compiles during installation. Source bundles work on any operating
system and R version, but packages with C, C++ or Fortran code need a
compiler there.

`bundle_packages(type = "binary")` bundles pre-built packages instead.
No compiler is needed, and installation is much faster. The catch is
that binaries only work on the same operating system and the same R
minor version (4.5, say) as the computer that made the bundle. CRAN has
no Linux binaries, so on Linux, source is the only option.

If you can match the two computers, binary saves you a lot of trouble.
If you cannot, or the offline computer runs Linux, use source and make
sure a compiler is available.

## Packages from other repositories

Anything in a CRAN-like repository can go in a bundle: Bioconductor,
R-universe, your organisation’s internal mirror. Pass all the
repositories you need, and dependencies are resolved across them:

``` r

bundle_packages(
  c("DESeq2", "dplyr"),
  path = "rnaseq-bundle",
  repos = c(
    CRAN = "https://cloud.r-project.org",
    BioCsoft = "https://bioconductor.org/packages/release/bioc",
    BioCann = "https://bioconductor.org/packages/release/data/annotation"
  )
)
```

Packages that only live on GitHub are not in any repository. Many of
them are on [R-universe](https://r-universe.dev), which is a CRAN-like
repository and works here.

## Where to go next

[`vignette("troubleshooting")`](https://capro.dev/tsdrtools/articles/troubleshooting.md)
covers installs that fail. If you work on the University of Oslo’s TSD,
[`vignette("tsd")`](https://capro.dev/tsdrtools/articles/tsd.md) covers
what is specific to it, and
[`vignette("slurm-setup")`](https://capro.dev/tsdrtools/articles/slurm-setup.md)
covers using your packages in cluster jobs.
