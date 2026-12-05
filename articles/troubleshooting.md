# When installs fail

Most bundles install cleanly. When one does not, the reason is almost
always in the build log, and it is almost always one of a handful of
things. This guide goes through them, roughly in the order you are
likely to meet them.

## Start with the logs

[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
keeps going when a package fails, and tells you which ones did:

``` r

result <- install_bundle("analysis-bundle.tar.gz")
result
error_logs(result)
```

Read the last twenty lines or so of each log first. The actual error is
usually near the end, after a lot of compiler output that only looks
alarming.

If you need someone else’s help, send them the log.
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md)
returns the logs invisibly, so you can write them to a file:

``` r

writeLines(unlist(error_logs(result)), "install-errors.txt")
```

When a package fails, every package that depends on it fails too, with a
log that only says a dependency is missing. Fix the deepest failure
first, then run
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
again. It skips what is already installed and retries the rest.

## A system library is missing

The most common failure looks like one of these:

    Package libxml-2.0 was not found in the pkg-config search path.
    configuration failed for package 'xml2'
    fatal error: curl/curl.h: No such file or directory

The package wraps a system library that is not on the offline computer.
R cannot install system libraries, but
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
warned you about them when you made the bundle: the “needs system
software” notice lists every package that declares one, with the names
Linux distributions use for it.

There are two ways to get the library onto the offline computer:

- **Ask the administrators to install it.** Send them the package name
  and its system requirements from the notice. Libraries are often
  listed in two forms, like `libxml2-dev (deb)` and
  `libxml2-devel (rpm)`: the first is for Debian and Ubuntu, the second
  for Red Hat-family systems.  
- **Load it as an environment module.** HPC systems often provide
  libraries through environment modules. Run `module avail` in a
  terminal to see what is there, and `module load <name>` before you
  start R.

Some packages only report the first library they cannot find. Expect to
go back and forth more than once if a package needs several.

## No compiler

Packages with C, C++ or Fortran code are compiled during a source
install. Without a compiler you will see something like:

    make: g++: No such file or directory
    gcc: command not found

On HPC systems, a compiler is usually one module away: `module load gcc`
before you start R. If you do this often, add it to your shell’s startup
file (`~/.bash_profile` for most).

If the offline computer has no compiler and cannot get one, use a binary
bundle instead. `bundle_packages(type = "binary")` bundles pre-built
packages that need no compiler, as long as the online computer runs the
same operating system and R minor version.

## The bundle is for a different computer

    No package index found in '.../analysis-bundle'.
    ℹ Binary bundles only install on the OS and R version that made them.

This comes from a binary bundle made on a different operating system or
R version than the one installing it. Either match the R version, or
make a source bundle instead.

## A package is in use

Upgrading a package that is loaded in your current R session can fail,
and on Windows it fails reliably, because the package’s files are
locked. Start a fresh R session, and do not load anything except
tsdrtools before calling
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md).

## A dependency is in a library you cannot write to

[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
skips packages that are installed at the bundled version or newer
anywhere on your library paths, including system-wide libraries. That is
usually what you want. If you need your own copy, for example because a
cluster job cannot see the system library, install to a library path
that comes first and set
[`.libPaths()`](https://rdrr.io/r/base/libPaths.html) accordingly.
[`vignette("slurm-setup")`](https://capro.dev/tsdrtools/articles/slurm-setup.md)
shows how.

## The package is not in the repository

    ✖ mypackage not found in https://cloud.r-project.org.

Check the spelling, which is case-sensitive. If the package is from
Bioconductor or R-universe, add that repository to `repos` in
[`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md);
[`vignette("tsdrtools")`](https://capro.dev/tsdrtools/articles/tsdrtools.md)
has an example. Packages that are only on GitHub cannot be bundled, but
many of them are also on [R-universe](https://r-universe.dev).

## A package needs build settings

A few packages need extra settings to build, such as the location of a
library that is installed somewhere unusual. Their README or
installation notes will say so.
[`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
passes extra arguments to
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html),
so `configure.vars` and `INSTALL_opts` work as they normally would:

``` r

install_bundle(
  "analysis-bundle.tar.gz",
  configure.vars = "INCLUDE_DIR=/opt/libxml2/include LIB_DIR=/opt/libxml2/lib"
)
```

## Still stuck?

If none of this fits, [open an
issue](https://github.com/capro-uio/tsdrtools/issues) and include the
output of
[`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md)
and [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html) from the
offline computer.
