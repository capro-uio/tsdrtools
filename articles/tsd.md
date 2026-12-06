# R packages on TSD

TSD, the University of Oslo’s Services for Sensitive Data, has no
internet access. That is the point of it, and it is also why
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
fails there out of the box.

tsdrtools was written for TSD, but you may not need it for every
package. USIT keeps copies of CRAN and Bioconductor inside TSD, and R on
TSD is set up to install from them, so `install.packages("dplyr")` just
works for most packages. Reach for tsdrtools when it does not.

USIT’s guide to [installing and using R in
TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/software/r/using-R.html)
is the place to start, and it is kept up to date by the people who run
TSD. This guide covers the parts where tsdrtools comes in.

If [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
cannot find any packages at all, R is probably not set up for the TSD
mirrors. That happens with older R versions on Windows; USIT’s guide
explains how to load their settings.

## When the mirror is not enough

Installs from the mirror fail for two kinds of reasons.

The first is that the package needs something TSD does not have: a
system library, or a compiler. tsdrtools cannot fix that on its own, but
it can tell you what is missing before you start; see [Getting system
software](#getting-system-software) below.

The second is that the mirror does not have what you need. It may lag
behind CRAN, miss a package entirely, or not include a repository you
rely on, such as R-universe. Or the package wants to download extra
files while it installs, which fails without internet access. This is
the case tsdrtools is for.

## Bundling packages for TSD

On a computer outside TSD with internet access, bundle what you need:

``` r

library(tsdrtools)
bundle_packages("tidyverse", path = "tidyverse")
```

This writes `tidyverse.tar.gz`, containing the tidyverse and the roughly
100 packages it depends on. Read the notices it prints: they list the
system libraries the bundle will need inside TSD, and that list is what
you send to USIT.

Import the file into your project through the [TSD Data
Portal](https://data.tsd.usit.no/); USIT’s [import
guide](https://www.uio.no/english/services/it/research/sensitive-data/help/export-and-import/import.html)
walks through it. It lands in the `file-import` folder under
`/tsd/pXX/data/durable`, in a subfolder for the group you chose, where
`pXX` is your project number. On a Windows machine in TSD, the same
folder is `Data\Durable\File-import`; USIT’s page on the [directory
structure](https://www.uio.no/english/services/it/research/sensitive-data/help/directory-structure.html)
lists the rest. That folder is for receiving files, not working in, and
a new import with the same name overwrites the old file, so move the
bundle somewhere else first:

``` bash
mkdir -p /tsd/pXX/data/durable/r-bundles
mv /tsd/pXX/data/durable/file-import/pXX-member-group/tidyverse.tar.gz \
  /tsd/pXX/data/durable/r-bundles/
cd /tsd/pXX/data/durable/r-bundles
```

You may also see these folders under `/ess/pXX/` instead of `/tsd/pXX/`.
They are the same storage: `/ess` is where it is actually mounted, and
`/tsd` is a link to it, so
[`getwd()`](https://rdrr.io/r/base/getwd.html),
[`normalizePath()`](https://rdrr.io/r/base/normalizePath.html) and error
messages often show the `/ess` form. Either works in your code. The old
`/tsd/pXX/cluster` area is deprecated; keep new work under
`/tsd/pXX/data/durable`. UiO’s HPC documentation lists the [storage
areas and their
aliases](https://docs.hpc.uio.no/storage/storage_areas.html).

The first time, install tsdrtools inside TSD from the bundle itself,
using base R. Point `repos` at the unpacked bundle with a full path:

``` r

untar("tidyverse.tar.gz", tar = "internal")
install.packages(
  "tsdrtools",
  repos = "file:///tsd/pXX/data/durable/r-bundles/tidyverse",
  type = "source"
)
```

Then install the bundle:

``` r

library(tsdrtools)
result <- install_bundle("tidyverse.tar.gz")
result
```

If anything failed, `error_logs(result)` shows why.

## Getting system software

TSD’s Linux machines are minimal installs, so system libraries that R
packages build against are often missing. The tidyverse is a good
example: its 100 or so packages need libraries for XML, SSL, curl,
compression, fonts and image formats, and pandoc for R Markdown.
Packages list these in two forms. TSD’s Linux machines run Red Hat
Enterprise Linux (RHEL 9 on the Colossus submit machines), and the
Colossus compute nodes run Rocky Linux 9, which is built from the same
sources, so the `(rpm)` names are the ones that apply, such as
`libxml2-devel`.

You cannot install system software on TSD’s Linux machines yourself.
There are two ways to get it.

**Ask USIT.** Email <tsd-drift@usit.uio.no>, as described in USIT’s
guide to [requesting
software](https://www.uio.no/english/services/it/research/sensitive-data/help/administrative-tasks/request-software-windows-linux.html).
Include the project number, that the machine runs Linux, the name of the
machine you install on, and the list from the bundle notices. We
recommend asking for the whole project rather than single users, so your
colleagues do not hit the same wall.

**Load a module.** On Colossus, TSD’s compute cluster, software comes as
environment modules, and most R modules include the compilers and build
tools packages need. In a terminal, `module spider R` lists them. There
are no default versions, so `module load` needs the full name, such as
`R/4.2.1-foss-2022a`, and the module stays loaded until you close the
terminal.
[`vignette("slurm-setup")`](https://capro.dev/tsdrtools/articles/slurm-setup.md)
covers this in more detail.

If installs fail because there is no compiler on your Linux machine,
check whether its development tools are installed with
`dnf grouplist "Development Tools"`, and ask USIT if they are not.

## On Windows machines

TSD also offers Windows machines. Building packages from source on
Windows needs [Rtools](https://cran.r-project.org/bin/windows/Rtools/),
which your project administrator can install from the Software Center.
Packages install to your `C:` drive by default, which can fill up;
USIT’s R guide explains what to do if it does.

You can skip compiling altogether with a binary bundle, if you can make
it on a Windows computer outside TSD running the same R minor version
(4.5, say) as the Windows machine in TSD:

``` r

bundle_packages("tidyverse", path = "tidyverse", type = "binary")
```

Binary bundles do not need Rtools, and they install much faster.

## Using your packages in cluster jobs

[`vignette("slurm-setup")`](https://capro.dev/tsdrtools/articles/slurm-setup.md)
explains how to set up a package library that your cluster jobs and your
colleagues can share.

## USIT’s documentation

These pages are maintained by the people who run TSD, and they win over
this guide wherever the two disagree:

- [Installing and using R in
  TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/software/r/using-R.html)
- [Software in
  TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/software.html),
  including what Linux machines come with
- [Importing
  files](https://www.uio.no/english/services/it/research/sensitive-data/help/export-and-import/import.html)
  and the [directory
  structure](https://www.uio.no/english/services/it/research/sensitive-data/help/directory-structure.html)
- [Installing R
  libraries](https://docs.hpc.uio.no/software/userinstallsw/R.html) and
  [running R](https://docs.hpc.uio.no/getting_started/R.html) on
  Colossus
- [The TSD operational
  log](https://www.uio.no/english/services/it/research/sensitive-data/log/),
  for maintenance and changes

If the steps here do not work for you, or you found something that needs
adding, please [open an
issue](https://github.com/capro-uio/tsdrtools/issues).
