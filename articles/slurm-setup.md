# Using your packages in SLURM jobs

You installed your packages, your script runs fine interactively, and
then you submit it to the cluster and it fails with
`there is no package called 'dplyr'`.

The package is installed. The job just ran a different R than the one
you installed it with.

R keeps your personal packages in a folder named after the R version,
something like `~/R/x86_64-pc-linux-gnu-library/4.4`. If you installed
dplyr with R 4.4 on your login machine, and the job loads an R 4.2
module, the job looks in the `4.2` folder and finds nothing.

The fix is to be deliberate about two things: which R your jobs use, and
where their packages live. This guide is written for Colossus, TSD’s
compute cluster, but the approach works on most SLURM systems. The UiO
HPC documentation covers [running R
jobs](https://docs.hpc.uio.no/getting_started/R.html) and [installing R
libraries](https://docs.hpc.uio.no/software/userinstallsw/R.html) on
Colossus in general.

## Where you work

Colossus has no shared login machine. Your project has its own submit
machine, a Linux virtual machine you reach from TSD, where you install
packages and submit jobs. The jobs themselves run on the compute nodes.

The two are not identical: the submit machine runs RHEL 9 and the
compute nodes run Rocky Linux 9. They are close enough that packages you
install on the submit machine work in your jobs, as long as both use the
same R module. The [UiO HPC documentation on submitting
jobs](https://docs.hpc.uio.no/jobs/submitting.html) lists the
differences.

## Pick one R and stick with it

On Colossus, R comes as environment modules. List them in a terminal:

``` bash
module spider R
```

Pick one, and use it both to install packages and in your job scripts.
There are no default versions, so always give the full module name, such
as `R/4.2.1-foss-2022a`. The modules include the compilers and build
tools that packages need, which also makes them the easiest way to
install packages from source. For Bioconductor,
`module spider bioconductor` lists modules with many Bioconductor
packages already installed.

Packages built with one R version are not guaranteed to work with
another. When you move to a newer R module, reinstall your packages for
it.

## A library to share

Your home directory is visible to cluster jobs, so a personal library
works. For a project with several people, a shared library in the
project area is better: everyone runs the same package versions, and
nobody installs the tidyverse five times.

``` bash
mkdir -p /tsd/pXX/data/durable/tools/r-libs/R-4.4
```

Replace `pXX` with your project number. Naming the folder after the R
version makes it obvious which module it belongs to.

Keep it under `data/durable`, which is backed up. The older
`/tsd/pXX/cluster` area is deprecated, and if you have a library there
from earlier years, it still works through a link, but new libraries
belong in `durable`. `/tsd/pXX/...` and `/ess/pXX/...` are the same
folders, so do not be surprised if
[`.libPaths()`](https://rdrr.io/r/base/libPaths.html) shows the `/ess`
form; the [storage
documentation](https://docs.hpc.uio.no/storage/storage_areas.html) lists
all the aliases.

If someone needs different package versions for one analysis, give them
a library of their own next to it, so they do not change the packages
under everyone else’s feet.

## Install into it

Load the module, start R, and install into the shared library:

``` bash
module purge
module load R/x.y.z-toolchain  # the full name of the module you picked
R
```

``` r

library(tsdrtools)
install_bundle(
  "analysis-bundle.tar.gz",
  lib = "/tsd/pXX/data/durable/tools/r-libs/R-4.4"
)
```

The same `lib` argument works with
[`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
for packages from the TSD mirror.

## Point your script at it

At the top of the R script you submit, put the shared library first in
R’s search path:

``` r

.libPaths(c("/tsd/pXX/data/durable/tools/r-libs/R-4.4", .libPaths()))

library(dplyr)
```

This is better than
[`library(dplyr, lib.loc = ...)`](https://rdrr.io/r/base/library.html),
which finds dplyr but not the packages dplyr itself needs.

Write your results to files, with
[`write.csv()`](https://rdrr.io/r/utils/write.table.html),
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) or similar. Nothing
you see in the console survives the job unless it goes to a file or the
log.

Speaking of the log: print progress messages with timestamps as the
script runs. When a job fails or stalls after three hours, you will want
to know where.

``` r

message(Sys.time(), " Reading data")
```

## The job script

Your job script loads the same R module and runs your R script. The
resource settings depend on your analysis; the [UiO HPC documentation on
jobs](https://docs.hpc.uio.no/jobs/overview.html) explains them.

``` bash
#!/bin/bash
#SBATCH --account=pXX
#SBATCH --job-name=analysis
#SBATCH --mem=1G
#SBATCH --ntasks=1
#SBATCH --time=01:00:00

set -o errexit
set -o nounset

module restore
module load R/x.y.z-toolchain  # the same module you installed with

Rscript --vanilla analysis.R
```

`module restore` resets the modules to a known state, and naming the
exact module makes sure the job uses the R your packages were built for.
`--vanilla` starts R without your personal startup files, so the job
does not depend on what happens to be in your `.Rprofile`. R’s output,
including your progress messages, goes to the job’s log file,
`slurm-<job id>.out`.

Submit it with:

``` bash
sbatch job.sh
```

The first submission rarely works. Read the log, fix what it complains
about, and submit again.
