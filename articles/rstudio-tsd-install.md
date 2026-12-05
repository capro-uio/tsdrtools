# Installing RStudio on TSD

> This guide was written in 2020, when TSD’s Linux machines ran Red Hat
> 6 and 7. What TSD provides changes over time, so check USIT’s current
> documentation, or ask them, before installing RStudio yourself. If
> they already provide it for your project, use theirs.

RStudio is not an R package, so tsdrtools cannot install it. But it is
the editor most R users reach for, so here is how we have set it up for
a whole TSD project at once: one shared installation, which an
administrator can update for everyone by changing a single link.

## Check your machine’s Linux version

Recent RStudio versions do not run on old Linux versions. When this
guide was written, new TSD users got Red Hat 6 machines by default,
which could only run a very old RStudio. If your project is on an old
version, ask USIT to move it to a newer one, for everyone on the
project. Remember to ask for the same for new colleagues as they join.

## Get RStudio into TSD

Outside TSD, download the RStudio **tarball** (`.tar.gz`) for the Red
Hat version your TSD machine runs, from [Posit’s download
page](https://docs.posit.co/ide/user/). Import it into your project
through the [TSD Data
Portal](https://www.uio.no/english/services/it/research/sensitive-data/help/export-and-import/import.html).

Inside TSD, unpack it into a shared tools folder in the project area, so
everyone on the project can reach it:

``` bash
mkdir -p /tsd/pXX/data/durable/tools/rstudio
mv /tsd/pXX/data/durable/file-import/pXX-member-group/rstudio-<version>-x86_64.tar.gz \
  /tsd/pXX/data/durable/tools/rstudio
cd /tsd/pXX/data/durable/tools/rstudio
tar xvzf rstudio-<version>-x86_64.tar.gz
```

Replace `pXX` with your project number and `<version>` with the version
you downloaded.

## Point a link at the current version

Several RStudio versions can sit side by side in this folder. Users
should not need to know which one is current, so make a link called
`current` that points at it:

``` bash
ln -s rstudio-<version> current
ls -l
```

    current -> rstudio-<version>
    rstudio-<version>

To upgrade everyone later, unpack the new version next to the old one,
and move the link:

``` bash
rm current
ln -s rstudio-<new version> current
```

## Let users start it

Each user adds one of these lines to the `.bash_profile` file in their
home directory:

``` bash
# either an alias
alias rstudio=/tsd/pXX/data/durable/tools/rstudio/current/bin/rstudio

# or add it to the search path
export PATH=/tsd/pXX/data/durable/tools/rstudio/current/bin:$PATH
```

After opening a new terminal, `rstudio` starts it.

If this does not work for you, or you know what has changed since it was
written, please [open an
issue](https://github.com/capro-uio/tsdrtools/issues) or send a pull
request.
