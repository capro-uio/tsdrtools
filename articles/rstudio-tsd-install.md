# Installing RStudio on TSD

RStudio is not an R package, so tsdrtools cannot install it. This guide
covers how to get it on TSD’s Linux machines.

## Check whether you already have it

Your machine may already have RStudio. Look for it in the applications
menu, or in a terminal:

``` bash
which rstudio
```

On Windows machines, your project administrator can look for it in the
Software Center.

If you have it, use it, and stop reading here. USIT keeps it updated,
which is more than a do-it-yourself installation will get.

## Ask USIT

If your machine does not have it, ask USIT to install it. USIT’s page on
[Software in
TSD](https://www.uio.no/english/services/it/research/sensitive-data/help/software.html)
explains that you cannot install software on Linux machines yourself,
and their guide to [requesting
software](https://www.uio.no/english/services/it/research/sensitive-data/help/administrative-tasks/request-software-windows-linux.html)
explains what to send to <tsd-drift@usit.uio.no>: the project number,
that the machine runs Linux, and the name of the software with a link to
its website. Ask for the whole project, so new colleagues get it too.

## Run it from project storage

If USIT cannot install it for your project, a shared copy in project
storage has worked for us: one installation for everyone, which anyone
with write access can update by changing a single link. Check with USIT
before you rely on it, since it sidesteps their software management.

### Get RStudio into TSD

TSD’s Linux machines run Red Hat Enterprise Linux. Outside TSD, download
the RStudio Desktop **tarball** (`.tar.gz`) for your machine’s Red Hat
version, from [Posit’s download
page](https://docs.posit.co/ide/user/download.html). For RHEL 9 it is
the file named like `rstudio-<version>-x86_64-fedora.tar.gz` under “RHEL
9”. If you do not know the version, `cat /etc/redhat-release` in a
terminal tells you.

Import it into your project through the [TSD Data
Portal](https://data.tsd.usit.no/).

Inside TSD, unpack it into a shared tools folder in the project area, so
everyone on the project can reach it:

``` bash
mkdir -p /tsd/pXX/data/durable/tools/rstudio
mv /tsd/pXX/data/durable/file-import/pXX-member-group/rstudio-<version>-x86_64-fedora.tar.gz \
  /tsd/pXX/data/durable/tools/rstudio
cd /tsd/pXX/data/durable/tools/rstudio
tar xzf rstudio-<version>-x86_64-fedora.tar.gz
ls
```

Replace `pXX` with your project number and `<version>` with the version
you downloaded. The tarball unpacks to a folder named after the version,
with a `+` where the file name has a `-`, such as
`rstudio-2026.11.1+204`; `ls` shows its exact name.

### Point a link at the current version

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
ln -sfn rstudio-<new version> current
```

### Let users start it

Each user adds one of these lines to the `.bash_profile` file in their
home directory:

``` bash
# either an alias
alias rstudio=/tsd/pXX/data/durable/tools/rstudio/current/rstudio

# or add it to the search path
export PATH=/tsd/pXX/data/durable/tools/rstudio/current:$PATH
```

After opening a new terminal, `rstudio` starts it.

If this does not work for you, or you know what has changed since it was
written, please [open an
issue](https://github.com/capro-uio/tsdrtools/issues) or send a pull
request.
