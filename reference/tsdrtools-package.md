# tsdrtools: Install R Packages on Offline and Air-Gapped Computers

Downloads R packages together with all of their recursive dependencies
into a portable, 'CRAN'-like repository archive. The archive can be
moved to a computer without internet access, such as the University of
Oslo's Services for Sensitive Data ('TSD'), where the packages are
installed in dependency order with a status report and the build logs of
any failed installation.

## Workflow

1.  On a computer with internet access,
    [`bundle_packages()`](https://capro.dev/tsdrtools/reference/bundle_packages.md)
    downloads the packages you need, with all their dependencies, into
    one `.tar.gz`.

2.  You move that file to the offline computer.

3.  There,
    [`install_bundle()`](https://capro.dev/tsdrtools/reference/install_bundle.md)
    installs everything in it and reports what failed, with build logs
    available through
    [`error_logs()`](https://capro.dev/tsdrtools/reference/error_logs.md).

Start with
[`vignette("tsdrtools")`](https://capro.dev/tsdrtools/articles/tsdrtools.md).
Users of the University of Oslo's TSD will also want
[`vignette("tsd")`](https://capro.dev/tsdrtools/articles/tsd.md).

## See also

Useful links:

- <https://capro.dev/tsdrtools/>

- <https://github.com/capro-uio/tsdrtools>

- Report bugs at <https://github.com/capro-uio/tsdrtools/issues>

## Author

**Maintainer**: Athanasia M. Mowinckel <a.m.mowinckel@psykologi.uio.no>
([ORCID](https://orcid.org/0000-0002-5756-0223))

Authors:

- Athanasia M. Mowinckel <a.m.mowinckel@psykologi.uio.no>
  ([ORCID](https://orcid.org/0000-0002-5756-0223))

Other contributors:

- CAPRO, University of Oslo \[copyright holder\]
