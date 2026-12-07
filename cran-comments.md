## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

Tests and examples run offline against a local file repository built in
`tempdir()`; nothing is installed outside temporary directories.

The examples for `bundle_packages()`, `get_dependency_tree()` and
`install_bundle()` contact CRAN, so they are wrapped in `\donttest{}`.
