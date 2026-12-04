#' @keywords internal
#' @section Workflow:
#' 1. On a computer with internet access, [bundle_packages()] downloads the
#'    packages you need, with all their dependencies, into one `.tar.gz`.
#' 2. You move that file to the offline computer.
#' 3. There, [install_bundle()] installs everything in it and reports what
#'    failed, with build logs available through [error_logs()].
#'
#' Start with `vignette("tsdrtools")`. Users of the University of Oslo's
#' TSD will also want `vignette("tsd")`.
"_PACKAGE"

# cli's condition functions call rlang, which cli only suggests
#' @importFrom rlang abort
NULL
