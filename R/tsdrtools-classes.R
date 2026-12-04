# tsdrtools_install ----
#' Constructor for tsdrtools_install
#'
#' @param success data.frame of class \code{tsdrtools_status}
#' @param error_logs list of class \code{install_error}
#'
#' @export
tsdrtools_install <- function(success, error_logs) {
  stopifnot(is.list(error_logs))

  structure(
    list(
      success = as_tsdrtools_status(success),
      error_logs = as_install_error(error_logs)
    ),
    class = "tsdrtools_install"
  )
}

#' Create tsdrtools_install
#' @param x list to make tsdrtools_install
#'
#' @export
as_tsdrtools_install <- function(x) {
  if (
    !is.null(names(x)) &&
      all(names(x) %in% c("success", "error_logs"))
  ) {
    tsdrtools_install(
      as_tsdrtools_status(x$success),
      as_install_error(x$error_logs)
    )
  } else {
    stop("Cannot make object to tsdrtools_install")
  }
}

#' Validate tsdrtools_install
#' @param x an object
#' @export
is_tsdrtools_install <- function(x) inherits(x, "tsdrtools_install")


#' @export
format.tsdrtools_install <- function(x, ...) {
  succs <- x$success$pkg[x$success$success == "success"]
  fails <- x$success$pkg[x$success$success == "failed"]

  c(
    "# Offline installation status",
    sprintf(
      "# Installation succeeded for %s packages: %s",
      length(succs),
      paste(succs, collapse = ", ")
    ),
    sprintf(
      "# Installation *failed* for %s packages: %s",
      length(fails),
      paste(fails, collapse = ", ")
    )
  )
}

#' @export
print.tsdrtools_install <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}


#' @export
as.data.frame.tsdrtools_install <- function(x, ...) {
  x$success
}

#' @export
as.list.tsdrtools_install <- function(x, ...) {
  list(
    x$success,
    x$error_logs
  )
}

# tsdrtools_status ----
#' Constructor for tsdrtools_status
#'
#' @param success character vector of "success" or "failed"
#' @param pkg character vector of packages
#' @param version character vector of versions
#'
#' @export
tsdrtools_status <- function(success, pkg, version) {
  structure(
    data.frame(
      success = success,
      pkg = pkg,
      version = version,
      stringsAsFactors = FALSE
    ),
    class = c("tsdrtools_status", "data.frame")
  )
}

#' Create tsdrtools_status
#' @param x list to make tsdrtools_status
#'
#' @export
as_tsdrtools_status <- function(x) {
  if (
    !is.null(names(x)) &&
      all(c("success", "pkg", "version") %in% names(x))
  ) {
    tsdrtools_status(x$success, x$pkg, x$version)
  } else {
    stop("Cannot make object to tsdrtools_status")
  }
}

#' Validate tsdrtools_status
#' @param x an object
#' @export
is_tsdrtools_status <- function(x) inherits(x, "tsdrtools_status")

#' Validate tsdrtools_status
#' @export
#' @inheritParams is_tsdrtools_status
# nolint start: object_name_linter. Public alias kept for compatibility.
is.tsdrtools_status <- function(x) is_tsdrtools_status(x)
# nolint end

# install_error ----
#' Constructor for install_error
#'
#' @param x named list of installation errors
#'
#' @export
install_error <- function(x) {
  if (length(x) > 0) {
    stopifnot(length(names(x)) > 0)
  }
  structure(
    x,
    class = c("install_error")
  )
}

#' Create install_error
#' @param x list to make install_error
#'
#' @export
as_install_error <- function(x) {
  install_error(x)
}

#' Validate install_error
#' @param x an object
#' @export
is_install_error <- function(x) inherits(x, "install_error")

#' Validate install_error
#' @export
#' @inheritParams is_install_error
# nolint start: object_name_linter. Public alias kept for compatibility.
is.install_error <- function(x) is_install_error(x)
# nolint end

#' @export
format.install_error <- function(x, ...) {
  vapply(x, paste0, character(1), collapse = "\n")
}

#' @export
print.install_error <- function(x, ...) {
  cat(format(x), sep = "\n")
  invisible(x)
}


#' @export
`[.install_error` <- function(x, i) {
  install_error(NextMethod())
}

#' Extract error logs from a tsdrtools_install object
#'
#' Prints the installation log of each package that failed to install.
#'
#' @param x object of class `tsdrtools_install`, as returned by
#'   [install_bundle()]
#' @param package NULL or character vector of package errors to extract.
#'   If NULL extracts all.
#'
#' @return The selected logs as an `install_error` object, invisibly.
#' @export
#'
#' @examples
#' status <- tsdrtools_install(
#'   tsdrtools_status("failed", "mypkg", "1.0.0"),
#'   list(mypkg = c("* installing *source* package 'mypkg' ...", "ERROR"))
#' )
#' error_logs(status)
error_logs <- function(x, package = NULL) {
  if (!is_tsdrtools_install(x)) {
    cli::cli_abort("{.arg x} must be a {.cls tsdrtools_install} object.")
  }
  available <- names(x$error_logs)
  if (is.null(package)) {
    package <- available
  }
  unknown <- setdiff(package, available)
  if (length(unknown) > 0) {
    cli::cli_abort("No error log for {.pkg {unknown}}.")
  }

  for (pkg in package) {
    cli::cli_h2(pkg)
    cli::cli_verbatim(x$error_logs[[pkg]])
  }
  invisible(x$error_logs[package])
}
