# tsdrtools_install ----
#' Installation results
#'
#' [install_bundle()] returns a `tsdrtools_install` object: a list holding
#' the status of every package it tried to install (`success`, a
#' `tsdrtools_status` data frame) and the build log of each package that
#' failed (`error_logs`, an `install_error` list). Printing it gives a short
#' summary; [error_logs()] prints the logs.
#'
#' You rarely need to build one yourself. The constructors are exported so
#' results can be saved, reloaded and inspected later.
#'
#' @param success A data frame with columns `success`, `pkg` and `version`,
#'   such as a `tsdrtools_status`.
#' @param error_logs A named list of character vectors, one per failed
#'   package.
#' @param x An object.
#'
#' @return `tsdrtools_install()` and `as_tsdrtools_install()` return a
#'   `tsdrtools_install` object. `is_tsdrtools_install()` returns `TRUE` or
#'   `FALSE`.
#' @family installation results
#' @export
#' @examples
#' result <- tsdrtools_install(
#'   tsdrtools_status(
#'     success = c("success", "failed"),
#'     pkg = c("glue", "xml2"),
#'     version = c("1.8.0", "1.3.6")
#'   ),
#'   error_logs = list(xml2 = c("checking for libxml-2.0... no", "ERROR"))
#' )
#' result
#'
#' as.data.frame(result)
#' is_tsdrtools_install(result)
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

#' @rdname tsdrtools_install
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
    cli::cli_abort("Cannot make object to tsdrtools_install.")
  }
}

#' @rdname tsdrtools_install
#' @export
is_tsdrtools_install <- function(x) inherits(x, "tsdrtools_install")


#' @export
format.tsdrtools_install <- function(x, ...) {
  succs <- x$success$pkg[x$success$success == "success"]
  fails <- x$success$pkg[x$success$success == "failed"]

  c(
    "# Offline installation status",
    sprintf(
      "# Installation succeeded for %s %s: %s",
      length(succs),
      ngettext(length(succs), "package", "packages"),
      paste(succs, collapse = ", ")
    ),
    sprintf(
      "# Installation *failed* for %s %s: %s",
      length(fails),
      ngettext(length(fails), "package", "packages"),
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
#' Installation status table
#'
#' A data frame with one row per package [install_bundle()] tried to
#' install, found in the `success` element of a [tsdrtools_install] object.
#'
#' @param success Character vector of `"success"` or `"failed"`.
#' @param pkg Character vector of package names.
#' @param version Character vector of the package versions in the bundle.
#' @param x An object. For `as_tsdrtools_status()`, a list or data frame
#'   with `success`, `pkg` and `version` elements.
#'
#' @return `tsdrtools_status()` and `as_tsdrtools_status()` return a
#'   `tsdrtools_status` data frame. `is_tsdrtools_status()` returns `TRUE` or
#'   `FALSE`.
#' @family installation results
#' @export
#' @examples
#' status <- tsdrtools_status(
#'   success = c("success", "failed"),
#'   pkg = c("glue", "xml2"),
#'   version = c("1.8.0", "1.3.6")
#' )
#' status[status$success == "failed", ]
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

#' @rdname tsdrtools_status
#' @export
as_tsdrtools_status <- function(x) {
  if (
    !is.null(names(x)) &&
      all(c("success", "pkg", "version") %in% names(x))
  ) {
    tsdrtools_status(x$success, x$pkg, x$version)
  } else {
    cli::cli_abort("Cannot make object to tsdrtools_status.")
  }
}

#' @rdname tsdrtools_status
#' @export
is_tsdrtools_status <- function(x) inherits(x, "tsdrtools_status")

#' @rdname tsdrtools_status
#' @export
# nolint start: object_name_linter. Public alias kept for compatibility.
is.tsdrtools_status <- function(x) is_tsdrtools_status(x)
# nolint end

# install_error ----
#' Installation error logs
#'
#' A named list with the build log of each package that failed to install,
#' found in the `error_logs` element of a [tsdrtools_install] object. Use
#' [error_logs()] to print them with headings.
#'
#' @param x For `install_error()` and `as_install_error()`, a named list of
#'   character vectors, one per package. Otherwise any object.
#'
#' @return `install_error()` and `as_install_error()` return an
#'   `install_error` object. `is_install_error()` returns `TRUE` or `FALSE`.
#' @family installation results
#' @export
#' @examples
#' logs <- install_error(
#'   list(xml2 = c("checking for libxml-2.0... no", "ERROR"))
#' )
#' logs
#' is_install_error(logs)
install_error <- function(x) {
  if (length(x) > 0) {
    stopifnot(length(names(x)) > 0)
  }
  structure(
    x,
    class = c("install_error")
  )
}

#' @rdname install_error
#' @export
as_install_error <- function(x) {
  install_error(x)
}

#' @rdname install_error
#' @export
is_install_error <- function(x) inherits(x, "install_error")

#' @rdname install_error
#' @export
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

#' Print the build logs of failed installs
#'
#' When a package fails to install, the reason is in its build log: a missing
#' system library, a compiler that is not on the path, a dependency that is
#' too old. `error_logs()` prints those logs under a heading per package, so
#' you can read them or pass them on to whoever administers the offline
#' machine.
#'
#' @param x A [tsdrtools_install] object, as returned by [install_bundle()].
#' @param package Names of the packages whose logs to print. `NULL`, the
#'   default, prints all of them.
#'
#' @return The selected logs as an [install_error] object, invisibly.
#' @family installation results
#' @export
#'
#' @examples
#' result <- tsdrtools_install(
#'   tsdrtools_status("failed", "xml2", "1.3.6"),
#'   list(xml2 = c(
#'     "checking for libxml-2.0... no",
#'     "ERROR: configuration failed"
#'   ))
#' )
#' error_logs(result)
#'
#' # keep a copy to send to IT
#' log_file <- tempfile(fileext = ".txt")
#' writeLines(unlist(error_logs(result, "xml2")), log_file)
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
