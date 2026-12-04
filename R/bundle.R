#' Bundle packages for an offline install
#'
#' Downloads `packages` and all their recursive dependencies into a local,
#' CRAN-like repository and, by default, packs it into a single `.tar.gz`
#' archive. Move the archive to the offline machine (for example by importing
#' it to TSD) and install from it with [install_bundle()].
#'
#' The bundle always includes 'cli' (and 'tsdrtools' when `repos` provides
#' it), so tsdrtools itself can be installed on the offline machine from the
#' bundle with base R alone:
#'   `install.packages("tsdrtools", repos = "file:///path/to/bundle",
#'   type = "source")`.
#'
#' @param packages character vector of packages to bundle.
#' @param path directory to create the bundle in. The archive is written next
#'   to it, as `<path>.tar.gz`.
#' @template repos
#' @param type `"source"` (default) works on any platform with the tools to
#'   build packages. `"binary"` needs no compilers, but the offline machine
#'   must run the same operating system and R minor version as this one.
#' @param archive logical, if the bundle should be packed into a `.tar.gz`.
#' @template verbose
#' @param ... additional arguments to [utils::download.packages()].
#'
#' When `verbose = TRUE`, packages that declare system requirements (such as
#' compilers or system libraries) are listed, so these can be arranged on the
#' offline machine before installing.
#'
#' @return The path to the archive, or to the bundle directory when
#'   `archive = FALSE`, invisibly.
#' @seealso [install_bundle()] to install the bundle,
#'   [get_dependency_tree()] to preview what will be included.
#' @export
#' @examples
#' \donttest{
#' bundle <- bundle_packages(
#'   "cli",
#'   path = file.path(tempdir(), "cli-bundle"),
#'   repos = "https://cloud.r-project.org"
#' )
#' bundle
#' }
bundle_packages <- function(
  packages,
  path,
  repos = getOption("repos"),
  type = c("source", "binary"),
  archive = TRUE,
  verbose = TRUE,
  ...
) {
  type <- match.arg(type)
  repos <- resolve_repos(repos)
  db <- fetch_available(packages, repos, type = type)

  bootstrap <- intersect(c("tsdrtools", "cli"), rownames(db))
  requested <- union(packages, bootstrap)
  needed <- c(
    requested,
    resolve_dependencies(requested, db, c("Depends", "Imports", "LinkingTo"))
  )

  contrib <- utils::contrib.url(path, type)
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  if (verbose) {
    cli::cli_inform(
      "Downloading {length(needed)} package{?s} to {.path {path}}."
    )
  }
  downloaded <- utils::download.packages(
    needed,
    destdir = contrib,
    available = db,
    repos = repos,
    type = type,
    quiet = !verbose,
    ...
  )
  # download.packages() leaves files from file:// repos in place, uncopied
  file.copy(downloaded[, 2], contrib)
  tools::write_PACKAGES(
    contrib,
    fields = "SystemRequirements",
    type = index_type(type)
  )

  result <- if (archive) archive_bundle(path) else normalizePath(path)
  if (verbose) {
    cli::cli_inform(c(
      v = "Bundle created at {.path {result}}.",
      i = "Move it to the offline machine and run {.fn install_bundle}."
    ))
    bundle_db <- utils::available.packages(
      repos = file_url(path),
      type = type,
      fields = "SystemRequirements"
    )
    inform_system_requirements(system_requirements(bundle_db, needed))
  }
  invisible(result)
}

#' Install packages from a bundle
#'
#' Installs every package in a bundle made by [bundle_packages()] that is
#' missing from, or older in, the library paths. R works out the install
#' order. No internet connection is used. When `verbose = TRUE`, packages
#' that declare system requirements are listed before installing.
#'
#' @param path path to a bundle archive (`.tar.gz`) or an unpacked bundle
#'   directory.
#' @param lib library directory to install to.
#' @template verbose
#' @param ... additional arguments to [utils::install.packages()], such as
#'   `INSTALL_opts`, `configure.vars` or `Ncpus`.
#'
#' @return A `tsdrtools_install` object with the status of each package and
#'   the installation logs of those that failed; see [error_logs()].
#' @export
#' @examples
#' \donttest{
#' bundle <- bundle_packages(
#'   "cli",
#'   path = file.path(tempdir(), "cli-bundle"),
#'   repos = "https://cloud.r-project.org",
#'   verbose = FALSE
#' )
#' lib <- file.path(tempdir(), "library")
#' dir.create(lib)
#' status <- install_bundle(bundle, lib = lib)
#' status
#' }
install_bundle <- function(path, lib = .libPaths()[1], verbose = TRUE, ...) {
  bundle <- locate_bundle(path)
  type <- bundle_type(bundle)
  repo <- file_url(bundle)
  db <- utils::available.packages(
    repos = repo,
    type = type,
    fields = "SystemRequirements"
  )

  to_install <- rownames(db)[needs_install(db, unique(c(lib, .libPaths())))]
  if (length(to_install) == 0) {
    if (verbose) {
      cli::cli_inform("All bundled packages are already installed.")
    }
    return(tsdrtools_install(
      tsdrtools_status(character(), character(), character()),
      list()
    ))
  }

  log_dir <- tempfile("tsdrtools-logs-")
  if (verbose) {
    cli::cli_inform(
      "Installing {length(to_install)} package{?s} into {.path {lib}}."
    )
    inform_system_requirements(system_requirements(db, to_install))
  }
  utils::install.packages(
    to_install,
    lib = lib,
    repos = repo,
    type = type,
    available = db,
    keep_outputs = log_dir,
    quiet = !verbose,
    ...
  )

  installed <- utils::installed.packages(lib.loc = lib)
  versions <- unname(db[to_install, "Version"])
  succeeded <- versions ==
    installed[match(to_install, installed[, "Package"]), "Version"]
  succeeded[is.na(succeeded)] <- FALSE

  failed <- to_install[!succeeded]
  logs <- lapply(
    file.path(log_dir, paste0(failed, ".out", recycle0 = TRUE)),
    read_log
  )
  names(logs) <- failed

  tsdrtools_install(
    tsdrtools_status(
      ifelse(succeeded, "success", "failed"),
      to_install,
      versions
    ),
    logs
  )
}

needs_install <- function(db, lib_paths) {
  installed <- utils::installed.packages(lib.loc = lib_paths)
  current <- installed[match(rownames(db), installed[, "Package"]), "Version"]
  missing <- is.na(current)
  outdated <- !missing
  outdated[!missing] <- package_version(current[!missing]) <
    package_version(db[!missing, "Version"])
  missing | outdated
}

read_log <- function(file) {
  if (file.exists(file)) readLines(file) else "No installation log available."
}

archive_bundle <- function(path) {
  path <- normalizePath(path)
  archive <- paste0(path, ".tar.gz")
  old <- setwd(dirname(path))
  on.exit(setwd(old))
  utils::tar(archive, basename(path), compression = "gzip", tar = "internal")
  archive
}

locate_bundle <- function(path) {
  if (dir.exists(path)) {
    return(normalizePath(path))
  }
  if (!file.exists(path)) {
    cli::cli_abort("{.path {path}} does not exist.")
  }
  exdir <- tempfile("tsdrtools-bundle-")
  utils::untar(path, exdir = exdir)
  contents <- list.dirs(exdir, recursive = FALSE)
  if (length(contents) != 1) {
    cli::cli_abort(
      "{.path {path}} is not a bundle made by {.fn bundle_packages}."
    )
  }
  contents
}

bundle_type <- function(bundle) {
  for (type in c("source", "binary")) {
    if (file.exists(file.path(utils::contrib.url(bundle, type), "PACKAGES"))) {
      return(type)
    }
  }
  cli::cli_abort(c(
    "No package index found in {.path {bundle}}.",
    i = "Binary bundles only install on the OS and R version that made them."
  ))
}
