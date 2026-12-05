#' Bundle packages for an offline computer
#'
#' Downloads `packages` and every package they need into a bundle: a small,
#' CRAN-like repository packed into one `.tar.gz` file. Move that file to the
#' offline computer however you normally move files there (for TSD, the
#' import portal) and install from it with [install_bundle()].
#'
#' # What goes into a bundle
#'
#' Dependencies are followed recursively through `Depends`, `Imports` and
#' `LinkingTo`, the last of which source builds need for C and C++ headers.
#' Packages that ship with R itself (see [core_pkgs()]) are left out. Use
#' [get_dependency_tree()] to preview the list.
#'
#' The bundle always includes cli and rlang, and tsdrtools itself when
#' `repos` provides it. That means the first step on the offline computer
#' needs only base R:
#'
#' ```r
#' untar("mybundle.tar.gz", tar = "internal")
#' install.packages(
#'   "tsdrtools",
#'   repos = "file:///full/path/to/mybundle",
#'   type = "source"
#' )
#' ```
#'
#' # System requirements
#'
#' Some packages need software that R cannot install, such as system
#' libraries or compilers. With `verbose = TRUE`, every bundled package that
#' declares such requirements is listed, so you can arrange them on the
#' offline computer before you get there: ask its administrators to install
#' them, or load them as environment modules on HPC systems.
#'
#' @param packages Character vector of packages to bundle.
#' @param path Directory to create the bundle in. It must not exist yet, or
#'   be empty. The archive is written next to it, as `<path>.tar.gz`, and its
#'   name is what the bundle will be called on the offline computer.
#' @template repos
#' @param type `"source"`, the default, works on any computer that can build
#'   packages. `"binary"` needs no compilers on the offline computer, but it
#'   must run the same operating system and R minor version (for example
#'   4.5) as the computer that made the bundle. Linux has no binary packages
#'   on CRAN, so use `"source"` there.
#' @param archive Pack the bundle into a `.tar.gz`? Set to `FALSE` to keep
#'   only the directory.
#' @template verbose
#' @param ... Further arguments to [utils::download.packages()], except
#'   `destdir`, `available`, `repos`, `type` and `quiet`, which are set here.
#'
#' @return The path to the archive, or to the bundle directory when
#'   `archive = FALSE`, invisibly.
#' @family bundling
#' @export
#' @examples
#' \donttest{
#' # on a computer with internet access
#' bundle <- bundle_packages(
#'   "glue",
#'   path = tempfile("glue-bundle-"),
#'   repos = "https://cloud.r-project.org"
#' )
#' bundle
#'
#' # several packages, from CRAN and Bioconductor
#' bundle_packages(
#'   c("glue", "BiocGenerics"),
#'   path = tempfile("analysis-bundle-"),
#'   repos = c(
#'     CRAN = "https://cloud.r-project.org",
#'     BioCsoft = "https://bioconductor.org/packages/release/bioc"
#'   ),
#'   verbose = FALSE
#' )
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
  index <- index_type(type)
  check_bundle_path(path)
  repos <- resolve_repos(repos)
  db <- fetch_available(packages, repos, type = type)
  needed <- bundle_contents(packages, db, repos)

  contrib <- utils::contrib.url(path, type)
  dir.create(contrib, recursive = TRUE, showWarnings = FALSE)
  if (verbose) {
    cli::cli_inform(
      "Downloading {length(needed)} package{?s} to {.path {path}}."
    )
  }
  download_bundle(needed, contrib, db, repos, type, verbose, ...)
  tools::write_PACKAGES(
    contrib,
    fields = "SystemRequirements",
    type = index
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

check_bundle_path <- function(path) {
  if (file.exists(path) && !dir.exists(path)) {
    cli::cli_abort("{.path {path}} is a file, not a directory.")
  }
  if (
    dir.exists(path) &&
      length(list.files(path, all.files = TRUE, no.. = TRUE)) > 0
  ) {
    cli::cli_abort(c(
      "{.path {path}} already exists and is not empty.",
      i = "Choose a new {.arg path}, or delete the old bundle first."
    ))
  }
}

bundle_contents <- function(packages, db, repos) {
  bootstrap <- intersect(c("tsdrtools", "cli", "rlang"), rownames(db))
  requested <- union(packages, bootstrap)
  needed <- c(
    requested,
    resolve_dependencies(requested, db, c("Depends", "Imports", "LinkingTo"))
  )
  unavailable <- setdiff(needed, rownames(db))
  if (length(unavailable) > 0) {
    cli::cli_abort(c(
      "{.pkg {unavailable}} {?is/are} needed but not found in {.url {repos}}.",
      i = paste(
        "Add the {cli::qty(unavailable)}repositor{?y/ies} that provide{?s/}",
        "{?it/them} to {.arg repos}, such as Bioconductor or R-universe."
      )
    ))
  }
  needed
}

download_bundle <- function(needed, contrib, db, repos, type, verbose, ...) {
  downloaded <- utils::download.packages(
    needed,
    destdir = contrib,
    available = db,
    repos = repos,
    type = type,
    quiet = !verbose,
    ...
  )
  not_downloaded <- setdiff(needed, downloaded[, 1])
  if (length(not_downloaded) > 0) {
    cli::cli_abort("Could not download {.pkg {not_downloaded}}.")
  }
  # download.packages() leaves files from file:// repos in place, uncopied
  file.copy(downloaded[, 2], contrib)
}

#' Install packages from a bundle
#'
#' Installs the packages in a bundle made by [bundle_packages()], without
#' any internet connection. R works out the install order. Packages already
#' installed at the bundled version or newer are skipped, so installing the
#' same bundle twice is harmless.
#'
#' Installation carries on past packages that fail. Afterwards, print the
#' result for a summary and pass it to [error_logs()] to read why each
#' failure happened. Build logs are kept for source bundles; binary
#' installs rarely fail, and leave no log when they do. With
#' `verbose = TRUE`, packages that declare system
#' requirements are listed before installing, since those are the usual
#' cause.
#'
#' @param path Path to a bundle archive (`.tar.gz`) or an unpacked bundle
#'   directory.
#' @param lib Library directory to install to. Defaults to the first library
#'   on [.libPaths()]. On HPC systems, a project library that compute nodes
#'   can reach is often a better choice than your home directory.
#' @template verbose
#' @param ... Further arguments to [utils::install.packages()], such as
#'   `Ncpus` to build several packages in parallel, or `INSTALL_opts` and
#'   `configure.vars` for packages that need build settings. `lib`, `repos`,
#'   `type`, `available`, `keep_outputs` and `quiet` are set here.
#'
#' @return A [tsdrtools_install] object with the status of each package, and
#'   the build log of each package that failed to build from source.
#' @family bundling
#' @export
#' @examples
#' \donttest{
#' bundle <- bundle_packages(
#'   "glue",
#'   path = tempfile("glue-bundle-"),
#'   repos = "https://cloud.r-project.org",
#'   verbose = FALSE
#' )
#'
#' # on the offline computer
#' lib <- file.path(tempdir(), "library")
#' dir.create(lib)
#' result <- install_bundle(bundle, lib = lib)
#' result
#' error_logs(result)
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

  install_status(db, to_install, lib, log_dir)
}

install_status <- function(db, to_install, lib, log_dir) {
  versions <- unname(db[to_install, "Version"])
  succeeded <- versions == installed_versions(to_install, lib)
  succeeded[is.na(succeeded)] <- FALSE

  failed <- to_install[!succeeded]
  logs <- lapply(
    file.path(log_dir, sprintf("%s.out", failed)),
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
  current <- installed_versions(rownames(db), lib_paths)
  missing <- is.na(current)
  outdated <- !missing
  outdated[!missing] <- package_version(current[!missing]) <
    package_version(db[!missing, "Version"])
  missing | outdated
}

installed_versions <- function(packages, lib_paths) {
  found <- find.package(packages, lib_paths, quiet = TRUE)
  versions <- vapply(
    file.path(found, "DESCRIPTION"),
    function(file) read.dcf(file, "Version")[1, 1],
    character(1)
  )
  unname(versions[match(packages, basename(found))])
}

read_log <- function(file) {
  if (file.exists(file)) readLines(file) else "No installation log available."
}

archive_bundle <- function(path) {
  path <- normalizePath(path)
  archive <- paste0(path, ".tar.gz")
  # utils::tar() stores member paths as given, so it must run from the parent
  old <- setwd(dirname(path)) # nolint: setwd_linter.
  on.exit(setwd(old), add = TRUE) # nolint: setwd_linter.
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
  utils::untar(path, exdir = exdir, tar = "internal")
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
