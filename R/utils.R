#' Packages that ship with R
#'
#' Lists the base packages every R installation has, such as utils and
#' stats. [bundle_packages()] and [get_dependency_tree()] leave these out,
#' since they cannot be installed separately.
#'
#' @return Character vector of package names.
#' @family dependencies
#' @export
#' @examples
#' core_pkgs()
core_pkgs <- function() {
  found <- find.package(list.files(.Library), .Library, quiet = TRUE)
  priority <- vapply(
    file.path(found, "DESCRIPTION"),
    function(file) read.dcf(file, "Priority")[1, 1],
    character(1)
  )
  basename(found)[which(priority == "base")]
}

#' Preview the dependencies of a package
#'
#' Lists every package needed to install `package`, following dependencies
#' recursively through the repositories' source packages. These are the
#' dependencies [bundle_packages()] downloads alongside `package` (plus cli,
#' rlang and tsdrtools, which every bundle carries), so it answers "how big will
#' this bundle be?" before you make it.
#'
#' With `verbose = TRUE` the dependencies print as a tree. A package that
#' appears more than once is expanded the first time only, and marked with
#' `*` after that.
#'
#' @template package
#' @param type Which kinds of dependency to follow, any of `"Depends"`,
#'   `"Imports"`, `"LinkingTo"`, `"Suggests"` and `"Enhances"`. The default
#'   matches what installing a package requires.
#' @template repos
#' @template verbose
#' @param ... Further arguments to [utils::available.packages()], except
#'   `repos` and `type`.
#' @return The dependencies, excluding [core_pkgs()], as a character vector,
#'   invisibly.
#' @family dependencies
#' @export
#' @examples
#' \donttest{
#' get_dependency_tree("glue", repos = "https://cloud.r-project.org")
#'
#' deps <- get_dependency_tree(
#'   "ggplot2",
#'   repos = "https://cloud.r-project.org",
#'   verbose = FALSE
#' )
#' length(deps)
#' }
get_dependency_tree <- function(
  package,
  type = c("Depends", "Imports", "LinkingTo"),
  repos = getOption("repos"),
  verbose = TRUE,
  ...
) {
  type <- match.arg(
    type,
    c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances"),
    several.ok = TRUE
  )
  db <- fetch_available(package, resolve_repos(repos), type = "source", ...)
  if (verbose) {
    seen <- new.env()
    seen$pkgs <- character()
    cli::cli_verbatim(dependency_tree_lines(package, db, type, 0, seen))
  }
  invisible(resolve_dependencies(package, db, type))
}

fetch_available <- function(packages, repos, ...) {
  db <- utils::available.packages(repos = repos, ...)
  missing <- setdiff(packages, rownames(db))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.pkg {missing}} not found in {.url {repos}}."
    )
  }
  db
}

resolve_dependencies <- function(packages, db, type) {
  deps <- tools::package_dependencies(
    packages,
    db,
    which = type,
    recursive = TRUE
  )
  setdiff(unique(unlist(deps, use.names = FALSE)), c(core_pkgs(), packages))
}

dependency_tree_lines <- function(packages, db, type, depth, seen) {
  lines <- character()
  for (pkg in packages) {
    indent <- strrep("  ", depth)
    if (pkg %in% seen$pkgs) {
      lines <- c(lines, paste0(indent, pkg, " *"))
      next
    }
    seen$pkgs <- c(seen$pkgs, pkg)
    children <- setdiff(
      tools::package_dependencies(pkg, db, which = type)[[1]],
      core_pkgs()
    )
    lines <- c(
      lines,
      paste0(indent, pkg),
      dependency_tree_lines(children, db, type, depth + 1, seen)
    )
  }
  lines
}

resolve_repos <- function(repos) {
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  repos
}

file_url <- function(path) {
  path_to_url(normalizePath(path, winslash = "/", mustWork = TRUE))
}

path_to_url <- function(path) {
  paste0("file://", if (!startsWith(path, "/")) "/", path)
}

platform_pkg_type <- function() .Platform$pkgType

index_type <- function(type) {
  if (type == "source") {
    return("source")
  }
  pkg_type <- platform_pkg_type()
  if (pkg_type == "source") {
    cli::cli_abort("Binary packages are not available on this platform.")
  }
  if (startsWith(pkg_type, "win")) "win.binary" else "mac.binary"
}
