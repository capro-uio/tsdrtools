#' R core packages
#'
#' Packages that ship with every R installation and therefore never need to
#' be bundled.
#'
#' @return character vector of R core-packages
#' @export
#' @examples
#' core_pkgs()
core_pkgs <- function() {
  unname(utils::installed.packages(priority = "base")[, "Package"])
}

#' Get package dependency tree
#'
#' Finds every package needed to install `package`, following dependencies
#' recursively. With `verbose = TRUE` the tree is printed, with packages that
#' were already listed marked by `*` and not expanded again.
#'
#' @template package
#' @param type Character vector, a subset of
#'   `c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")`.
#'   `LinkingTo` is needed to build packages from source.
#' @template repos
#' @template verbose
#' @param ... additional arguments to [utils::available.packages()]
#' @return character vector of unique dependencies, excluding core packages
#' @export
#' @examples
#' \donttest{
#' get_dependency_tree("cli", repos = "https://cloud.r-project.org")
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
  db <- fetch_available(package, resolve_repos(repos), ...)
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
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  paste0("file://", if (!startsWith(path, "/")) "/", path)
}

platform_pkg_type <- function() .Platform$pkgType

index_type <- function(type) {
  if (type == "source") {
    return("source")
  }
  if (platform_pkg_type() == "source") {
    cli::cli_abort("Binary packages are not available on this platform.")
  }
  if (.Platform$OS.type == "windows") "win.binary" else "mac.binary"
}
