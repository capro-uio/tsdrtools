system_requirements <- function(db, packages) {
  if (!"SystemRequirements" %in% colnames(db)) {
    return(character())
  }
  reqs <- db[packages, "SystemRequirements"]
  reqs <- reqs[!is.na(reqs) & nzchar(trimws(reqs))]
  gsub("\\s+", " ", reqs)
}

inform_system_requirements <- function(reqs) {
  if (length(reqs) == 0) {
    return(invisible())
  }
  bullets <- vapply(
    names(reqs),
    function(pkg) cli::format_inline("{.pkg {pkg}}: {reqs[[pkg]]}"),
    character(1)
  )
  names(bullets) <- rep("*", length(bullets))
  cli::cli_inform(c(
    "!" = "{length(reqs)} package{?s} need{?s/} system software:",
    bullets,
    i = "Make sure it is available on the offline machine before installing."
  ))
}
