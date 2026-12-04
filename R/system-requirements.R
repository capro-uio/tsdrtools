system_requirements <- function(db, packages) {
  if (!"SystemRequirements" %in% colnames(db)) {
    return(character())
  }
  packages <- intersect(packages, rownames(db))
  reqs <- db[packages, "SystemRequirements"]
  names(reqs) <- packages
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
  # bullets are glue templates again inside cli_inform(), so braces from
  # package metadata must be escaped to stay text rather than run as code
  bullets <- gsub("([{}])", "\\1\\1", bullets)
  remedies <- c(
    "asking its administrators to install it, or",
    "loading it as an environment module ({.code module load}) on HPC."
  )
  cli::cli_inform(c(
    "!" = "{length(reqs)} package{?s} need{?s/} system software:",
    rlang::set_names(bullets, rep("*", length(bullets))),
    i = "Before installing, make it available on the offline machine by:",
    rlang::set_names(remedies, rep("*", length(remedies)))
  ))
}
