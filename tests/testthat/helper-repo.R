fake_package_specs <- list(
  fakeleaf = list(imports = character(), code = "leaf <- function() 1"),
  fakeroot = list(
    imports = c("fakeleaf", "utils"),
    code = "root <- function() 2"
  ),
  fakebroken = list(imports = character(), code = "broken <- function( {")
)

write_fake_package <- function(name, spec, src_dir, contrib) {
  pkg_dir <- file.path(src_dir, name)
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  description <- c(
    Package = name,
    Version = "1.0.0",
    Title = "Fake Package",
    Description = "Fake package for tests.",
    License = "MIT",
    `Authors@R` = "person('A', 'B', role = c('aut', 'cre'), email = 'a@b.c')"
  )
  if (length(spec$imports) > 0) {
    description["Imports"] <- paste(spec$imports, collapse = ", ")
  }
  write.dcf(t(description), file.path(pkg_dir, "DESCRIPTION"))
  writeLines("", file.path(pkg_dir, "NAMESPACE"))
  writeLines(spec$code, file.path(pkg_dir, "R", "code.R"))

  withr::local_dir(src_dir)
  utils::tar(
    file.path(contrib, paste0(name, "_1.0.0.tar.gz")),
    name,
    compression = "gzip",
    tar = "internal"
  )
}

local_fake_repo <- function(specs = fake_package_specs, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  src_dir <- withr::local_tempdir(.local_envir = env)
  contrib <- contrib.url(root, "source")
  dir.create(contrib, recursive = TRUE)
  Map(write_fake_package, names(specs), specs, src_dir, contrib)
  tools::write_PACKAGES(contrib, type = "source")
  file_url(root)
}
