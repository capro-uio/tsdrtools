fake_spec <- function(
  imports = character(),
  version = "1.0.0",
  code = "",
  sysreqs = NULL,
  depends = character(),
  linking_to = character()
) {
  list(
    imports = imports,
    version = version,
    code = code,
    sysreqs = sysreqs,
    depends = depends,
    linking_to = linking_to
  )
}

fake_package_specs <- list(
  fakeleaf = fake_spec(code = "leaf <- function() 1"),
  fakeroot = fake_spec(c("fakeleaf", "utils"), code = "root <- function() 2"),
  fakebroken = fake_spec(code = "broken <- function( {")
)

write_fake_package <- function(name, spec, src_dir) {
  pkg_dir <- file.path(src_dir, name)
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  description <- c(
    Package = name,
    Version = spec$version,
    Title = "Fake Package",
    Description = "Fake package for tests.",
    License = "MIT",
    `Authors@R` = "person('A', 'B', role = c('aut', 'cre'), email = 'a@b.c')"
  )
  if (!is.null(spec$sysreqs)) {
    description["SystemRequirements"] <- spec$sysreqs
  }
  dependency_fields <- c(
    Imports = "imports",
    Depends = "depends",
    LinkingTo = "linking_to"
  )
  for (field in names(dependency_fields)) {
    deps <- spec[[dependency_fields[[field]]]]
    if (length(deps) > 0) {
      description[field] <- paste(deps, collapse = ", ")
    }
  }
  write.dcf(t(description), file.path(pkg_dir, "DESCRIPTION"))
  writeLines("", file.path(pkg_dir, "NAMESPACE"))
  writeLines(spec$code, file.path(pkg_dir, "R", "code.R"))
  pkg_dir
}

tar_fake_package <- function(pkg_dir, contrib) {
  version <- read.dcf(file.path(pkg_dir, "DESCRIPTION"), "Version")[1, 1]
  withr::local_dir(dirname(pkg_dir))
  utils::tar(
    file.path(contrib, paste0(basename(pkg_dir), "_", version, ".tar.gz")),
    basename(pkg_dir),
    compression = "gzip",
    tar = "internal"
  )
}

build_fake_binary <- function(pkg_dir, contrib, lib) {
  withr::local_dir(contrib)
  withr::local_envvar(R_LIBS = lib)
  status <- system2(
    file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--build", "-l", shQuote(lib), shQuote(pkg_dir)),
    stdout = FALSE,
    stderr = FALSE
  )
  stopifnot(status == 0)
}

local_fake_repo <- function(
  specs = fake_package_specs,
  type = "source",
  env = parent.frame()
) {
  root <- withr::local_tempdir(.local_envir = env)
  src_dir <- withr::local_tempdir(.local_envir = env)
  contrib <- contrib.url(root, type)
  dir.create(contrib, recursive = TRUE)
  pkg_dirs <- Map(write_fake_package, names(specs), specs, src_dir)

  if (type == "source") {
    lapply(pkg_dirs, tar_fake_package, contrib = contrib)
  } else {
    lib <- withr::local_tempdir(.local_envir = env)
    lapply(pkg_dirs, build_fake_binary, contrib = contrib, lib = lib)
  }
  tools::write_PACKAGES(contrib, type = index_type(type))
  file_url(root)
}
