type <- Sys.getenv("BUNDLE_TYPE", "source")
expected <- c("xml2", "stringi")

offline <- tryCatch(
  {
    download.file("https://cloud.r-project.org", tempfile(), quiet = TRUE)
    FALSE
  },
  error = function(e) TRUE,
  warning = function(w) TRUE
)
stopifnot("network is still reachable" = offline)

if (.Platform$OS.type == "windows") {
  stopifnot(
    "Rtools is still reachable" = !nzchar(Sys.which("make")) &&
      !nzchar(Sys.which("gcc"))
  )
}

bundle <- normalizePath(file.path("import", "bundle.tar.gz"), winslash = "/")
import_before <- list.files("import", recursive = TRUE, all.files = TRUE)
lib <- normalizePath("offline-lib", winslash = "/")
.libPaths(lib)

unpacked <- file.path(tempdir(), "unpacked")
untar(bundle, exdir = unpacked, tar = "internal")
repo_dir <- normalizePath(file.path(unpacked, "bundle"), winslash = "/")
repo <- paste0("file://", if (!startsWith(repo_dir, "/")) "/", repo_dir)
install.packages(c("cli", "rlang"), lib = lib, repos = repo, type = type)
install.packages(".", lib = lib, repos = NULL, type = "source")

status <- tsdrtools::install_bundle(bundle, lib = lib)
print(status)
tsdrtools::error_logs(status)
stopifnot(
  expected %in% status$success$pkg,
  all(status$success$success == "success"),
  "files were written next to the bundle" = identical(
    list.files("import", recursive = TRUE, all.files = TRUE),
    import_before
  )
)
for (pkg in expected) {
  library(pkg, lib.loc = lib, character.only = TRUE)
}
