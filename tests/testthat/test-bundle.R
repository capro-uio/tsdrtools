describe("bundle_packages()", {
  it("bundles a package with its recursive dependencies", {
    repo <- local_fake_repo()
    path <- file.path(withr::local_tempdir(), "bundle")

    archive <- bundle_packages("fakeroot", path, repos = repo, verbose = FALSE)

    expect_identical(archive, paste0(normalizePath(path), ".tar.gz"))
    expect_true(file.exists(archive))
    bundled <- list.files(contrib.url(path, "source"))
    expect_setequal(
      bundled,
      c(
        "fakeroot_1.0.0.tar.gz",
        "fakeleaf_1.0.0.tar.gz",
        "PACKAGES",
        "PACKAGES.gz",
        "PACKAGES.rds"
      )
    )
  })

  it("includes cli, rlang and tsdrtools when the repository provides them", {
    specs <- c(
      fake_package_specs,
      list(
        cli = fake_spec(),
        rlang = fake_spec(),
        tsdrtools = fake_spec(c("cli", "rlang"))
      )
    )
    repo <- local_fake_repo(specs)
    path <- file.path(withr::local_tempdir(), "bundle")

    bundle_packages(
      "fakeleaf",
      path,
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )

    expect_setequal(
      list.files(contrib.url(path, "source"), "tar.gz$"),
      c(
        "fakeleaf_1.0.0.tar.gz",
        "cli_1.0.0.tar.gz",
        "rlang_1.0.0.tar.gz",
        "tsdrtools_1.0.0.tar.gz"
      )
    )
  })

  it("follows Depends and LinkingTo as well as Imports", {
    specs <- list(
      fakeheaders = fake_spec(),
      fakebase = fake_spec(),
      fakeapp = fake_spec(depends = "fakebase", linking_to = "fakeheaders")
    )
    repo <- local_fake_repo(specs)
    path <- file.path(withr::local_tempdir(), "bundle")

    bundle_packages(
      "fakeapp",
      path,
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )

    expect_setequal(
      list.files(contrib.url(path, "source"), "tar.gz$"),
      c(
        "fakeapp_1.0.0.tar.gz",
        "fakebase_1.0.0.tar.gz",
        "fakeheaders_1.0.0.tar.gz"
      )
    )
  })

  it("errors before downloading when a dependency is not in the repositories", {
    repo <- local_fake_repo(list(fakeroot = fake_spec("ghostpkg")))
    path <- file.path(withr::local_tempdir(), "bundle")

    expect_error(
      bundle_packages("fakeroot", path, repos = repo, verbose = FALSE),
      "ghostpkg.*needed but not found"
    )
    expect_false(dir.exists(path))
  })

  it("errors when a package fails to download", {
    repo <- local_fake_repo()
    stopifnot(file.remove(file.path(
      sub(
        "^file://(/(?=[A-Za-z]:))?",
        "",
        contrib.url(repo, "source"),
        perl = TRUE
      ),
      "fakeleaf_1.0.0.tar.gz"
    )))
    path <- file.path(withr::local_tempdir(), "bundle")

    expect_error(
      expect_warning(
        bundle_packages("fakeroot", path, repos = repo, verbose = FALSE),
        "fakeleaf"
      ),
      "Could not download.*fakeleaf"
    )
  })

  it("refuses a path that is a file", {
    repo <- local_fake_repo()
    path <- withr::local_tempfile(lines = "my notes")

    expect_error(
      bundle_packages("fakeleaf", path, repos = repo, verbose = FALSE),
      "is a file, not a directory"
    )
    expect_identical(readLines(path), "my notes")
  })

  it("refuses a path that already has files in it", {
    repo <- local_fake_repo()
    path <- withr::local_tempdir()
    writeLines("private", file.path(path, "notes.txt"))

    expect_error(
      bundle_packages("fakeleaf", path, repos = repo, verbose = FALSE),
      "already exists and is not empty"
    )
    expect_identical(list.files(path), "notes.txt")
  })

  it("accepts an existing empty directory", {
    repo <- local_fake_repo()
    path <- withr::local_tempdir()

    bundle_packages(
      "fakeleaf",
      path,
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )

    expect_true(file.exists(file.path(
      contrib.url(path, "source"),
      "fakeleaf_1.0.0.tar.gz"
    )))
  })

  it("bundles across several repositories", {
    leaf_repo <- local_fake_repo(fake_package_specs["fakeleaf"])
    app_repo <- local_fake_repo(list(fakeapp = fake_spec("fakeleaf")))
    path <- file.path(withr::local_tempdir(), "bundle")

    bundle_packages(
      "fakeapp",
      path,
      repos = c(leaf = leaf_repo, app = app_repo),
      archive = FALSE,
      verbose = FALSE
    )

    expect_setequal(
      list.files(utils::contrib.url(path, "source"), "tar.gz$"),
      c("fakeapp_1.0.0.tar.gz", "fakeleaf_1.0.0.tar.gz")
    )
  })

  it("returns the directory when not archiving", {
    repo <- local_fake_repo()
    path <- file.path(withr::local_tempdir(), "bundle")

    result <- bundle_packages(
      "fakeleaf",
      path,
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )

    expect_identical(result, normalizePath(path))
    expect_false(file.exists(paste0(path, ".tar.gz")))
  })

  it("reports progress when verbose", {
    repo <- local_fake_repo()
    path <- file.path(withr::local_tempdir(), "bundle")

    expect_message(
      expect_message(
        bundle_packages("fakeleaf", path, repos = repo, archive = FALSE),
        "Downloading 1 package"
      ),
      "Bundle created"
    )
  })

  it("errors on packages missing from the repository", {
    repo <- local_fake_repo()

    expect_error(
      bundle_packages(
        "nopkg",
        withr::local_tempdir(),
        repos = repo,
        verbose = FALSE
      ),
      "nopkg"
    )
  })

  it("indexes source bundles as source", {
    expect_identical(index_type("source"), "source")
  })

  it("indexes binary bundles for Windows", {
    local_mocked_bindings(platform_pkg_type = function() "win.binary")
    expect_identical(index_type("binary"), "win.binary")
  })

  it("indexes binary bundles for macOS", {
    local_mocked_bindings(platform_pkg_type = function() {
      "mac.binary.big-sur-arm64"
    })
    expect_identical(index_type("binary"), "mac.binary")
  })

  it("indexes binary bundles for the running platform", {
    if (.Platform$pkgType == "source") {
      expect_error(index_type("binary"), "not available on this platform")
    } else {
      expect_true(startsWith(.Platform$pkgType, index_type("binary")))
    }
  })

  it("errors on binary bundles where binaries do not exist", {
    local_mocked_bindings(platform_pkg_type = function() "source")
    expect_error(index_type("binary"), "not available on this platform")
  })

  it("fails on binary bundles before downloading anything", {
    local_mocked_bindings(platform_pkg_type = function() "source")
    repo <- local_fake_repo()
    path <- file.path(withr::local_tempdir(), "bundle")

    expect_error(
      bundle_packages("fakeleaf", path, repos = repo, type = "binary"),
      "not available on this platform"
    )
    expect_false(dir.exists(path))
  })
})

describe("install_bundle()", {
  it("installs a bundle archive into the library", {
    repo <- local_fake_repo()
    archive <- bundle_packages(
      "fakeroot",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      verbose = FALSE
    )
    lib <- withr::local_tempdir()

    status <- install_bundle(archive, lib = lib, verbose = FALSE)

    expect_true(is_tsdrtools_install(status))
    expect_setequal(status$success$pkg, c("fakeroot", "fakeleaf"))
    expect_true(all(status$success$success == "success"))
    expect_length(status$error_logs, 0)
    expect_setequal(list.files(lib), c("fakeroot", "fakeleaf"))
  })

  it("unpacks the archive without the system tar program", {
    repo <- local_fake_repo()
    archive <- bundle_packages(
      "fakeleaf",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      verbose = FALSE
    )
    withr::local_envvar(TAR = "no-such-tar-program")

    status <- install_bundle(
      archive,
      lib = withr::local_tempdir(),
      verbose = FALSE
    )

    expect_identical(status$success$success, "success")
  })

  it("installs from an unpacked bundle directory", {
    repo <- local_fake_repo()
    path <- bundle_packages(
      "fakeleaf",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    lib <- withr::local_tempdir()

    status <- install_bundle(path, lib = lib, verbose = FALSE)

    expect_identical(status$success$pkg, "fakeleaf")
  })

  it("installs from a read-only location without writing beside the bundle", {
    repo <- local_fake_repo()
    dir <- withr::local_tempdir()
    archive <- bundle_packages(
      c("fakeleaf", "fakebroken"),
      file.path(dir, "bundle"),
      repos = repo,
      verbose = FALSE
    )
    path <- bundle_packages(
      c("fakeleaf", "fakebroken"),
      file.path(dir, "unpacked"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    before <- list.files(dir, recursive = TRUE, all.files = TRUE)
    Sys.chmod(c(dir, path, file.path(path, "src", "contrib")), "555")
    withr::defer(Sys.chmod(
      c(dir, path, file.path(path, "src", "contrib")),
      "755"
    ))

    for (bundle in c(archive, path)) {
      expect_warning(
        status <- install_bundle(
          bundle,
          lib = withr::local_tempdir(),
          verbose = FALSE
        ),
        "non-zero exit status"
      )
      expect_identical(
        status$success$success[status$success$pkg == "fakeleaf"],
        "success"
      )
      expect_named(status$error_logs, "fakebroken")
    }
    expect_identical(
      list.files(dir, recursive = TRUE, all.files = TRUE),
      before
    )
  })

  it("skips packages that are already installed", {
    repo <- local_fake_repo()
    path <- bundle_packages(
      "fakeleaf",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    lib <- withr::local_tempdir()
    install_bundle(path, lib = lib, verbose = FALSE)

    expect_message(
      status <- install_bundle(path, lib = lib),
      "already installed"
    )
    expect_identical(nrow(status$success), 0L)
  })

  it("reports failed installs with their logs", {
    withr::local_language("en")
    repo <- local_fake_repo()
    path <- bundle_packages(
      "fakebroken",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    lib <- withr::local_tempdir()

    expect_warning(
      status <- install_bundle(path, lib = lib, verbose = FALSE),
      "non-zero exit status"
    )

    expect_identical(status$success$success, "failed")
    expect_named(status$error_logs, "fakebroken")
    expect_true(any(grepl(
      "fakebroken",
      status$error_logs$fakebroken,
      fixed = TRUE
    )))
  })

  it("reports a mix of successful and failed installs", {
    withr::local_language("en")
    repo <- local_fake_repo()
    path <- bundle_packages(
      c("fakeroot", "fakebroken"),
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    lib <- withr::local_tempdir()

    expect_warning(
      status <- install_bundle(path, lib = lib, verbose = FALSE),
      "non-zero exit status"
    )

    statuses <- stats::setNames(status$success$success, status$success$pkg)
    expect_identical(
      statuses[c("fakeleaf", "fakeroot", "fakebroken")],
      c(fakeleaf = "success", fakeroot = "success", fakebroken = "failed")
    )
    expect_named(status$error_logs, "fakebroken")
  })

  it("reports a failed upgrade that leaves the old version installed", {
    withr::local_language("en")
    lib <- withr::local_tempdir()
    bundle_dir <- withr::local_tempdir()
    old <- local_fake_repo(list(fakebroken = fake_spec(version = "0.9.0")))
    install_bundle(
      bundle_packages(
        "fakebroken",
        file.path(bundle_dir, "old"),
        repos = old,
        verbose = FALSE
      ),
      lib = lib,
      verbose = FALSE
    )
    new <- local_fake_repo(list(
      fakebroken = fake_spec(version = "1.0.0", code = "broken <- function( {")
    ))

    expect_warning(
      status <- install_bundle(
        bundle_packages(
          "fakebroken",
          file.path(bundle_dir, "new"),
          repos = new,
          verbose = FALSE
        ),
        lib = lib,
        verbose = FALSE
      ),
      "non-zero exit status"
    )

    expect_identical(status$success$success, "failed")
    expect_identical(
      as.character(packageVersion("fakebroken", lib.loc = lib)),
      "0.9.0"
    )
  })

  it("skips packages installed at a newer version than the bundle", {
    lib <- withr::local_tempdir()
    bundle_dir <- withr::local_tempdir()
    newer <- local_fake_repo(list(fakeleaf = fake_spec(version = "1.1.0")))
    older <- local_fake_repo(list(fakeleaf = fake_spec(version = "1.0.0")))
    install_bundle(
      bundle_packages(
        "fakeleaf",
        file.path(bundle_dir, "newer"),
        repos = newer,
        verbose = FALSE
      ),
      lib = lib,
      verbose = FALSE
    )

    status <- install_bundle(
      bundle_packages(
        "fakeleaf",
        file.path(bundle_dir, "older"),
        repos = older,
        verbose = FALSE
      ),
      lib = lib,
      verbose = FALSE
    )

    expect_identical(nrow(status$success), 0L)
    expect_identical(
      as.character(packageVersion("fakeleaf", lib.loc = lib)),
      "1.1.0"
    )
  })

  it("skips packages installed in another library on the search path", {
    repo <- local_fake_repo()
    path <- bundle_packages(
      "fakeleaf",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    shared_lib <- withr::local_tempdir()
    install_bundle(path, lib = shared_lib, verbose = FALSE)
    withr::local_libpaths(shared_lib, action = "prefix")

    status <- install_bundle(
      path,
      lib = withr::local_tempdir(),
      verbose = FALSE
    )

    expect_identical(nrow(status$success), 0L)
  })

  it("upgrades packages older than the bundled version", {
    lib <- withr::local_tempdir()
    old <- local_fake_repo(list(fakeleaf = fake_spec(version = "0.9.0")))
    new <- local_fake_repo(list(fakeleaf = fake_spec(version = "1.0.0")))
    bundle_dir <- withr::local_tempdir()
    install_bundle(
      bundle_packages(
        "fakeleaf",
        file.path(bundle_dir, "old"),
        repos = old,
        verbose = FALSE
      ),
      lib = lib,
      verbose = FALSE
    )

    status <- install_bundle(
      bundle_packages(
        "fakeleaf",
        file.path(bundle_dir, "new"),
        repos = new,
        verbose = FALSE
      ),
      lib = lib,
      verbose = FALSE
    )

    expect_identical(status$success$version, "1.0.0")
    expect_identical(
      as.character(packageVersion("fakeleaf", lib.loc = lib)),
      "1.0.0"
    )
  })

  it("installs without network access from paths with spaces", {
    withr::local_options(repos = c(CRAN = "http://unreachable.invalid"))
    repo <- local_fake_repo()
    dir <- file.path(withr::local_tempdir(), "folder with spaces")
    lib <- file.path(dir, "my library")
    dir.create(lib, recursive = TRUE)
    archive <- bundle_packages(
      "fakeroot",
      file.path(dir, "my bundle"),
      repos = repo,
      verbose = FALSE
    )

    status <- install_bundle(archive, lib = lib, verbose = FALSE)

    expect_true(all(status$success$success == "success"))
  })

  it("installs binary bundles", {
    skip_if(
      platform_pkg_type() == "source",
      "Binary packages are not used on this platform"
    )
    repo <- local_fake_repo(
      fake_package_specs[c("fakeleaf", "fakeroot")],
      type = "binary"
    )
    path <- file.path(withr::local_tempdir(), "bundle")
    lib <- withr::local_tempdir()

    archive <- bundle_packages(
      "fakeroot",
      path,
      repos = repo,
      type = "binary",
      verbose = FALSE
    )
    status <- install_bundle(archive, lib = lib, verbose = FALSE)

    expect_false(dir.exists(utils::contrib.url(path, "source")))
    expect_setequal(status$success$pkg, c("fakeleaf", "fakeroot"))
    expect_true(all(status$success$success == "success"))
  })

  it("reports progress when verbose", {
    repo <- local_fake_repo()
    path <- bundle_packages(
      "fakeleaf",
      file.path(withr::local_tempdir(), "bundle"),
      repos = repo,
      archive = FALSE,
      verbose = FALSE
    )
    local_mocked_bindings(
      install.packages = function(...) NULL,
      .package = "utils"
    )

    expect_message(
      install_bundle(path, lib = withr::local_tempdir()),
      "Installing 1 package"
    )
  })

  it("notes when no installation log exists", {
    expect_identical(read_log("missing.out"), "No installation log available.")
  })

  it("errors on a missing path", {
    expect_error(install_bundle("does-not-exist.tar.gz"), "does not exist")
  })

  it("errors on an archive that is not a bundle", {
    dir <- withr::local_tempdir()
    writeLines("a", file.path(dir, "a.txt"))
    writeLines("b", file.path(dir, "b.txt"))
    archive <- file.path(withr::local_tempdir(), "junk.tar.gz")
    withr::local_dir(dir)
    utils::tar(
      archive,
      c("a.txt", "b.txt"),
      compression = "gzip",
      tar = "internal"
    )

    expect_error(install_bundle(archive), "not a bundle")
  })

  it("errors on a directory without a package index", {
    expect_error(install_bundle(withr::local_tempdir()), "No package index")
  })
})

describe("installed_versions()", {
  it("returns the first version found on the library path, NA if none", {
    repo <- local_fake_repo(list(fakeleaf = fake_spec(version = "2.0.0")))
    newer <- withr::local_tempdir()
    install_bundle(
      bundle_packages(
        "fakeleaf",
        file.path(withr::local_tempdir(), "bundle"),
        repos = repo,
        verbose = FALSE
      ),
      lib = newer,
      verbose = FALSE
    )

    expect_identical(
      installed_versions(
        c("absent", "fakeleaf"),
        c(withr::local_tempdir(), newer)
      ),
      c(NA_character_, "2.0.0")
    )
    expect_identical(installed_versions(character(), newer), character())
  })
})
