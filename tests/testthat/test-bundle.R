describe("bundle_packages()", {
  it("bundles a package with its recursive dependencies", {
    repo <- local_fake_repo()
    path <- file.path(withr::local_tempdir(), "bundle")

    archive <- bundle_packages("fakeroot", path, repos = repo, verbose = FALSE)

    expect_equal(archive, paste0(normalizePath(path), ".tar.gz"))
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

  it("includes cli when the repository provides it", {
    specs <- c(
      fake_package_specs,
      list(cli = list(imports = character(), code = ""))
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

    expect_true(file.exists(file.path(
      contrib.url(path, "source"),
      "cli_1.0.0.tar.gz"
    )))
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

    expect_equal(result, normalizePath(path))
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

  it("indexes binary bundles for the platform", {
    local_mocked_bindings(platform_pkg_type = function() {
      "mac.binary.big-sur-arm64"
    })
    expected <- if (.Platform$OS.type == "windows") {
      "win.binary"
    } else {
      "mac.binary"
    }
    expect_equal(index_type("binary"), expected)
  })

  it("reads the platform package type", {
    expect_equal(platform_pkg_type(), .Platform$pkgType)
  })

  it("errors on binary bundles where binaries do not exist", {
    local_mocked_bindings(platform_pkg_type = function() "source")
    expect_error(index_type("binary"), "not available on this platform")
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

    expect_equal(status$success$pkg, "fakeleaf")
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
    expect_equal(nrow(status$success), 0)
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

    expect_equal(status$success$success, "failed")
    expect_named(status$error_logs, "fakebroken")
    expect_true(any(grepl("fakebroken", status$error_logs$fakebroken)))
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
    expect_equal(read_log("missing.out"), "No installation log available.")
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
