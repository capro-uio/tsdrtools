sysreq_specs <- list(
  fakexml = fake_spec(sysreqs = "libxml2 (>= 2.6.3):\n    libxml2-dev (deb)"),
  fakeapp = fake_spec(c("fakexml", "fakeleaf")),
  fakeleaf = fake_spec()
)

describe("system_requirements()", {
  it("returns declared requirements by package, with whitespace collapsed", {
    db <- matrix(
      c("a", "libxml2,\n   libcurl", "b", NA, "c", "  "),
      ncol = 2,
      byrow = TRUE,
      dimnames = list(c("a", "b", "c"), c("Package", "SystemRequirements"))
    )

    expect_identical(
      system_requirements(db, c("a", "b", "c")),
      c(a = "libxml2, libcurl")
    )
  })

  it("keeps the package name when there is only one", {
    db <- matrix(
      c("a", "libxml2", "b", "libcurl"),
      ncol = 2,
      byrow = TRUE,
      dimnames = list(c("a", "b"), c("Package", "SystemRequirements"))
    )

    expect_identical(system_requirements(db, "a"), c(a = "libxml2"))
  })

  it("ignores packages that are not in the index", {
    db <- matrix(
      c("a", "libxml2"),
      ncol = 2,
      dimnames = list("a", c("Package", "SystemRequirements"))
    )

    expect_identical(system_requirements(db, c("a", "gone")), c(a = "libxml2"))
  })

  it("returns nothing for indexes without the field", {
    db <- matrix("a", dimnames = list("a", "Package"))
    expect_length(system_requirements(db, "a"), 0)
  })
})

describe("inform_system_requirements()", {
  it("lists each package and its requirements", {
    expect_snapshot(
      inform_system_requirements(c(fakexml = "libxml2", fakessl = "OpenSSL"))
    )
  })

  it("names a single package", {
    expect_message(
      inform_system_requirements(c(fakexml = "libxml2")),
      "fakexml: libxml2"
    )
  })

  it("shows braces in package metadata as text instead of running them", {
    ran <- FALSE
    reqs <- c(evil = "libfoo {ran <<- TRUE}", odd = "C++ {x}")

    expect_message(
      inform_system_requirements(reqs),
      "libfoo \\{ran <<- TRUE\\}"
    )
    expect_false(ran)
  })

  it("is silent without requirements", {
    expect_silent(inform_system_requirements(character()))
  })
})

describe("system requirements in bundles", {
  it("are reported when bundling, including for dependencies", {
    repo <- local_fake_repo(sysreq_specs)
    path <- file.path(withr::local_tempdir(), "bundle")

    expect_message(
      expect_message(
        expect_message(
          bundle_packages("fakeapp", path, repos = repo, archive = FALSE),
          "Downloading"
        ),
        "Bundle created"
      ),
      "fakexml.*libxml2"
    )
  })

  it("are reported again when installing", {
    repo <- local_fake_repo(sysreq_specs)
    path <- bundle_packages(
      "fakeapp",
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
      expect_message(
        install_bundle(path, lib = withr::local_tempdir()),
        "Installing 3 packages"
      ),
      "fakexml.*libxml2"
    )
  })
})
