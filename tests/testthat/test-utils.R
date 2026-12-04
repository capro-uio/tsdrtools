describe("core_pkgs()", {
  it("lists the base packages", {
    expect_true(all(c("base", "utils", "tools", "stats") %in% core_pkgs()))
    expect_false("cli" %in% core_pkgs())
  })
})

describe("get_dependency_tree()", {
  it("returns recursive dependencies without core packages", {
    repo <- local_fake_repo()

    deps <- get_dependency_tree("fakeroot", repos = repo, verbose = FALSE)

    expect_equal(deps, "fakeleaf")
  })

  it("prints the tree when verbose", {
    repo <- local_fake_repo()

    expect_snapshot(get_dependency_tree("fakeroot", repos = repo))
  })

  it("errors on unknown packages", {
    repo <- local_fake_repo()

    expect_error(
      get_dependency_tree("nopkg", repos = repo, verbose = FALSE),
      "not found"
    )
  })
})

describe("dependency_tree_lines()", {
  it("marks repeated packages instead of expanding them", {
    db <- matrix(
      c("a", "b, c", "b", "c", "c", ""),
      ncol = 2,
      byrow = TRUE,
      dimnames = list(c("a", "b", "c"), c("Package", "Imports"))
    )
    seen <- new.env()
    seen$pkgs <- character()

    lines <- dependency_tree_lines("a", db, "Imports", 0, seen)

    expect_equal(lines, c("a", "  b", "    c", "  c *"))
  })
})

describe("resolve_repos()", {
  it("replaces an unset CRAN mirror", {
    expect_equal(
      resolve_repos(c(CRAN = "@CRAN@", other = "https://x.org")),
      c(CRAN = "https://cloud.r-project.org", other = "https://x.org")
    )
  })
})

describe("file_url()", {
  it("builds a file URL from a path", {
    expect_match(file_url(withr::local_tempdir()), "^file:///[^/]")
  })
})
