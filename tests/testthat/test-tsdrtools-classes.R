example_status <- function() {
  data.frame(
    pkg = c("clipr", "lme4", "Matrix"),
    success = c("success", "failed", "success"),
    version = c("1.0", "2.3", "1.6"),
    stringsAsFactors = FALSE
  )
}

describe("tsdrtools_install()", {
  it("validates its inputs", {
    expect_error(tsdrtools_install(), "missing")
    expect_error(tsdrtools_install(success = list()), "missing")
    expect_error(
      tsdrtools_install(success = list(), error_logs = list()),
      "Cannot make"
    )
    expect_error(
      tsdrtools_install(success = data.frame(), error_logs = list()),
      "Cannot make"
    )
  })

  it("constructs the class", {
    j <- tsdrtools_install(success = example_status(), error_logs = list())

    expect_s3_class(j, "tsdrtools_install")
    expect_true(is_tsdrtools_install(j))
    expect_false(is_tsdrtools_install(as.list(j)))
    expect_s3_class(as.data.frame(j), "tsdrtools_status")
  })

  it("prints every succeeded and failed package", {
    j <- tsdrtools_install(example_status(), list(lme4 = "error"))
    expect_snapshot(print(j))
  })

  it("uses the singular for one package", {
    j <- tsdrtools_install(
      tsdrtools_status(c("success", "failed"), c("a", "b"), c("1", "1")),
      list(b = "error")
    )
    expect_match(format(j)[2], "for 1 package: a")
    expect_match(format(j)[3], "for 1 package: b")
  })

  it("is created from a list", {
    j <- as_tsdrtools_install(list(
      success = example_status(),
      error_logs = list()
    ))
    expect_true(is_tsdrtools_install(j))
    expect_error(as_tsdrtools_install(list(a = 1)), "Cannot make")
    expect_error(
      as_tsdrtools_install(list(success = example_status())),
      "Cannot make"
    )
  })

  it("survives a round trip through a plain list", {
    j <- tsdrtools_install(example_status(), list(lme4 = "error"))

    expect_equal(as_tsdrtools_install(as.list(j)), j)
  })
})

describe("tsdrtools_status()", {
  it("validates its inputs", {
    expect_error(tsdrtools_status(), "missing")
    expect_error(as_tsdrtools_status(list(a = 1)), "Cannot make")
  })

  it("is created from a data.frame", {
    k <- as_tsdrtools_status(example_status())
    expect_true(is_tsdrtools_status(k))
    expect_true(is.tsdrtools_status(k))
    expect_false(is_tsdrtools_status(example_status()))
    expect_false(is.tsdrtools_status(list()))
  })
})

describe("install_error()", {
  it("requires names", {
    expect_error(install_error(), "missing")
    expect_error(install_error(list("unnamed")), "names")
  })

  it("constructs and subsets the class", {
    kk <- as_install_error(list(
      pkg1 = c("some", "error"),
      pkg2 = c("another", "error")
    ))

    expect_true(is_install_error(kk))
    expect_true(is.install_error(kk))
    expect_false(is_install_error(list(pkg1 = "error")))
    expect_false(is.install_error(list()))
    expect_true(is_install_error(kk["pkg1"]))
    expect_equal(unclass(kk["pkg1"]), list(pkg1 = c("some", "error")))
    expect_snapshot(print(kk))
  })
})

describe("error_logs()", {
  status <- tsdrtools_install(example_status(), list(lme4 = c("some", "error")))

  it("prints all logs by default", {
    expect_snapshot(logs <- error_logs(status))
    expect_named(logs, "lme4")
  })

  it("prints only the selected logs", {
    two <- tsdrtools_install(
      example_status(),
      list(lme4 = "lme4 failed", clipr = "clipr failed")
    )

    expect_message(logs <- error_logs(two, "clipr"), "clipr failed")
    expect_named(logs, "clipr")
  })

  it("errors on packages without a log", {
    expect_error(error_logs(status, "clipr"), "No error log")
  })

  it("errors on objects of the wrong class", {
    expect_error(error_logs(list()), "tsdrtools_install")
  })
})
