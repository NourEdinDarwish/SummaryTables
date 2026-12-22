describe("collectNotices()", {
  it("deduplicates warnings and messages and filters noise", {
    collected <- collectNotices({
      warning("Duplicate warning")
      warning("  Duplicate warning  ")
      warning("   ")
      warning("Something in C:/Rtools/home/builder/path")
      message("The following warnings were returned during : test")
      message("The following warnings were returned during : test")
      message("   \n  ")
      packageStartupMessage("Loading dependency noise")
      42L
    })

    expect_identical(collected$value, 42L)
    expect_identical(collected$notices$warnings, "Duplicate warning")
    expect_identical(
      collected$notices$messages,
      "The following warnings occurred: test"
    )
  })

  it("returns NULL notices when nothing survives filtering", {
    collected <- collectNotices({
      warning("   ")
      message("")
      packageStartupMessage("Startup noise")
      "ok"
    })

    expect_identical(collected$value, "ok")
    expect_null(collected$notices)
  })
})
