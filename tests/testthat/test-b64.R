describe("decodeB64Conditions()", {
  it("decodes warnings and messages while preserving startup filtering", {
    b64Map <- buildB64Map(c("Study Arm", "Age"))
    armB64 <- jmvcore::toB64("Study Arm")
    ageB64 <- jmvcore::toB64("Age")

    collected <- collectNotices(
      decodeB64Conditions(b64Map, {
        warning(sprintf("Issue in %s and %s", armB64, ageB64))
        message(sprintf("Note for %s", armB64))
        packageStartupMessage(sprintf("Startup %s", armB64))
        "done"
      })
    )

    expect_identical(collected$value, "done")
    expect_identical(collected$notices$warnings, "Issue in Study Arm and Age")
    expect_identical(collected$notices$messages, "Note for Study Arm")
  })

  it("decodes jmvcore::reject() errors and preserves error codes", {
    b64Map <- buildB64Map("Study Arm")
    armB64 <- jmvcore::toB64("Study Arm")

    err <- expect_error(
      decodeB64Conditions(
        b64Map,
        jmvcore::reject("Invalid column {}", code = "bad_col", armB64)
      )
    )

    expect_identical(conditionMessage(err), "Invalid column Study Arm")
    expect_identical(err$code, "bad_col")
  })

  it("decodes header and bullets in rlang errors and keeps call", {
    b64Map <- buildB64Map("Study Arm")
    armB64 <- jmvcore::toB64("Study Arm")
    failingHelper <- function() {
      rlang::abort(
        c(
          paste("Failed for", armB64),
          x = paste("Bad value in", armB64)
        ),
        use_cli_format = TRUE
      )
    }

    err <- expect_error(decodeB64Conditions(b64Map, failingHelper()))

    msg <- conditionMessage(err)
    expect_identical(err$message, msg)
    expect_match(msg, "Failed for Study Arm", fixed = TRUE)
    expect_match(msg, "Bad value in Study Arm", fixed = TRUE)
    expect_no_match(msg, armB64, fixed = TRUE)
    expect_identical(conditionCall(err), quote(failingHelper()))
  })
})
