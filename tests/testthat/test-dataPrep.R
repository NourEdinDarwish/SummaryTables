describe("asFactor()", {
  it("strips ordered while preserving level order and unused levels", {
    x <- ordered(c("Low", "High", "Low"), levels = c("Low", "Medium", "High"))
    result <- asFactor(x)

    expect_identical(class(result), "factor")
    expect_identical(levels(result), c("Low", "Medium", "High"))
  })

  it("preserves additional S3 classes when removing ordered", {
    x <- ordered(c("Low", "High"), levels = c("Low", "High"))
    class(x) <- c("customClass", class(x))
    result <- asFactor(x)

    expect_identical(class(result), c("customClass", "factor"))
  })

  it("converts plain character and numeric vectors to unordered factors", {
    charResult <- asFactor(c("b", "a", "b"))
    numResult <- asFactor(c(2, 1, 2))

    expect_identical(class(charResult), "factor")
    expect_identical(levels(charResult), c("a", "b"))
    expect_identical(class(numResult), "factor")
    expect_identical(levels(numResult), c("1", "2"))
  })
})
