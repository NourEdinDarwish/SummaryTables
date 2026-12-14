describe("Univariable Linear Regression", {
  it("displays coefficients from separate models in the selected order", {
    result <- tblUniRegLinear(
      data = gtsummary::trial,
      dep = "marker",
      covs = "age",
      factors = "grade",
      varOrder = c("grade", "age")
    )

    expectSnapshotHtml(result, "coefficients.html")
  })

  it("standardizes each model on its own complete cases", {
    data <- gtsummary::trial
    data$grade[1:5] <- NA
    result <- tblUniRegLinear(
      data = data,
      dep = "marker",
      covs = "age",
      factors = "grade",
      standardize = TRUE,
      addNLocation = "both",
      ciMerge = TRUE,
      digitsCoef = "3",
      digitsPvalue = "3",
      journal = "nejm"
    )

    expectSnapshotHtml(result, "standardized.html")
  })

  it("treats ordered factors the same as unordered factors", {
    unorderedData <- gtsummary::trial
    unorderedData$`Age Group` <- factor(
      unorderedData$grade,
      levels = c("I", "II", "III"),
      ordered = FALSE
    )

    orderedData <- unorderedData
    orderedData$`Age Group` <- ordered(
      orderedData$`Age Group`,
      levels = c("I", "II", "III")
    )

    unorderedResult <- tblUniRegLinear(
      data = unorderedData,
      dep = "marker",
      factors = "Age Group"
    )
    orderedResult <- tblUniRegLinear(
      data = orderedData,
      dep = "marker",
      factors = "Age Group"
    )

    expect_identical(
      normalizeSnapshotHtml(orderedResult$tbl$content),
      normalizeSnapshotHtml(unorderedResult$tbl$content)
    )
    # Ordered factors trigger R's contr.poly contrasts, causing gtsummary to
    # display raw B64 term names (e.g. X...L) instead of factor levels.
    expect_no_match(
      orderedResult$tbl$content,
      jmvcore::toB64("Age Group"),
      fixed = TRUE
    )
  })
})
