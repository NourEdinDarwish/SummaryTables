# validateEventNumeric ------------------------------------------------------

#' Validate a numeric event variable for survival analysis
#'
#' Checks that a numeric event column contains only valid event coding:
#' `{0, 1}` (0 = censored, 1 = event) or `{1, 2}` (1 = censored, 2 = event).
#' Both conventions are supported natively by [survival::Surv()].
#'
#' @param data Data frame containing the variable
#' @param event Character: column name of the event variable
#' @noRd
validateEventNumeric <- function(data, event) {
  uniqueVals <- unique(data[[event]][!is.na(data[[event]])])
  valid01 <- all(uniqueVals %in% c(0, 1))
  valid12 <- all(uniqueVals %in% c(1, 2))
  if (!valid01 && !valid12) {
    jmvcore::reject(
      paste(
        "Invalid values in the Event variable. It must be coded using",
        "0/1 (0 = censored, 1 = event) or",
        "1/2 (1 = censored, 2 = event).",
        "Found values: {}"
      ),
      code = NULL,
      paste(sort(uniqueVals), collapse = ", ")
    )
  }
}


# parseCommaNumeric ---------------------------------------------------------

#' Parse a comma-separated string of numbers
#'
#' Splits a string by commas, trims whitespace, and converts to numeric.
#' Non-numeric and non-finite tokens (typos, "Inf") are silently dropped.
#'
#' @param text Character string, e.g. "12, 24, 60"
#' @return Numeric vector of valid, non-negative time points
#' @noRd
parseCommaNumeric <- function(text) {
  tokens <- trimws(strsplit(text, ",", fixed = TRUE)[[1]])
  values <- suppressWarnings(as.numeric(tokens))
  # Use is.finite() rather than !is.na(): as.numeric() also parses text such as
  # "Inf", "Infinity", or overflows (e.g. "1e999") into Inf/-Inf, so is.finite()
  # drops NA, NaN, and +/-Inf in one check.
  values <- values[is.finite(values)]

  if (length(values) == 0) {
    jmvcore::reject(
      paste(
        "Please enter one or more comma-separated",
        "numeric time points (e.g. 12 or 12, 24, 60)"
      )
    )
  }

  if (any(values < 0)) {
    jmvcore::reject(
      "Time points must be non-negative numbers"
    )
  }

  values
}


# buildSurvfitList ----------------------------------------------------------

#' Build a list of survfit objects for tbl_survfit
#'
#' Creates an overall (`~1`) fit followed by one fit per stratifying variable.
#' Uses rlang::inject() to embed the formula and data values directly into each
#' survfit call, which is required for add_n() and add_nevent() to re-extract
#' them later (see ?tbl_survfit_errors).
#'
#' Expects B64-encoded column names (elapsed, event, strata). Since B64 names
#' are syntactically valid R identifiers, no backtick quoting is needed.
#'
#' @param data Data frame with B64-encoded column names
#' @param elapsedB64 B64-encoded name of the time variable
#' @param eventB64 B64-encoded name of the event variable
#' @param strataB64 Character vector of B64-encoded stratifying variable names
#' @param confInt Numeric: confidence level as a proportion (e.g. 0.95)
#' @return A list of survfit objects (overall first, then one per stratum)
#' @noRd
buildSurvfitList <- function(data, elapsedB64, eventB64, strataB64, confInt) {
  survLHS <- sprintf("survival::Surv(%s, %s)", elapsedB64, eventB64)

  # Overall
  overallF <- stats::reformulate("1", response = survLHS)
  fits <- list(
    rlang::inject(survival::survfit(
      !!overallF,
      data = !!data,
      conf.int = confInt
    ))
  )

  # One fit per stratifying variable (each analyzed independently)
  for (s in strataB64) {
    stratumF <- stats::reformulate(s, response = survLHS)
    fits <- c(
      fits,
      list(
        rlang::inject(survival::survfit(
          !!stratumF,
          data = !!data,
          conf.int = confInt
        ))
      )
    )
  }

  fits
}


# buildSurvfitHeader --------------------------------------------------------

#' Build descriptive label and spanning headers for tbl_survfit
#'
#' Returns a list with `labelHeader` (per-column glue template) and optionally
#' `spanningHeader` for multi-time-point tables. The CI portion uses the same
#' dynamic formatting as the regression analysis.
#'
#' @param statistic `"times"` or `"median"`
#' @param type `"survival"`, `"risk"`, or `"cumhaz"`
#' @param confLevel Numeric confidence level as percentage (e.g. 95)
#' @param timeSuffix Character label appended to time values (e.g. "-Month",
#'   "-Year")
#' @param nTimes Number of time points (used only when statistic == "times")
#' @return A list with `labelHeader` and `spanningHeader` (NULL if not needed)
#' @noRd
buildSurvfitHeader <- function(
  statistic,
  type,
  confLevel,
  timeSuffix,
  nTimes = 1
) {
  ciPart <- paste0(
    " (",
    confLevel,
    "% ",
    gtsummary:::translate_string("CI"),
    ")"
  )

  typePart <- switch(
    type,
    "survival" = "Survival",
    "risk" = "Cumulative Incidence",
    "cumhaz" = "Cumulative Hazard"
  )

  timeGlue <- paste0("{time}", timeSuffix)

  if (statistic == "median") {
    return(list(
      labelHeader = paste0("**Median Survival", ciPart, "**"),
      spanningHeader = NULL
    ))
  }

  # statistic == "times"
  if (nTimes >= 2) {
    list(
      labelHeader = paste0("**", timeGlue, "**"),
      spanningHeader = paste0("**", typePart, ciPart, "**")
    )
  } else {
    list(
      labelHeader = paste0("**", timeGlue, " ", typePart, ciPart, "**"),
      spanningHeader = NULL
    )
  }
}


# pipeAddPSurvfit -----------------------------------------------------------

#' Add p-values to a tbl_survfit table
#'
#' Pipeline step. Calls gtsummary::add_p() on a tbl_survfit using the
#' test names from add_p.tbl_survfit: "logrank", "survdiff",
#' "petopeto_gehanwilcoxon", "coxph_lrt", "coxph_wald", "coxph_score".
#'
#' Option names match gtsummary test names directly — no alias mapping needed.
#'
#' @param table A gtsummary tbl_survfit table
#' @param strata Character vector of original strata variable names
#' @param options Jamovi options object
#' @return The table with p-values added (or unchanged)
#' @noRd
pipeAddPSurvfit <- function(table, strata, options) {
  if (!options$addPvalue || length(strata) == 0) {
    return(table)
  }

  addPArgs <- list(x = table)

  # Assign default test to every stratum, then override specific ones.
  # Unlike tbl_summary/tbl_continuous, assign_tests.tbl_survfit has no
  # internal defaults — a named list must cover ALL strata or it crashes
  # (fill_formula_selectors breaks with partial coverage).
  # `strata` are B64-encoded names matching the table's variable column.
  testArguments <- stats::setNames(
    rep(list(options$testDefault), length(strata)),
    strata
  )

  # Per-variable overrides from UI; item$var is the original name —
  # convert to B64 to match the strata keys.
  for (item in options$testSpecific) {
    if (item$test != "useDefault") {
      testArguments[[jmvcore::toB64(item$var)]] <- item$test
    }
  }

  addPArgs$test <- testArguments

  # P-value digits
  pvDigits <- options$digitsPvalue
  if (pvDigits != "auto") {
    addPArgs$pvalue_fun <- gtsummary::label_style_pvalue(
      digits = as.integer(pvDigits)
    )
  }

  do.call(gtsummary::add_p, addPArgs)
}
