# asFactor ------------------------------------------------------------------

#' Coerce a vector to an unordered factor
#'
#' Converts `x` to a factor via `as.factor()` and strips only the `"ordered"`
#' S3 class. Jamovi supplies ordinal variables as `c("ordered", "factor")`,
#' which `as.factor()` leaves unchanged. Keeping `"ordered"` causes R's
#' regression functions (`lm`, `glm`, `coxph`) to fit orthogonal polynomial
#' contrasts (`contr.poly`) — producing unexpected coefficients and leaking
#' Base64 column names in `gtsummary` tables — and causes
#' `gtsummary::add_ci()` (`cardx`) to error when comparing `ordered` against
#' `factor`.
#'
#' Removing `"ordered"` with `setdiff()` instead of calling
#' `factor(..., ordered = FALSE)` preserves custom level order, unused factor
#' levels (e.g. `0 (0%)` rows in descriptive/Likert tables), and any additional
#' S3 classes.
#'
#' @param x A vector or factor to coerce
#' @return An unordered factor with original levels and non-ordered classes
#'   preserved
#' @noRd
asFactor <- function(x) {
  x <- as.factor(x)
  class(x) <- setdiff(class(x), "ordered")
  x
}


# sortByFreq ----------------------------------------------------------------

#' Sort categorical factor levels by frequency
#'
#' Reorders the factor levels of categorical variables by descending frequency
#' (most common level first). Mirrors the internal sort logic used by
#' gtsummary's tbl_summary(sort = "frequency"), but applied at the data level
#' before passing to any gtsummary table function.
#'
#' Variables with sort set to "default" (i.e. as defined) keep their
#' current factor order. Labels are preserved through the reordering.
#'
#' @param data The data frame to sort
#' @param varsCat Character vector of categorical variable names to consider
#' @param options Jamovi options object with `sortCatDefault` and
#'   `sortCatSpecific` entries
#' @return The data frame with factor levels reordered where requested
#' @noRd
sortByFreq <- function(data, varsCat, options) {
  if (length(varsCat) == 0) {
    return(data)
  }

  # Build per-variable sort spec from options
  sortSpec <- stats::setNames(
    rep(options$sortCatDefault, length(varsCat)),
    varsCat
  )

  for (item in options$sortCatSpecific) {
    if (item$sort != "useDefault" && item$var %in% varsCat) {
      sortSpec[[item$var]] <- item$sort
    }
  }

  # Reorder factor levels by frequency where requested
  for (v in varsCat) {
    if (sortSpec[[v]] == "frequency" && v %in% names(data)) {
      lbl <- attr(data[[v]], "label")
      data[[v]] <- forcats::fct_infreq(data[[v]])
      attr(data[[v]], "label") <- lbl
    }
  }

  data
}
