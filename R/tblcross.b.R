tblCrossClass <- R6::R6Class(
  "tblCrossClass",
  inherit = tblCrossBase,
  private = list(
    .init = function() {
      row <- self$options$row
      col <- self$options$col
      if (is.null(row) || is.null(col)) {
        renderPlaceholder(
          "Add a Row Variable and a Column Variable to generate the table",
          self$results$tbl
        )
        self$results$status$setVisible(FALSE)
      }
    },

    .run = function() {
      on.exit(self$results$status$setVisible(FALSE), add = TRUE)
      # Guard ---------------------------------------------------------------
      if (
        self$options$manualRun &&
          !self$options$run &&
          !self$options$openDocx
      ) {
        return()
      }

      row <- self$options$row
      col <- self$options$col
      if (is.null(row) || is.null(col)) {
        return()
      }

      # Collector -----------------------------------------------------------
      collector <- newCollector()

      # Theme ---------------------------------------------------------------
      on.exit(gtsummary::reset_gtsummary_theme(), add = TRUE)
      applyTheme(
        journalOption = self$options$journal,
        languageOption = self$options$language,
        compactOption = self$options$compact
      )

      # Data prep -----------------------------------------------------------
      data <- self$data
      data[[row]] <- asFactor(data[[row]])
      data[[col]] <- asFactor(data[[col]])

      # Build statistic string ----------------------------------------------
      statisticArgument <- switch(
        self$options$statistic,
        n = "{n}",
        nPercent = "{n} ({p}%)",
        percent = "{p}%"
      )

      # Build percent argument ----------------------------------------------
      # "percent" controls how gtsummary computes p:
      # When statistic is count-only ({n}), percent type is irrelevant
      # but gtsummary still needs a value — default to "cell"
      percentArgument <- if (self$options$statistic == "n") {
        "none"
      } else {
        self$options$percent
      }

      # Build margin argument -----------------------------------------------
      marginArgument <- switch(
        self$options$margin,
        both = c("column", "row"),
        column = "column",
        row = "row",
        none = NULL
      )

      # Build digits argument -----------------------------------------------
      digitsArgument <- if (self$options$digits == "auto") {
        NULL
      } else {
        list(p = as.numeric(self$options$digits))
      }

      # Build missing text argument -----------------------------------------
      # Translate default "Unknown" to match tbl_summary() since tbl_cross()
      # does not translate missing_text ("Total" has no translation)
      missingText <- if (self$options$missingText == "Unknown") {
        gtsummary:::translate_string("Unknown")
      } else {
        self$options$missingText
      }

      # Core table ----------------------------------------------------------
      table <- runSafe(
        gtsummary::tbl_cross(
          data = data,
          row = row,
          col = col,
          statistic = statisticArgument,
          percent = percentArgument,
          margin = marginArgument,
          margin_text = self$options$marginText,
          missing = self$options$missing,
          missing_text = missingText,
          digits = digitsArgument
        ),
        collector
      )

      # P-value -------------------------------------------------------------
      if (self$options$addPvalue) {
        testArgument <- if (self$options$testDefault == "auto") {
          NULL
        } else {
          self$options$testDefault
        }

        addPArgs <- list(
          x = table,
          source_note = self$options$sourceNote
        )

        if (!is.null(testArgument)) {
          addPArgs$test <- testArgument
        }

        pvDigits <- self$options$digitsPvalue
        if (pvDigits == "auto") {
          themeKey <- if (self$options$sourceNote) {
            "pkgwide-fn:prependpvalue_fun"
          } else {
            "pkgwide-fn:pvalue_fun"
          }
          addPArgs$pvalue_fun <- gtsummary:::get_theme_element(
            themeKey,
            default = gtsummary::label_style_pvalue(
              digits = 1,
              prepend_p = self$options$sourceNote
            )
          )
        } else {
          addPArgs$pvalue_fun <- gtsummary::label_style_pvalue(
            digits = as.integer(pvDigits),
            prepend_p = self$options$sourceNote
          )
        }

        table <- runSafe(do.call(gtsummary::add_p, addPArgs), collector)
      }

      # Text formatting -----------------------------------------------------
      # tblCross always has a "group" (the col variable), so hasGroupVar=TRUE
      table <- applyTextFormatting(
        table,
        hasPvalue = self$options$addPvalue,
        options = self$options
      )

      # Render and export ---------------------------------------------------
      renderHtml(table, self$results$tbl)

      exportDocx(table, self$options, "Cross Table.docx")

      # Notices -------------------------------------------------------------
      displayNotices(collector, self$options, self$results)
    }
  )
)
