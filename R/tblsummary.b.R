tblSummaryClass <- R6::R6Class(
  "tblSummaryClass",
  inherit = tblSummaryBase,
  private = list(
    .init = function() {
      varsCont <- self$options$varsCont
      varsCat <- self$options$varsCat
      hasCont <- length(varsCont) > 0
      hasCat <- length(varsCat) > 0

      if (!hasCont && !hasCat) {
        renderPlaceholder(
          paste(
            "Add at least one Continuous or Categorical Variable",
            "to generate the table"
          ),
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

      varsCont <- self$options$varsCont
      varsCat <- self$options$varsCat
      hasCont <- length(varsCont) > 0
      hasCat <- length(varsCat) > 0

      if (!hasCont && !hasCat) {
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
      themeStrings <- getThemeStrings(self$options$journal)

      # Data prep -----------------------------------------------------------
      data <- self$data

      # The UI supplies varOrder. R calls without it list continuous variables
      # first, then categorical variables, preserving each selection's order.
      allVars <- self$options$varOrder
      if (length(allVars) == 0) {
        allVars <- c(varsCont, varsCat)
      }

      groupVar <- self$options$groupVar
      hasGroupVar <- !is.null(groupVar)

      if (hasCont) {
        data[varsCont] <- lapply(data[varsCont], jmvcore::toNumeric)
      }

      if (hasCat) {
        data[varsCat] <- lapply(data[varsCat], asFactor)
      }

      if (hasGroupVar) {
        data[[groupVar]] <- asFactor(data[[groupVar]])
      }

      data <- sortByFreq(
        data = data,
        varsCat = varsCat,
        options = self$options
      )

      # Build arguments -----------------------------------------------------
      typeArguments <- buildTypeArgs(
        data = data,
        varsCont = varsCont,
        varsCat = varsCat,
        groupVar = groupVar,
        hasGroupVar = hasGroupVar,
        options = self$options
      )

      statisticArguments <- buildStatArgs(
        varsCont = varsCont,
        varsCat = varsCat,
        options = self$options,
        themeStrings = themeStrings
      )

      digitsArguments <- buildDigitsArgs(options = self$options)

      # Passing "Unknown" directly bypasses gtsummary's built-in translation
      missingText <- if (self$options$missingText == "Unknown") {
        gtsummary:::translate_string("Unknown")
      } else {
        self$options$missingText
      }

      # Core table ----------------------------------------------------------
      table <- runSafe(
        gtsummary::tbl_summary(
          data = data,
          include = allVars,
          by = groupVar,
          type = typeArguments$type,
          value = typeArguments$dichotValue,
          statistic = statisticArguments,
          digits = digitsArguments,
          missing = self$options$missing,
          missing_text = missingText,
          missing_stat = switch(
            self$options$missingStat,
            n = "{N_miss}",
            nPercent = paste0(
              "{N_miss} ({p_miss}",
              themeStrings$pctSuffix,
              ")"
            ),
            percent = paste0("{p_miss}", themeStrings$pctSuffix)
          ),
          percent = if (hasGroupVar) self$options$percent else "column"
        ),
        collector
      )

      # Overall -------------------------------------------------------------
      # Run pipeAddOverall() before the IQR label patch, which changes
      # "Median (Q1 – Q3)" to "Median (IQR)" for journal themes.
      # Otherwise, gtsummary::add_overall() finds different row labels in the
      # existing and newly calculated overall tables and stops with an error.
      # Also run it before pipeAddCi() so the overall column receives CIs.
      table <- pipeAddOverall(
        table,
        hasGroupVar = hasGroupVar,
        options = self$options,
        collector = collector
      )

      # IQR label patch -----------------------------------------------------
      if (themeStrings$iqrJournals) {
        table <- gtsummary::modify_table_body(table, function(tbl) {
          tbl$label <- gsub("Q1 \U2013 Q3", "IQR", tbl$label)
          tbl
        })
      }

      # Pipeline ------------------------------------------------------------
      varsDichot <- names(typeArguments$dichotValue)

      table <- pipeAddDifference(
        table,
        varsCont = varsCont,
        varsDichot = varsDichot,
        hasGroupVar = hasGroupVar,
        options = self$options,
        collector = collector
      )

      table <- pipeCiMergeDiff(
        table,
        hasGroupVar = hasGroupVar,
        options = self$options
      )

      table <- pipeAddP(
        table,
        varsCont = varsCont,
        varsCat = varsCat,
        hasGroupVar = hasGroupVar,
        options = self$options,
        collector = collector
      )

      hasPvalue <- hasGroupVar &&
        (self$options$addPvalue || self$options$addDifference)

      table <- pipeAddQ(
        table,
        hasPvalue = hasPvalue,
        options = self$options,
        collector = collector
      )

      table <- pipeAddCi(
        table,
        varsCont = varsCont,
        varsCat = varsCat,
        options = self$options,
        themeStrings = themeStrings,
        collector = collector
      )

      table <- pipeAddN(table, options = self$options, collector = collector)

      # Text formatting -----------------------------------------------------
      table <- applyTextFormatting(
        table,
        hasPvalue = hasPvalue,
        options = self$options
      )

      # Render and export ---------------------------------------------------
      renderHtml(table, self$results$tbl)

      exportDocx(table, self$options, "Summary Table.docx")

      # Notices -------------------------------------------------------------
      displayNotices(collector, self$options, self$results)
    }
  )
)
