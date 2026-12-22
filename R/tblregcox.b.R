tblRegCoxClass <- R6::R6Class(
  "tblRegCoxClass",
  inherit = tblRegCoxBase,
  private = list(
    .init = function() {
      elapsed <- self$options$elapsed
      event <- self$options$event
      terms <- self$options$modelTerms

      if (is.null(elapsed) || is.null(event) || length(terms) == 0) {
        renderPlaceholder(
          paste(
            "Add a Time variable, an Event variable,",
            "and at least one Model Term to generate the table"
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

      elapsed <- self$options$elapsed
      event <- self$options$event
      terms <- self$options$modelTerms

      if (is.null(elapsed) || is.null(event) || length(terms) == 0) {
        return()
      }

      # B64 encoding map ----------------------------------------------------
      b64Map <- buildB64Map(names(self$data))

      # Theme ---------------------------------------------------------------
      on.exit(gtsummary::reset_gtsummary_theme(), add = TRUE)
      applyTheme(
        journalOption = self$options$journal,
        languageOption = self$options$language,
        compactOption = self$options$compact
      )

      withNotices(
        self,
        decodeB64Conditions(b64Map, {
          # Data prep -------------------------------------------------------
          data <- self$data

          # Convert event variable to 0/1 numeric
          if (is.numeric(data[[event]])) {
            validateEventNumeric(data, event)
            data[[event]] <- jmvcore::toNumeric(data[[event]])
          } else {
            data[[event]] <- ifelse(
              data[[event]] == self$options$eventLevel,
              1,
              0
            )
          }

          data[[elapsed]] <- jmvcore::toNumeric(data[[elapsed]])
          data[self$options$covs] <- lapply(
            data[self$options$covs],
            jmvcore::toNumeric
          )
          data[self$options$factors] <- lapply(
            data[self$options$factors],
            asFactor
          )

          validateFactorPolynomials(terms, self$options$factors)

          # Encode data to B64
          data <- encodeB64(data)
          elapsedB64 <- jmvcore::toB64(elapsed)
          eventB64 <- jmvcore::toB64(event)

          # Formula and model ---------------------------------------------
          survLHS <- sprintf(
            "survival::Surv(%s, %s)",
            elapsedB64,
            eventB64
          )
          termsB64 <- lapply(terms, jmvcore::toB64)
          formula <- buildFormula(survLHS, termsB64)
          model <- survival::coxph(formula, data = data, model = TRUE)

          # Regression table ----------------------------------------------
          table <- buildMultiRegTable(model, self$options, b64Map)

          # Pipeline ------------------------------------------------------
          table <- pipeAddGlobalP(table, options = self$options)

          table <- pipeAddQ(table, hasPvalue = TRUE, options = self$options)

          table <- pipeAddVif(table, options = self$options)

          table <- pipeAddNReg(table, options = self$options)

          table <- pipeAddNEvent(table, options = self$options)

          table <- pipeAddSignificanceStars(
            table,
            options = self$options,
            ratioName = "hazard"
          )

          table <- pipeCiMergeReg(table, options = self$options)

          table <- pipeAddGlance(table, options = self$options)

          # Text formatting -----------------------------------------------
          table <- applyTextFormatting(
            table,
            hasPvalue = TRUE,
            options = self$options
          )

          # Render and export ---------------------------------------------
          renderHtml(table, self$results$tbl)

          exportDocx(table, self$options, "Multivariable Cox Regression.docx")
        })
      )
    }
  )
)
