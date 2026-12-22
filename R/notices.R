#' Evaluate an Analysis Block with Notice Handling
#'
#' Called from `.run()` to evaluate `expr` while collecting warnings and
#' messages, then insert them into `self$results` as jamovi notices.
#'
#' Errors are not caught and propagate normally to jamovi without inserting
#' notices. Avoid `return()` inside `expr`, which exits `.run()` immediately
#' and skips notice display.
#'
#' Register `on.exit()` cleanup above `withNotices()` so its attachment to
#' `.run()` is explicit rather than appearing scoped to `withNotices()`.
#' Early-return guards and silent setup that does not emit notices (such as
#' `applyTheme()` and `buildB64Map()`) can also stay above `withNotices()`.
#'
#' @param self The jamovi `self` object.
#' @param expr The `.run()` body expression to evaluate.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
withNotices <- function(self, expr) {
  # 1. Evaluate expr and collect warnings and messages
  collected <- collectNotices(expr)

  # 2. Insert collected notices into self$results
  insertNotices(self$results, collected$notices)

  invisible(NULL)
}


#' Evaluate an Expression While Collecting Warnings and Messages
#'
#' Warnings are collected as `WARNING` notices and messages as `INFO` notices
#' (`cards` re-emits statistical test warnings as messages via `cli_inform()`).
#' Collected conditions are muffled so they do not propagate to enclosing
#' handlers. Known noise patterns (Rtools builder path warnings,
#' `packageStartupMessage`, and blank/whitespace-only strings) are filtered out,
#' and duplicates are removed.
#'
#' Avoid `return()` inside `expr`, which exits the caller immediately and skips
#' returning the collected notices.
#'
#' @param expr The expression to evaluate.
#' @return A list with `value` (the evaluated result of `expr`) and `notices`
#'   (a list with `warnings` and `messages` character vectors, or `NULL` when
#'   no warnings or messages were collected).
#' @noRd
collectNotices <- function(expr) {
  warnings <- character()
  messages <- character()

  # 1. Intercept and muffle warnings and messages while letting errors propagate
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      msg <- gsub(
        "were returned during :",
        "occurred:",
        conditionMessage(w),
        fixed = TRUE
      )
      msg <- trimws(msg)
      if (nzchar(msg) && !grepl("C:/Rtools/home/builder", msg, fixed = TRUE)) {
        warnings <<- c(warnings, msg)
      }
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      # Package startup output is dependency-loading noise,
      # not analysis feedback.
      if (!inherits(m, "packageStartupMessage")) {
        msg <- gsub(
          "were returned during :",
          "occurred:",
          conditionMessage(m),
          fixed = TRUE
        )
        msg <- trimws(msg)
        if (nzchar(msg)) {
          messages <<- c(messages, msg)
        }
      }
      invokeRestart("muffleMessage")
    }
  )

  # 2. Remove duplicate warnings and messages
  warnings <- unique(warnings)
  messages <- unique(messages)

  notices <- if (length(warnings) > 0 || length(messages) > 0) {
    list(warnings = warnings, messages = messages)
  }

  list(value = value, notices = notices)
}


#' Insert Warning and Info Notice Elements into a Jamovi Result Container
#'
#' Inserts `WARNING` and `INFO` notices at the top of `container`, placing
#' warnings above info notices. Deduplicates `notices$warnings` and
#' `notices$messages` on its own so insertion never emits duplicate notices,
#' independent of `collectNotices()`.
#'
#' @param container A jamovi `Group` (typically `self$results`).
#' @param notices A list with `warnings` and `messages` character vectors, or
#'   `NULL`.
#' @return `NULL` invisibly. Called for side effects.
#' @noRd
insertNotices <- function(container, notices) {
  # 1. Remove duplicate warnings and messages
  warnings <- unique(notices$warnings)
  messages <- unique(notices$messages)

  if (length(warnings) == 0 && length(messages) == 0) {
    return(invisible(NULL))
  }

  # 2. Insert INFO first, then WARNING at index 1 so WARNING sits above INFO.
  #    Every jmvcore Group exposes self$options via container$options.
  #    Always call setContent() rather than Notice$new(content = ...) so
  #    jmvcore marks the notice as non-stale (private$.stale <- FALSE).
  if (length(messages) > 0) {
    infoNotice <- jmvcore::Notice$new(
      options = container$options,
      name = "noticeInfo",
      type = jmvcore::NoticeType$INFO
    )
    infoNotice$setContent(paste(messages, collapse = "\n\n"))
    container$insert(1, infoNotice)
  }

  if (length(warnings) > 0) {
    warningNotice <- jmvcore::Notice$new(
      options = container$options,
      name = "noticeWarning",
      type = jmvcore::NoticeType$WARNING
    )
    warningNotice$setContent(paste(warnings, collapse = "\n\n"))
    container$insert(1, warningNotice)
  }

  invisible(NULL)
}
