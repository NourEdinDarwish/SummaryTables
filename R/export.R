#' Fix blank spanning header cells in flextable
#'
#' gtsummary pads unspanned header columns with " ". This function vertically
#' merges those blank cells with the label row below, eliminating the floating
#' border artifact in Word export.
#'
#' Assumes " " is gtsummary padding (not user content), and that blanks extend
#' continuously down to the label row.
#'
#' @param x A `flextable` object, typically produced by
#'   [gtsummary::as_flex_table()].
#' @return The same `flextable` object with blank header cells vertically
#'   merged.
#' @noRd
fixSpanningHeader <- function(x) {
  nrows <- nrow(x$header$dataset)
  if (nrows <= 1) {
    return(x)
  }

  ncols <- ncol(x$header$dataset)
  handled <- logical(ncols)
  mergeOps <- list()

  for (i in seq_len(nrows - 1)) {
    for (j in seq_len(ncols)) {
      if (x$header$dataset[i, j] == " ") {
        x$header$spans$rows[i, j] <- 1
        if (!handled[j]) {
          mergeOps <- c(mergeOps, list(list(rows = seq(i, nrows), col = j)))
          handled[j] <- TRUE
        }
      }
    }
  }

  for (op in mergeOps) {
    anchorR <- op$rows[1]
    baseR <- op$rows[length(op$rows)]
    col <- op$col
    x$header$dataset[anchorR, col] <- x$header$dataset[baseR, col]
    x$header$content$data[anchorR, col] <- x$header$content$data[baseR, col]
    x <- flextable::merge_at(x, i = op$rows, j = col, part = "header")
  }

  x
}

#' Save a flextable to .docx without writing to tempdir()
#'
#' Single-table replacement for `flextable::save_as_docx()` that stages files
#' inside `dirname(path)` (jamovi's writable session temp) rather than
#' `tempdir()`, which is read-only on jamovi Cloud. Verified against
#' flextable 0.10.3 and officer 0.7.7; re-check `flextable::save_as_docx()`,
#' `flextable:::to_wml.flextable()`, and `officer:::print.rdocx()` when
#' upgrading either package.
#'
#' Kept from `flextable::save_as_docx()` / `officer`:
#' - Unzips `officer`'s `template/template.docx` into a staging directory.
#' - Sets `properties$align <- "center"` and calls `officer::to_wml()` (which
#'   runs `post_process_all`, `post_process_docx`, `fix_border_issues`, and
#'   `gen_raw_wml`).
#' - Resolves `w:pstlname="Normal"` to `w:val="Normal"` and inserts `<w:tbl>`
#'   before `<w:body>/<w:sectPr>`.
#' - Updates `docProps/core.xml` to clear inherited `lastModifiedBy`, reset
#'   `revision` to `"1"`, and set `created` and `modified` to UTC export time.
#' - Zips with `zip::zipr(..., include_directories = FALSE)`.
#'
#' Intentionally skipped (re-check if SummaryTables adds these features):
#' - Leading empty paragraph, table captions, and custom section properties
#'   (`template.docx` already ends with a continuous `w:sectPr`).
#' - Post-processing for images, SVGs, hyperlinks, list markers, Word comments,
#'   and Word-native footnotes (`gtsummary::as_flex_table()` emits text-only
#'   `<w:tbl>` XML).
#' - Windows open-file checks (`is_doc_open()`).
#'
#' @param flexTableObject A `flextable` object
#' @param path Output file path for the Word document
#' @noRd
saveDocx <- function(flexTableObject, path) {
  workDir <- tempfile(tmpdir = dirname(path))
  dir.create(workDir)
  on.exit(unlink(workDir, recursive = TRUE), add = TRUE)

  template <- system.file(package = "officer", "template/template.docx")
  zip::unzip(zipfile = template, exdir = workDir)

  flexTableObject$properties$align <- "center"
  wml <- officer::to_wml(flexTableObject)
  wml <- gsub('w:pstlname="Normal"', 'w:val="Normal"', wml, fixed = TRUE)

  docPath <- file.path(workDir, "word", "document.xml")
  docXml <- xml2::read_xml(docPath)
  sectNode <- xml2::xml_find_first(docXml, ".//w:body/w:sectPr")
  xml2::xml_add_sibling(sectNode, xml2::read_xml(wml), .where = "before")
  xml2::write_xml(docXml, docPath)

  corePath <- file.path(workDir, "docProps", "core.xml")
  coreXml <- xml2::read_xml(corePath)
  exportTime <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  coreFields <- c(
    ".//cp:lastModifiedBy" = "",
    ".//cp:revision" = "1",
    ".//dcterms:created" = exportTime,
    ".//dcterms:modified" = exportTime
  )
  for (xpath in names(coreFields)) {
    xml2::xml_set_text(
      xml2::xml_find_first(coreXml, xpath),
      coreFields[[xpath]]
    )
  }
  xml2::write_xml(coreXml, corePath)

  zip::zipr(
    zipfile = path,
    files = list.files(workDir),
    root = workDir,
    include_directories = FALSE
  )
}

#' Open a gtsummary table as a Word document
#'
#' Handles the Open in Word action by converting the table to a flextable and
#' saving it as a .docx file. jamovi handles opening the file on desktop or
#' downloading it in jamovi Cloud.
#'
#' @param table A gtsummary object to open
#' @param options The analysis options containing the `openDocx` action
#' @param filename The suggested Word filename, including the .docx extension
#' @noRd
exportDocx <- function(table, options, filename) {
  if (!options$openDocx) {
    return()
  }

  option <- options$option("openDocx")
  option$perform(function(action) {
    flexTableObject <- gtsummary::as_flex_table(table) |>
      fixSpanningHeader()
    saveDocx(flexTableObject, path = action$params$fullPath)

    list(filename = filename)
  })
}
