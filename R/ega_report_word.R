#' Save an EGA Report as a Word Document
#'
#' @description
#' Writes the text returned by \code{\link{ega_report}} to a Word file with the
#' layout of the ExGraf report: a title, the date, the data analysis, the
#' results and the reference list. The format follows APA 7: Times New Roman
#' 12, double spacing, first-line indent in the body, hanging indent and
#' italics in the references.
#'
#' @param report The output of \code{\link{ega_report}}.
#' @param file Path of the \code{.docx} file to write. Default
#'   \code{"informe_EGA.docx"} in the working directory.
#' @param title Title at the top of the document. By default "INFORME DE
#'   AN\enc{Á}{A}LISIS EGA" in Spanish or "EGA ANALYSIS REPORT" in English,
#'   following the language of the report.
#' @param note Logical. If \code{TRUE} (default), a closing note says which
#'   model drafted the text and that it must be checked before it is used.
#' @param overwrite Logical. If \code{FALSE} (default), an existing file is
#'   not replaced.
#'
#' @details
#' Paragraphs are separated where the text has a blank line. Text written
#' between asterisks (\code{*p*}) is set in italics and between double
#' asterisks in bold. Needs the \code{officer} package.
#'
#' @return The path of the file, invisibly.
#' @seealso \code{\link{ega_report}}
#' @export
#' @examples
#' \dontrun{
#' # Needs an Anthropic API key in ANTHROPIC_API_KEY and an internet connection.
#' data(wmt2, package = "EGAnet")
#' ega <- EGAnet::EGA(wmt2[, 7:24], plot.EGA = FALSE)
#' rep <- ega_report(ega)
#' ega_report_word(rep, "informe_EGA.docx")
#' }
ega_report_word <- function(report, file = "informe_EGA.docx", title = NULL,
                            note = TRUE, overwrite = FALSE) {
  if (!inherits(report, "ega_report")) {
    stop("'report' must be the output of ega_report().", call. = FALSE)
  }
  if (!requireNamespace("officer", quietly = TRUE)) {
    stop("The 'officer' package is needed: install.packages(\"officer\").", call. = FALSE)
  }
  if (!is.character(file) || length(file) != 1L || !grepl("\\.docx$", file, ignore.case = TRUE)) {
    stop("'file' must be one path ending in .docx.", call. = FALSE)
  }
  if (file.exists(file) && !isTRUE(overwrite)) {
    stop("The file already exists: ", file, ". Use overwrite = TRUE to replace it.", call. = FALSE)
  }

  en <- identical(report$language, "en")
  lab <- if (en) {
    list(title = "EGA ANALYSIS REPORT", analysis = "1. Data analysis", results = "2. Results",
         refs = "References", note = "Note.",
         note_text = paste0(" Draft written by ", word_model_name(report$model),
                            " from the EGAnet results. Check it against report$facts before using it."))
  } else {
    list(title = "INFORME DE AN\u00c1LISIS EGA", analysis = "1. An\u00e1lisis de datos",
         results = "2. Resultados", refs = "Referencias", note = "Nota.",
         note_text = paste0(" Borrador redactado por ", word_model_name(report$model),
                            " a partir de los resultados de EGAnet. Rev\u00edselo contra report$facts antes de usarlo."))
  }
  if (!is.null(title)) lab$title <- as.character(title)[1]

  doc <- officer::read_docx()
  add <- function(xml) doc <<- officer::body_add_xml(doc, str = xml)

  add(word_par(list(word_run(lab$title, bold = TRUE)), align = "center", spacing = 240))
  add(word_par(list(word_run(word_date(Sys.Date(), en))), align = "center", spacing = 240))

  add(word_heading(lab$analysis))
  for (p in word_paragraphs(report$analysis)) add(word_par(word_inline(p), first_line = TRUE))

  add(word_heading(lab$results))
  for (p in word_paragraphs(report$results)) add(word_par(word_inline(p), first_line = TRUE))

  if (length(report$references)) {
    add(word_heading(lab$refs, page_break = TRUE))
    for (r in report$references) add(word_par(word_reference_runs(r), hanging = TRUE))
  }

  if (isTRUE(note)) {
    add(word_par(list(word_run(lab$note, italic = TRUE, size = 20),
                      word_run(lab$note_text, size = 20)), spacing = 240, before = 240))
  }

  print(doc, target = file)
  invisible(normalizePath(file, winslash = "/"))
}

# ---- helpers for ega_report_word() -------------------------------------------

word_model_name <- function(model) {
  m <- tolower(as.character(model)[1])
  if (is.na(m)) return("Claude")
  if (grepl("haiku", m)) return("Claude Haiku 5.5")
  if (grepl("opus", m)) return("Claude Opus 5.5")
  "Claude"
}

word_date <- function(d, en) {
  if (en) return(format(d, "%B %d, %Y"))
  meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
             "agosto", "septiembre", "octubre", "noviembre", "diciembre")
  paste0(as.integer(format(d, "%d")), " de ", meses[as.integer(format(d, "%m"))],
         " de ", format(d, "%Y"))
}

word_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

word_run <- function(text, italic = FALSE, bold = FALSE, size = 24) {
  paste0(
    "<w:r><w:rPr>",
    "<w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\" w:cs=\"Times New Roman\" w:eastAsia=\"Times New Roman\"/>",
    if (bold) "<w:b/>" else "", if (italic) "<w:i/>" else "",
    "<w:color w:val=\"000000\"/><w:sz w:val=\"", size, "\"/><w:szCs w:val=\"", size, "\"/>",
    "</w:rPr><w:t xml:space=\"preserve\">", word_escape(text), "</w:t></w:r>"
  )
}

word_par <- function(runs, align = "left", first_line = FALSE, hanging = FALSE,
                     spacing = 480, before = 0, outline = NULL, keep_next = FALSE,
                     page_break = FALSE) {
  ind <- if (first_line) {
    "<w:ind w:left=\"0\" w:firstLine=\"720\"/>"
  } else if (hanging) {
    "<w:ind w:left=\"720\" w:hanging=\"720\"/>"
  } else {
    "<w:ind w:left=\"0\" w:firstLine=\"0\"/>"
  }
  paste0(
    "<w:p xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:pPr>",
    if (keep_next) "<w:keepNext/>" else "",
    if (page_break) "<w:pageBreakBefore/>" else "",
    "<w:spacing w:before=\"", before, "\" w:after=\"0\" w:line=\"", spacing, "\" w:lineRule=\"auto\"/>",
    ind, "<w:jc w:val=\"", align, "\"/>",
    if (!is.null(outline)) paste0("<w:outlineLvl w:val=\"", outline, "\"/>") else "",
    "</w:pPr>",
    paste(unlist(runs), collapse = ""), "</w:p>"
  )
}

# APA level-1 heading: bold, centered. No Word style (the template's "heading 1"
# adds its own numbering and a rule); the outline level puts it in Word's
# navigation pane.
word_heading <- function(text, page_break = FALSE) {
  word_par(list(word_run(text, bold = TRUE)), align = "center", outline = 0,
           keep_next = TRUE, page_break = page_break, before = 240)
}

word_paragraphs <- function(text) {
  text <- paste(text, collapse = "\n\n")
  pars <- unlist(strsplit(text, "\n[ \t]*\n"))
  pars <- gsub("^#+\\s*", "", pars)
  pars <- trimws(gsub("\\s*\n\\s*", " ", pars))
  pars[nzchar(pars)]
}

# *italics* and **bold**, as plain runs.
word_inline <- function(p) {
  m <- gregexpr("\\*\\*[^*]+\\*\\*|\\*[^*\\s][^*]*\\*", p, perl = TRUE)[[1]]
  if (m[1] == -1) return(list(word_run(p)))
  runs <- list()
  pos <- 1
  for (k in seq_along(m)) {
    s <- m[k]; len <- attr(m, "match.length")[k]
    if (s > pos) runs[[length(runs) + 1]] <- word_run(substr(p, pos, s - 1))
    piece <- substr(p, s, s + len - 1)
    if (startsWith(piece, "**")) {
      runs[[length(runs) + 1]] <- word_run(substr(piece, 3, nchar(piece) - 2), bold = TRUE)
    } else {
      runs[[length(runs) + 1]] <- word_run(substr(piece, 2, nchar(piece) - 1), italic = TRUE)
    }
    pos <- s + len
  }
  if (pos <= nchar(p)) runs[[length(runs) + 1]] <- word_run(substr(p, pos, nchar(p)))
  runs
}

# APA 7 italics: the title of software ("... (Version") or the journal name and
# volume of an article ("Journal, 12(3), ..."). If neither shape is found the
# entry is written in roman type.
word_reference_runs <- function(r) {
  sw <- regmatches(r, regexec("^(.*?\\(\\d{4}[a-z]?\\)\\. )(.+?)( \\(Version .*)$", r, perl = TRUE))[[1]]
  if (length(sw) == 4) {
    return(list(word_run(sw[2]), word_run(sw[3], italic = TRUE), word_run(sw[4])))
  }
  ar <- regmatches(r, regexec("^(.*?\\(\\d{4}[a-z]?\\)\\. .+?[.?!] )([^.]+?, \\d+)(.*)$", r, perl = TRUE))[[1]]
  if (length(ar) == 4) {
    return(list(word_run(ar[2]), word_run(ar[3], italic = TRUE), word_run(ar[4])))
  }
  list(word_run(r))
}
