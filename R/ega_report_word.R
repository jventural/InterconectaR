#' Save an EGA Report as a Word Document
#'
#' @description
#' Writes the text returned by \code{\link{ega_report}} to a Word file with the
#' layout of the ExGraf report: a title, the date, the data analysis, the
#' results by subsection (preliminary item analysis, dimensionality, network
#' loadings, stability, invariance and additional analyses) with their
#' figures and table, and the reference list. The format follows APA 7: Times New Roman
#' 12, double spacing, first-line indent in the body, hanging indent and
#' italics in the references.
#'
#' @param report The output of \code{\link{ega_report}}.
#' @param file Path of the \code{.docx} file to write. Default
#'   \code{"informe_EGA.docx"} in the working directory.
#' @param title Title at the top of the document. By default "INFORME DE
#'   AN\enc{Á}{A}LISIS EGA" in Spanish or "EGA ANALYSIS REPORT" in English,
#'   following the language of the report.
#' @param figures Logical. If \code{TRUE} (default), the figures and the
#'   table of network loadings are drawn from the EGAnet objects and inserted
#'   in APA format at the end of the subsection that mentions them: the
#'   response distribution (when \code{data} was given to
#'   \code{ega_report()}), the network, the loadings table, the item
#'   stability (with \code{boot}) and the hierarchical structure (with
#'   \code{hier}).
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
                            figures = TRUE, note = TRUE, overwrite = FALSE) {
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
  secs <- report$results_sections
  figs <- report$facts$figures_and_tables
  if (length(secs) && !is.null(names(secs))) {
    heads <- ega_report_section_titles(report$language)
    tmp <- tempfile("ega_word_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    for (k in names(secs)) {
      add(word_par(list(word_run(heads[[k]], bold = TRUE)), outline = 1, keep_next = TRUE, before = 360))
      for (p in word_paragraphs(secs[[k]])) add(word_par(word_inline(p), first_line = TRUE))
      if (isTRUE(figures) && !is.null(figs)) {
        for (f in which(figs$section == k)) {
          doc <- word_add_figure_or_table(doc, report, figs[f, ], tmp, en)
        }
      }
    }
  } else {
    for (p in word_paragraphs(report$results)) add(word_par(word_inline(p), first_line = TRUE))
  }

  if (length(report$references)) {
    add(word_heading(lab$refs, page_break = TRUE))
    for (r in report$references) add(word_par(word_reference_runs(r), hanging = TRUE))
  }

  if (isTRUE(note)) {
    add(word_par(list(word_run(lab$note, italic = TRUE, size = 20),
                      word_run(lab$note_text, size = 20)), spacing = 240, before = 240))
  }

  print(doc, target = file)
  path <- normalizePath(file, winslash = "/")
  message(if (en) "Report saved in " else "Informe guardado en ", path)
  invisible(path)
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

# ---- figures and table -------------------------------------------------------

word_caption <- function(label, title) {
  c(word_par(list(word_run(label, bold = TRUE)), spacing = 480, before = 240, keep_next = TRUE),
    word_par(list(word_run(title, italic = TRUE)), spacing = 480, keep_next = TRUE))
}

word_add_figure_or_table <- function(doc, report, fig, tmp, en) {
  key <- fig$key
  for (x in word_caption(fig$label, fig$title)) doc <- officer::body_add_xml(doc, str = x)
  if (key == "loadings") {
    tab <- word_loadings_table(report$inputs$ega, en)
    if (is.null(tab)) return(doc)
    doc <- officer::body_add_xml(doc, str = tab)
    note <- if (en) {
      " Standardized network loadings. In bold, the loading of each item on its own dimension. Thresholds: .15 small, .25 moderate and .35 large."
    } else {
      " Cargas de red estandarizadas. En negrita, la carga de cada \u00edtem en su propia dimensi\u00f3n. Umbrales: .15 peque\u00f1a, .25 moderada y .35 grande."
    }
    return(officer::body_add_xml(doc, str = word_par(list(
      word_run(if (en) "Note." else "Nota.", italic = TRUE, size = 20), word_run(note, size = 20)),
      spacing = 240)))
  }
  p <- tryCatch(word_plot(key, report, en), error = function(e) NULL)
  if (is.null(p)) return(doc)
  png <- file.path(tmp, paste0(key, ".png"))
  h <- if (key == "distribution") max(3, 0.22 * length(report$facts$item_distribution$items$item) + 1) else 5
  ggplot2::ggsave(png, p, width = 6.5, height = min(h, 8.5), dpi = 300, bg = "white")
  officer::body_add_img(doc, src = png, width = 6.3, height = 6.3 * min(h, 8.5) / 6.5, style = "centered")
}

word_plot <- function(key, report, en) {
  inp <- report$inputs
  if (key == "network") {
    set.seed(1)
    return(suppressMessages(plot(inp$ega)))
  }
  if (key == "stability") {
    p <- suppressMessages(EGAnet::itemStability(inp$boot, IS.plot = TRUE)$plot)
    return(p + ggplot2::labs(
      # EGAnet draws this plot with coord_flip(): x holds the items
      x = if (en) "Item" else "\u00cdtem",
      y = if (en) "Proportion of replicates" else "Proporci\u00f3n de r\u00e9plicas",
      colour = if (en) "Dimension" else "Dimensi\u00f3n"))
  }
  if (key == "hierarchical") {
    set.seed(1)
    return(suppressMessages(suppressWarnings(plot(inp$hier))))
  }
  if (key == "distribution") {
    fd <- report$facts$item_distribution
    d <- as.data.frame(inp$data)[, fd$items$item, drop = FALSE]
    d[] <- lapply(d, function(v) suppressWarnings(as.numeric(as.character(v))))
    cats <- sort(unique(stats::na.omit(unlist(d))))
    long <- do.call(rbind, lapply(names(d), function(it) {
      v <- d[[it]]
      data.frame(item = it, category = factor(cats, levels = rev(cats)),
                 pct = vapply(cats, function(cc) 100 * mean(v == cc, na.rm = TRUE), numeric(1)))
    }))
    long$item <- factor(long$item, levels = rev(names(d)))
    n <- length(cats)
    pal <- if (n <= 11) RColorBrewer::brewer.pal(max(3, n), "BrBG")[seq_len(n)] else grDevices::hcl.colors(n, "BrBG")
    return(
      ggplot2::ggplot(long, ggplot2::aes(x = .data$pct, y = .data$item, fill = .data$category)) +
        ggplot2::geom_col(width = 0.75, colour = "white", linewidth = 0.2) +
        ggplot2::scale_fill_manual(values = rev(pal), breaks = cats,
                                   name = if (en) "Response" else "Respuesta",
                                   guide = ggplot2::guide_legend(nrow = 1)) +
        ggplot2::scale_x_continuous(expand = c(0, 0), labels = function(x) paste0(x, "%")) +
        ggplot2::labs(x = if (en) "Percentage of respondents" else "Porcentaje de participantes", y = NULL) +
        ggplot2::theme_minimal(base_size = 10, base_family = "serif") +
        ggplot2::theme(legend.position = "top", panel.grid.major.y = ggplot2::element_blank(),
                       panel.grid.minor = ggplot2::element_blank(),
                       plot.margin = ggplot2::margin(5, 15, 5, 5))
    )
  }
  NULL
}

word_num <- function(x) {
  x <- round(x, 2)
  x[x == 0] <- 0
  s <- formatC(x, format = "f", digits = 2)
  s <- sub("^(-?)0\\.", "\\1.", s)
  sub("^-", "\u2212", s)
}

# APA table: rule above and below the header and at the bottom, no vertical rules.
word_loadings_table <- function(ega, en) {
  nl <- tryCatch(suppressMessages(EGAnet::net.loads(ega)$std), error = function(e) NULL)
  if (is.null(nl)) return(NULL)
  dims <- ega$dim.variables
  items <- as.character(dims$items)
  own <- as.character(dims$dimension)
  ord <- order(match(own, colnames(nl)), -vapply(seq_along(items), function(i) {
    if (own[i] %in% colnames(nl)) abs(nl[items[i], own[i]]) else 0
  }, numeric(1)))
  items <- items[ord]; own <- own[ord]

  cell <- function(text, bold = FALSE, align = "center", top = FALSE, bottom = FALSE) {
    b <- paste0(if (top) "<w:top w:val=\"single\" w:sz=\"8\" w:space=\"0\" w:color=\"000000\"/>" else "",
                if (bottom) "<w:bottom w:val=\"single\" w:sz=\"8\" w:space=\"0\" w:color=\"000000\"/>" else "")
    paste0("<w:tc><w:tcPr>", if (nzchar(b)) paste0("<w:tcBorders>", b, "</w:tcBorders>") else "",
           "</w:tcPr><w:p><w:pPr><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"240\" w:lineRule=\"auto\"/>",
           "<w:jc w:val=\"", align, "\"/></w:pPr>", word_run(text, bold = bold, size = 20), "</w:p></w:tc>")
  }
  head <- c(if (en) "Item" else "\u00cdtem", paste0(if (en) "Dim. " else "Dim. ", colnames(nl)))
  rows <- paste0("<w:tr><w:trPr><w:tblHeader/></w:trPr>",
                 paste(mapply(cell, head, align = c("left", rep("center", ncol(nl))),
                              MoreArgs = list(top = TRUE, bottom = TRUE)), collapse = ""), "</w:tr>")
  for (i in seq_along(items)) {
    last <- i == length(items)
    vals <- vapply(colnames(nl), function(cn) word_num(nl[items[i], cn]), character(1))
    cells <- c(cell(items[i], align = "left", bottom = last),
               mapply(function(v, cn) cell(v, bold = identical(cn, own[i]), bottom = last),
                      vals, colnames(nl)))
    rows <- c(rows, paste0("<w:tr><w:trPr><w:cantSplit/></w:trPr>", paste(cells, collapse = ""), "</w:tr>"))
  }
  paste0(
    "<w:tbl xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:tblPr><w:tblW w:w=\"0\" w:type=\"auto\"/><w:jc w:val=\"center\"/>",
    "<w:tblCellMar><w:left w:w=\"100\" w:type=\"dxa\"/><w:right w:w=\"100\" w:type=\"dxa\"/></w:tblCellMar>",
    "</w:tblPr>", paste(rows, collapse = ""), "</w:tbl>"
  )
}
