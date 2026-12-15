# Helpers of ega_report(): the results subsections, the extra facts (item
# distribution, UVA, hierEGA, riEGA) and the list of figures and tables.

ega_report_section_keys <- function() {
  c("items", "dimensionality", "loadings", "stability", "invariance", "additional")
}

ega_report_section_titles <- function(language) {
  if (identical(language, "en")) {
    list(items = "Preliminary item analysis", dimensionality = "Dimensionality",
         loadings = "Network loadings", stability = "Stability and structural consistency",
         invariance = "Measurement invariance", additional = "Additional analyses")
  } else {
    list(items = "An\u00e1lisis preliminar de los \u00edtems", dimensionality = "Dimensionalidad",
         loadings = "Cargas de red", stability = "Estabilidad y consistencia estructural",
         invariance = "Invarianza de medici\u00f3n", additional = "An\u00e1lisis adicionales")
  }
}

ega_report_schema <- function() {
  keys <- ega_report_section_keys()
  props <- stats::setNames(rep(list(list(type = "string")), length(keys)), keys)
  list(
    type = "object",
    properties = list(
      analysis = list(type = "string"),
      results = list(type = "object", properties = props,
                     required = as.list(keys), additionalProperties = FALSE)
    ),
    required = list("analysis", "results"),
    additionalProperties = FALSE
  )
}

# Response distribution, UVA, hierEGA and riEGA, added to the facts.
ega_report_facts_extra <- function(facts, ega, data, uva, hier, wording) {
  items <- as.character(ega$dim.variables$items)

  if (!is.null(data)) {
    cols <- intersect(items, colnames(data))
    d <- as.data.frame(data)[, cols, drop = FALSE]
    d[] <- lapply(d, function(v) suppressWarnings(as.numeric(as.character(v))))
    lo <- min(unlist(d), na.rm = TRUE)
    hi <- max(unlist(d), na.rm = TRUE)
    pct <- function(v, x) round(100 * mean(v == x, na.rm = TRUE), 1)
    tab <- data.frame(
      item = cols,
      pct_lowest = vapply(d, pct, numeric(1), x = lo),
      pct_highest = vapply(d, pct, numeric(1), x = hi),
      categories_used = vapply(d, function(v) length(unique(stats::na.omit(v))), integer(1)),
      pct_missing = vapply(d, function(v) round(100 * mean(is.na(v)), 1), numeric(1)),
      stringsAsFactors = FALSE, row.names = NULL
    )
    facts$item_distribution <- list(
      n = nrow(d),
      scale_lowest = lo, scale_highest = hi,
      items = tab,
      floor_above_15 = tab$item[tab$pct_lowest > 15],
      ceiling_above_15 = tab$item[tab$pct_highest > 15],
      notes = c(
        "pct_lowest and pct_highest: percentage of respondents who chose the lowest or the highest option of the scale.",
        "Floor or ceiling effect when more than 15% chose the lowest or the highest option.",
        "The items are ordinal: report percentages, never means or standard deviations."
      )
    )
  }

  if (!is.null(uva)) {
    pw <- uva$wto$pairwise
    cut <- uva$wto$cut_off
    if (is.null(cut)) cut <- 0.25
    red <- if (is.data.frame(pw)) pw[pw$wto >= cut, , drop = FALSE] else NULL
    removed <- as.character(uva$keep_remove$remove)
    facts$uva <- list(
      cutoff = cut,
      redundant_pairs = if (!is.null(red) && nrow(red)) {
        data.frame(item_1 = red$node_i, item_2 = red$node_j, wto = round(red$wto, 2),
                   stringsAsFactors = FALSE, row.names = NULL)
      } else NULL,
      suggested_to_remove = removed,
      kept_in_the_analysis = intersect(removed, items),
      removed_from_the_analysis = setdiff(removed, items),
      notes = c(
        "Weighted topological overlap (wTO); pairs at or above the cutoff are redundant.",
        "kept_in_the_analysis: items UVA suggested removing that are still in the EGA; report that they were kept."
      )
    )
  }

  if (!is.null(hier)) {
    dv <- hier$dim.variables
    hl <- split(as.character(dv$lower), factor(dv$higher))
    facts$hierEGA <- list(
      lower_order_dimensions = na_if_null(hier$lower_order$n.dim),
      higher_order_dimensions = na_if_null(hier$higher_order$n.dim),
      items_per_lower_dimension = split(as.character(dv$items), factor(dv$lower)),
      lower_dimensions_in_each_higher = lapply(hl, function(v) sort(unique(v))),
      TEFI = round(na_if_null(unlist(hier$TEFI)[1]), 2)
    )
  }

  if (!is.null(wording)) {
    conv <- tryCatch(lavaan::lavInspect(wording$RI$fit, "converged"), error = function(e) NA)
    ril <- as.numeric(wording$RI$loadings)
    wv <- wording$EGA$dim.variables
    facts$riEGA <- list(
      random_intercept_converged = conv,
      random_intercept_loadings_range = round(range(ril, na.rm = TRUE), 2),
      dimensions_after_random_intercept = na_if_null(wording$EGA$n.dim),
      items_per_dimension = split(as.character(wv$items), factor(wv$dimension)),
      TEFI = round(na_if_null(unlist(wording$TEFI)[1]), 2),
      notes = "The random intercept captures acquiescence; the results are valid only if the reversed items were not recoded."
    )
  }
  facts
}

# Figures and tables that ega_report_word() will insert, with their numbers.
ega_report_figures <- function(facts, ega, boot, data, hier, language) {
  es <- !identical(language, "en")
  rows <- list(
    if (!is.null(data)) c("distribution", "figure", "items",
      if (es) "Distribuci\u00f3n de las respuestas por \u00edtem" else "Response distribution by item"),
    c("network", "figure", "dimensionality",
      if (es) "Red de los \u00edtems y dimensiones estimadas con EGA" else "Item network and dimensions estimated with EGA"),
    c("loadings", "table", "loadings",
      if (es) "Cargas de red estandarizadas" else "Standardized network loadings"),
    if (!is.null(boot)) c("stability", "figure", "stability",
      if (es) "Estabilidad de los \u00edtems en las r\u00e9plicas de bootEGA" else "Item stability across the bootEGA replicates"),
    if (!is.null(hier)) c("hierarchical", "figure", "additional",
      if (es) "Estructura jer\u00e1rquica estimada con hierEGA" else "Hierarchical structure estimated with hierEGA")
  )
  rows <- do.call(rbind, Filter(Negate(is.null), rows))
  out <- data.frame(key = rows[, 1], kind = rows[, 2], section = rows[, 3], title = rows[, 4],
                    stringsAsFactors = FALSE)
  word <- ifelse(out$kind == "figure", if (es) "Figura" else "Figure", if (es) "Tabla" else "Table")
  num <- stats::ave(seq_len(nrow(out)), out$kind, FUN = seq_along)
  out$label <- paste(word, num)
  out[, c("label", "key", "section", "title")]
}
