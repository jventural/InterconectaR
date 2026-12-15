#' Draft the Data Analysis and Results Sections of an EGA with Claude
#'
#' @description
#' Writes, from the objects that \code{EGAnet} returns, a first draft of the
#' two sections of a paper that describe an exploratory graph analysis: the
#' data analysis (software, estimation and criteria) and the results
#' (dimensions, network loadings, stability and, when given, invariance). It
#' does from R what the report button of the ExGraf application does, with
#' Claude (Anthropic) in place of OpenAI.
#'
#' The numbers are taken from the objects in R and sent to the model as fixed
#' facts; the model only writes the prose around them. It may cite only a
#' closed list of references checked against Crossref, and the reference list
#' that comes back is assembled in R from the citations found in the text, not
#' written by the model.
#'
#' @param ega The output of \code{EGAnet::EGA()}.
#' @param boot Optional. The output of \code{EGAnet::bootEGA()} on the same
#'   data. Adds the bootstrap dimensions, structural consistency and item
#'   stability. A bootEGA run on a hierarchical model is not supported; give
#'   the hierEGA() output in \code{hier} instead.
#' @param invariance Optional. The output of \code{EGAnet::invariance()}. Adds
#'   the permutation test of the network loadings between groups.
#' @param data Optional. The data frame of item responses given to
#'   \code{EGA()}. Adds the preliminary item analysis: percentage of
#'   respondents in the lowest and highest option of each item, with the 15\%
#'   floor and ceiling criterion (never means: the items are ordinal), and the
#'   figure of the response distribution in \code{\link{ega_report_word}}.
#' @param uva Optional. The output of \code{EGAnet::UVA()}. Adds the redundant
#'   pairs of items and whether the suggested items were kept.
#' @param hier Optional. The output of \code{EGAnet::hierEGA()}. Adds the
#'   lower-order and higher-order dimensions.
#' @param wording Optional. The output of \code{EGAnet::riEGA()}. Adds the
#'   random-intercept model of wording effects.
#' @param language Language of the text: \code{"es"} (Spanish, default) or
#'   \code{"en"} (English).
#' @param model \code{"haiku"} (Claude Haiku 5.5, default: fast and cheap) or
#'   \code{"opus"} (Claude Opus 5.5: more careful prose, higher cost).
#' @param api_key An Anthropic API key. By default it is read from the
#'   environment variable \code{ANTHROPIC_API_KEY}.
#'
#' @details
#' \strong{What is sent.} Only summaries: item names, the community of each
#' item, network loadings, stability proportions, invariance tests and the
#' estimation settings. The raw responses are never sent. The full set of
#' facts is returned in \code{facts}, so it can be checked against the text.
#'
#' \strong{The key.} Create an API key in the Claude Console and keep it out of
#' scripts: write \code{ANTHROPIC_API_KEY=sk-ant-...} in your
#' \code{.Renviron} file (for example with \code{usethis::edit_r_environ()})
#' and restart R, or run \code{Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-...")}
#' for the current session only.
#'
#' \strong{It is a draft.} Read it against \code{facts} before using it. The
#' model is told not to compute new statistics or to cite outside the list; a
#' warning is raised if the text cites, in parentheses, a source that is not
#' in the list.
#'
#' \strong{A worked script.} A commented script (in Spanish) that runs every
#' step of an EGA, from the response distribution to invariance, hierarchical
#' EGA and wording effects, and ends with this function, comes with the
#' package: open it with
#' \code{file.edit(system.file("ejemplos", "flujo_EGA_y_reporte.R", package = "InterconectaR"))}.
#'
#' @return A list of class \code{ega_report} with:
#' \describe{
#'   \item{analysis}{Character. The data analysis section.}
#'   \item{results}{Character. The results section, all subsections together.}
#'   \item{results_sections}{Named character vector. One text per results
#'     subsection that has facts: \code{items}, \code{dimensionality},
#'     \code{loadings}, \code{stability}, \code{invariance},
#'     \code{additional}.}
#'   \item{references}{Character vector. APA 7 entries of the sources cited in
#'     the text, in alphabetical order.}
#'   \item{facts}{List. Everything that was sent to the model.}
#'   \item{model}{Character. The model that wrote the text.}
#'   \item{usage}{List. Input and output tokens of the request.}
#'   \item{inputs}{List. The EGAnet objects and data, used by
#'     \code{\link{ega_report_word}} to draw the figures and the table.}
#' }
#' Printing the object shows the two sections and the references; to save
#' them in Word, use \code{\link{ega_report_word}}.
#' @export
#' @examples
#' \dontrun{
#' # Needs an Anthropic API key in ANTHROPIC_API_KEY and an internet connection.
#' data(wmt2, package = "EGAnet")
#' items <- wmt2[, 7:24]
#'
#' ega <- EGAnet::EGA(items, plot.EGA = FALSE)
#' boot <- EGAnet::bootEGA(items, iter = 500, seed = 1,
#'                         plot.itemStability = FALSE, verbose = FALSE)
#'
#' rep <- ega_report(ega, boot)            # Claude Haiku 5.5, in Spanish
#' rep
#'
#' rep_en <- ega_report(ega, boot, language = "en", model = "opus")
#' writeLines(c(rep_en$analysis, "", rep_en$results, "", rep_en$references),
#'            "ega_report.txt")
#' }
ega_report <- function(ega, boot = NULL, invariance = NULL, data = NULL,
                       uva = NULL, hier = NULL, wording = NULL,
                       language = c("es", "en"), model = c("haiku", "opus"),
                       api_key = Sys.getenv("ANTHROPIC_API_KEY")) {
  language <- match.arg(language)
  model <- match.arg(model)

  if (!inherits(ega, "EGA")) {
    stop("'ega' must be the output of EGAnet::EGA().", call. = FALSE)
  }
  if (!is.null(boot)) {
    if (!inherits(boot, "bootEGA")) {
      stop("'boot' must be the output of EGAnet::bootEGA().", call. = FALSE)
    }
    if (inherits(boot$EGA, "hierEGA") || !is.null(boot$lower_order)) {
      stop("Hierarchical results (EGAnet::hierEGA()) are not supported.", call. = FALSE)
    }
  }
  if (!is.null(invariance) && !inherits(invariance, "invariance")) {
    stop("'invariance' must be the output of EGAnet::invariance().", call. = FALSE)
  }
  if (!is.null(data)) {
    if (!is.data.frame(data) && !is.matrix(data)) {
      stop("'data' must be the data frame of item responses used in EGA().", call. = FALSE)
    }
    if (!length(intersect(colnames(data), as.character(ega$dim.variables$items)))) {
      stop("'data' has none of the items of 'ega'.", call. = FALSE)
    }
  }
  if (!is.null(uva) && !inherits(uva, "UVA")) {
    stop("'uva' must be the output of EGAnet::UVA().", call. = FALSE)
  }
  if (!is.null(hier) && (is.null(hier$lower_order) || is.null(hier$higher_order))) {
    stop("'hier' must be the output of EGAnet::hierEGA().", call. = FALSE)
  }
  if (!is.null(wording) && (is.null(wording$RI) || is.null(wording$EGA))) {
    stop("'wording' must be the output of EGAnet::riEGA().", call. = FALSE)
  }
  if (!is.character(api_key) || length(api_key) != 1L || !nzchar(api_key)) {
    stop("No Anthropic API key. Create one in the Claude Console and write ",
         "ANTHROPIC_API_KEY=sk-ant-... in your .Renviron (usethis::edit_r_environ()), ",
         "then restart R; or run Sys.setenv(ANTHROPIC_API_KEY = \"sk-ant-...\").",
         call. = FALSE)
  }

  facts <- ega_report_facts(ega, boot, invariance)
  facts <- ega_report_facts_extra(facts, ega, data, uva, hier, wording)
  facts$figures_and_tables <- ega_report_figures(facts, ega, boot, data, hier, language)
  refs <- ega_report_references(facts)
  prompt <- ega_report_prompt(facts, refs, language)
  model_id <- c(haiku = "claude-haiku-5-5", opus = "claude-opus-5-5")[[model]]

  answer <- claude_messages(prompt$system, prompt$user, model_id, api_key,
                            schema = ega_report_schema())
  sections <- tryCatch(
    jsonlite::fromJSON(answer$text, simplifyVector = TRUE),
    error = function(e) NULL
  )
  if (is.null(sections) || is.null(sections$analysis) || is.null(sections$results)) {
    stop("The answer of the model could not be read as the report sections.", call. = FALSE)
  }
  res <- unlist(sections$results[ega_report_section_keys()])
  res <- res[!is.na(res) & nzchar(trimws(res))]

  text <- paste(sections$analysis, paste(res, collapse = " "))
  cited <- vapply(refs$pattern, grepl, logical(1), x = text, perl = TRUE)
  check_unlisted_citations(text, refs$pattern)

  structure(
    list(
      analysis = sections$analysis,
      results = paste(res, collapse = "\n\n"),
      results_sections = res,
      references = sort(refs$apa[cited]),
      facts = facts,
      model = answer$model,
      usage = answer$usage,
      language = language,
      inputs = list(ega = ega, boot = boot, data = data, hier = hier)
    ),
    class = "ega_report"
  )
}

#' @export
print.ega_report <- function(x, ...) {
  labels <- if (identical(x$language, "en")) {
    c("Data analysis", "Results", "References")
  } else {
    c("An\u00e1lisis de datos", "Resultados", "Referencias")
  }
  cat(labels[1], "\n\n", x$analysis, "\n\n", labels[2], "\n\n", sep = "")
  secs <- x$results_sections
  if (length(secs) && !is.null(names(secs))) {
    heads <- ega_report_section_titles(x$language)
    for (k in names(secs)) cat(heads[[k]], "\n\n", secs[[k]], "\n\n", sep = "")
  } else {
    cat(x$results, "\n", sep = "")
  }
  if (length(x$references)) {
    cat("\n", labels[3], "\n\n", paste(x$references, collapse = "\n\n"), "\n", sep = "")
  }
  invisible(x)
}

# ---- facts read from the EGAnet objects -------------------------------------

na_if_null <- function(x) if (is.null(x)) NA else x

# Two community vectors describe the same partition when each community of one
# matches exactly one community of the other, whatever their numbers.
same_partition <- function(a, b) {
  if (length(a) != length(b) || anyNA(a) || anyNA(b)) return(FALSE)
  tab <- table(a, b) > 0
  all(rowSums(tab) == 1) && all(colSums(tab) == 1)
}

# Group labels and sizes of EGAnet::invariance(). In EGAnet 2.x, $groups holds
# the EGA of each group, not the labels.
invariance_groups <- function(invariance) {
  g <- invariance$groups
  if (is.list(g) && !is.null(g$unique_groups)) {
    sizes <- vapply(g$EGA, function(e) as.numeric(na_if_null(e$n)), numeric(1))
    return(list(labels = as.character(g$unique_groups), sizes = as.list(sizes)))
  }
  if (is.atomic(g)) {
    tb <- table(g)
    return(list(labels = names(tb), sizes = as.list(stats::setNames(as.numeric(tb), names(tb)))))
  }
  list(labels = NULL, sizes = NULL)
}

ega_report_facts <- function(ega, boot, invariance) {
  net_methods <- attr(ega$network, "methods")
  wc_methods <- attr(ega$wc, "methods")
  dims <- ega$dim.variables
  items <- as.character(dims$items)
  dimension <- as.character(dims$dimension)
  dimension[is.na(dimension)] <- "unassigned"

  membership <- split(items, factor(dimension, levels = unique(dimension)))

  nl <- tryCatch(suppressMessages(EGAnet::net.loads(ega)$std), error = function(e) NULL)
  loadings <- NULL
  if (!is.null(nl)) {
    own <- cross <- rep(NA_real_, length(items))
    for (i in seq_along(items)) {
      d <- dimension[i]
      if (d %in% colnames(nl) && items[i] %in% rownames(nl)) {
        own[i] <- nl[items[i], d]
        others <- nl[items[i], setdiff(colnames(nl), d)]
        if (length(others)) cross[i] <- others[which.max(abs(others))]
      }
    }
    loadings <- data.frame(
      item = items, dimension = dimension,
      loading = round(own, 2), largest_cross_loading = round(cross, 2),
      stringsAsFactors = FALSE
    )
  }

  facts <- list(
    software = list(
      R = paste(R.version$major, R.version$minor, sep = "."),
      EGAnet = as.character(utils::packageVersion("EGAnet"))
    ),
    sample = list(n = na_if_null(ega$n), items = length(items)),
    estimation = list(
      correlation = na_if_null(net_methods$corr),
      correlation_note = "'auto' means EGAnet chose the correlation by the level of each variable (polychoric for ordinal items with few categories, Pearson for continuous ones); do not state which one was used.",
      network_model = na_if_null(net_methods$model),
      model_selection = na_if_null(net_methods$model.selection),
      ebic_gamma = na_if_null(net_methods$gamma),
      community_algorithm = na_if_null(wc_methods$algorithm),
      objective_function = na_if_null(wc_methods$objective_function)
    ),
    ega = list(
      dimensions = ega$n.dim,
      TEFI = round(na_if_null(ega$TEFI), 2),
      items_per_dimension = membership,
      network_loadings = loadings,
      loading_note = "Standardized network loadings: loading on the item's own dimension and its largest loading on another dimension."
    )
  )

  if (!is.null(boot)) {
    st <- boot$summary.table
    freq <- boot$frequency
    ds <- suppressMessages(EGAnet::dimensionStability(boot, IS.plot = FALSE))
    same <- same_partition(ega$wc, boot$EGA$wc[names(ega$wc)])
    facts$bootEGA <- list(
      iterations = na_if_null(boot$iter),
      type = na_if_null(boot$type),
      median_dimensions = na_if_null(st$median.dim),
      quantiles_2.5_97.5 = c(na_if_null(st$Lower.Quantile), na_if_null(st$Upper.Quantile)),
      frequency_of_dimensions = as.list(stats::setNames(round(freq[[2]], 2), as.character(freq[[1]]))),
      structural_consistency = as.list(round(ds$dimension.stability$structural.consistency, 2)),
      average_item_stability = as.list(round(ds$dimension.stability$average.item.stability, 2)),
      item_stability = as.list(round(ds$item.stability$item.stability$empirical.dimensions, 2)),
      same_structure_as_ega = same,
      notes = c(
        "Structural consistency: proportion of replicates in which a dimension is recovered with exactly the same items.",
        "Item stability: proportion of replicates in which an item falls in its empirical dimension. There is no universal cutoff; .70 is a common reference, not a rule.",
        if (!same) "The empirical structure of bootEGA differs from 'ega'; the stability values refer to the bootEGA structure."
      )
    )
  }

  if (!is.null(invariance)) {
    res <- invariance$results
    if (is.data.frame(res)) res <- list(res)
    comparisons <- lapply(seq_along(res), function(k) {
      r <- res[[k]]
      raw <- r$p < .05
      list(
        comparison = if (!is.null(names(res))) names(res)[k] else as.character(k),
        items_tested = nrow(r),
        uncorrected_p_below_.05 = data.frame(
          item = rownames(r)[raw], difference = r$Difference[raw],
          p = r$p[raw], p_BH = r$p_BH[raw], stringsAsFactors = FALSE
        ),
        BH_corrected_p_below_.05 = rownames(r)[r$p_BH < .05]
      )
    })
    facts$invariance <- list(
      groups = invariance_groups(invariance)$labels,
      group_sizes = invariance_groups(invariance)$sizes,
      comparisons = comparisons,
      notes = c(
        "Permutation test of the difference in network loadings between groups, item by item; p_BH is the p value with the Benjamini-Hochberg correction.",
        "Report as non-invariant only the items with p_BH < .05. Uncorrected p values are exploratory and must be labelled as such."
      )
    )
  }
  facts
}

# ---- closed list of references, checked against Crossref (2026-12-14) -------

ega_report_references <- function(facts) {
  pkg_year <- function(pkg) {
    d <- utils::packageDescription(pkg)
    y <- substr(c(d[["Date/Publication"]], d[["Date"]], d[["Packaged"]])[1], 1, 4)
    if (length(y) && grepl("^[0-9]{4}$", y)) y else "n.d."
  }
  egy <- pkg_year("EGAnet")
  ry <- R.version$year
  two <- function(a, b, y) paste0(a, "\\s+(&|y|and)\\s+", b, "[,\\s(]+", y, "(?![a-z0-9])")
  etal <- function(a, y) paste0(a, "\\s+et\\s+al\\.[,\\s(]+", y, "(?![a-z0-9])")
  nd <- "\u2013"

  refs <- data.frame(
    key = c("golino2017", "golino2020", "loadings2021", "tefi2021", "eganet", "r",
            "glasso2008", "epskamp2018", "walktrap2006", "leiden2019",
            "bootega2021", "structural2020", "invariance2024",
            "terwee2007", "uva2023", "hier2025", "wording2024"),
    cite = c("Golino & Epskamp, 2017", "Golino et al., 2020", "Christensen & Golino, 2021b",
             "Golino et al., 2021", paste0("Golino & Christensen, ", egy),
             paste0("R Core Team, ", ry), "Friedman et al., 2008", "Epskamp & Fried, 2018",
             "Pons & Latapy, 2006", "Traag et al., 2019", "Christensen & Golino, 2021a",
             "Christensen et al., 2020", "Jamison et al., 2024",
             "Terwee et al., 2007", "Christensen et al., 2023", "Jim\u00e9nez et al., 2025",
             "Garcia-Pardina et al., 2024"),
    use = c(
      "exploratory graph analysis (EGA) as a method to estimate dimensions",
      "performance of EGA against traditional techniques to identify the number of factors",
      "standardized network loadings and the .15, .25 and .35 thresholds for small, moderate and large",
      "total entropy fit index (TEFI), lower values mean better fit",
      "the EGAnet package",
      "the R software",
      "graphical lasso (glasso)",
      "regularized partial correlation networks with EBIC model selection",
      "Walktrap community detection algorithm",
      "Leiden community detection algorithm",
      "bootstrap EGA (bootEGA), structural consistency and item stability",
      "structural consistency as different from internal consistency",
      "metric invariance in EGA by permutation of network loadings",
      "floor and ceiling effects when more than 15% of the respondents choose the lowest or the highest option",
      "unique variable analysis (UVA) to detect redundant items (local dependence) with weighted topological overlap",
      "hierarchical EGA (hierEGA) for structures with lower-order and higher-order dimensions",
      "random-intercept EGA (riEGA) to model wording (acquiescence) effects"
    ),
    apa = c(
      paste0("Golino, H. F., & Epskamp, S. (2017). Exploratory graph analysis: A new approach for estimating the number of dimensions in psychological research. PLOS ONE, 12(6), e0174035. https://doi.org/10.1371/journal.pone.0174035"),
      paste0("Golino, H., Shi, D., Christensen, A. P., Garrido, L. E., Nieto, M. D., Sadana, R., Thiyagarajan, J. A., & Martinez-Molina, A. (2020). Investigating the performance of exploratory graph analysis and traditional techniques to identify the number of latent factors: A simulation and tutorial. Psychological Methods, 25(3), 292", nd, "320. https://doi.org/10.1037/met0000255"),
      paste0("Christensen, A. P., & Golino, H. (2021b). On the equivalency of factor and network loadings. Behavior Research Methods, 53(4), 1563", nd, "1580. https://doi.org/10.3758/s13428-020-01500-6"),
      paste0("Golino, H., Moulder, R., Shi, D., Christensen, A. P., Garrido, L. E., Nieto, M. D., Nesselroade, J., Sadana, R., Thiyagarajan, J. A., & Boker, S. M. (2021). Entropy fit indices: New fit measures for assessing the structure and dimensionality of multiple latent variables. Multivariate Behavioral Research, 56(6), 874", nd, "902. https://doi.org/10.1080/00273171.2020.1779642"),
      paste0("Golino, H., & Christensen, A. P. (", egy, "). EGAnet: Exploratory graph analysis: A framework for estimating the number of dimensions in multivariate data using network psychometrics (Version ", facts$software$EGAnet, ") [R package]. https://doi.org/10.32614/CRAN.package.EGAnet"),
      paste0("R Core Team. (", ry, "). R: A language and environment for statistical computing (Version ", facts$software$R, ") [Computer software]. R Foundation for Statistical Computing. https://www.R-project.org/"),
      paste0("Friedman, J., Hastie, T., & Tibshirani, R. (2008). Sparse inverse covariance estimation with the graphical lasso. Biostatistics, 9(3), 432", nd, "441. https://doi.org/10.1093/biostatistics/kxm045"),
      paste0("Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. Psychological Methods, 23(4), 617", nd, "634. https://doi.org/10.1037/met0000167"),
      paste0("Pons, P., & Latapy, M. (2006). Computing communities in large networks using random walks. Journal of Graph Algorithms and Applications, 10(2), 191", nd, "218. https://doi.org/10.7155/jgaa.00124"),
      "Traag, V. A., Waltman, L., & van Eck, N. J. (2019). From Louvain to Leiden: Guaranteeing well-connected communities. Scientific Reports, 9, Article 5233. https://doi.org/10.1038/s41598-019-41695-z",
      paste0("Christensen, A. P., & Golino, H. (2021a). Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis: A Monte Carlo simulation and tutorial. Psych, 3(3), 479", nd, "500. https://doi.org/10.3390/psych3030032"),
      paste0("Christensen, A. P., Golino, H., & Silvia, P. J. (2020). A psychometric network perspective on the validity and validation of personality trait questionnaires. European Journal of Personality, 34(6), 1095", nd, "1108. https://doi.org/10.1002/per.2265"),
      paste0("Jamison, L., Christensen, A. P., & Golino, H. F. (2024). Metric invariance in exploratory graph analysis via permutation testing. Methodology, 20(2), 144", nd, "186. https://doi.org/10.5964/meth.12877"),
      paste0("Terwee, C. B., Bot, S. D. M., de Boer, M. R., van der Windt, D. A. W. M., Knol, D. L., Dekker, J., Bouter, L. M., & de Vet, H. C. W. (2007). Quality criteria were proposed for measurement properties of health status questionnaires. Journal of Clinical Epidemiology, 60(1), 34", nd, "42. https://doi.org/10.1016/j.jclinepi.2006.03.012"),
      paste0("Christensen, A. P., Garrido, L. E., & Golino, H. (2023). Unique variable analysis: A network psychometrics method to detect local dependence. Multivariate Behavioral Research, 58(6), 1165", nd, "1182. https://doi.org/10.1080/00273171.2023.2194606"),
      paste0("Jim\u00e9nez, M., Abad, F. J., Garcia-Garzon, E., Golino, H., Christensen, A. P., & Garrido, L. E. (2025). Dimensionality assessment in bifactor structures with multiple general factors: A network psychometrics approach. Psychological Methods, 30(4), 770", nd, "792. https://doi.org/10.1037/met0000590"),
      paste0("Garcia-Pardina, A., Abad, F. J., Christensen, A. P., Golino, H., & Garrido, L. E. (2024). Dimensionality assessment in the presence of wording effects: A network psychometric and factorial approach. Behavior Research Methods, 56(6), 6179", nd, "6197. https://doi.org/10.3758/s13428-024-02348-w")
    ),
    pattern = c(
      two("Golino", "Epskamp", "2017"), etal("Golino", "2020"), two("Christensen", "Golino", "2021b"),
      etal("Golino", "2021"), two("Golino", "Christensen", egy),
      paste0("R\\s+Core\\s+Team[,\\s(]+", ry), etal("Friedman", "2008"), two("Epskamp", "Fried", "2018"),
      two("Pons", "Latapy", "2006"), etal("Traag", "2019"), two("Christensen", "Golino", "2021a"),
      etal("Christensen", "2020"), etal("Jamison", "2024"),
      etal("Terwee", "2007"), etal("Christensen", "2023"), etal("Jim(\u00e9|e)nez", "2025"),
      etal("Garcia-Pardina", "2024")
    ),
    stringsAsFactors = FALSE
  )

  est <- facts$estimation
  keep <- c("golino2017", "golino2020", "loadings2021", "tefi2021", "eganet", "r")
  if (identical(tolower(est$network_model), "glasso")) keep <- c(keep, "glasso2008", "epskamp2018")
  alg <- tolower(as.character(est$community_algorithm))
  if (identical(alg, "walktrap")) keep <- c(keep, "walktrap2006")
  if (identical(alg, "leiden")) keep <- c(keep, "leiden2019")
  if (!is.null(facts$bootEGA)) keep <- c(keep, "bootega2021", "structural2020")
  if (!is.null(facts$invariance)) keep <- c(keep, "invariance2024")
  if (!is.null(facts$item_distribution)) keep <- c(keep, "terwee2007")
  if (!is.null(facts$uva)) keep <- c(keep, "uva2023")
  if (!is.null(facts$hierEGA)) keep <- c(keep, "hier2025")
  if (!is.null(facts$riEGA)) keep <- c(keep, "wording2024")
  refs[refs$key %in% keep, , drop = FALSE]
}

check_unlisted_citations <- function(text, patterns) {
  groups <- regmatches(text, gregexpr("\\([^()]*\\b(19|20)[0-9]{2}[a-z]?\\)", text, perl = TRUE))[[1]]
  pieces <- trimws(unlist(strsplit(gsub("^\\(|\\)$", "", groups), ";")))
  pieces <- pieces[grepl("[A-Za-z]{2,}", pieces) & grepl("(19|20)[0-9]{2}", pieces)]
  known <- vapply(pieces, function(p) any(vapply(patterns, grepl, logical(1), x = p, perl = TRUE)), logical(1))
  if (any(!known)) {
    warning("The text cites sources outside the verified list; check them: ",
            paste(unique(pieces[!known]), collapse = "; "), call. = FALSE)
  }
  invisible(NULL)
}

# ---- prompt -----------------------------------------------------------------

ega_report_prompt <- function(facts, refs, language) {
  lang <- if (language == "es") "Spanish" else "English"
  and_word <- if (language == "es") "y" else "and"
  cites <- paste0("- (", refs$cite, "): ", refs$use, collapse = "\n")
  facts_json <- jsonlite::toJSON(facts, auto_unbox = TRUE, digits = NA, na = "null",
                                 null = "null", dataframe = "rows", pretty = FALSE)

  system <- paste(
    "You are a psychometrician who writes the data analysis and results sections of",
    "journal articles in APA 7 style. You write only from the facts you are given and",
    "never add numbers, analyses or sources that are not in them."
  )

  user <- paste0(
    "Write in ", lang, " the data analysis and the results of a paper that reports an exploratory graph analysis (EGA).\n\n",
    "analysis: the data analysis subsection of the Method, in three to five paragraphs. (1) Software and versions. ",
    "(2) Only if present in FACTS, the preliminary item analysis: response distribution with the floor and ceiling ",
    "criterion, and the redundancy analysis (UVA) with its cutoff. (3) How the network was estimated (correlation, ",
    "network model and its selection, community detection algorithm), the network loadings and their thresholds, and ",
    "TEFI, as one cohesive paragraph. (4) Only if present, bootEGA (number and type of replicates, structural consistency, ",
    "item stability), invariance (permutation test, Benjamini-Hochberg correction), hierEGA and riEGA. Say what each ",
    "criterion means in one clause and why it was chosen.\n\n",
    "results: an object with one text per subsection, in this order. Write \"\" for a subsection whose facts are absent.\n",
    "- items: response distribution (items above the floor or ceiling criterion, or that none was), then UVA ",
    "(redundant pairs and whether the suggested items were kept or removed).\n",
    "- dimensionality: number of dimensions, the items of each and TEFI.\n",
    "- loadings: network loadings (range per dimension, items below .15 on their own dimension, cross-loadings that stand out).\n",
    "- stability: bootEGA dimensions and their frequency, structural consistency of each dimension, items with the lowest stability.\n",
    "- invariance: the permutation test between groups.\n",
    "- additional: hierEGA (lower-order and higher-order dimensions and which lower dimensions form each higher one) and riEGA ",
    "(wording effects: whether the random intercept model converged, the random intercept loadings and the dimensions after it).\n",
    "Each figure and table listed in FACTS.figures_and_tables must be mentioned once, in the subsection given in its ",
    "'section' field, by its label, e.g. \"(", if (language == "es") "Figura" else "Figure", " 1)\" or \"",
    if (language == "es") "Tabla" else "Table", " 1 shows ...\". Do not describe what is not in FACTS.\n\n",
    "RULES\n",
    "1. Use only the numbers in FACTS. You may count items or give ranges, but do not compute new statistics. ",
    "Items are ordinal: never write means or standard deviations of items.\n",
    "2. Two decimals. Decimal point. No leading zero for values that cannot exceed 1 (loadings, proportions, p). ",
    "Percentages with one decimal; a proportion of bootEGA replicates may be written as a percentage (.97 as 97%). ",
    "The bootEGA quantiles are the 2.5 and 97.5 percentiles of the number of dimensions.",
    if (language == "es") " In Spanish write the plural \"\u00edtems\"." else "", "\n",
    "3. Past tense, academic register, paragraphs separated by a blank line. No headings, lists, tables or markdown ",
    "inside the texts.\n",
    "4. Cite only the sources below, attached to the idea they support, exactly in the form shown. Inside parentheses keep ",
    "the ampersand; in narrative citations write '", and_word, "' between two authors, e.g. Author ", and_word,
    " Author (Year). Do not write a reference list.\n",
    "5. Do not use em dashes. Use straight double quotes.\n",
    "6. If a fact is missing or null, leave it out without comment. Follow the notes inside FACTS.\n\n",
    "SOURCES YOU MAY CITE\n", cites, "\n\n",
    "FACTS (JSON)\n", facts_json
  )
  list(system = system, user = user)
}

# ---- Claude Messages API ----------------------------------------------------

claude_messages <- function(system, user, model_id, api_key, max_tokens = 16000,
                            schema = NULL) {
  if (is.null(schema)) {
    schema <- list(
      type = "object",
      properties = list(analysis = list(type = "string"), results = list(type = "string")),
      required = list("analysis", "results"),
      additionalProperties = FALSE
    )
  }
  body <- list(
    model = model_id,
    max_tokens = max_tokens,
    system = system,
    messages = list(list(role = "user", content = user)),
    output_config = list(
      effort = "medium",
      format = list(
        type = "json_schema",
        schema = schema
      )
    )
  )

  req <- httr2::request("https://api.anthropic.com/v1/messages")
  req <- httr2::req_headers(req, `x-api-key` = api_key, .redact = "x-api-key")
  req <- httr2::req_headers(req, `anthropic-version` = "2026-10-21")
  if (startsWith(model_id, "claude-opus")) {
    # if Opus declines, the API passes the same request to a fallback model
    req <- httr2::req_headers(req, `anthropic-beta` = "server-side-fallback-2026-07-01")
    body$fallbacks <- "default"
  }
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE)
  req <- httr2::req_timeout(req, 600)
  req <- httr2::req_retry(
    req, max_tries = 3, retry_on_failure = TRUE,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 529)
  )
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  resp <- httr2::req_perform(req)
  out <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  status <- httr2::resp_status(resp)
  if (status >= 400) {
    msg <- if (!is.null(out$error$message)) out$error$message else "no message"
    stop("The Claude API returned an error (HTTP ", status, "): ", msg, call. = FALSE)
  }
  if (identical(out$stop_reason, "refusal")) {
    stop("Claude declined to write this report.", call. = FALSE)
  }
  if (identical(out$stop_reason, "max_tokens")) {
    stop("The answer was cut off before the end (max_tokens).", call. = FALSE)
  }
  blocks <- Filter(function(b) identical(b$type, "text"), out$content)
  list(
    text = paste(vapply(blocks, function(b) b$text, character(1)), collapse = ""),
    model = if (!is.null(out$model)) out$model else model_id,
    usage = list(input_tokens = out$usage$input_tokens, output_tokens = out$usage$output_tokens)
  )
}
