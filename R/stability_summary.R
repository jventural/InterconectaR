#' Item Stability and Structural Consistency, in Two Tables and Two Plots
#'
#' @description
#' Puts in one call the two numbers that are usually reported after
#' \code{EGAnet::bootEGA()}: the stability of each item (the proportion of
#' bootstrap replicates in which the item falls in its own empirical
#' community, \code{EGAnet::itemStability()}) and the structural consistency
#' of each community (the proportion of replicates in which all its items stay
#' together, \code{EGAnet::dimensionStability()}). Both come as rounded tables
#' and as bar plots with a reference line at \code{cutoff}, with the theme and
#' community colours of the \code{EGAnet} plots.
#'
#' @param x The output of \code{EGAnet::bootEGA()} or of
#'   \code{EGAnet::dimensionStability()}. Hierarchical results
#'   (\code{EGAnet::hierEGA()}) are not supported.
#' @param digits Number of decimals of the tables and of the values written
#'   on the bars. Default \code{2}.
#' @param cutoff Value of the dashed reference line in both plots. Default
#'   \code{0.70}, a common reference, not a rule. Use \code{NULL} to draw no
#'   line.
#' @param community_labels Optional character vector with a short name for
#'   the communities, in the order of their numbers (the first element names
#'   community 1, and so on). Tables and plots then show, for example,
#'   \code{"1 (A+E)"}.
#'
#' @return A list of class \code{stability_summary} with four elements:
#' \describe{
#'   \item{items}{A data frame with one row per item, in the order of the
#'     \code{EGAnet} item stability plot: \code{Item}, \code{Community} (its
#'     empirical community) and \code{Stability} (proportion of replicates in
#'     its own community), rounded to \code{digits}.}
#'   \item{dimensions}{A data frame with one row per community:
#'     \code{Community}, \code{Items} (number of items),
#'     \code{Structural_consistency} and \code{Average_item_stability},
#'     rounded to \code{digits}.}
#'   \item{plot_items}{A \code{ggplot} object with one bar per item.}
#'   \item{plot_dimensions}{A \code{ggplot} object with one bar per
#'     community.}
#' }
#' Printing the object shows the two tables; the plots are drawn by printing
#' \code{plot_items} or \code{plot_dimensions}.
#' @export
#' @examples
#' \donttest{
#' set.seed(123)
#' n <- 300
#' f1 <- rnorm(n)
#' f2 <- 0.3 * f1 + rnorm(n)
#' items <- data.frame(
#'   sapply(1:4, function(i) 0.7 * f1 + rnorm(n, 0, 0.7)),
#'   sapply(1:4, function(i) 0.7 * f2 + rnorm(n, 0, 0.7))
#' )
#' names(items) <- c(paste0("A", 1:4), paste0("B", 1:4))
#'
#' boot <- EGAnet::bootEGA(items, iter = 20, seed = 1, ncores = 1,
#'                         plot.itemStability = FALSE, verbose = FALSE)
#' res <- stability_summary(boot)
#' res
#' res$plot_items
#' res$plot_dimensions
#' }
stability_summary <- function(x, digits = 2, cutoff = 0.70, community_labels = NULL) {
  if (inherits(x, "bootEGA")) {
    if (!is.null(x$lower_order)) {
      stop("Hierarchical results (EGAnet::hierEGA()) are not supported.", call. = FALSE)
    }
    x <- EGAnet::dimensionStability(x, IS.plot = FALSE)
  }
  if (!inherits(x, "dimensionStability")) {
    stop("'x' must be the output of EGAnet::bootEGA() or EGAnet::dimensionStability().", call. = FALSE)
  }
  if (!is.null(x$lower_order)) {
    stop("Hierarchical results (EGAnet::hierEGA()) are not supported.", call. = FALSE)
  }
  is <- x$item.stability

  # the EGAnet item stability plot gives the theme and the order of the items
  canvas <- plot(is)
  orden <- as.character(canvas$data$Node)

  # community names: "1" or "1 (A+E)"
  structure <- is$membership$structure
  numeros <- sort(unique(stats::na.omit(as.numeric(structure))))
  etiquetas <- as.character(numeros)
  if (!is.null(community_labels)) {
    k <- min(length(community_labels), length(numeros))
    etiquetas[seq_len(k)] <- paste0(numeros[seq_len(k)], " (", community_labels[seq_len(k)], ")")
  }
  nombre <- function(v) factor(etiquetas[match(as.numeric(v), numeros)], levels = etiquetas)
  colores <- stats::setNames(EGAnet::color_palette_EGA("polychrome", seq_along(numeros)), etiquetas)

  # table and plot of the items
  estab <- is$item.stability$empirical.dimensions
  items <- data.frame(Item = orden, Community = nombre(structure[orden]),
                      Stability = round(as.numeric(estab[orden]), digits),
                      stringsAsFactors = FALSE)
  rownames(items) <- NULL
  items_plot <- items
  items_plot$Item <- factor(items_plot$Item, levels = rev(orden))

  # table and plot of the communities
  ds <- x$dimension.stability
  comunidades <- as.numeric(names(ds$structural.consistency))
  dimensions <- data.frame(
    Community = nombre(comunidades),
    Items = as.integer(vapply(comunidades, function(k) sum(structure == k, na.rm = TRUE), numeric(1))),
    Structural_consistency = round(as.numeric(ds$structural.consistency), digits),
    Average_item_stability = round(as.numeric(ds$average.item.stability), digits)
  )
  rownames(dimensions) <- NULL
  dims_plot <- dimensions
  dims_plot$Community <- factor(dims_plot$Community, levels = rev(levels(dims_plot$Community)))

  barras <- function(datos, eje, valor, titulo_eje, titulo_valor, leyenda) {
    p <- ggplot2::ggplot(datos, ggplot2::aes(x = .data[[eje]], y = .data[[valor]], fill = .data$Community)) +
      ggplot2::geom_col(width = 0.72, alpha = 0.85)
    if (!is.null(cutoff)) {
      p <- p + ggplot2::geom_hline(yintercept = cutoff, linetype = "dashed", colour = "grey40")
    }
    p + ggplot2::geom_text(ggplot2::aes(label = format(.data[[valor]], nsmall = digits)),
                           hjust = -0.15, size = 8 / 3, colour = "black") +
      ggplot2::scale_y_continuous(breaks = seq(0, 1, 0.25)) +
      ggplot2::scale_fill_manual(values = colores, drop = FALSE,
                                 guide = if (leyenda) ggplot2::guide_legend(nrow = 1) else "none") +
      ggplot2::coord_flip(ylim = c(0, 1.08)) +
      ggplot2::labs(x = titulo_eje, y = titulo_valor, fill = "Communities") +
      canvas$theme
  }

  res <- list(items = items, dimensions = dimensions,
              plot_items = barras(items_plot, "Item", "Stability", "Node", "Replication", TRUE),
              plot_dimensions = barras(dims_plot, "Community", "Structural_consistency", "Community",
                                       "Structural consistency", FALSE))
  class(res) <- "stability_summary"
  res
}

#' Print Method for stability_summary Objects
#'
#' @description
#' Shows the two tables of \code{stability_summary()}: the stability of each
#' item and the structural consistency of each community.
#'
#' @param x An object of class \code{stability_summary}.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly. Called for its side effect of printing the two
#'   tables.
#' @export
print.stability_summary <- function(x, ...) {
  cat("Item stability (proportion of replicates in its own community)\n\n")
  print(x$items, row.names = FALSE)
  cat("\nStructural consistency (proportion of replicates in which all the items of the community stay together)\n\n")
  print(x$dimensions, row.names = FALSE)
  invisible(x)
}
