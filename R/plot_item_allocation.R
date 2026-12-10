#' Where Each Item Goes Across bootEGA Replicates
#'
#' @description
#' Plots the \code{all.dimensions} table of \code{EGAnet::itemStability()}:
#' for each item, the proportion of bootstrap replicates in which it was
#' placed in each community. \code{EGAnet} stores this table but its
#' \code{plot()} method only draws the stability of each item in its own
#' (empirical) community. This function draws the whole table with the look
#' of that plot: the same theme, axis titles, item order and community
#' colours (\code{EGAnet::color_palette_EGA()}). Each bar is one item and
#' adds up to 1; the segment in the colour of its own community is the value
#' shown by the \code{EGAnet} plot, and the other segments show where the
#' item goes the rest of the time.
#'
#' @param x The output of \code{EGAnet::bootEGA()} or of
#'   \code{EGAnet::itemStability()}. Hierarchical results
#'   (\code{EGAnet::hierEGA()}) are not supported.
#' @param min_label Smallest proportion written inside a segment. Default
#'   \code{0.10}; use \code{0} to write every segment or \code{1.01} to write
#'   none.
#' @param digits Number of decimals of the written proportions, rounded as
#'   in the \code{EGAnet} plot. Default \code{2}.
#' @param community_labels Optional character vector with a short name for
#'   the communities, in the order of their numbers (the first element names
#'   community 1, and so on). The legend then shows, for example,
#'   \code{"1 (A+E)"}. Communities without a name keep their number, which
#'   is useful for the new communities that appear only in some replicates.
#'
#' @return A \code{ggplot} object, which can be printed, saved with
#'   \code{ggplot2::ggsave()} or modified with \code{+}. Its \code{data}
#'   element is a data frame with one row per item and community with a
#'   proportion above zero: \code{Node} (the item, a factor in the order of
#'   the plot), \code{Community} (a factor) and \code{Replication} (the
#'   proportion of replicates in which the item was placed in that
#'   community) and \code{label} (the text written inside the segment).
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
#' plot_item_allocation(boot)
#' plot_item_allocation(boot, community_labels = c("A", "B"))
#' }
plot_item_allocation <- function(x, min_label = 0.10, digits = 2, community_labels = NULL) {
  if (inherits(x, "bootEGA")) {
    x <- EGAnet::itemStability(x, IS.plot = FALSE)
  }
  if (!inherits(x, "itemStability")) {
    stop("'x' must be the output of EGAnet::bootEGA() or EGAnet::itemStability().", call. = FALSE)
  }
  if (!is.null(x$lower_order)) {
    stop("Hierarchical results (EGAnet::hierEGA()) are not supported.", call. = FALSE)
  }
  M <- as.matrix(x$item.stability$all.dimensions)
  if (is.null(colnames(M))) colnames(M) <- seq_len(ncol(M))

  # the EGAnet plot gives the theme and the order of the items
  canvas <- plot(x)
  orden <- as.character(canvas$data$Node)
  M <- M[orden, , drop = FALSE]

  D <- data.frame(
    Node = factor(rep(rownames(M), ncol(M)), levels = orden),
    Community = factor(rep(colnames(M), each = nrow(M)), levels = colnames(M)),
    Replication = as.vector(M),
    stringsAsFactors = FALSE
  )
  D <- D[!is.na(D$Replication) & D$Replication > 0, , drop = FALSE]
  rownames(D) <- NULL
  D$label <- ifelse(D$Replication >= min_label, as.character(round(D$Replication, digits)), "")

  legend_labels <- colnames(M)
  if (!is.null(community_labels)) {
    k <- min(length(community_labels), length(legend_labels))
    legend_labels[seq_len(k)] <- paste0(legend_labels[seq_len(k)], " (", community_labels[seq_len(k)], ")")
  }
  colours <- EGAnet::color_palette_EGA("polychrome", seq_len(ncol(M)))

  p <- ggplot2::ggplot(D, ggplot2::aes(x = .data$Node, y = .data$Replication,
                                       fill = .data$Community, group = .data$Community)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.72, alpha = 0.85) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label),
                       position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE),
                       size = 8 / 3, colour = "black") +
    ggplot2::scale_x_discrete(limits = rev(orden)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, 0.25)) +
    ggplot2::scale_fill_manual(values = stats::setNames(colours, colnames(M)), labels = legend_labels,
                               guide = ggplot2::guide_legend(nrow = 1)) +
    ggplot2::coord_flip(ylim = c(0, 1)) +
    ggplot2::labs(x = "Node", y = "Replication", fill = "Communities") +
    canvas$theme
  p
}
