#' Does the Network Change With the Type of Correlation?
#'
#' @description
#' Estimates the same exploratory graph analysis (EGA) with Pearson, Spearman
#' and \code{"auto"} (polychoric for ordinal items with up to seven options,
#' tetrachoric for yes/no items) and reports, for each one, the number of
#' dimensions, the number of edges and how many edges it shares with the
#' \code{"auto"} network.
#'
#' @param data A data frame or matrix with the items, without missing values
#'   or with them to be handled by \code{EGAnet::EGA()} (pairwise by default).
#' @param corr Correlations to compare. Default
#'   \code{c("pearson", "spearman", "auto")}.
#'
#' @return A data frame with one row per correlation: \code{corr},
#'   \code{n_dim} (number of dimensions), \code{edges} (non-zero edges),
#'   \code{shared_with_auto} (edges also present in the \code{"auto"} network)
#'   and \code{r_weights} (correlation between its edge weights and those of
#'   the \code{"auto"} network).
#' @export
#' @examples
#' set.seed(1)
#' f <- rnorm(300); g <- rnorm(300)
#' x <- data.frame(sapply(1:4, function(i) findInterval(f + rnorm(300), c(-1, 0, 1))),
#'                 sapply(1:4, function(i) findInterval(g + rnorm(300), c(-1, 0, 1))))
#' compare_correlations(x)
compare_correlations <- function(data, corr = c("pearson", "spearman", "auto")) {
  data <- as.data.frame(data)
  if (!"auto" %in% corr) corr <- c(corr, "auto")
  nets <- lapply(corr, function(cc) EGAnet::EGA(data, corr = cc, plot.EGA = FALSE))
  names(nets) <- corr
  upper <- upper.tri(diag(ncol(data)))
  ref <- unclass(nets[["auto"]]$network)[upper]
  out <- do.call(rbind, lapply(corr, function(cc) {
    w <- unclass(nets[[cc]]$network)[upper]
    data.frame(corr = cc, n_dim = nets[[cc]]$n.dim, edges = sum(w != 0),
               shared_with_auto = sum(w != 0 & ref != 0),
               r_weights = round(stats::cor(w, ref), 3))
  }))
  rownames(out) <- NULL
  out
}
