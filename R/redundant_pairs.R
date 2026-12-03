#' Redundant Item Pairs (wTO) in One Table
#'
#' @description
#' Runs unique variable analysis (\code{EGAnet::UVA()}) without removing
#' anything and returns the item pairs whose weighted topological overlap
#' (wTO) is above \code{cut_off}, with their correlation and the size of the
#' redundancy. The number points to the pair; the content of the items
#' decides what to do with it.
#'
#' @param data A data frame or matrix with the items.
#' @param cut_off Lowest wTO to report. Default \code{0.20}, the lower limit
#'   of small-to-moderate redundancy in \code{EGAnet::UVA()}.
#'
#' @return A data frame with one row per pair, sorted from most to least
#'   redundant: \code{item_i}, \code{item_j}, \code{wto}, \code{r} (the
#'   correlation used by \code{EGAnet::UVA()}, polychoric or tetrachoric for
#'   ordinal or yes/no items) and \code{redundancy} (\code{"small-to-moderate"},
#'   \code{"moderate-to-large"} or \code{"large-to-very large"}, for wTO above
#'   0.20, 0.25 and 0.30). With no pair above \code{cut_off}, a data frame
#'   with zero rows.
#' @export
#' @examples
#' set.seed(1)
#' f <- rnorm(300)
#' x <- data.frame(sapply(1:5, function(i) findInterval(f + rnorm(300), c(-1, 0, 1))))
#' x$X6 <- pmin(3, pmax(0, x$X1 + sample(-1:1, 300, TRUE, prob = c(.1, .8, .1))))
#' redundant_pairs(x)
redundant_pairs <- function(data, cut_off = 0.20) {
  data <- as.data.frame(data)
  u <- EGAnet::UVA(data, reduce = FALSE)
  p <- u$wto$pairwise
  p <- p[abs(p$wto) > cut_off, , drop = FALSE]
  r <- EGAnet::auto.correlate(data)
  out <- data.frame(item_i = as.character(p$node_i), item_j = as.character(p$node_j),
                    wto = round(p$wto, 3), stringsAsFactors = FALSE)
  out$r <- round(vapply(seq_len(nrow(out)), function(k) r[out$item_i[k], out$item_j[k]], numeric(1)), 3)
  out$redundancy <- as.character(cut(abs(out$wto), c(0, 0.25, 0.30, Inf), right = FALSE,
                                     labels = c("small-to-moderate", "moderate-to-large", "large-to-very large")))
  out <- out[order(-abs(out$wto)), ]
  rownames(out) <- NULL
  out
}
