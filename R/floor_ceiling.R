#' Floor and Ceiling Effects of Ordinal Items
#'
#' @description
#' For each item, the percentage of people who chose the lowest option
#' (floor) and the highest option (ceiling), and the percentage of the least
#' used option. Rates, not means: Likert items are ordinal. A nearly empty
#' option makes the polychoric correlation unstable; in that case it can be
#' merged with the neighbouring option.
#'
#' @param data A data frame or matrix with the items, coded as integers.
#' @param cutoff Percentage above which a floor or ceiling effect is flagged.
#'   Default \code{15}; values between 15 and 30 are used in the literature.
#' @param min_value,max_value Lowest and highest response options. By default
#'   the lowest and highest values observed in \code{data}.
#'
#' @return A data frame with one row per item: \code{item}, \code{floor} and
#'   \code{ceiling} (percentages of people in the lowest and highest option),
#'   \code{least_used} (percentage of the least chosen option),
#'   \code{skewness}, and \code{flag} (\code{"floor"}, \code{"ceiling"},
#'   \code{"floor and ceiling"} or \code{""}).
#' @export
#' @examples
#' set.seed(1)
#' x <- data.frame(easy = sample(1:5, 300, TRUE, prob = c(.02, .03, .1, .25, .6)),
#'                 balanced = sample(1:5, 300, TRUE),
#'                 hard = sample(1:5, 300, TRUE, prob = c(.5, .3, .1, .05, .05)))
#' floor_ceiling(x)
floor_ceiling <- function(data, cutoff = 15, min_value = NULL, max_value = NULL) {
  data <- as.data.frame(data)
  if (is.null(min_value)) min_value <- min(data, na.rm = TRUE)
  if (is.null(max_value)) max_value <- max(data, na.rm = TRUE)
  options <- seq(min_value, max_value)
  pct_option <- function(x) 100 * prop.table(table(factor(x, levels = options)))
  skew <- function(x) {
    x <- x[!is.na(x)]
    m <- mean(x)
    mean((x - m)^3) / mean((x - m)^2)^1.5
  }
  out <- data.frame(item = names(data),
                    floor = vapply(data, function(x) round(pct_option(x)[1], 1), numeric(1)),
                    ceiling = vapply(data, function(x) round(pct_option(x)[length(options)], 1), numeric(1)),
                    least_used = vapply(data, function(x) round(min(pct_option(x)), 1), numeric(1)),
                    skewness = vapply(data, function(x) round(skew(x), 2), numeric(1)),
                    row.names = NULL)
  out$flag <- ifelse(out$floor > cutoff & out$ceiling > cutoff, "floor and ceiling",
                     ifelse(out$floor > cutoff, "floor", ifelse(out$ceiling > cutoff, "ceiling", "")))
  out
}
