#' Summarise Missing Responses Before Estimating a Network
#'
#' @description
#' Answers the three questions that come before choosing between complete
#' cases and pairwise deletion: how many responses are missing in each item,
#' how many blanks each person left, and whether the people with blanks
#' differ by group (for example, sex or age group).
#'
#' @param data A data frame or matrix with the items (one column per item).
#' @param group Optional vector with one value per row of \code{data} (for
#'   example, sex). When given, the percentage of people with at least one
#'   blank is compared across groups with a chi-squared test.
#' @param max_missing Proportion of blank items above which a person is
#'   flagged as an incomplete questionnaire. Default \code{0.25}.
#'
#' @return A list with:
#' \describe{
#'   \item{items}{Data frame with \code{item}, \code{n_missing} and
#'     \code{pct_missing}, sorted from most to least missing.}
#'   \item{persons}{Data frame with the number of blanks per person
#'     (\code{n_missing}) and how many people left that many
#'     (\code{n_persons}).}
#'   \item{flagged}{Integer vector with the rows of the people whose
#'     proportion of blanks is above \code{max_missing}.}
#'   \item{n_total, n_complete}{Number of people and number of people
#'     without blanks.}
#'   \item{by_group}{Only when \code{group} is given: data frame with the
#'     percentage of people with at least one blank in each group, and the
#'     \code{p_value} of the chi-squared test. \code{NULL} otherwise.}
#' }
#' @export
#' @examples
#' set.seed(1)
#' m <- matrix(sample(1:5, 200 * 6, replace = TRUE), 200, 6)
#' m[sample(length(m), 40)] <- NA
#' x <- as.data.frame(m)
#' sex <- sample(c("man", "woman"), 200, replace = TRUE)
#' missing_summary(x, group = sex)
missing_summary <- function(data, group = NULL, max_missing = 0.25) {
  data <- as.data.frame(data)
  na <- is.na(data)
  items <- data.frame(item = names(data), n_missing = colSums(na),
                      pct_missing = round(100 * colMeans(na), 2), row.names = NULL)
  items <- items[order(-items$pct_missing), ]
  rownames(items) <- NULL
  blanks <- rowSums(na)
  persons <- as.data.frame(table(n_missing = blanks), responseName = "n_persons")
  by_group <- NULL
  if (!is.null(group)) {
    if (length(group) != nrow(data)) stop("'group' must have one value per row of 'data'.")
    any_blank <- blanks > 0
    pct <- tapply(any_blank, group, mean) * 100
    test <- suppressWarnings(stats::chisq.test(table(any_blank, group)))
    by_group <- data.frame(group = names(pct), pct_with_blanks = round(as.numeric(pct), 1),
                           p_value = round(test$p.value, 3), row.names = NULL)
  }
  list(items = items, persons = persons, flagged = which(blanks / ncol(data) > max_missing),
       n_total = nrow(data), n_complete = sum(blanks == 0), by_group = by_group)
}
