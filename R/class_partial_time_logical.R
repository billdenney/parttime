#' This class is purely for retaining logical information for immediate
#' truncation as to not overccomplicate coersion needs with another vctr class
#'
#' @param x create a parttime logical to store logical matrix following parttime
#'   comparison operations
#'
#' @keywords internal
#'
parttime_logical <- function(x) {
  structure(unname(x[, ncol(x)]),
    pttm_lgl = x,
    class = c("partial_time_logical", "logical"))
}



#' Leave a comparison with a missing value unanswered
#'
#' A missing value has no components to compare, so the comparison is `NA` at
#' every resolution.  `definitely()` and `possibly()` resolve an uncertain
#' comparison and leave one that is `NA` throughout as `NA`.
#'
#' @param x a partial_time_logical
#' @param na a logical vector, `TRUE` where either value compared was missing
#'
#' @return `x`, with the comparisons flagged by `na` set to `NA`
#' @noRd
missing_parttime_logical <- function(x, na) {
  lgl <- attr(x, "pttm_lgl")
  lgl[na, ] <- NA
  parttime_logical(lgl)
}



validate_res <- function(x, res) {
  if (is.character(res))
    res <- match(res, colnames(attr(x, "pttm_lgl")))

  if (!is.finite(res) || res < 1 || res > ncol(attr(x, "pttm_lgl")))
    stop("res must be a valid pttm_lgl matrix column index")

  res
}



#' @export
as.logical.partial_time_logical <- function(x, ...,
    res = ncol(attr(x, "pttm_lgl"))) {
  res <- validate_res(x, res)
  unname(attr(x, "pttm_lgl")[, res])
}



#' Subset a partial time comparison
#'
#' Keeps the class and the answers at every resolution of the elements
#' selected, so that [possibly()] and [definitely()] still apply to the
#' result. An index beyond the end selects a comparison that is `NA`
#' throughout, as it selects `NA` from a logical vector.
#'
#' @param x a `partial_time_logical`, the result of comparing partial times
#' @param i the elements to select: positive or negative positions, or a
#'   logical vector. All elements when missing.
#'
#' @return A `partial_time_logical` of the selected comparisons.
#'
#' @examples
#' cmp <- as.parttime(c("2019", "2020", "2021")) < as.parttime("2020-06")
#' cmp[2:3]
#' possibly(cmp[2:3])
#' definitely(cmp[-1])
#'
#' @export
`[.partial_time_logical` <- function(x, i) {
  if (missing(i)) return(x)

  # positions, so that the rows are chosen as the elements of a vector are
  rows <- seq_along(x)[i]
  parttime_logical(attr(x, "pttm_lgl")[rows, , drop = FALSE])
}



#' @export
print.partial_time_logical <- function(x, ...) {
  print(as.logical(x))
}



#' @export
format.partial_time_logical <- function(x, ...) {
  format(as.logical(x))
}
