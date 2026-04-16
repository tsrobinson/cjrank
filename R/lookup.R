#' Vectorized column lookup by row
#'
#' @description For each row in a data frame, retrieves the value from a column
#'   whose name is specified per-row. This replaces the slow
#'   `rowwise() \%>\% mutate(cur_data()[[...]])` pattern with a vectorized
#'   operation.
#'
#' @param data A data.frame.
#' @param col_names A character vector of length `nrow(data)`. Each element is
#'   the name of a column in `data` from which to retrieve the value for that
#'   row. All referenced columns should be of the same type.
#'
#' @return A vector of the same length as `col_names`, with each element being
#'   the value from the specified column at the corresponding row.
#'
#' @details This function is useful when working with wide-format survey data
#'   where the column to look up varies by row (e.g., rank columns named by
#'   condition, round, and profile). It processes one unique column name at a
#'   time using vectorized indexing, making it orders of magnitude faster than
#'   row-wise approaches for typical survey datasets.
#'
#' @examples
#' d <- data.frame(x = 1:3, y = 4:6, col = c("x", "y", "x"))
#' lookup_by_row(d, d$col)
#' # returns c(1, 5, 3)
#'
#' # Common pattern: dynamic column names from multiple variables
#' d2 <- data.frame(
#'   r_1_1 = c(2, 1), r_1_2 = c(1, 2), r_2_1 = c(1, 2), r_2_2 = c(2, 1),
#'   round = c(1, 2), profile = c(1, 2)
#' )
#' col_names <- paste0("r_", d2$round, "_", d2$profile)
#' lookup_by_row(d2, col_names)
#' # returns c(2, 2) — row 1 from "r_1_1", row 2 from "r_2_2"
#'
#' @export
lookup_by_row <- function(data, col_names) {

  if (length(col_names) != nrow(data)) {
    stop("`col_names` must have the same length as `nrow(data)` (",
         length(col_names), " vs ", nrow(data), ")")
  }

  col_idx <- match(col_names, names(data))

  if (any(is.na(col_idx))) {
    bad <- unique(col_names[is.na(col_idx)])
    stop("Column(s) not found in data: ", paste(bad, collapse = ", "))
  }

  n <- nrow(data)
  result <- rep(NA, n)

  # Process one unique column at a time (vectorized within each column)
  for (ci in unique(col_idx)) {
    mask <- col_idx == ci
    result[mask] <- data[[ci]][mask]
  }

  result
}
