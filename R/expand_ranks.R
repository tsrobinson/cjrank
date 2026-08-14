#' Expand ranked profiles into pairwise comparisons
#'
#' @description Converts rank orderings from a ranked-choice conjoint experiment
#'   into all pairwise comparisons between profiles within each task. For \eqn{k}
#'   profiles, this generates \eqn{k(k-1)/2} pairs per task with a binary
#'   `choice` outcome derived from the rank ordering (lower rank = preferred).
#'
#' @param data A data.frame in long format (one row per profile), containing
#'   at minimum: a respondent identifier, a task/round identifier, a profile
#'   identifier, and a rank variable.
#' @param id Character string. Column name identifying individual respondents.
#' @param round Character string. Column name identifying tasks/rounds of the
#'   experiment.
#' @param profile Character string. Column name identifying profiles within
#'   each task.
#' @param rank Character string. Column name containing the respondent's
#'   ranking of each profile (1 = most preferred).
#' @param max_depth Optional integer. If supplied, the expansion is
#'   \emph{truncated}: only pairs whose depth (see below) is at most
#'   `max_depth` are retained. Use this to discard comparisons below the
#'   depth the diagnostics certify (see [cj_depth_diagnostic()]). The default
#'   `NULL` retains all pairs.
#'
#' @return A data.frame with all pairwise comparisons. Each original task
#'   with \eqn{k} profiles yields \eqn{k(k-1)/2} pairs (each pair has 2 rows).
#'   A `choice` column indicates which profile in each pair was preferred
#'   (1 = preferred, 0 = not preferred), and a `depth` column records the
#'   rank of the pair's winning profile: depth-1 pairs are those won by the
#'   top-ranked profile (the information a top-choice task would collect),
#'   and depths \eqn{2, \ldots, k-1} are what ranking adds. Pairs involving
#'   a missing rank have `NA` `choice` and `depth`, and are dropped when
#'   `max_depth` is set.
#'
#' @details This is the core function for analysing ranked-choice conjoint
#'   data using standard AMCE estimation. By decomposing full rankings into
#'   all implied pairwise comparisons, the resulting data can be analysed with
#'   any conjoint tool that accepts binary forced-choice data.
#'
#'   The `depth` tags support the depth diagnostic of
#'   [cj_depth_diagnostic()]: when that diagnostic (read against
#'   [cj_depth_benchmark()]) indicates that deep ranks decay, re-run the
#'   expansion with `max_depth` set to the deepest trusted depth and estimate
#'   as usual.
#'
#' @examples
#' # Minimal example with 2 respondents, 1 task, 3 profiles
#' d <- data.frame(
#'   id = rep(1, 3),
#'   task = rep(1, 3),
#'   profile = 1:3,
#'   rank = c(2, 1, 3),
#'   party = c("Dem", "Rep", "Ind")
#' )
#' expand_ranks(d, id = "id", round = "task", profile = "profile", rank = "rank")
#'
#' # Truncated expansion: keep only pairs won by the top two ranks
#' expand_ranks(d, id = "id", round = "task", profile = "profile",
#'              rank = "rank", max_depth = 1)
#'
#' @export
expand_ranks <- function(data, id, round, profile, rank, max_depth = NULL) {

  if (!all(c(id, round, profile, rank) %in% names(data))) {
    missing <- setdiff(c(id, round, profile, rank), names(data))
    stop("Column(s) not found in data: ", paste(missing, collapse = ", "))
  }

  comparisons <- t(utils::combn(sort(unique(data[[profile]])), m = 2))

  # Split by respondent-task group (single pass, not repeated subsetting)
  grp <- interaction(data[[id]], data[[round]], drop = TRUE, lex.order = TRUE)
  task_list <- split(data, grp)

  expanded <- lapply(task_list, function(task_data) {
    profs <- task_data[[profile]]

    do.call("rbind", lapply(1:nrow(comparisons), function(i) {
      idx <- profs %in% comparisons[i, ]
      pair <- task_data[idx, ]
      pair_ranks <- as.numeric(pair[[rank]])
      pair$choice <- as.integer(pair_ranks == min(pair_ranks))
      pair$depth <- min(pair_ranks)
      pair
    }))
  })

  result <- do.call("rbind", expanded)
  rownames(result) <- NULL

  if (!is.null(max_depth)) {
    result <- result[which(result$depth <= max_depth), , drop = FALSE]
    rownames(result) <- NULL
  }

  return(result)
}
