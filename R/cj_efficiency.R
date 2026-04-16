#' Estimate separate AMCE models per round
#'
#' @description Fits independent AMCE models for each task/round, useful for
#'   assessing the stability of estimates across rounds.
#'
#' @param data A data.frame (or list of data.frames) of conjoint data. If a
#'   list, each element is treated as a separate condition.
#' @param formula A formula for the AMCE model (see [cj_amce()]).
#' @param id Character string. Column name identifying respondents.
#' @param round Character string. Column name identifying task/round.
#' @param condition_labels Optional character vector of labels for each dataset
#'   (when `data` is a list). If `NULL` and `data` is a single data.frame,
#'   no condition column is added.
#' @param ... Additional arguments passed to [cj_amce()].
#'
#' @return A data.frame of AMCE estimates with added `condition` and `round`
#'   columns.
#'
#' @seealso [cj_amce()], [cj_amce_incremental()]
#' @export
cj_amce_by_round <- function(data, formula, id, round,
                              condition_labels = NULL, ...) {

  datasets <- .as_dataset_list(data)

  results <- lapply(seq_along(datasets), function(idx) {
    d <- datasets[[idx]]
    n_tasks <- max(as.numeric(d[[round]]))
    cond <- if (!is.null(condition_labels)) condition_labels[idx] else idx

    lapply(1:n_tasks, function(task_num) {
      d_task <- d[d[[round]] == task_num, ]
      cj_amce(d_task, formula, id = id, ...) |>
        transform(condition = cond, round = task_num)
    }) |> do.call(what = "rbind")
  }) |> do.call(what = "rbind")

  results <- results[results$term != "(Intercept)", ]
  rownames(results) <- NULL
  return(results)
}


#' Estimate AMCE models with increasing numbers of rounds
#'
#' @description Fits cumulative AMCE models using data from round 1, then
#'   rounds 1-2, then 1-3, etc. Useful for assessing how quickly estimates
#'   stabilise and comparing efficiency across conditions.
#'
#' @inheritParams cj_amce_by_round
#' @param profile Character string. Column name identifying profiles within
#'   each task (used to compute profile counts).
#'
#' @return A data.frame of AMCE estimates with added `condition`, `rounds`,
#'   `comparisons`, and `profiles` columns.
#'
#' @seealso [cj_amce()], [cj_amce_by_round()]
#' @export
cj_amce_incremental <- function(data, formula, id, round,
                                 profile = NULL,
                                 condition_labels = NULL, ...) {

  datasets <- .as_dataset_list(data)

  results <- lapply(seq_along(datasets), function(idx) {
    d <- datasets[[idx]]
    n_tasks <- max(as.numeric(d[[round]]))
    cond <- if (!is.null(condition_labels)) condition_labels[idx] else idx

    n_profiles <- if (!is.null(profile)) {
      max(as.numeric(d[[profile]]))
    } else {
      NA
    }

    # Observations per task: 2 for FCC, 2*C(k,2) for RCC (after expansion)
    obs_per_task <- if (!is.null(profile) && !is.na(n_profiles)) {
      ifelse(n_profiles == 2, 2, 2 * choose(n_profiles, 2))
    } else {
      NA
    }

    lapply(1:n_tasks, function(tasks) {
      d_cumul <- d[as.numeric(d[[round]]) <= tasks, ]
      cj_amce(d_cumul, formula, id = id, ...) |>
        transform(
          condition = cond,
          rounds = tasks,
          comparisons = if (!is.na(obs_per_task)) tasks * obs_per_task else NA,
          profiles = if (!is.na(n_profiles)) tasks * n_profiles else NA
        )
    }) |> do.call(what = "rbind")
  }) |> do.call(what = "rbind")

  results <- results[results$term != "(Intercept)", ]
  rownames(results) <- NULL
  return(results)
}


#' Ensure data is wrapped in a list
#' @param data A data.frame or list of data.frames.
#' @return A list of data.frames.
#' @keywords internal
.as_dataset_list <- function(data) {
  if (is.data.frame(data)) list(data) else data
}
