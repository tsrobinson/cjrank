#' Test consistency of pairwise preferences (IIA / transitivity)
#'
#' @description Tests whether pairwise preferences implied by an original
#'   ranking are consistent with preferences expressed in a separate retest
#'   task. This general framework covers both IIA tests (re-presenting a subset
#'   from the same ranked task) and transitivity tests (re-presenting profiles
#'   from different tasks or comparing implied transitive orderings).
#'
#' @param original_preferred Logical or numeric vector. `TRUE` (or `1`) if
#'   profile 1 was preferred over profile 2 in the original task (i.e., had a
#'   lower rank).
#' @param retest_preferred Logical or numeric vector. `TRUE` (or `1`) if
#'   profile 1 was preferred over profile 2 in the retest task.
#' @param condition Optional vector identifying experimental conditions. If
#'   supplied, violation rates and pairwise proportion tests are computed per
#'   condition.
#'
#' @return A list with:
#'   \describe{
#'     \item{violations}{A data.frame with columns `condition`, `n`,
#'       `n_violations`, and `prop_violations`.}
#'     \item{pairwise_tests}{A data.frame of pairwise proportion test results
#'       between conditions (if more than one condition is present). Contains
#'       `cond_1`, `cond_2`, `prop_1`, `prop_2`, `statistic`, and `p.value`.
#'       `NULL` if only one condition.}
#'     \item{overall}{Named vector with `n`, `n_violations`, and
#'       `prop_violations` across all observations.}
#'   }
#'
#' @details
#' **Usage for IIA tests:** In a ranked-choice conjoint experiment, two
#' profiles from a ranked task are re-presented as a forced-choice pair. If
#' the respondent's forced-choice answer disagrees with the ranking-implied
#' preference, this constitutes an IIA violation.
#'
#' **Usage for transitivity tests:** Two profiles that share a common
#' comparison profile (either from the same task or across tasks) are
#' re-presented. If the forced-choice answer disagrees with the
#' ranking-implied transitive ordering, this constitutes a transitivity
#' violation.
#'
#' In both cases, the researcher must prepare `original_preferred` and
#' `retest_preferred` from their experimental data. These are simply logical
#' vectors indicating the direction of preference for each tested pair.
#'
#' @examples
#' # 10 respondents, some with violations
#' set.seed(42)
#' orig <- sample(c(TRUE, FALSE), 10, replace = TRUE)
#' retest <- orig
#' retest[c(3, 7)] <- !retest[c(3, 7)]  # introduce 2 violations
#' cond <- rep(c("k=2", "k=4"), each = 5)
#'
#' cj_test_consistency(orig, retest, condition = cond)
#'
#' @export
cj_test_consistency <- function(original_preferred, retest_preferred,
                                 condition = NULL) {

  if (length(original_preferred) != length(retest_preferred)) {
    stop("`original_preferred` and `retest_preferred` must have the same length")
  }

  original_preferred <- as.logical(original_preferred)
  retest_preferred <- as.logical(retest_preferred)

  # Remove NAs pairwise
  valid <- !is.na(original_preferred) & !is.na(retest_preferred)
  original_preferred <- original_preferred[valid]
  retest_preferred <- retest_preferred[valid]
  if (!is.null(condition)) condition <- condition[valid]

  violation <- original_preferred != retest_preferred

  # Overall
  overall <- c(
    n = length(violation),
    n_violations = sum(violation),
    prop_violations = mean(violation)
  )

  # Per condition
  if (is.null(condition)) {
    violations_df <- data.frame(
      condition = "all",
      n = length(violation),
      n_violations = sum(violation),
      prop_violations = mean(violation)
    )
    pairwise <- NULL
  } else {
    conds <- unique(condition)
    violations_df <- do.call("rbind", lapply(conds, function(cond) {
      idx <- condition == cond
      data.frame(
        condition = cond,
        n = sum(idx),
        n_violations = sum(violation[idx]),
        prop_violations = mean(violation[idx])
      )
    }))

    # Pairwise proportion tests
    if (length(conds) > 1) {
      pairs <- utils::combn(conds, 2, simplify = FALSE)
      pairwise <- do.call("rbind", lapply(pairs, function(pair) {
        v1 <- violations_df[violations_df$condition == pair[1], ]
        v2 <- violations_df[violations_df$condition == pair[2], ]
        pt <- stats::prop.test(
          x = c(v1$n_violations, v2$n_violations),
          n = c(v1$n, v2$n)
        )
        data.frame(
          cond_1 = pair[1],
          cond_2 = pair[2],
          prop_1 = v1$prop_violations,
          prop_2 = v2$prop_violations,
          statistic = pt$statistic,
          p.value = pt$p.value,
          row.names = NULL
        )
      }))
    } else {
      pairwise <- NULL
    }
  }

  structure(
    list(
      violations = violations_df,
      pairwise_tests = pairwise,
      overall = overall
    ),
    class = "cjrank_consistency"
  )
}


#' @export
print.cjrank_consistency <- function(x, ...) {
  cat("Preference consistency test\n")
  cat("---------------------------\n")
  cat("Overall: ", x$overall["n_violations"], "/", x$overall["n"],
      " violations (", round(100 * x$overall["prop_violations"], 1), "%)\n\n",
      sep = "")

  if (nrow(x$violations) > 1) {
    cat("By condition:\n")
    print(x$violations, row.names = FALSE)
    cat("\nPairwise proportion tests:\n")
    print(x$pairwise_tests, row.names = FALSE)
  }

  invisible(x)
}
