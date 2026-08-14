#' Test consistency of pairwise preferences (IIA / transitivity)
#'
#' @description Tests whether pairwise preferences implied by an original
#'   ranking are consistent with preferences expressed in a separate retest
#'   task. This general framework covers both IIA tests (re-presenting a subset
#'   from the same ranked task) and transitivity tests (re-presenting profiles
#'   from different tasks or comparing implied transitive orderings).
#'   Optionally breaks violation rates out by the probed pair's rank
#'   \emph{depth} and \emph{adjacency}, and tests whether depth predicts
#'   violations beyond adjacency.
#'
#' @param original_preferred Logical or numeric vector. `TRUE` (or `1`) if
#'   profile 1 was preferred over profile 2 in the original task (i.e., had a
#'   lower rank).
#' @param retest_preferred Logical or numeric vector. `TRUE` (or `1`) if
#'   profile 1 was preferred over profile 2 in the retest task.
#' @param condition Optional vector identifying experimental conditions. If
#'   supplied, violation rates and pairwise proportion tests are computed per
#'   condition.
#' @param depth Optional numeric vector: the depth of each probed pair in the
#'   original ranking, i.e. the better (smaller) of the two profiles' original
#'   ranks. Enables the by-depth breakout and trend tests.
#' @param adjacent Optional logical vector: `TRUE` if the two probed profiles
#'   occupied consecutive positions in the original ranking. Under a
#'   random-utility model, adjacently ranked profiles have the closest latent
#'   utilities, so reversals concentrate there even when ranking is faithful;
#'   controlling for adjacency separates that benign near-indifference pattern
#'   from genuine depth decay.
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
#'     \item{by_depth}{Violation rates by probed-pair depth (and condition,
#'       if supplied), with 95\% confidence intervals. `NULL` unless `depth`
#'       is supplied.}
#'     \item{by_adjacency}{Violation rates for adjacent versus non-adjacent
#'       probed pairs. `NULL` unless `adjacent` is supplied.}
#'     \item{trend_tests}{Logistic regressions of the violation indicator on
#'       depth, without and (if `adjacent` is supplied) with an adjacency
#'       control, per condition and pooled. A depth effect that survives the
#'       adjacency control indicates genuine deep-rank decay. `NULL` unless
#'       `depth` is supplied.}
#'   }
#'
#' @details
#' **Usage for IIA tests:** In a ranked-choice conjoint experiment, two
#' profiles from a ranked task are re-presented alongside a new profile and
#' re-ranked. If the relative order of the two originals is not preserved,
#' this constitutes an IIA violation.
#'
#' **Usage for transitivity tests:** Two profiles from a ranked task are
#' re-presented as a forced-choice pair. If the forced-choice answer disagrees
#' with the ranking-implied preference, this constitutes a violation of
#' faithful ranking.
#'
#' In both cases, the researcher must prepare `original_preferred` and
#' `retest_preferred` from their experimental data. These are simply logical
#' vectors indicating the direction of preference for each tested pair.
#'
#' Interpreting the breakouts: a violation rate that rises with depth is not
#' by itself evidence of decay, because deeper probed pairs are
#' disproportionately \emph{adjacent} (near-indifferent). The trend tests
#' therefore report the depth coefficient both without and with the adjacency
#' control; only a depth effect that survives the control locates genuine
#' deep-rank decay.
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
#' # With depth and adjacency breakouts
#' dep <- sample(1:3, 10, replace = TRUE)
#' adj <- sample(c(TRUE, FALSE), 10, replace = TRUE)
#' cj_test_consistency(orig, retest, depth = dep, adjacent = adj)
#'
#' @export
cj_test_consistency <- function(original_preferred, retest_preferred,
                                 condition = NULL, depth = NULL,
                                 adjacent = NULL) {

  if (length(original_preferred) != length(retest_preferred)) {
    stop("`original_preferred` and `retest_preferred` must have the same length")
  }
  for (arg in c("condition", "depth", "adjacent")) {
    v <- get(arg)
    if (!is.null(v) && length(v) != length(original_preferred)) {
      stop("`", arg, "` must have the same length as `original_preferred`")
    }
  }

  original_preferred <- as.logical(original_preferred)
  retest_preferred <- as.logical(retest_preferred)

  # Remove NAs pairwise
  valid <- !is.na(original_preferred) & !is.na(retest_preferred)
  original_preferred <- original_preferred[valid]
  retest_preferred <- retest_preferred[valid]
  if (!is.null(condition)) condition <- condition[valid]
  if (!is.null(depth)) depth <- as.numeric(depth)[valid]
  if (!is.null(adjacent)) adjacent <- as.logical(adjacent)[valid]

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

  # Rate table with binomial CIs for an arbitrary grouping
  rate_table <- function(group, group_name) {
    ok <- !is.na(group)
    gg <- group[ok]; vv <- violation[ok]
    cc <- if (is.null(condition)) rep("all", sum(ok)) else condition[ok]
    cells <- unique(data.frame(condition = cc, g = gg,
                               stringsAsFactors = FALSE))
    cells <- cells[order(cells$condition, cells$g), , drop = FALSE]
    out <- do.call("rbind", lapply(seq_len(nrow(cells)), function(i) {
      idx <- cc == cells$condition[i] & gg == cells$g[i]
      n <- sum(idx); x <- sum(vv[idx])
      ci <- if (n > 0) {
        suppressWarnings(stats::prop.test(x, n)$conf.int)
      } else c(NA, NA)
      data.frame(condition = cells$condition[i], g = cells$g[i], n = n,
                 n_violations = x, prop_violations = x / n,
                 conf.low = ci[1], conf.high = ci[2], row.names = NULL)
    }))
    names(out)[names(out) == "g"] <- group_name
    out
  }

  by_depth <- if (!is.null(depth)) rate_table(depth, "depth") else NULL
  by_adjacency <- if (!is.null(adjacent)) {
    rate_table(ifelse(adjacent, "adjacent", "non-adjacent"), "pair_type")
  } else NULL

  # Logistic trend tests: depth without / with adjacency control
  trend_tests <- NULL
  if (!is.null(depth)) {
    run_trends <- function(idx, cond_label) {
      dd <- depth[idx]; vv <- violation[idx]
      if (length(unique(dd[!is.na(dd)])) < 2) return(NULL)
      rows <- list()
      m1 <- tryCatch(stats::glm(vv ~ dd, family = stats::binomial()),
                     error = function(e) NULL)
      if (!is.null(m1)) {
        s <- summary(m1)$coefficients
        rows[[1]] <- data.frame(condition = cond_label, model = "depth only",
                                term = "depth", estimate = s["dd", 1],
                                std.error = s["dd", 2], p.value = s["dd", 4],
                                row.names = NULL)
      }
      if (!is.null(adjacent)) {
        aa <- adjacent[idx]
        if (length(unique(aa[!is.na(aa)])) == 2) {
          m2 <- tryCatch(stats::glm(vv ~ aa + dd, family = stats::binomial()),
                         error = function(e) NULL)
          if (!is.null(m2)) {
            s <- summary(m2)$coefficients
            rows[[2]] <- data.frame(
              condition = rep(cond_label, 2),
              model = rep("adjacency + depth", 2),
              term = c("adjacent", "depth"),
              estimate = c(s["aaTRUE", 1], s["dd", 1]),
              std.error = c(s["aaTRUE", 2], s["dd", 2]),
              p.value = c(s["aaTRUE", 4], s["dd", 4]),
              row.names = NULL)
          }
        }
      }
      do.call("rbind", rows)
    }
    pieces <- list()
    if (!is.null(condition) && length(unique(condition)) > 1) {
      for (cond in unique(condition)) {
        pieces[[length(pieces) + 1]] <-
          run_trends(condition == cond, as.character(cond))
      }
      pieces[[length(pieces) + 1]] <-
        run_trends(rep(TRUE, length(violation)), "pooled")
    } else {
      pieces[[1]] <- run_trends(rep(TRUE, length(violation)), "all")
    }
    trend_tests <- do.call("rbind", pieces)
  }

  structure(
    list(
      violations = violations_df,
      pairwise_tests = pairwise,
      overall = overall,
      by_depth = by_depth,
      by_adjacency = by_adjacency,
      trend_tests = trend_tests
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

  if (!is.null(x$by_adjacency)) {
    cat("\nAdjacent vs non-adjacent probed pairs:\n")
    print(x$by_adjacency, row.names = FALSE, digits = 3)
  }
  if (!is.null(x$by_depth)) {
    cat("\nBy depth of probed pair:\n")
    print(x$by_depth, row.names = FALSE, digits = 3)
  }
  if (!is.null(x$trend_tests)) {
    cat("\nLogistic trend tests (violation ~ depth [+ adjacency]):\n")
    print(x$trend_tests, row.names = FALSE, digits = 3)
    if (any(x$trend_tests$model == "adjacency + depth")) {
      cat("\nA depth effect that survives the adjacency control indicates\n")
      cat("genuine deep-rank decay (near-indifference alone concentrates\n")
      cat("reversals on adjacent pairs at any depth).\n")
    }
  }

  invisible(x)
}
