#' The depth diagnostic: how many ranks should be pooled?
#'
#' @description Computes the three-part depth diagnostic for a ranked-choice
#'   conjoint experiment: (i) the \emph{sensitivity contrast} between AMCEs
#'   estimated from top-choice (depth-1) comparisons only and from the full
#'   rank expansion, (ii) the accompanying ratio of mean standard errors
#'   (full over top-only), and (iii) the \emph{deep-stage shrinkage ratio} on
#'   the exploded-logit (Plackett--Luce) scale: the mean absolute conditional-
#'   logit coefficient in ranking stages two and deeper over stage one.
#'
#' @param data A data.frame in long format (one row per profile), as passed to
#'   [expand_ranks()]: respondent, task, profile, and rank identifiers plus
#'   attribute columns.
#' @param formula Model formula for the AMCEs, e.g. `choice ~ party + age`.
#'   The left-hand side must be `choice` (the column created by rank
#'   expansion); the right-hand side lists the attributes.
#' @param id,round,profile,rank Character strings naming the respondent, task,
#'   profile, and rank columns, as in [expand_ranks()].
#' @param boot Integer. Number of cluster-bootstrap replicates (resampling
#'   respondents) for percentile confidence intervals. `0` (default) skips the
#'   bootstrap.
#' @param conf_level Confidence level for bootstrap intervals (default 0.95).
#' @param se_type Standard-error type for the point-estimate AMCE fits
#'   (default `"CR2"`, as in [cj_amce()]). Bootstrap replicates use a fast
#'   CR1 kernel.
#' @param seed Optional integer seed for the bootstrap.
#' @param cores Integer. Number of cores for the bootstrap via
#'   [parallel::mclapply()] (forking; ignored with a message on Windows).
#'
#' @return An object of class `cjrank_depth`: a list with `estimates` (a
#'   data.frame of the diagnostic quantities, with bootstrap intervals if
#'   `boot > 0`), `design` (K, respondents, tasks, pairs), `amce_top` and
#'   `amce_full` (the two AMCE tables, as returned by [cj_amce()]), and
#'   `boot_draws` (matrix of bootstrap replicates, or `NULL`).
#'
#' @details A ranking of \eqn{K} profiles decomposes into \eqn{K-1} nested
#'   stages (best of all \eqn{K}, best of the rest, and so on). Every expanded
#'   pairwise comparison is tagged with a \emph{depth} --- the rank of its
#'   winning profile --- so depth-1 comparisons are exactly what a top-choice
#'   task would collect, and deeper comparisons are what ranking adds. The
#'   diagnostic asks whether that addition can be trusted.
#'
#'   Interpretation requires care on two points. First, comparing AMCEs across
#'   depth strata is \emph{not} a validity test: strata condition on outcomes,
#'   and preference heterogeneity moves them even under perfectly faithful
#'   ranking. Second, heterogeneity alone pushes the deep-stage shrinkage
#'   ratio \emph{below one} (dominant attributes resolve the top of the
#'   ranking and discriminate less in later stages), so the ratio should be
#'   read against a faithful-ranking benchmark calibrated to the design and
#'   sample at hand --- see [cj_depth_benchmark()] --- rather than against 1.
#'   Genuine decay of deep ranks presents as shrinkage \emph{below} that
#'   benchmark band; the remedy is to truncate the expansion to trusted
#'   depths via `expand_ranks(..., max_depth = )`.
#'
#'   Failing to detect decay in a small sample is weak evidence of clean
#'   pooling: bands widen as the number of respondents falls. The bootstrap
#'   quantifies the sampling uncertainty of each diagnostic quantity.
#'
#' @examples
#' d <- cj_sim_ranked(n = 60, tasks = 2, k = 4, seed = 1)
#' cj_depth_diagnostic(d, choice ~ party + age, id = "id", round = "task",
#'                     profile = "profile", rank = "rank")
#'
#' @seealso [cj_depth_benchmark()], [expand_ranks()], [cj_test_consistency()]
#' @export
cj_depth_diagnostic <- function(data, formula, id, round, profile, rank,
                                boot = 0, conf_level = 0.95,
                                se_type = "CR2", seed = NULL, cores = 1L) {

  atts <- .cj_atts(formula)
  miss <- setdiff(c(id, round, profile, rank, atts), names(data))
  if (length(miss) > 0) {
    stop("Column(s) not found in data: ", paste(miss, collapse = ", "))
  }
  data <- .cj_factorise(data, atts)
  rk <- as.numeric(data[[rank]])
  K <- max(rk, na.rm = TRUE)
  if (K < 3) {
    stop("The depth diagnostic requires K >= 3 profiles per task ",
         "(no deep ranks exist at K = 2).")
  }
  f <- stats::reformulate(attr(stats::terms(formula), "term.labels"),
                          response = "choice")
  rhs <- stats::reformulate(attr(stats::terms(formula), "term.labels"))

  # --- expanded pairs with depth tags -------------------------------------
  exp_all <- expand_ranks(data, id = id, round = round,
                          profile = profile, rank = rank)
  exp_top <- exp_all[!is.na(exp_all$depth) & exp_all$depth == 1, ]

  amce_full <- cj_amce(exp_all, f, id = id, se_type = se_type)
  amce_top <- cj_amce(exp_top, f, id = id, se_type = se_type)
  bf <- amce_full[amce_full$term != "(Intercept)", ]
  bt <- amce_top[amce_top$term != "(Intercept)", ]
  bt <- bt[match(bf$term, bt$term), ]
  corr_tf <- stats::cor(bt$estimate, bf$estimate)
  se_ratio <- mean(bf$std.error) / mean(bt$std.error)

  # --- exploded-logit stages ----------------------------------------------
  ex <- .cj_explode(data, id = id, round = round, rank = rank)
  Xc <- stats::model.matrix(rhs, stats::model.frame(rhs, ex,
                                                    na.action = stats::na.pass))
  Xc <- Xc[, -1, drop = FALSE]
  s1 <- ex$.cj_stage == 1
  b_top <- .cj_clogit(Xc[s1, , drop = FALSE], ex$.cj_choice[s1],
                      ex$.cj_strat[s1])
  b_deep <- .cj_clogit(Xc[!s1, , drop = FALSE], ex$.cj_choice[!s1],
                       ex$.cj_strat[!s1])
  shrink <- mean(abs(b_deep)) / mean(abs(b_top))
  stage_corr <- stats::cor(b_top, b_deep)

  est <- data.frame(
    quantity = c("corr_top_full", "se_ratio", "shrinkage", "stage_corr"),
    estimate = c(corr_tf, se_ratio, shrink, stage_corr)
  )

  # --- cluster bootstrap ---------------------------------------------------
  boot_draws <- NULL
  if (boot > 0) {
    Xe <- stats::model.matrix(rhs, stats::model.frame(rhs, exp_all,
                                                      na.action = stats::na.pass))
    lp <- list(X = Xe, y = as.numeric(exp_all$choice), depth = exp_all$depth)
    cl <- list(X = Xc, y = ex$.cj_choice, depth = ex$.cj_stage)
    subj_lp <- as.character(exp_all[[id]])
    subj_cl <- as.character(ex[[id]])
    strat_cl <- ex$.cj_strat
    lp_idx <- split(seq_along(subj_lp), subj_lp)
    cl_idx <- split(seq_along(subj_cl), subj_cl)
    subjects <- names(lp_idx)
    lp_len <- lengths(lp_idx)
    cl_len <- stats::setNames(integer(length(subjects)), subjects)
    cl_len[names(cl_idx)] <- lengths(cl_idx)

    one_draw <- function(b) {
      ids <- sample(subjects, length(subjects), replace = TRUE)
      rows_lp <- unlist(lp_idx[ids], use.names = FALSE)
      clust <- rep(seq_along(ids), lp_len[ids])
      rows_cl <- unlist(cl_idx[ids], use.names = FALSE)
      strat_new <- paste0(rep(seq_along(ids), cl_len[ids]), "\r",
                          strat_cl[rows_cl])
      tryCatch(.cj_diag_quantities(lp, cl, rows_lp, clust, rows_cl, strat_new),
               error = function(e) rep(NA_real_, 4))
    }
    if (!is.null(seed)) set.seed(seed)
    if (cores > 1L && .Platform$OS.type != "unix") {
      message("Parallel bootstrap requires forking; using a single core.")
      cores <- 1L
    }
    draws <- if (cores > 1L) {
      parallel::mclapply(seq_len(boot), function(b) one_draw(b),
                         mc.cores = cores, mc.set.seed = TRUE)
    } else {
      lapply(seq_len(boot), one_draw)
    }
    ok <- vapply(draws, function(d) is.numeric(d) && length(d) == 4,
                 logical(1))
    boot_draws <- do.call("rbind", draws[ok])
    colnames(boot_draws) <- est$quantity
    a <- (1 - conf_level) / 2
    qs <- apply(boot_draws, 2, stats::quantile, probs = c(a, 1 - a),
                na.rm = TRUE)
    est$conf.low <- qs[1, ]
    est$conf.high <- qs[2, ]
  }

  structure(
    list(
      estimates = est,
      design = c(K = K,
                 respondents = length(unique(data[[id]])),
                 tasks = length(unique(data[[round]])),
                 pairs = nrow(exp_all) / 2),
      amce_top = amce_top,
      amce_full = amce_full,
      boot_draws = boot_draws,
      conf_level = conf_level
    ),
    class = "cjrank_depth"
  )
}


#' @export
print.cjrank_depth <- function(x, digits = 3, ...) {
  d <- x$design
  cat("Depth diagnostic (K = ", d["K"], ", ", d["respondents"],
      " respondents, ", d["tasks"], " tasks, ", d["pairs"],
      " expanded pairs)\n", sep = "")
  cat(strrep("-", 62), "\n", sep = "")
  labs <- c(corr_top_full = "Corr(top-only, full) AMCEs",
            se_ratio = "SE ratio (full / top-only)",
            shrinkage = "Deep-stage shrinkage ratio",
            stage_corr = "Stage coefficient correlation")
  for (i in seq_len(nrow(x$estimates))) {
    row <- x$estimates[i, ]
    ci <- if (!is.null(row$conf.low)) {
      sprintf("  [%.*f, %.*f]", digits, row$conf.low, digits, row$conf.high)
    } else ""
    cat(sprintf("%-31s %.*f%s\n", labs[row$quantity], digits, row$estimate, ci))
  }
  cat("\nHeterogeneity alone pushes the shrinkage ratio below 1: read it\n")
  cat("against a faithful-ranking benchmark from cj_depth_benchmark().\n")
  cat("If decay is indicated, truncate via expand_ranks(max_depth = ).\n")
  invisible(x)
}


#' Simulated faithful-ranking benchmark for the depth diagnostic
#'
#' @description Calibrates a mixed Plackett--Luce model to the data's own
#'   \emph{stage-1} choices (the top choice of each vignette --- the stratum
#'   every design trusts), then simulates the sampling distribution of the
#'   depth diagnostic under \emph{perfectly faithful ranking} at the same
#'   \eqn{N}, \eqn{J}, and \eqn{K}. Observed diagnostic values are read
#'   against the resulting benchmark band: shrinkage \emph{below} the band
#'   indicates deep-rank decay that heterogeneity cannot explain.
#'
#' @inheritParams cj_depth_diagnostic
#' @param types Optional character string naming a respondent-level column
#'   (constant within respondent) that captures major preference
#'   heterogeneity, e.g. partisanship. Stage-1 utilities are calibrated
#'   separately by type and mixed at the observed shares. If `NULL`, a
#'   homogeneous benchmark is used, which centres near 1 and is therefore
#'   \emph{more} likely to flag decay in genuinely heterogeneous samples.
#' @param n_sims Number of simulated faithful experiments (default 200).
#' @param gamma Stagewise noise-inflation parameter: the Gumbel noise scale
#'   at ranking stage \eqn{d} is \eqn{1 + \gamma(d-1)}. The default `0` is
#'   faithful ranking (the benchmark); positive values simulate decay of
#'   known size, e.g. to gauge the diagnostic's power at the design's
#'   dimensions before fielding.
#' @param quantiles Band quantiles (default `c(0.025, 0.975)`).
#' @param diagnostic Optional `cjrank_depth` object for the same data (from
#'   [cj_depth_diagnostic()]), to avoid recomputing the observed values.
#'
#' @return An object of class `cjrank_depth_benchmark`: a list with `band`
#'   (a data.frame of simulated means and band quantiles per quantity),
#'   `observed` (observed values with their percentile within the simulated
#'   distribution), `draws` (matrix of simulated diagnostics), `calibration`
#'   (type coefficients and weights), and `design`.
#'
#' @details The calibration estimates a conditional logit of the stage-1
#'   choice on the attributes, separately by `types` group, and simulates
#'   rankings by sequential Gumbel-max choice (exactly the Plackett--Luce
#'   model, which satisfies faithful ranking and pairwise independence by
#'   construction). Attributes are drawn independently and uniformly over
#'   the observed levels; if your design uses weighted or constrained
#'   randomization, the band is approximate. Discrete type structures
#'   understate continuous taste heterogeneity, so the sensitivity
#'   correlation's band is typically too narrow; the shrinkage ratio is the
#'   quantity this benchmark adjudicates.
#'
#' @examples
#' \donttest{
#' d <- cj_sim_ranked(n = 80, tasks = 2, k = 4, seed = 1)
#' bench <- cj_depth_benchmark(d, choice ~ party + age, id = "id",
#'                             round = "task", profile = "profile",
#'                             rank = "rank", types = "group", n_sims = 25)
#' bench
#' }
#'
#' @seealso [cj_depth_diagnostic()]
#' @export
cj_depth_benchmark <- function(data, formula, id, round, profile, rank,
                               types = NULL, n_sims = 200, gamma = 0,
                               quantiles = c(0.025, 0.975), seed = NULL,
                               cores = 1L, diagnostic = NULL) {

  atts <- .cj_atts(formula)
  miss <- setdiff(c(id, round, profile, rank, atts, types), names(data))
  if (length(miss) > 0) {
    stop("Column(s) not found in data: ", paste(miss, collapse = ", "))
  }
  data <- .cj_factorise(data, atts)
  rhs <- stats::reformulate(attr(stats::terms(formula), "term.labels"))

  rk <- as.numeric(data[[rank]])
  K <- max(rk, na.rm = TRUE)
  if (K < 3) stop("The benchmark requires K >= 3 profiles per task.")
  n_per_task <- table(paste0(data[[id]], "\r", data[[round]]))
  if (length(unique(n_per_task)) > 1) {
    stop("All tasks must display the same number of profiles; ",
         "filter the data to a single K before benchmarking.")
  }
  N <- length(unique(data[[id]]))
  J <- round(nrow(data) / (N * K))

  # --- calibrate stage-1 utilities ----------------------------------------
  ex <- .cj_explode(data, id = id, round = round, rank = rank)
  s1 <- ex$.cj_stage == 1
  ex1 <- ex[s1, , drop = FALSE]
  X1 <- stats::model.matrix(rhs, stats::model.frame(rhs, ex1,
                                                    na.action = stats::na.pass))
  X1 <- X1[, -1, drop = FALSE]

  if (is.null(types)) {
    message("No `types` supplied: using a homogeneous benchmark, which is ",
            "more likely to flag decay when preferences are heterogeneous. ",
            "Supplying a grouping such as partisanship sharpens the band.")
    B <- matrix(.cj_clogit(X1, ex1$.cj_choice, ex1$.cj_strat),
                ncol = 1, dimnames = list(colnames(X1), "pooled"))
    w_types <- 1
  } else {
    tvals <- ex1[[types]]
    keep <- !is.na(tvals)
    tl <- sort(unique(as.character(tvals[keep])))
    B <- matrix(NA_real_, ncol(X1), length(tl),
                dimnames = list(colnames(X1), tl))
    for (t in tl) {
      sel <- keep & as.character(tvals) == t
      B[, t] <- .cj_clogit(X1[sel, , drop = FALSE], ex1$.cj_choice[sel],
                           ex1$.cj_strat[sel])
    }
    if (anyNA(B)) {
      stop("Stage-1 calibration failed for at least one `types` group ",
           "(too few respondents?). Use coarser groups.")
    }
    subj_types <- tapply(as.character(data[[types]]), data[[id]],
                         function(v) v[1])
    subj_types <- subj_types[!is.na(subj_types)]
    w_types <- as.numeric(table(factor(subj_types, levels = tl)))
    w_types <- w_types / sum(w_types)
  }
  lvls <- lapply(data[atts], function(col) levels(as.factor(col)))

  # --- simulate ------------------------------------------------------------
  if (!is.null(seed)) set.seed(seed)
  if (cores > 1L && .Platform$OS.type != "unix") {
    message("Parallel simulation requires forking; using a single core.")
    cores <- 1L
  }
  one_sim <- function(s) {
    tryCatch(.cj_pl_sim(N, J, K, B, w_types, lvls, rhs, gamma = gamma),
             error = function(e) rep(NA_real_, 4))
  }
  draws <- if (cores > 1L) {
    parallel::mclapply(seq_len(n_sims), one_sim, mc.cores = cores,
                       mc.set.seed = TRUE)
  } else {
    lapply(seq_len(n_sims), one_sim)
  }
  M <- do.call("rbind", draws)
  colnames(M) <- c("corr_top_full", "se_ratio", "shrinkage", "stage_corr")

  band <- data.frame(
    quantity = colnames(M),
    mean = colMeans(M, na.rm = TRUE),
    lower = apply(M, 2, stats::quantile, probs = quantiles[1], na.rm = TRUE),
    upper = apply(M, 2, stats::quantile, probs = quantiles[2], na.rm = TRUE),
    row.names = NULL
  )

  # --- observed values -----------------------------------------------------
  if (is.null(diagnostic)) {
    diagnostic <- cj_depth_diagnostic(data, formula, id = id, round = round,
                                      profile = profile, rank = rank)
  }
  obs <- diagnostic$estimates[, c("quantity", "estimate")]
  obs$percentile <- vapply(seq_len(nrow(obs)), function(i) {
    col <- M[, obs$quantity[i]]
    100 * mean(col <= obs$estimate[i], na.rm = TRUE)
  }, numeric(1))

  structure(
    list(band = band, observed = obs, draws = M,
         calibration = list(coefficients = B, weights = w_types,
                            types = types, gamma = gamma),
         design = c(K = K, respondents = N, tasks = J, n_sims = n_sims),
         quantiles = quantiles),
    class = "cjrank_depth_benchmark"
  )
}


#' @export
print.cjrank_depth_benchmark <- function(x, digits = 3, ...) {
  d <- x$design
  g <- x$calibration$gamma
  cat("Faithful-ranking benchmark (K = ", d["K"], ", N = ",
      d["respondents"], ", J = ", d["tasks"], ", ", d["n_sims"],
      " simulations", if (g > 0) paste0(", gamma = ", g), ")\n", sep = "")
  if (is.null(x$calibration$types)) {
    cat("Calibration: homogeneous (no `types` supplied)\n")
  } else {
    cat("Calibration: ", ncol(x$calibration$coefficients),
        " types by '", x$calibration$types, "'\n", sep = "")
  }
  cat(strrep("-", 66), "\n", sep = "")
  labs <- c(corr_top_full = "Corr(top, full)",
            se_ratio = "SE ratio",
            shrinkage = "Shrinkage",
            stage_corr = "Stage corr.")
  cat(sprintf("%-16s %10s %20s %10s %6s\n",
              "quantity", "observed", "benchmark band", "mean", "pctl"))
  for (i in seq_len(nrow(x$band))) {
    b <- x$band[i, ]
    o <- x$observed[x$observed$quantity == b$quantity, ]
    cat(sprintf("%-16s %10.*f    [%.*f, %.*f] %10.*f %5.0f%%\n",
                labs[b$quantity], digits, o$estimate, digits, b$lower,
                digits, b$upper, digits, b$mean, o$percentile))
  }
  sh_o <- x$observed$estimate[x$observed$quantity == "shrinkage"]
  sh_lo <- x$band$lower[x$band$quantity == "shrinkage"]
  cat("\n")
  if (!is.na(sh_o) && !is.na(sh_lo) && sh_o < sh_lo) {
    cat("Observed shrinkage falls BELOW the faithful-ranking band:\n")
    cat("deep-rank decay is indicated. Consider truncating the expansion\n")
    cat("(expand_ranks(max_depth = )) or reducing K in future waves.\n")
  } else {
    cat("Observed shrinkage lies within the faithful-ranking band: no\n")
    cat("evidence of deep-rank decay. Note that with few respondents the\n")
    cat("band is wide, so absence of evidence is weak evidence of absence.\n")
  }
  invisible(x)
}


#' Simulate a small ranked-choice conjoint example
#'
#' @description Generates a toy long-format ranked-choice conjoint dataset
#'   from a two-type Plackett--Luce model. Used in examples and tests.
#'
#' @param n Number of respondents.
#' @param tasks Tasks per respondent.
#' @param k Profiles per task.
#' @param gamma Stagewise noise inflation (0 = faithful ranking).
#' @param seed Optional seed.
#'
#' @return A long-format data.frame with columns `id`, `task`, `profile`,
#'   `rank`, `party`, `age`, and `group` (the respondent's latent type).
#'
#' @export
cj_sim_ranked <- function(n = 100, tasks = 3, k = 4, gamma = 0,
                            seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  parties <- c("Dem", "Ind", "Rep")
  ages <- c("35", "50", "65")
  G <- n * tasks
  d <- data.frame(
    id = rep(seq_len(n), each = tasks * k),
    task = rep(rep(seq_len(tasks), each = k), n),
    profile = rep(seq_len(k), n * tasks),
    party = sample(parties, n * tasks * k, replace = TRUE),
    age = sample(ages, n * tasks * k, replace = TRUE)
  )
  grp <- sample(c("L", "R"), n, replace = TRUE)
  d$group <- grp[d$id]
  u_party <- ifelse(d$group == "L",
                    c(Dem = 1.2, Ind = 0, Rep = -1.2)[d$party],
                    c(Dem = -1, Ind = 0, Rep = 1.1)[d$party])
  u_age <- c("35" = 0.2, "50" = 0.3, "65" = 0)[d$age]
  V <- u_party + u_age
  Vm <- matrix(V, nrow = G, ncol = k, byrow = TRUE)
  ranks <- matrix(0L, G, k)
  alive <- matrix(TRUE, G, k)
  for (dd in seq_len(k - 1)) {
    lam <- 1 + gamma * (dd - 1)
    score <- Vm / lam - log(-log(matrix(stats::runif(G * k), G, k)))
    score[!alive] <- -Inf
    wcol <- max.col(score)
    ranks[cbind(seq_len(G), wcol)] <- dd
    alive[cbind(seq_len(G), wcol)] <- FALSE
  }
  ranks[alive] <- k
  d$rank <- as.integer(t(ranks))
  d
}
