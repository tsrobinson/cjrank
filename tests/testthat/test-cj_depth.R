test_that("expand_ranks tags pair depth correctly", {
  # K = 4, ranks: profile 1 -> rank 2, profile 2 -> rank 1,
  # profile 3 -> rank 4, profile 4 -> rank 3
  d <- data.frame(
    id = rep(1, 4), task = rep(1, 4), profile = 1:4,
    rank = c(2, 1, 4, 3), att = letters[1:4]
  )
  res <- expand_ranks(d, id = "id", round = "task",
                      profile = "profile", rank = "rank")
  expect_true("depth" %in% names(res))
  expect_equal(nrow(res), 12)  # C(4,2) = 6 pairs x 2 rows

  # depth = min(rank in pair): pairs (1,2)->1, (1,3)->2, (1,4)->2,
  # (2,3)->1, (2,4)->1, (3,4)->3
  pair_depth <- res$depth[seq(1, 12, by = 2)]
  expect_setequal(pair_depth, c(1, 2, 2, 1, 1, 3))
  expect_equal(sum(pair_depth == 1), 3)  # K-1 pairs won by rank 1
  expect_equal(sum(pair_depth == 2), 2)
  expect_equal(sum(pair_depth == 3), 1)

  # every pair's two rows share a depth, and winner has lower rank
  for (i in seq(1, 12, by = 2)) {
    pair <- res[i:(i + 1), ]
    expect_equal(pair$depth[1], pair$depth[2])
    expect_equal(pair$depth[1], min(pair$rank))
    expect_equal(pair$rank[pair$choice == 1], min(pair$rank))
  }
})

test_that("expand_ranks max_depth truncates the expansion", {
  d <- data.frame(
    id = rep(1, 4), task = rep(1, 4), profile = 1:4,
    rank = c(2, 1, 4, 3)
  )
  full <- expand_ranks(d, id = "id", round = "task",
                       profile = "profile", rank = "rank")
  d2 <- expand_ranks(d, id = "id", round = "task",
                     profile = "profile", rank = "rank", max_depth = 2)
  d1 <- expand_ranks(d, id = "id", round = "task",
                     profile = "profile", rank = "rank", max_depth = 1)
  expect_equal(nrow(full), 12)
  expect_equal(nrow(d2), 10)  # 3 depth-1 + 2 depth-2 pairs
  expect_equal(nrow(d1), 6)   # 3 depth-1 pairs
  expect_true(all(d2$depth <= 2))
  expect_true(all(d1$depth == 1))
})

test_that("expand_ranks handles missing ranks (NA depth; dropped if truncated)", {
  d <- data.frame(
    id = rep(1, 3), task = rep(1, 3), profile = 1:3,
    rank = c(1, 2, NA)
  )
  res <- expand_ranks(d, id = "id", round = "task",
                      profile = "profile", rank = "rank")
  # pairs involving profile 3 have NA depth and NA choice
  na_pairs <- res[is.na(res$depth), ]
  expect_equal(nrow(na_pairs), 4)
  expect_true(all(is.na(na_pairs$choice)))
  # complete pair (1,2) has depth 1
  expect_equal(res$depth[!is.na(res$depth)], rep(1, 2))
  # truncation drops NA-depth pairs
  tr <- expand_ranks(d, id = "id", round = "task",
                     profile = "profile", rank = "rank", max_depth = 2)
  expect_equal(nrow(tr), 2)
})

test_that("cj_sim_ranked produces valid rankings", {
  d <- cj_sim_ranked(n = 20, tasks = 3, k = 5, seed = 7)
  expect_equal(nrow(d), 20 * 3 * 5)
  ok <- tapply(d$rank, paste(d$id, d$task), function(r) setequal(r, 1:5))
  expect_true(all(ok))
  expect_true(all(d$group %in% c("L", "R")))
})

test_that("cj_depth_diagnostic returns sane structure and values", {
  d <- cj_sim_ranked(n = 120, tasks = 2, k = 4, seed = 42)
  out <- cj_depth_diagnostic(d, choice ~ party + age, id = "id",
                             round = "task", profile = "profile",
                             rank = "rank")
  expect_s3_class(out, "cjrank_depth")
  expect_equal(out$estimates$quantity,
               c("corr_top_full", "se_ratio", "shrinkage", "stage_corr"))
  est <- setNames(out$estimates$estimate, out$estimates$quantity)
  expect_true(est["se_ratio"] > 0.4 && est["se_ratio"] < 1)
  expect_true(est["shrinkage"] > 0.4 && est["shrinkage"] < 1.5)
  expect_true(est["corr_top_full"] > 0.6)
  expect_equal(unname(out$design["K"]), 4)
  expect_equal(unname(out$design["respondents"]), 120)
  expect_output(print(out), "Depth diagnostic")
})

test_that("cj_depth_diagnostic errors on K = 2 and missing columns", {
  d <- cj_sim_ranked(n = 10, tasks = 2, k = 2, seed = 1)
  expect_error(
    cj_depth_diagnostic(d, choice ~ party + age, id = "id", round = "task",
                        profile = "profile", rank = "rank"),
    "K >= 3"
  )
  d4 <- cj_sim_ranked(n = 10, tasks = 2, k = 4, seed = 1)
  expect_error(
    cj_depth_diagnostic(d4, choice ~ party + wrong, id = "id",
                        round = "task", profile = "profile", rank = "rank"),
    "not found"
  )
})

test_that("cj_depth_diagnostic bootstrap returns intervals", {
  d <- cj_sim_ranked(n = 60, tasks = 2, k = 3, seed = 3)
  out <- cj_depth_diagnostic(d, choice ~ party + age, id = "id",
                             round = "task", profile = "profile",
                             rank = "rank", boot = 8, seed = 11)
  expect_true(all(c("conf.low", "conf.high") %in% names(out$estimates)))
  expect_true(all(is.finite(out$estimates$conf.low)))
  expect_true(all(out$estimates$conf.low <= out$estimates$conf.high))
  expect_equal(nrow(out$boot_draws), 8)
})

test_that("internal clogit matches survival::clogit", {
  skip_if_not_installed("survival")
  library(survival)
  d <- cj_sim_ranked(n = 60, tasks = 2, k = 4, seed = 5)
  ex <- cjrank:::.cj_explode(d, id = "id", round = "task", rank = "rank")
  ex$party <- as.factor(ex$party)
  ex$age <- as.factor(ex$age)
  X <- stats::model.matrix(~ party + age, ex)[, -1]
  b1 <- cjrank:::.cj_clogit(X, ex$.cj_choice, ex$.cj_strat)
  m <- survival::clogit(
    .cj_choice ~ party + age + strata(.cj_strat), data = ex
  )
  expect_equal(unname(b1), unname(coef(m)), tolerance = 1e-4)
})

test_that("internal CR1 LPM matches estimatr stata SEs", {
  d <- cj_sim_ranked(n = 50, tasks = 2, k = 3, seed = 9)
  ee <- expand_ranks(d, id = "id", round = "task", profile = "profile",
                     rank = "rank")
  ee$party <- as.factor(ee$party)
  ee$age <- as.factor(ee$age)
  X <- stats::model.matrix(~ party + age, ee)
  f <- cjrank:::.cj_lpm_cr1(X, ee$choice, ee$id)
  m <- estimatr::lm_robust(choice ~ party + age, data = ee,
                           clusters = id, se_type = "stata")
  expect_equal(unname(f$coef), unname(coef(m)), tolerance = 1e-8)
  expect_equal(unname(f$se), unname(m$std.error), tolerance = 1e-6)
})

test_that("cj_depth_benchmark covers faithful data and flags heavy decay", {
  d0 <- cj_sim_ranked(n = 100, tasks = 2, k = 4, seed = 21)
  b0 <- cj_depth_benchmark(d0, choice ~ party + age, id = "id",
                           round = "task", profile = "profile",
                           rank = "rank", types = "group", n_sims = 20,
                           seed = 22)
  expect_s3_class(b0, "cjrank_depth_benchmark")
  sh_band <- b0$band[b0$band$quantity == "shrinkage", ]
  sh_obs <- b0$observed$estimate[b0$observed$quantity == "shrinkage"]
  expect_true(sh_band$lower < sh_band$upper)
  # faithful data: observed shrinkage should not fall clearly below the band
  expect_gt(sh_obs, sh_band$lower - 0.1)

  # heavy stagewise decay: observed shrinkage falls below the faithful band
  d1 <- cj_sim_ranked(n = 100, tasks = 2, k = 4, gamma = 1.5, seed = 23)
  diag1 <- cj_depth_diagnostic(d1, choice ~ party + age, id = "id",
                               round = "task", profile = "profile",
                               rank = "rank")
  b1 <- cj_depth_benchmark(d1, choice ~ party + age, id = "id",
                           round = "task", profile = "profile",
                           rank = "rank", types = "group", n_sims = 20,
                           seed = 24, diagnostic = diag1)
  sh_band1 <- b1$band[b1$band$quantity == "shrinkage", ]
  sh_obs1 <- b1$observed$estimate[b1$observed$quantity == "shrinkage"]
  expect_lt(sh_obs1, sh_band1$lower)
  expect_output(print(b1), "BELOW the faithful-ranking band")
})

test_that("cj_depth_benchmark homogeneous fallback messages", {
  d <- cj_sim_ranked(n = 60, tasks = 2, k = 3, seed = 31)
  expect_message(
    cj_depth_benchmark(d, choice ~ party + age, id = "id", round = "task",
                       profile = "profile", rank = "rank", n_sims = 5,
                       seed = 32),
    "homogeneous"
  )
})

test_that("cj_test_consistency depth/adjacency breakouts are correct", {
  orig <- rep(TRUE, 12)
  retest <- rep(TRUE, 12)
  retest[c(6, 9, 10, 12)] <- FALSE  # 1 violation at depth 2, 3 at depth 3
  dep <- rep(c(1, 2, 3), each = 4)
  adj <- rep(c(TRUE, FALSE), 6)

  out <- cj_test_consistency(orig, retest, depth = dep, adjacent = adj)
  expect_false(is.null(out$by_depth))
  expect_false(is.null(out$by_adjacency))
  expect_false(is.null(out$trend_tests))

  bd <- out$by_depth
  expect_equal(bd$n, c(4, 4, 4))
  expect_equal(bd$n_violations, c(0, 1, 3))
  expect_equal(bd$prop_violations, c(0, 0.25, 0.75))
  expect_true(all(c("depth only", "adjacency + depth") %in%
                    out$trend_tests$model))

  # backwards compatibility: no new args -> NULL breakouts
  out0 <- cj_test_consistency(orig, retest)
  expect_null(out0$by_depth)
  expect_null(out0$by_adjacency)
  expect_null(out0$trend_tests)
})
