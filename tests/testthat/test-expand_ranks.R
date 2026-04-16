test_that("expand_ranks produces correct number of pairwise comparisons", {
  # 1 respondent, 1 task, 3 profiles => C(3,2) = 3 pairs, 2 rows each = 6 rows

  d <- data.frame(
    id = rep(1, 3),
    task = rep(1, 3),
    profile = 1:3,
    rank = c(2, 1, 3),
    party = c("Dem", "Rep", "Ind")
  )
  result <- expand_ranks(d, id = "id", round = "task",
                          profile = "profile", rank = "rank")
  expect_equal(nrow(result), 6)
  expect_true("choice" %in% names(result))

  # Each pair should have exactly one winner
  pairs <- split(result, rep(1:3, each = 2))
  for (p in pairs) {
    expect_equal(sum(p$choice), 1)
  }
})

test_that("expand_ranks respects rank ordering", {
  d <- data.frame(
    id = rep(1, 3),
    task = rep(1, 3),
    profile = 1:3,
    rank = c(3, 1, 2),  # profile 2 best, then 3, then 1
    att = c("a", "b", "c")
  )
  result <- expand_ranks(d, id = "id", round = "task",
                          profile = "profile", rank = "rank")

  # In pairwise comparison between profiles 1 and 2:
  # Profile 2 (rank 1) should beat profile 1 (rank 3)
  # Find the specific pair: consecutive rows where one is profile 1, other is 2
  for (i in seq(1, nrow(result), by = 2)) {
    pair <- result[i:(i + 1), ]
    if (setequal(pair$profile, c(1, 2))) {
      expect_equal(pair$choice[pair$profile == 2], 1)
      expect_equal(pair$choice[pair$profile == 1], 0)
      break
    }
  }
})

test_that("expand_ranks errors on missing columns", {
  d <- data.frame(id = 1, task = 1, profile = 1, rank = 1)
  expect_error(
    expand_ranks(d, id = "id", round = "task",
                  profile = "profile", rank = "missing"),
    "not found"
  )
})

test_that("expand_ranks handles multiple respondents and tasks", {
  # 2 respondents, 2 tasks, 3 profiles each
  d <- data.frame(
    id = rep(1:2, each = 6),
    task = rep(rep(1:2, each = 3), 2),
    profile = rep(1:3, 4),
    rank = rep(c(2, 1, 3), 4),
    att = sample(letters[1:3], 12, replace = TRUE)
  )
  result <- expand_ranks(d, id = "id", round = "task",
                          profile = "profile", rank = "rank")
  # 2 subjects * 2 tasks * 3 pairs * 2 rows = 24
  expect_equal(nrow(result), 24)
})
