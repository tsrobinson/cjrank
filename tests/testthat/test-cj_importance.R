test_that("cj_boot_importance returns expected structure", {
  set.seed(42)
  d <- data.frame(
    choice = sample(0:1, 200, replace = TRUE),
    party = sample(c("Dem", "Rep", "Ind"), 200, replace = TRUE),
    age = sample(c("30", "50", "70"), 200, replace = TRUE),
    id = rep(1:20, each = 10)
  )

  result <- cj_boot_importance(d, choice ~ party + age, id = "id", B = 50)

  expect_true(is.data.frame(result))
  expect_true(all(c("attribute", "importance", "std.error") %in% names(result)))
  expect_equal(nrow(result), 2)  # party and age
  expect_true(is.numeric(result$importance))
  expect_true(is.numeric(result$std.error))
  expect_true(all(result$importance > 0))
  # Importance should sum to ~100 (it's percentage-based)
  expect_true(abs(sum(result$importance) - 100) < 5)
})

test_that("cj_boot_importance handles sparse bootstrap samples", {
  # Small dataset where some bootstrap samples may drop factor levels
  set.seed(99)
  d <- data.frame(
    choice = c(1, 0, 1, 0, 1, 0, 1, 0, 1, 0,
               0, 1, 0, 1, 0, 1, 0, 1, 0, 1),
    party = rep(c("Dem", "Rep"), 10),
    age = rep(c("30", "50"), 10),
    id = rep(1:5, each = 4)
  )

  # Should not error even with small data
  result <- cj_boot_importance(d, choice ~ party + age, id = "id", B = 20)
  expect_true(is.data.frame(result))
  expect_true(is.numeric(result$importance))
})
