test_that("cj_test_consistency computes violation rates correctly", {
  orig <- c(TRUE, TRUE, FALSE, TRUE, FALSE)
  retest <- c(TRUE, FALSE, FALSE, TRUE, TRUE)  # violations at positions 2, 5

  result <- cj_test_consistency(orig, retest)

  expect_equal(result$overall["n_violations"], c(n_violations = 2))
  expect_equal(result$overall["prop_violations"], c(prop_violations = 0.4))
})

test_that("cj_test_consistency handles conditions", {
  orig <- c(TRUE, TRUE, FALSE, TRUE)
  retest <- c(TRUE, FALSE, FALSE, FALSE)  # violations at 2, 4
  cond <- c("A", "A", "B", "B")

  result <- cj_test_consistency(orig, retest, condition = cond)

  expect_equal(nrow(result$violations), 2)
  expect_true(!is.null(result$pairwise_tests))
  expect_equal(nrow(result$pairwise_tests), 1)
})

test_that("cj_test_consistency handles NAs", {
  orig <- c(TRUE, NA, FALSE)
  retest <- c(TRUE, TRUE, TRUE)

  result <- cj_test_consistency(orig, retest)
  expect_equal(result$overall["n"], c(n = 2))
})

test_that("cj_test_consistency errors on length mismatch", {
  expect_error(
    cj_test_consistency(c(TRUE, FALSE), c(TRUE)),
    "same length"
  )
})
