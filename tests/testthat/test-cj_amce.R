test_that("cj_amce returns expected structure", {
  set.seed(42)
  d <- data.frame(
    choice = sample(0:1, 200, replace = TRUE),
    party = sample(c("Dem", "Rep", "Ind"), 200, replace = TRUE),
    age = sample(c("30", "50", "70"), 200, replace = TRUE),
    id = rep(1:20, each = 10)
  )

  result <- cj_amce(d, choice ~ party + age, id = "id")

  expect_true(is.data.frame(result))
  expect_true(all(c("term", "estimate", "std.error", "attribute", "level")
                   %in% names(result)))

  # Should have intercept + (3-1) party levels + (3-1) age levels = 5 rows
  expect_equal(nrow(result), 5)
})

test_that("cj_amce works without clustering", {
  set.seed(42)
  d <- data.frame(
    choice = sample(0:1, 100, replace = TRUE),
    party = sample(c("Dem", "Rep"), 100, replace = TRUE)
  )
  result <- cj_amce(d, choice ~ party)
  expect_true(is.data.frame(result))
})

test_that("cj_amce errors on missing id column", {
  d <- data.frame(choice = 0:1, party = c("A", "B"))
  expect_error(cj_amce(d, choice ~ party, id = "missing"), "not found")
})
