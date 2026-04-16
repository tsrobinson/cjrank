test_that("lookup_by_row returns correct values", {
  d <- data.frame(x = 1:3, y = 4:6)
  col_names <- c("x", "y", "x")

  result <- lookup_by_row(d, col_names)
  expect_equal(result, c(1, 5, 3))
})

test_that("lookup_by_row works with dynamic column names", {
  d <- data.frame(
    r_1_1 = c(2, 1),
    r_1_2 = c(1, 2),
    r_2_1 = c(1, 2),
    r_2_2 = c(2, 1),
    round = c(1, 2),
    profile = c(1, 2)
  )
  col_names <- paste0("r_", d$round, "_", d$profile)
  result <- lookup_by_row(d, col_names)
  expect_equal(result, c(2, 1))
})

test_that("lookup_by_row errors on missing columns", {
  d <- data.frame(x = 1:3)
  expect_error(
    lookup_by_row(d, c("x", "y", "x")),
    "not found"
  )
})

test_that("lookup_by_row errors on length mismatch", {
  d <- data.frame(x = 1:3)
  expect_error(
    lookup_by_row(d, c("x", "x")),
    "same length"
  )
})

test_that("lookup_by_row handles character columns", {
  d <- data.frame(
    a = c("foo", "bar", "baz"),
    b = c("one", "two", "three"),
    stringsAsFactors = FALSE
  )
  result <- lookup_by_row(d, c("a", "b", "a"))
  expect_equal(result, c("foo", "two", "baz"))
})
