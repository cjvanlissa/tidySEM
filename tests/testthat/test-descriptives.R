test_that("descriptives() handles non-numeric columns with only missing values", {
  df <- data.frame(a = c(NA, NA, NA), b = factor(c(NA, NA, NA)),
                   c = rep(NA_character_, 3), d = factor(c("x", "y", "y")))
  out <- descriptives(df)
  expect_equal(out$n, c(0, 0, 0, 3))
  expect_equal(out$missing, c(1, 1, 1, 0))
  expect_equal(out$unique, c(0, 0, 0, 2))
  expect_equal(out$mode, c(NA, NA, NA, 2))
  expect_equal(out$mode_value, c(NA, NA, NA, "y"))
})
