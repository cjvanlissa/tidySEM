test_that("sum.posterior has a row for a model with one class", {
  skip_if_not_installed("OpenMx")
  df <- data.frame(x = iris$Sepal.Length)
  res <- suppressWarnings(mx_profiles(df, classes = 1))
  out <- class_prob(res, "sum.posterior")$sum.posterior
  expect_equal(out, data.frame(class = "class1", count = 150, proportion = 1))
})
