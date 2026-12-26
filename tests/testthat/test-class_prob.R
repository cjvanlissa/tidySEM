test_that("sum.mostlikely labels each count with its own class", {
  skip_if_not_installed("OpenMx")
  set.seed(3)
  df <- data.frame(x = c(rnorm(30, 6), rnorm(70, 0)))
  res <- mx_profiles(df, classes = 2)
  out <- class_prob(res, "sum.mostlikely")$sum.mostlikely
  expect_named(out, c("class", "count", "proportion"))
  means <- c(class1 = res$class1$M$values[1], class2 = res$class2$M$values[1])
  # 70 cases were drawn around 0 and 30 cases around 6
  expect_equal(out$count[match(names(sort(means)), out$class)], c(70, 30))
  expect_equal(out$proportion, out$count / 100)
})
