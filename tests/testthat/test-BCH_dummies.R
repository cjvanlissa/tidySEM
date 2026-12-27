test_that("BCH() estimates dummy variables without warning", {
  skip_if_not_installed("OpenMx")
  set.seed(1)
  mix <- mx_profiles(data.frame(x = iris$Petal.Length), classes = 2)
  dummies <- mx_dummies(factor(rep(1:3, 50)))
  names(dummies) <- c("a", "b", "c")

  expect_no_warning(
    res <- BCH(mix, model = "a | t1
                             b | t1
                             c | t1", data = dummies)
  )

  # The thresholds reproduce the weighted proportions in each class
  for(class in res@submodels){
    weights <- class$data$observed[[class$data$weight]]
    zero <- sapply(class$data$observed[names(dummies)], as.integer) == 1
    expect_equal(pnorm(as.vector(class$Thresholds$values)),
                 unname(colSums(zero * weights) / sum(weights)),
                 tolerance = 1e-3)
  }
})
