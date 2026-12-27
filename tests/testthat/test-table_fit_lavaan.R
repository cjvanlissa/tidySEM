test_that("table_fit renames lavaan AIC and BIC, so ic_weights works", {
  data <- lavaan::HolzingerSwineford1939
  two <- lavaan::cfa("v =~ x1+x2+x3\n t =~ x4+x5+x6", data)
  one <- lavaan::cfa("g =~ x1+x2+x3+x4+x5+x6", data)
  fit <- table_fit(list(two = two, one = one))
  expect_equal(fit$AIC, unname(c(AIC(two), AIC(one))))
  expect_equal(fit$BIC, unname(c(BIC(two), BIC(one))))
  expect_equal(unname(ic_weights(fit)$weights), c(1, 0), tolerance = 1e-6)
})
