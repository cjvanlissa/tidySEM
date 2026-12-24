test_that("wald_test reports df, chisq and p for a glm", {
  mod <- glm(am ~ wt, data = mtcars, family = binomial)
  z <- coef(summary(mod))["wt", "z value"]
  res <- wald_test(mod, "wt = 0")
  expect_named(res, c("Hypothesis", "df", "chisq", "p"))
  expect_equal(res$df, 1)
  expect_equal(res$chisq, z^2)
  expect_equal(res$p, 2 * pnorm(-abs(z)))
})
