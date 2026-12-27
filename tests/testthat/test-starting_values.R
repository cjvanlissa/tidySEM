if(requireNamespace("OpenMx", quietly = TRUE)){

  minus2ll <- function(model, data, ...){
    run_mx(as_ram(model, data = data, ...))$output$Minus2LogLikelihood
  }
  # The same model in lavaan
  expect_lavaan_fit <- function(model, data){
    res <- lavaan::sem(model, data = data, fixed.x = FALSE, meanstructure = TRUE)
    expect_equal(minus2ll(model, data),
                 -2 * as.numeric(lavaan::fitMeasures(res, "logl")),
                 tolerance = 1e-6)
  }

  test_that("run_mx() estimates models of variables with different scales", {
    set.seed(1)
    n <- 200
    df <- data.frame(x = rnorm(n, 100, 15), w = rnorm(n, 3))
    df$m <- 20 + .1 * df$x + rnorm(n)
    df$y <- 1000 + 50 * df$m + 5 * df$w + rnorm(n, sd = 40)
    expect_lavaan_fit("m ~ x
                       y ~ m + w", df)

    f <- rnorm(n)
    df <- data.frame(a = 10 - f + rnorm(n), b = 200 + 24 * f + rnorm(n, sd = 30),
                     c = 1.2 * f + rnorm(n), d = .6 * f + rnorm(n))
    expect_lavaan_fit("f =~ a + b + c + d", df)
    # Without a fixed loading
    expect_lavaan_fit("f =~ NA*a + b + c + d
                       f ~~ 1*f", df)
  })

  test_that("run_mx() starts with admissible covariances", {
    df <- lavaan::HolzingerSwineford1939[paste0("x", 1:3)]
    df <- as.data.frame(Map(`*`, df, 1:3))
    expect_lavaan_fit("x1 ~~ v*x1 + c*x2 + c*x3
                       x2 ~~ v*x2 + c*x3
                       x3 ~~ v*x3", df)
  })

  items <- lavaan::HolzingerSwineford1939[paste0("x", 1:4)]
  items <- as.data.frame(lapply(items, function(x){
    ordered(cut(x, quantile(x, 0:3/3), include.lowest = TRUE), labels = 1:3)
  }))
  thresholds <- paste(names(items), "| t1 + t2", collapse = "\n")
  items$age <- lavaan::HolzingerSwineford1939$ageyr * 12

  test_that("run_mx() determines starting values for models with thresholds", {
    # Means, variances, and slopes of zero are not suitable for this model
    model <- paste("f =~ x1 + x2 + x3 + x4", "f ~ age", thresholds, sep = "\n")
    centered <- items
    centered$age <- items$age - mean(items$age)
    expect_equal(minus2ll(model, items), minus2ll(model, centered),
                 tolerance = 1e-4)

    # Ordinal regression, compared with a probit model
    df <- data.frame(age = items$age, y = ordered(items$x1 == 3))
    res <- run_mx(as_ram("y ~ age
                          y | t1", data = df))
    probit <- glm(y ~ age, binomial("probit"), df)
    expect_equal(c(-res$Thresholds$values, res$A$values["y", "age"]),
                 unname(coef(probit)), tolerance = .02)
  })

  test_that("Starting values are chosen for each group and respect labels", {
    df <- lavaan::HolzingerSwineford1939[c("x1", "x2", "x3", "school")]
    df$x2 <- 100 * df$x2
    mod <- as_ram("f =~ x1 + x2 + c(a, a)*x3", data = df, groups = "school")
    expect_false(has_startvalues(mod))
    starts <- regression_starts(mod)
    expect_true(has_startvalues(starts))
    x2 <- tapply(df$x2, df$school, mean)
    for(school in names(x2)){
      expect_equal(unname(starts[[school]]$M$values[, "x2"]), x2[[school]])
    }
    loadings <- lapply(names(x2), function(s) starts[[s]]$A$values["x3", "f"])
    expect_equal(loadings[[1]], loadings[[2]])
  })

  test_that("Starting values of the user are not replaced", {
    df <- lavaan::HolzingerSwineford1939[c("x1", "x2", "x3")]
    expect_true(has_startvalues(as_ram("f =~ x1 + start(.7)*x2 + x3", data = df)))
  })
}
