df <- mtcars[c("mpg", "vs", "am")]
df$vs <- ordered(df$vs)
df$am <- ordered(df$am)

# Same model and estimates as lavaan
expect_lavaan <- function(res, model, data, ...){
  expected <- lavaan::sem(model, data = data, fixed.x = FALSE,
                          conditional.x = FALSE, ...)
  measures <- c("npar", "df", "chisq")
  expect_equal(as.numeric(lavaan::fitMeasures(res, measures)),
               as.numeric(lavaan::fitMeasures(expected, measures)),
               tolerance = 1e-4)
  coefs <- unclass(lavaan::coef(expected))
  expect_equal(unclass(lavaan::coef(res))[names(coefs)], coefs, tolerance = 1e-4,
               ignore_attr = TRUE)
}

test_that("Models with ordered dependent variables can be estimated", {
  mod <- add_paths(tidy_sem(df[c("mpg", "vs")]), "vs ~ mpg")
  expect_lavaan(estimate_lavaan(mod), "vs ~ mpg", df)
  expect_lavaan(run_lavaan(mod), "vs ~ mpg", df)

  mod <- add_paths(tidy_sem(df), "vs + am ~ mpg; vs ~~ am")
  expect_lavaan(estimate_lavaan(mod), "vs + am ~ mpg", df)
})

test_that("Argument 'ordered' adds thresholds", {
  mod <- add_paths(tidy_sem(mtcars[c("mpg", "vs")]), "vs ~ mpg")
  expect_lavaan(estimate_lavaan(mod, ordered = "vs"), "vs ~ mpg", df)
})

test_that("Exogenous variables can be fixed", {
  mod <- tidy_sem(df[c("mpg", "vs")])
  mod$syntax <- lavaan::lavaanify("vs ~ mpg", meanstructure = TRUE,
                                  int.ov.free = TRUE, auto = TRUE,
                                  fixed.x = TRUE)
  for(conditional in c(TRUE, FALSE)){
    expected <- lavaan::sem("vs ~ mpg", data = df, conditional.x = conditional)
    res <- estimate_lavaan(mod, conditional.x = conditional)
    pars <- c("vs~mpg", "vs|t1")
    expect_equal(unclass(lavaan::coef(res))[pars],
                 unclass(lavaan::coef(expected))[pars], tolerance = 1e-4)
  }
})

test_that("Thresholds can be added to an existing model", {
  mod <- add_paths(tidy_sem(df[c("mpg", "vs")]), "vs ~ mpg")
  mod <- add_paths(mod, "vs | t1")
  expect_lavaan(estimate_lavaan(mod), "vs ~ mpg", df)

  tab <- add_paths(mod, "vs ~~ mpg")$syntax
  expect_equal(tab$free[tab$lhs == "vs" & tab$op == "~1"], 0)
  expect_equal(tab$ustart[tab$lhs == "vs" & tab$rhs == "vs"], c(1, 1))
})

items <- as.data.frame(lapply(
  lavaan::HolzingerSwineford1939[paste0("x", 1:4)],
  function(x) ordered(cut(x, quantile(x, 0:3/3), include.lowest = TRUE), labels = 1:3)
))
names(items) <- paste0("vis_", 1:4)
items$school <- lavaan::HolzingerSwineford1939$school

test_that("Measurement models with ordered indicators can be estimated", {
  mod <- "vis =~ vis_1 + vis_2 + vis_3 + vis_4"
  expect_lavaan(estimate_lavaan(measurement(tidy_sem(items[1:4]))), mod, items)
  expect_lavaan(
    estimate_lavaan(measurement(tidy_sem(items), groups = "school"),
                    group = "school"),
    mod, items, group = "school"
  )
})

test_that("Variables can have different numbers of categories", {
  df <- items[1:3]
  levels(df$vis_2) <- c(1, 2, 2)
  quantiles <- mx_data_quantiles(df)
  expect_equal(pnorm(quantiles$vis_1), 1:2/3, tolerance = .1)
  expect_equal(quantiles$vis_2[2], NA_real_)
  expect_no_warning(as_ram("vis =~ vis_1 + vis_2 + vis_3", data = df))
})

test_that("Ordered variables can be used in OpenMx", {
  skip_if_not_installed("OpenMx")
  mod <- add_paths(tidy_sem(df[c("mpg", "vs")]), "vs ~ a*mpg")
  expected <- run_mx(as_ram("vs ~ a*mpg
                             vs | t1", data = df[c("mpg", "vs")]))
  fit <- expected$output$Minus2LogLikelihood
  expect_equal(estimate_mx(mod)$output$Minus2LogLikelihood, fit)
  expect_equal(run_mx(mod)$output$Minus2LogLikelihood, fit)
  res <- run_mx(as_ram("vs ~ a*mpg", data = df[c("mpg", "vs")]))
  expect_equal(res$output$Minus2LogLikelihood, fit)

  # Labels for equal parameters and defined parameters
  mod <- as_ram("vis =~ vis_1 + a*vis_2 + a*vis_3
                 b := a^2", data = items[1:3])
  expect_equal(dim(mod$Thresholds), c(2, 3))
  expect_true(all(mod$A$free[c("vis_2", "vis_3"), "vis"]))
  expect_false(any(diag(mod$S$free)[paste0("vis_", 1:3)]))
})
