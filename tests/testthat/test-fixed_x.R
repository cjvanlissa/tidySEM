test_that("lavaan options are recognized by their old and new names", {
  df <- lavaan::HolzingerSwineford1939[paste0("x", 1:3)]
  names(df) <- paste0("vis_", 1:3)
  tab <- measurement(tidy_sem(df), std.lv = TRUE)$syntax

  expect_equal(measurement(tidy_sem(df), std_lv = TRUE)$syntax, tab)
  expect_true(all(tab$free[tab$op == "=~"] == 1))
  expect_equal(tab$ustart[tab$lhs == "vis" & tab$rhs == "vis"], 1)
})

df <- iris[1:4]
names(df) <- paste0("x", 1:4)
df$group <- rep(c("a", "b"), 75)

test_that("std.lv = TRUE only fixes the variance of latent variables", {
  skip_if_not_installed("OpenMx")
  mod <- as_ram("f =~ x1 + x2 + x3", std.lv = TRUE)
  expect_true(all(mod$A$free[c("x1", "x2", "x3"), "f"]))
  expect_false(mod$S$free["f", "f"])
})

test_that("fixed.x = TRUE works for lavaan models", {
  res <- estimate_lavaan(
    add_paths(tidy_sem(df[c("x1", "x2", "x4")]), "x4 ~ x1 + x2", fixed.x = TRUE)
  )
  expected <- lavaan::sem("x4 ~ x1 + x2", df, meanstructure = TRUE)
  expect_equal(unclass(lavaan::vcov(res)), unclass(lavaan::vcov(expected)))
})

if(requireNamespace("OpenMx", quietly = TRUE)){
  # Same estimates as lavaan, and same likelihood as with free means and
  # (co)variances of the exogenous variables
  expect_fixed_x <- function(model, data = df, ...){
    lav <- lavaan::sem(model, data = data, meanstructure = TRUE, ...)
    free <- lavaan::sem(model, data = data, meanstructure = TRUE,
                        fixed.x = FALSE, ...)
    res <- run_mx(as_ram(model, fixed.x = TRUE, data = data,
                         groups = list(...)$group))
    expect_equal(sort(unname(coef(res))), sort(unname(lavaan::coef(lav))),
                 tolerance = 1e-3)
    expect_equal(as.numeric(logLik(res)),
                 as.numeric(lavaan::fitMeasures(free, "logl")),
                 tolerance = 1e-5)
    fits <- table_fit(res)
    expect_equal(c(fits$ChiDoF, fits$Chi),
                 unname(as.numeric(lavaan::fitMeasures(lav, c("df", "chisq")))),
                 tolerance = 1e-3)
  }

  test_that("fixed.x = TRUE fixes exogenous variables to their sample moments", {
    expect_fixed_x("x4 ~ x1 + x2")
    expect_fixed_x("x3 ~ x1 + x2
                    x4 ~ x3")
    expect_fixed_x("f =~ x1 + x2 + x3
                    f ~ ageyr", data = lavaan::HolzingerSwineford1939)
  })

  test_that("fixed.x = TRUE works with user-specified values", {
    expect_fixed_x("x4 ~ .3*x1 + x2
                    x4 ~~ start(.2)*x4")
  })

  test_that("fixed.x = TRUE uses the sample moments of each group", {
    expect_fixed_x("x4 ~ x1 + x2", group = "group")
  })

  test_that("fixed.x = TRUE uses sampling weights", {
    df$w <- rep(c(.5, 1.5, 1), 50)
    lav <- lavaan::sem("x4 ~ x1 + x2", df, sampling.weights = "w",
                       meanstructure = TRUE, estimator = "ML")
    res <- run_mx(OpenMx::mxModel(
      as_ram("x4 ~ x1 + x2", fixed.x = TRUE),
      OpenMx::mxData(df[c("x4", "x1", "x2", "w")], type = "raw", weight = "w")
    ))
    expect_equal(sort(unname(coef(res))), sort(unname(lavaan::coef(lav))),
                 tolerance = 1e-3)
  })

  test_that("fixed.x = TRUE drops cases with missing exogenous variables", {
    df$x1[1:20] <- NA
    df$x4[31:50] <- NA
    lav <- lavaan::sem("x4 ~ x1 + x2", df[-(1:20), ], missing = "fiml")
    expect_warning(
      res <- run_mx(as_ram("x4 ~ x1 + x2", fixed.x = TRUE),
                    data = df[c("x4", "x1", "x2")]),
      "Dropped 20 cases"
    )
    expect_equal(sort(unname(coef(res))), sort(unname(lavaan::coef(lav))),
                 tolerance = 1e-3)
  })

  test_that("Classes of a mixture model have the same exogenous variables", {
    mod <- mx_mixture("x4 ~ x1
                       x4 ~~ v{C}*x4", classes = 2, data = df[1:4],
                      fixed.x = TRUE, run = FALSE)
    expect_equal(mod$class1$M$values[[1, "x1"]], mean(df$x1))
    expect_equal(mod$class2$M$values[[1, "x1"]], mean(df$x1))
    expect_equal(mod$class1$S$values["x1", "x1"], var(df$x1) * 149/150)
  })
}
