df <- iris[1:4]
names(df) <- paste0("x_", 1:4)
models <- list(
  one_call = add_paths(tidy_sem(df), "x_3 ~ a*x_2 + a*x_4"),
  # Merging into existing syntax must not duplicate plabels
  two_calls = add_paths(add_paths(tidy_sem(df), "x_1 ~ x_2"),
                        "x_3 ~ a*x_2 + a*x_4; x_4 ~ a*x_2")
)

test_that("add_paths constrains parameters with the same label to be equal", {
  for (model in models) {
    syntax <- model$syntax
    expect_false(anyDuplicated(syntax$plabel[syntax$plabel != ""]) > 0)
    est <- lavaan::parameterEstimates(estimate_lavaan(model))
    est <- est$est[est$label == "a"]
    expect_equal(est, rep(est[1], length(est)))
  }
})

test_that("as_ram keeps the labels of parameters constrained by add_paths", {
  skip_if_not_installed("OpenMx")
  for (model in models) {
    mx <- as_ram(model)
    expect_equal(unname(mx$A$labels["x_3", c("x_2", "x_4")]), c("a", "a"))
  }
})
