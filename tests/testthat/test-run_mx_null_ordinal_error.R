if (requireNamespace("OpenMx", quietly = TRUE)) {
  test_that("run_mx handles NULL maxRelativeOrdinalError without error", {
    df <- iris[1:3]
    names(df) <- paste0("X_", 1:3)
    mod <- as_ram(measurement(tidy_sem(df), meanstructure = TRUE), data = df)

    expect_error({
      res <- run_mx(mod, onlyFrontend = TRUE)
    }, NA)
    expect_true(inherits(res, "MxModel"))
    expect_null(res$output[["maxRelativeOrdinalError"]])
  })
}
