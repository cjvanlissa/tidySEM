if (requireNamespace("OpenMx", quietly = TRUE)) {
  make_test_mixture <- function() {
    df <- data.frame(
      x = c(1.0, 1.2, 0.8, 1.1, 5.0, 5.2, 4.8, 5.1)
    )
    mx_mixture(
      model = "x ~ m{C}*1\nx ~~ v{C}*x",
      classes = 2,
      data = df,
      run = FALSE,
      run_mixture_starts = FALSE
    )
  }

  set_status_and_means <- function(model, code, m1, m2) {
    model[["class1"]][["M"]]$values[1, "x"] <- m1
    model[["class2"]][["M"]]$values[1, "x"] <- m2
    model@output <- list(status = list(code = code))
    model
  }

  is_ml_multigroup <- function(model) {
    inherits(model$fitfunction, "MxFitFunctionMultigroup") &&
      length(model@submodels) > 0L &&
      inherits(model@submodels[[1L]]$fitfunction, "MxFitFunctionML")
  }

  test_that("mixture_starts falls back to mxTryHard on unacceptable status codes", {
    mod <- make_test_mixture()
    splits <- c(1, 1, 1, 1, 2, 2, 2, 2)
    orig_mxRun <- OpenMx::mxRun

    for (bad_code in c(6L, 10L)) {
      tryhard_calls <- 0L
      res <- testthat::with_mocked_bindings(
        mixture_starts(mod, splits = splits),
        mxRun = function(model, ...) {
          if (!is_ml_multigroup(model)) {
            return(orig_mxRun(model, ...))
          }
          set_status_and_means(model, bad_code, m1 = -25, m2 = -73)
        },
        mxTryHard = function(model, ...) {
          tryhard_calls <<- tryhard_calls + 1L
          set_status_and_means(model, 0L, m1 = 1.5, m2 = 4.5)
        },
        .package = "OpenMx"
      )

      expect_equal(tryhard_calls, 1L)
      expect_equal(unname(res[["class1"]][["M"]]$values[1, "x"]), 1.5)
      expect_equal(unname(res[["class2"]][["M"]]$values[1, "x"]), 4.5)
    }
  })

  test_that("mixture_starts accepts status codes 0, 1, and NULL without mxTryHard", {
    mod <- make_test_mixture()
    splits <- c(1, 1, 1, 1, 2, 2, 2, 2)
    orig_mxRun <- OpenMx::mxRun

    for (ok_code in list(0L, 1L, NULL)) {
      tryhard_calls <- 0L
      res <- testthat::with_mocked_bindings(
        mixture_starts(mod, splits = splits),
        mxRun = function(model, ...) {
          if (!is_ml_multigroup(model)) {
            return(orig_mxRun(model, ...))
          }
          set_status_and_means(model, ok_code, m1 = 1.2, m2 = 4.8)
        },
        mxTryHard = function(model, ...) {
          tryhard_calls <<- tryhard_calls + 1L
          set_status_and_means(model, 0L, m1 = 9.9, m2 = 9.9)
        },
        .package = "OpenMx"
      )

      expect_equal(tryhard_calls, 0L)
      expect_equal(unname(res[["class1"]][["M"]]$values[1, "x"]), 1.2)
      expect_equal(unname(res[["class2"]][["M"]]$values[1, "x"]), 4.8)
    }
  })

  test_that("mixture_starts falls back to mxTryHard after omxAssignFirstParameters retry has bad status", {
    mod <- make_test_mixture()
    splits <- c(1, 1, 1, 1, 2, 2, 2, 2)
    orig_mxRun <- OpenMx::mxRun
    mxrun_calls <- 0L
    assign_calls <- 0L
    tryhard_calls <- 0L
    tryhard_saw_assigned <- FALSE

    testthat::local_mocked_bindings(
      mxRun = function(model, ...) {
        if (!is_ml_multigroup(model)) {
          return(orig_mxRun(model, ...))
        }
        mxrun_calls <<- mxrun_calls + 1L
        if (mxrun_calls == 1L) {
          stop("Call omxAssignFirstParameters before running.")
        }
        set_status_and_means(model, 6L, m1 = -25, m2 = -73)
      },
      omxAssignFirstParameters = function(model, ...) {
        assign_calls <<- assign_calls + 1L
        model[["class1"]][["M"]]$values[1, "x"] <- 2.2
        model
      },
      mxTryHard = function(model, ...) {
        tryhard_calls <<- tryhard_calls + 1L
        tryhard_saw_assigned <<- isTRUE(all.equal(unname(model[["class1"]][["M"]]$values[1, "x"]), 2.2))
        set_status_and_means(model, 0L, m1 = 1.6, m2 = 4.4)
      },
      .package = "OpenMx"
    )

    res <- mixture_starts(mod, splits = splits)
    expect_equal(mxrun_calls, 2L)
    expect_equal(assign_calls, 1L)
    expect_equal(tryhard_calls, 1L)
    expect_true(tryhard_saw_assigned)
    expect_equal(unname(res[["class1"]][["M"]]$values[1, "x"]), 1.6)
    expect_equal(unname(res[["class2"]][["M"]]$values[1, "x"]), 4.4)
  })
}
