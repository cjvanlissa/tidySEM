if(requireNamespace("OpenMx", quietly = TRUE)){
  df = iris[1:3]
  names(df) <- letters[1:3]
  res <- mx_profiles(df, 2)
  df_aux <- cut(iris[[4]], 3)
  df_aux <- mx_dummies(df_aux)
  names(df_aux) <- letters[1:ncol(df_aux)]
  res_bch <- suppressWarnings(BCH(res, paste0(names(df_aux), " | t1", collapse = "\n"), data = df_aux))
  testres <- suppressWarnings(lr_test(res_bch))

  test_that("lr_test does not give negative df", {
    expect_true(testres$overall$df > 0)
    expect_true(all(testres$pairwise$df > 0))
  })

  test_that("lr_test works with several distal outcomes", {
    set.seed(1)
    res2 <- mx_profiles(data.frame(x = c(rnorm(50), rnorm(50, 5))), 2)
    df2 <- data.frame(matrix(rnorm(600), 100))
    names(df2) <- letters[1:6]
    bch2 <- BCH(res2, paste0(names(df2), " ~ 1", collapse = "\n"), data = df2)
    overall <- lr_test(bch2)$overall
    # 6 means, 6 variances and no covariances per class
    expect_equal(overall$df, 12)
    # Equal classes: one normal distribution per variable
    ll <- sapply(df2, function(v) 100 * (log(2 * pi * mean((v - mean(v))^2)) + 1))
    expect_equal(overall$LL_restricted, sum(ll), tolerance = 1e-5)
    expect_equal(lr_test(bch2, compare = "M")$overall$df, 6)
  })

}
