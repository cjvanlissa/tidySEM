test_that("near_pd_s repairs non-PD matrices with negative or zero diagonal entries", {
  cases <- list(
    one_negative_diag = matrix(
      c(-0.1, 0.5, 0.5, 1.0),
      nrow = 2,
      dimnames = list(c("a", "b"), c("a", "b"))
    ),
    negative_diag_zero_cov = matrix(
      c(-0.1, 0.0, 0.0, 1.0),
      nrow = 2,
      dimnames = list(c("a", "b"), c("a", "b"))
    ),
    both_negative_diag = matrix(
      c(-0.1, 0.5, 0.5, -0.1),
      nrow = 2,
      dimnames = list(c("a", "b"), c("a", "b"))
    ),
    zero_diag_nonzero_cov = matrix(
      c(0.0, 0.5, 0.5, 1.0),
      nrow = 2,
      dimnames = list(c("a", "b"), c("a", "b"))
    )
  )

  for (nm in names(cases)) {
    m <- cases[[nm]]
    res <- near_pd_s(m)
    expect_true(is.matrix(res), info = nm)
    expect_identical(res, t(res), info = nm)
    expect_identical(dimnames(res), dimnames(m), info = nm)
    expect_true(all(diag(res) > 0), info = nm)
    expect_true(
      all(eigen(res, symmetric = TRUE, only.values = TRUE)$values > 0),
      info = nm
    )
  }
})

test_that("near_pd_s preserves positive diagonals and all-zero rows/columns", {
  pos_diag <- matrix(
    c(1.0, 1.5, 1.5, 1.0),
    nrow = 2,
    dimnames = list(c("a", "b"), c("a", "b"))
  )
  res_pos <- near_pd_s(pos_diag)
  expect_true(is.matrix(res_pos))
  expect_identical(res_pos, t(res_pos))
  expect_identical(dimnames(res_pos), dimnames(pos_diag))
  expect_equal(diag(res_pos), diag(pos_diag))
  expect_true(all(eigen(res_pos, symmetric = TRUE, only.values = TRUE)$values > 0))

  fixed_zero <- matrix(
    c(0.0, 0.0, 0.0,
      0.0, 1.0, 1.5,
      0.0, 1.5, 1.0),
    nrow = 3,
    dimnames = list(c("i", "x1", "x2"), c("i", "x1", "x2"))
  )
  res_fixed <- near_pd_s(fixed_zero)
  expect_true(is.matrix(res_fixed))
  expect_identical(res_fixed, t(res_fixed))
  expect_identical(dimnames(res_fixed), dimnames(fixed_zero))
  expect_equal(res_fixed[1, ], c(i = 0, x1 = 0, x2 = 0))
  expect_equal(res_fixed[, 1], c(i = 0, x1 = 0, x2 = 0))
  expect_equal(diag(res_fixed)[2:3], c(x1 = 1.0, x2 = 1.0))
  expect_true(
    all(eigen(res_fixed[2:3, 2:3], symmetric = TRUE, only.values = TRUE)$values > 0)
  )
})
