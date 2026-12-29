skip_if_not_installed("lavaan.mi")
data("HS20imps", package = "lavaan.mi")
model <- "visual =~ x1 + x2 + x3
          textual =~ x4 + a*x5 + x6
          textual ~ b*visual + ageyr
          visual ~ ageyr
          ab := a*b"

# lavaan.mi warns if it is not attached
fit_mi <- function(...) suppressWarnings(lavaan.mi::sem.mi(..., data = HS20imps))

expect_pooled <- function(fit){
  tab <- table_results(fit, columns = NULL, format_numeric = FALSE)
  est <- lavaan.mi::parameterEstimates.mi(fit)
  std <- lavaan.mi::standardizedSolution.mi(fit)

  # Variances of exogenous latent variables are listed once more, as covariances
  ids <- match(paste(est$lhs, est$op, est$rhs), paste(tab$lhs, tab$op, tab$rhs))
  if(is.null(est$group)){
    expect_false(anyNA(ids))
    expect_equal(as.numeric(tab$est[ids]), as.numeric(est$est))
    expect_equal(as.numeric(tab$est_std[ids]), as.numeric(std$est.std))
  } else {
    expect_setequal(round(as.numeric(tab$est), 6), round(est$est, 6))
  }
  tab
}

test_that("table_results() pools estimates of multiply imputed data", {
  tab <- expect_pooled(fit_mi(model))
  expect_true("ab" %in% tab$lhs)
})

test_that("Models of multiply imputed data can be plotted", {
  fit <- fit_mi(model)
  graph <- prepare_graph(fit)
  expect_setequal(graph$nodes$name,
                  c("visual", "textual", "ageyr", paste0("x", 1:6)))
  expect_true(any(graph$edges$from == "visual" & graph$edges$to == "textual"))
  expect_s3_class(get_nodes(fit), "tidy_nodes")
  expect_s3_class(get_edges(fit), "tidy_edges")
  expect_s3_class(graph_sem(fit), "ggplot")
})

test_that("Groups of multiply imputed data are labeled", {
  fit <- fit_mi("visual =~ x1 + x2 + x3", group = "school")
  tab <- expect_pooled(fit)
  expect_setequal(tab$group, c("Pasteur", "Grant-White"))
  expect_setequal(prepare_graph(fit)$nodes$group, c("Pasteur", "Grant-White"))
})
