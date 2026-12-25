test_that("table_results() keeps level as an index for multilevel lavaan models", {
  skip_if_not_installed("lavaan")
  model <- "level: 1
              fw =~ y1 + y2 + y3
            level: 2
              fb =~ y1 + y2 + y3"
  fit <- suppressWarnings(
    lavaan::sem(model, data = lavaan::Demo.twolevel, cluster = "cluster")
  )
  res <- table_results(fit, columns = NULL)
  expect_equal(unique(res$level), 1:2)
  expect_equal(unique(res$block), 1:2)
  expect_true(all(c("fw.1", "y1.1", "fb.2", "y1.2") %in% get_nodes(fit)$name))
  expect_true(all(c("fw.1", "fb.2") %in% get_edges(fit)$from))
})
