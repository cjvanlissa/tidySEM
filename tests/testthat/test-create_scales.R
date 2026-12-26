test_that("two-item reliability uses the reversed item", {
  set.seed(1)
  f <- rnorm(200)
  df <- data.frame(a = f + rnorm(200), b = -(f + rnorm(200)))
  keys <- list(A = c("a", "b"))
  r <- cor(df$a, -df$b)
  sb <- function(r) paste0(formatC(2 * r / (1 + r), digits = 2, format = "f"), "(sb)")
  out <- suppressMessages(create_scales(df, keys))
  expect_equal(out$descriptives$Reliability, sb(r))
  out <- suppressWarnings(create_scales(df, keys, reverse_items = FALSE))
  expect_equal(out$descriptives$Reliability, sb(-r))
})

test_that("two-item reliability is interpreted from the reported value", {
  set.seed(1)
  f <- rnorm(300)
  df <- data.frame(a = f + rnorm(300, 0, .7), b = 5 * (f + rnorm(300, 0, .7)))
  out <- suppressMessages(create_scales(df, list(A = c("a", "b"))))$descriptives
  # Spearman-Brown is 0.79, coefficient alpha is below 0.5
  expect_equal(out$Reliability, "0.79(sb)")
  expect_equal(out$Interpret, "Acceptable")
})

test_that("two-item reliability works for a tibble", {
  skip_if_not_installed("dplyr")
  keys <- list(A = c("Sepal.Length", "Petal.Length"))
  expect_equal(create_scales(dplyr::as_tibble(iris), keys)$descriptives,
               create_scales(iris, keys)$descriptives)
})
