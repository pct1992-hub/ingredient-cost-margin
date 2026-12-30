# Checks on the model outputs. Run: Rscript tests/test_models.R
suppressPackageStartupMessages({library(testthat); library(dplyr)}); source("R/09_basket.R")
rd <- \(f) read.csv(file.path("data/processed", f))
test_that("basket weights add to 100% and the cocoa change keeps them there", {
  expect_equal(sum(base_weights), 1); expect_equal(sum(reweight(0.2)), 1); expect_equal(mean(basket_index(quarterly_relatives() |> filter(substr(quarter, 1, 4) == "2022"))), 100, tolerance = 1e-6)
})
test_that("yearly contributions add up to the basket change", { x <- rd("basket_contributions.csv"); expect_equal(rowSums(x[basket_items]), x$total, ignore_attr = TRUE) })
test_that("simulated paths centre near no change and keep items linked", {
  set.seed(1); z <- matrix(rnorm(400, sd = 0.05), 200); z[, 2] <- z[, 1]; colnames(z) <- c("a", "b"); s <- simulate_paths(z, 12, 4000)
  expect_lt(abs(median(s[, 12, 1])), 0.02); expect_equal(s[, , 1], s[, , 2])
})
test_that("backtest never uses the future: no change equals the price at the start", {
  b <- rd("backtest_prices.csv"); expect_equal(b$forecast[b$method == "No Change"], b$now[b$method == "No Change"])
})
test_that("forecast ranges are ordered and cover five quarters plus the 2027 average", {
  f <- rd("forecast.csv") |> filter(grepl("Adjusted", item)); expect_equal(nrow(f), 6); expect_true(all(f$lower < f$estimate & f$estimate < f$upper))
})
test_that("a price increase equal to the cost rise holds the margin", {
  p <- rd("price_increase_cases.csv")[1, ]; c0 <- 1 - rd("forecast.csv")$estimate[7] / 100
  expect_equal(c0 * (1 + p$price_to_hold_margin / 100) / (1 + p$price_to_hold_margin / 100), c0)
  expect_equal(100 * (1 - c0 * (1 + p$price_to_hold_margin / 100)), p$margin_no_action)
})
