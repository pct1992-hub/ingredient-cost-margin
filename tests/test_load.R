# Checks the saved data against the figures in the project brief. Run: Rscript tests/test_load.R
suppressPackageStartupMessages({library(testthat); library(dplyr)})
p <- read.csv("data/processed/prices.csv"); m <- read.csv("data/processed/margin.csv")
cocoa <- p |> filter(ingredient == "Cocoa") |> mutate(year = substr(month, 1, 4))
year <- m |> mutate(year = substr(quarter, 1, 4)) |> group_by(year) |>
  summarise(n = n(), rev = sum(revenue), gp = sum(gross_profit), hedge = sum(hedge_loss))

test_that("cocoa matches the brief", {
  avg <- unlist(lapply(split(cocoa$value, cocoa$year), mean))
  expect_equal(round(unname(avg[c("2023", "2024", "2025")]), 2), c(3.28, 7.33, 7.80))
  expect_equal(cocoa$value[cocoa$month == "2026-11-01"], 5.34)
})
test_that("annual revenue and gross profit match the brief", {
  y <- year |> filter(year %in% 2023:2025)
  expect_equal(round(y$rev, 1), c(11165.0, 11202.3, 11692.6))
  expect_equal(round(y$gp, 1), c(4997.8, 5300.9, 3922.7))
  expect_equal(round(100 * y$gp / y$rev, 1), c(44.8, 47.3, 33.5))
})
test_that("quarterly reported margin matches the brief", {
  q <- m |> filter(quarter >= "2025")
  expect_equal(round(100 * q$reported_margin, 1), c(33.7, 30.5, 32.6, 37.0, 39.4, 45.3, 46.1))
})
test_that("annual hedge amounts match the 2025 annual report", {
  expect_equal(round(year$hedge[year$year %in% 2023:2025], 1), c(58.9, -460.4, 423.2))
})
test_that("quarters are complete and unique", {
  expect_equal(nrow(m), 71); expect_false(any(duplicated(m$quarter)))
  expect_true(all(year$n[year$year != "2026"] == 4))
})
test_that("contact details are not in any file that could be committed", {
  mail <- Sys.getenv("SEC_CONTACT_EMAIL"); skip_if(mail == "")
  f <- list.files(".", recursive = TRUE, pattern = "\\.(R|md|csv|json|xml|htm)$")
  hit <- f[vapply(f, \(x) any(grepl(mail, readLines(x, warn = FALSE), fixed = TRUE, useBytes = TRUE)), TRUE)]
  expect_equal(hit, character(0))
})
