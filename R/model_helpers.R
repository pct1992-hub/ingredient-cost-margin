# Shared pieces for the price and margin models.
suppressPackageStartupMessages({library(dplyr); library(tidyr)})
basket_items <- c("cocoa", "sugar", "dairy", "corn_sweetener", "packaging", "freight")
all_items <- c(basket_items, "coffee")          # coffee is for the app's bottled coffee example

# One row per month, one column per item, all as log prices. Packaging is half plastic, half paper.
monthly_log_prices <- function() {
  p <- read.csv("data/processed/prices.csv") |> select(month, ingredient, value) |>
    pivot_wider(names_from = ingredient, values_from = value) |> arrange(month)
  fill <- function(v) {                         # one missing month (corn sweeteners, February 2010)
    ok <- which(!is.na(v)); i <- seq_along(v); inside <- i >= min(ok) & i <= max(ok)
    v[inside] <- approx(ok, v[ok], xout = i[inside])$y; v
  }
  l <- function(name) fill(log(p[[name]]))
  data.frame(month = as.Date(p$month), cocoa = l("Cocoa"), sugar = l("Sugar, US"), dairy = l("Dairy products"),
             corn_sweetener = l("Corn sweeteners"),
             packaging = (l("Plastic packaging") + l("Paper boxes and containers")) / 2,
             freight = l("Truck freight"), coffee = l("Coffee, Arabica"))
}

# Simulate linked price paths by drawing blocks of consecutive past months, all items together.
# The average past change is removed, so the middle of the range is "no change".
# scaled = TRUE also stretches each past month to today's level of volatility.
simulate_paths <- function(changes, months = 12, n = 2000, block = 6, scaled = FALSE, lambda = 0.94) {
  x <- scale(as.matrix(changes), scale = FALSE); rows <- nrow(x)
  if (scaled) {
    v <- x^2; s <- v; s[1, ] <- colMeans(v[1:min(24, rows), , drop = FALSE])
    for (i in 2:rows) s[i, ] <- lambda * s[i - 1, ] + (1 - lambda) * v[i - 1, ]
    now <- lambda * s[rows, ] + (1 - lambda) * v[rows, ]
    x <- sweep(x / sqrt(s), 2, sqrt(now), "*")
  }
  starts <- matrix(sample.int(rows - block + 1, n * ceiling(months / block), replace = TRUE), nrow = n)
  idx <- do.call(cbind, lapply(seq_len(ncol(starts)), \(j) outer(starts[, j], 0:(block - 1), "+")))[, 1:months, drop = FALSE]
  out <- array(0, c(n, months, ncol(x)), dimnames = list(NULL, NULL, colnames(x)))
  for (k in seq_len(ncol(x))) out[, , k] <- t(apply(matrix(x[idx, k], n), 1, cumsum))
  out                                            # cumulative log change from today
}
