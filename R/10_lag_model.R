# Part B. How long after the cost basket moves does gross margin move?
# Both sides use the change from the same quarter a year earlier, which removes seasonal patterns.
source("R/09_basket.R")
back <- \(v, k) if (k == 0) v else c(rep(NA, k), head(v, -k))
windows <- lapply(0:5, \(k) k:(k + 3)); names(windows) <- vapply(windows, \(w) paste0(w[1], " to ", w[4]), "")

lag_data <- function(w = base_weights, q = quarterly_relatives()) {
  q$basket <- basket_index(q, w)
  d <- left_join(q |> select(quarter, months, basket), read.csv("data/processed/margin.csv") |>
                   select(quarter, adjusted_margin, reported_margin), by = "quarter") |>
    left_join(read.csv("data/processed/price_volume.csv") |> select(quarter, price), by = "quarter")
  d |> mutate(basket_growth = 100 * (basket / back(basket, 4) - 1),
              margin_change = 100 * (adjusted_margin - back(adjusted_margin, 4)),
              # cost per unit: undo Hershey's own price increases, reported from the third quarter of 2022
              unit_cost_growth = 100 * ((1 - adjusted_margin) / (1 - back(adjusted_margin, 4)) * (1 + price / 100) - 1))
}
window_mean <- \(g, w) rowMeans(vapply(w, \(k) back(g, k), numeric(length(g))))
r2 <- \(x, y) cor(x, y)^2; slope <- \(x, y) cov(x, y) / var(x)

if (sys.nframe() == 0) {
  d <- lag_data(); set.seed(20261230)
  X1 <- vapply(0:8, \(k) back(d$basket_growth, k), numeric(nrow(d))); X4 <- vapply(windows, \(w) window_mean(d$basket_growth, w), numeric(nrow(d)))
  full <- complete.cases(X1); odd <- d$quarter %in% c("2024 Q1", "2024 Q2", "2025 Q1", "2025 Q2")
  sets <- list("Margin, All Quarters" = list("margin_change", full), "Margin, Before 2024" = list("margin_change", full & d$quarter < "2024"),
               "Margin, Without Unusual Quarters" = list("margin_change", full & !odd),
               "Unit Cost, Price Increases Removed" = list("unit_cost_growth", full))
  boot <- function(y, X, B = 2000, block = 4) {   # redraw blocks of four quarters to see how sure we are
    n <- length(y); t(replicate(B, {
      i <- as.vector(outer(0:(block - 1), sample.int(n - block + 1, ceiling(n / block), TRUE), "+"))[1:n]
      s <- vapply(seq_len(ncol(X)), \(j) c(r2(X[i, j], y[i]), slope(X[i, j], y[i])), c(0, 0)); c(s[1, ], s[2, ]) }))
  }
  out <- list(); pick <- list()
  for (nm in names(sets)) {
    y <- d[[sets[[nm]][[1]]]]; ok <- sets[[nm]][[2]] & !is.na(y); sgn <- if (sets[[nm]][[1]] == "margin_change") -1 else 1
    for (type in c("Single Quarter", "Four-Quarter Average")) {
      X <- (if (type == "Single Quarter") X1 else X4)[ok, ]; b <- boot(y[ok], X); k <- ncol(X)
      lab <- if (type == "Single Quarter") as.character(0:8) else names(windows)
      signed <- b[, 1:k] * (sgn * b[, k + 1:k] > 0)          # only count the expected direction
      best <- max.col(signed, ties.method = "first")
      out[[length(out) + 1]] <- data.frame(measure = nm, type, delay = lab, quarters = sum(ok),
        r2 = apply(X, 2, r2, y[ok]), slope = apply(X, 2, slope, y[ok]), slope_lo = apply(b[, k + 1:k], 2, quantile, .1),
        slope_hi = apply(b[, k + 1:k], 2, quantile, .9), chosen_share = tabulate(best, k) / length(best))
    }
  }
  lag <- do.call(rbind, out); write.csv(lag, "data/processed/lag_results.csv", row.names = FALSE)
  sens <- do.call(rbind, lapply(seq(0.20, 0.50, 0.05), \(cw) { z <- lag_data(reweight(cw))
    do.call(rbind, lapply(c("margin_change", "unit_cost_growth"), \(v) do.call(rbind, lapply(names(windows), \(n) {
      x <- window_mean(z$basket_growth, windows[[n]]); ok <- full & !is.na(z[[v]]) & !is.na(x)
      data.frame(cocoa = cw, measure = v, delay = n, r2 = r2(x[ok], z[[v]][ok]), slope = slope(x[ok], z[[v]][ok])) }))))}))
  write.csv(sens, "data/processed/weight_sensitivity.csv", row.names = FALSE)
}
