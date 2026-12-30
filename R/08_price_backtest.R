# Part A. Can anything beat "next year's price equals today's price"? And how wide should the range be?
# Every forecast uses only data up to its start month. Uses today's revised data, not first releases.
source("R/model_helpers.R")
library(parallel)
lp <- monthly_log_prices(); lp <- lp[lp$month >= as.Date("2009-06-01"), ]
horizons <- c(3, 6, 12)
origins <- which(lp$month %in% seq(as.Date("2013-12-01"), as.Date("2025-09-01"), by = "3 months"))

features <- function(l, at) {                    # what the machine learning model sees at each month
  d <- \(k) l[at] - l[at - k]
  m <- vapply(at, \(i) mean(l[max(1, i - 35):i]), 0); s <- vapply(at, \(i) sd(diff(l[(i - 12):i])), 0)
  data.frame(d1 = d(1), d3 = d(3), d6 = d(6), d12 = d(12), gap = l[at] - m, vol = s)
}
one_origin <- function(o) {
  out <- list()
  for (it in all_items) {
    y <- lp[[it]][1:o]
    fits <- lapply(list(c(1, 1, 0), c(0, 1, 1), c(1, 1, 1), c(2, 1, 0)), \(k) tryCatch(arima(y, k), error = \(e) NULL))
    fits <- Filter(Negate(is.null), fits); best <- fits[[which.min(vapply(fits, AIC, 0))]]
    ar <- as.numeric(predict(best, 12)$pred)
    hw <- tryCatch({h <- HoltWinters(y, gamma = FALSE); as.numeric(predict(h, 12))}, error = \(e) rep(NA_real_, 12))
    for (h in horizons) {
      actual <- if (o + h <= nrow(lp)) lp[[it]][o + h] else NA
      out[[length(out) + 1]] <- data.frame(origin = lp$month[o], item = it, h, now = y[o], actual,
        method = c("No Change", "ARIMA", "Trend Smoothing"), forecast = c(y[o], ar[h], hw[h]))
    }
  }
  for (h in horizons) {                          # one random forest across all items for each horizon
    at <- 13:(o - h)
    tr <- do.call(rbind, lapply(all_items, \(it) cbind(features(lp[[it]], at), item = it, y = lp[[it]][at + h] - lp[[it]][at])))
    te <- do.call(rbind, lapply(all_items, \(it) cbind(features(lp[[it]], o), item = it)))
    tr$item <- factor(tr$item, all_items); te$item <- factor(te$item, all_items)
    fit <- ranger::ranger(y ~ ., tr, num.trees = 300, min.node.size = 20, seed = 1, num.threads = 1)
    now <- vapply(all_items, \(it) lp[[it]][o], 0)
    act <- vapply(all_items, \(it) if (o + h <= nrow(lp)) lp[[it]][o + h] else NA_real_, 0)
    out[[length(out) + 1]] <- data.frame(origin = lp$month[o], item = all_items, h, now, actual = act,
      method = "Random Forest", forecast = now + predict(fit, te, num.threads = 1)$predictions)
  }
  set.seed(1000 + o)
  ch <- apply(as.matrix(lp[1:o, all_items]), 2, diff)
  cover <- do.call(rbind, lapply(c(FALSE, TRUE), \(s) {
    sim <- simulate_paths(ch, 12, 2000, scaled = s)
    do.call(rbind, lapply(horizons, \(h) data.frame(origin = lp$month[o], item = all_items, h, scaled = s,
      lo = apply(sim[, h, ], 2, quantile, 0.1), hi = apply(sim[, h, ], 2, quantile, 0.9),
      actual = vapply(all_items, \(it) if (o + h <= nrow(lp)) lp[[it]][o + h] - lp[[it]][o] else NA_real_, 0))))
  }))
  list(point = do.call(rbind, out), cover = cover)
}
cl <- makeCluster(max(2, min(8, detectCores() - 4)))
clusterExport(cl, c("lp", "horizons", "all_items", "features", "simulate_paths"))
res <- parLapply(cl, origins, one_origin); stopCluster(cl)
point <- do.call(rbind, lapply(res, `[[`, "point")); cover <- do.call(rbind, lapply(res, `[[`, "cover"))
rownames(point) <- rownames(cover) <- NULL
write.csv(point, "data/processed/backtest_prices.csv", row.names = FALSE)
write.csv(cover, "data/processed/backtest_ranges.csv", row.names = FALSE)
