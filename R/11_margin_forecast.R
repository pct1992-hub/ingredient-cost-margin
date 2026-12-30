# Test the delay model from the ends of 2023, 2024, and 2025, then forecast five quarters.
# Each test sees only prices and margins available at its start. The delay is also chosen from past data only.
source("R/10_lag_model.R")
next_q <- function(q, k = 1) { n <- as.integer(substr(q, 1, 4)) * 4 + as.integer(substr(q, 7, 7)) - 1 + k; paste0(n %/% 4, " Q", n %% 4 + 1) }

margin_forecast <- function(last_month, last_margin, steps = 5, w = base_weights, n = 4000, window = NULL, seed = 1) {
  set.seed(seed)
  lp <- monthly_log_prices(); known <- lp[lp$month <= last_month, ]; r <- relative_prices(); r <- r[r$month <= last_month, ]
  past <- known[known$month >= as.Date("2009-06-01"), basket_items]
  end_q <- next_q(last_margin, steps); m_end <- as.Date(sprintf("%s-%02d-01", substr(end_q, 1, 4), 3 * as.integer(substr(end_q, 7, 7))))
  ahead <- seq(last_month, m_end, by = "month")[-1]; H <- length(ahead)
  sim <- simulate_paths(apply(as.matrix(past), 2, diff), H, n, scaled = TRUE)
  monthly_past <- as.numeric(as.matrix(r[names(w)]) %*% w) * 100
  now <- unlist(r[nrow(r), names(w)])
  fut <- Reduce(`+`, lapply(names(w), \(k) w[[k]] * now[[k]] * exp(sim[, , k]))) * 100          # paths by month
  nochange <- rep(sum(w * now) * 100, H)
  qs <- quarter_of(c(r$month, ahead)); uq <- unique(qs); np <- nrow(r)
  Qp <- vapply(uq, \(u) { i <- which(qs == u); a <- i[i <= np]; b <- i[i > np] - np
    (sum(monthly_past[a]) + (if (length(b)) rowSums(fut[, b, drop = FALSE]) else rep(0, n))) / length(i) }, numeric(n))
  Q0 <- vapply(uq, \(u) mean(c(monthly_past, nochange)[qs == u]), 0)
  G <- \(M) cbind(matrix(NA, nrow(M), 4), 100 * (M[, -(1:4), drop = FALSE] / M[, 1:(ncol(M) - 4), drop = FALSE] - 1))
  Gp <- G(Qp); G0 <- as.numeric(G(matrix(Q0, 1)))
  d <- lag_data(w) |> filter(quarter <= last_margin); g_hist <- d$basket_growth
  use <- complete.cases(vapply(0:8, \(k) back(g_hist, k), numeric(nrow(d)))) & !is.na(d$margin_change); y <- d$margin_change[use]
  fits <- vapply(windows, \(v) { x <- window_mean(g_hist, v)[use]; c(r2(x, y), slope(x, y)) }, c(0, 0))
  if (is.null(window)) window <- names(windows)[which.max(ifelse(fits[2, ] < 0, fits[1, ], -1))]   # cost up, margin down
  x <- window_mean(g_hist, windows[[window]])[use]; b <- slope(x, y); a <- mean(y) - b * mean(x); e <- y - a - b * x; N <- length(y)
  coefs <- t(replicate(n, { i <- as.vector(outer(0:3, sample.int(N - 3, ceiling(N / 4), TRUE), "+"))[1:N]; s <- slope(x[i], y[i]); c(mean(y[i]) - s * mean(x[i]), s) }))
  st <- sample.int(N - steps + 1, n, TRUE); m <- d$adjusted_margin * 100; names(m) <- d$quarter
  sims <- matrix(NA, n, steps); mid <- numeric(steps); fq <- vapply(1:steps, \(k) next_q(last_margin, k), "")
  for (k in 1:steps) {
    j <- match(fq[k], uq) - windows[[window]]; xs <- rowMeans(Gp[, j, drop = FALSE]); x0 <- mean(G0[j]); base <- next_q(fq[k], -4)
    b_s <- if (base %in% names(m)) m[[base]] else sims[, match(base, fq)]; b_0 <- if (base %in% names(m)) m[[base]] else mid[match(base, fq)]
    sims[, k] <- b_s + coefs[, 1] + coefs[, 2] * xs + e[st + k - 1]; mid[k] <- b_0 + a + b * x0
  }
  yr <- sims[, steps - 3:0, drop = FALSE]
  list(window = window, slope = b, r2 = r2(x, y), naive = mean(tail(m, 4)), Qp = Qp, uq = uq, sims = sims,
       table = data.frame(period = c(fq, paste(substr(end_q, 1, 4), "Average")), estimate = c(mid, mean(mid[steps - 3:0])),
                          lower = c(apply(sims, 2, quantile, .1), quantile(rowMeans(yr), .1)), upper = c(apply(sims, 2, quantile, .9), quantile(rowMeans(yr), .9))))
}
if (sys.nframe() == 0) {
  act <- read.csv("data/processed/margin.csv"); am <- setNames(100 * act$adjusted_margin, act$quarter)
  hold <- do.call(rbind, lapply(2023:2025, \(y) do.call(rbind, lapply(c("Chosen From Past Data", "1 to 4"), \(how) {
    f <- margin_forecast(as.Date(paste0(y, "-12-01")), paste0(y, " Q3"), window = if (how == "1 to 4") how else NULL)
    t <- f$table; t$actual <- am[t$period]; k <- am[grepl(paste0("^", y + 1), names(am))]; if (length(k) == 4) t$actual[6] <- mean(k)
    cbind(start = paste("End of", y), how, delay = f$window, slope = f$slope, t, naive = f$naive) }))))
  write.csv(hold, "data/processed/holdout_margin.csv", row.names = FALSE)
  now <- margin_forecast(as.Date("2026-11-01"), "2026 Q3", n = 10000)
  saveRDS(now, "data/processed/current_forecast.rds")
  write.csv(cbind(now$table, delay = now$window, same_as_last_year = now$naive), "data/processed/margin_forecast_draft.csv", row.names = FALSE)
}
