# Part C. What to budget for, and what price increases and hedging can do.
# Also writes the tables the app and dashboard will read.
source("R/11_margin_forecast.R")
today <- "2026-12-30"
hold <- read.csv("data/processed/holdout_margin.csv") |> filter(how == "Chosen From Past Data", !grepl("Average", period), !is.na(actual))

# The hold-out ranges were too narrow. Find how much wider they needed to be to hold about 80% of the time.
need <- with(hold, ifelse(actual < estimate, (estimate - actual) / (estimate - lower), (actual - estimate) / (upper - estimate)))
widen <- unname(quantile(need, 0.8, type = 1)); cat("Hold-out quarters:", nrow(hold), " inside before:", sum(need <= 1), " widening:", round(widen, 2), "\n")
f <- readRDS("data/processed/current_forecast.rds"); t <- f$table
t$lower <- t$estimate - widen * (t$estimate - t$lower); t$upper <- t$estimate + widen * (t$upper - t$estimate)

# Ingredient ranges: linked paths from November 2026 through December 2027.
set.seed(2); n <- 10000
lp <- monthly_log_prices(); past <- lp[lp$month >= as.Date("2009-06-01"), all_items]; r <- relative_prices()
sim <- exp(simulate_paths(apply(as.matrix(past), 2, diff), 13, n, scaled = TRUE))
avg27 <- apply(sim[, 2:13, ], c(1, 3), mean)               # 2027 average as a multiple of today's price
q3 <- \(x) unname(quantile(x, c(.1, .5, .9)))
now <- unlist(r[nrow(r), basket_items]); share <- base_weights * now / sum(base_weights * now)     # basket shares at today's prices
rng <- do.call(rbind, lapply(all_items, \(k) data.frame(item = k, nov27_lo = q3(sim[, 12, k])[1], nov27_hi = q3(sim[, 12, k])[3],
  avg27_lo = q3(avg27[, k])[1], avg27_hi = q3(avg27[, k])[3])))
basket27 <- as.numeric(avg27[, basket_items] %*% share)

# Simple product math. Start from the last four quarters of adjusted margin.
c0 <- 1 - f$naive / 100
d <- lag_data(); x <- window_mean(d$basket_growth, 3:6); ok <- !is.na(d$unit_cost_growth); pass <- slope(x[ok], d$unit_cost_growth[ok])
margin <- \(basket, price = 0, p = pass) 100 * (1 - c0 * (1 + p * (basket - 1)) / (1 + price))
cocoa_shock <- \(up) 1 + share[["cocoa"]] * up
cases <- c("Basket Up 10%" = 1.10, "Basket Up 25%" = 1.25, "High End of 2027 Range" = q3(basket27)[3], "Cocoa Repeats Its 2024 Jump" = cocoa_shock(7.33 / 3.28 - 1))
prices <- do.call(rbind, lapply(names(cases), \(k) { g <- pass * (cases[[k]] - 1); p <- g; new <- c0 * (1 + g)
  data.frame(case = k, basket_change = 100 * (cases[[k]] - 1), margin_no_action = margin(cases[[k]]), price_to_hold_margin = 100 * p,
             price_to_hold_dollars = 100 * c0 * g, volume_can_lose = 100 * (1 - (1 - new) / (1 + p - new)),
             margin_low_pass = margin(cases[[k]], p = 0.10), margin_high_pass = margin(cases[[k]], p = 0.38)) }))
hedge <- do.call(rbind, lapply(c(0, .5, 1), \(h) { a <- avg27[, basket_items]; a[, "cocoa"] <- h + (1 - h) * a[, "cocoa"]; m <- margin(as.numeric(a %*% share))
  down <- avg27[, "cocoa"] <= quantile(avg27[, "cocoa"], .2); up <- avg27[, "cocoa"] >= quantile(avg27[, "cocoa"], .8)
  data.frame(covered = 100 * h, low = q3(m)[1], middle = q3(m)[2], high = q3(m)[3], if_cocoa_falls = mean(m[down]), if_cocoa_jumps = mean(m[up])) }))
risk <- do.call(rbind, lapply(basket_items, \(k) { z <- q3(avg27[, k]); data.frame(item = k, share_today = 100 * share[[k]],
  margin_if_high = margin(1 + share[[k]] * (z[3] - 1)) - margin(1), margin_if_low = margin(1 + share[[k]] * (z[1] - 1)) - margin(1)) })) |>
  mutate(spread = margin_if_low - margin_if_high) |> arrange(desc(spread))

# What each ingredient added to the basket each year.
q <- quarterly_relatives() |> mutate(year = substr(quarter, 1, 4)) |> group_by(year) |> summarise(across(all_of(basket_items), mean))
W <- sweep(as.matrix(q[basket_items]), 2, base_weights, "*") * 100; tot <- rowSums(W)
contrib <- data.frame(year = q$year[-1], 100 * diff(W) / head(tot, -1), total = 100 * (tot[-1] / head(tot, -1) - 1)) |> filter(year >= "2019")

save_csv <- \(x, name) write.csv(x, file.path("data/processed", name), row.names = FALSE)
save_csv(prices, "price_increase_cases.csv"); save_csv(hedge, "hedging_cases.csv"); save_csv(risk, "risk_ranking.csv")
save_csv(contrib, "basket_contributions.csv"); save_csv(rng, "price_ranges.csv")
long <- quarterly_relatives; m <- relative_prices()
save_csv(do.call(rbind, lapply(basket_items, \(k) data.frame(month = m$month, ingredient = k, weight = base_weights[[k]], contribution = 100 * base_weights[[k]] * m[[k]]))) |> filter(!is.na(contribution)), "basket.csv")
unit <- c(cocoa = 5.34, sugar = 0.90, coffee = 7.05)
fc <- rbind(data.frame(forecast_date = today, period = t$period, item = "Adjusted Gross Margin (%)", estimate = t$estimate, lower = t$lower, upper = t$upper),
            data.frame(forecast_date = today, period = "2027 Average", item = "Same as Last Four Quarters (%)", estimate = f$naive, lower = NA, upper = NA),
            data.frame(forecast_date = today, period = "2027 Average", item = paste(rng$item, "(today = 100)"), estimate = 100, lower = 100 * rng$avg27_lo, upper = 100 * rng$avg27_hi))
save_csv(fc, "forecast.csv")
bp <- read.csv("data/processed/backtest_prices.csv") |> transmute(forecast_date = origin, item, months_ahead = h, method, forecast = exp(forecast), actual = exp(actual))
save_csv(bp, "backtest.csv")
options(width = 170, digits = 4); print(fc); print(prices); print(hedge); print(risk); print(contrib); cat("pass", pass, "c0", c0, "basket27", q3(basket27), "\n"); print(100 * share)
