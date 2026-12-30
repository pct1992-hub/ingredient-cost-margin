# Save everything the app needs in one small file, so it never calls an outside source.
source("R/09_basket.R")
lp <- monthly_log_prices(); last <- max(read.csv("data/processed/prices.csv")$month) |> as.Date()
lp <- lp[lp$month <= last, ]; stopifnot(!anyNA(tail(lp, 19)))
past <- as.matrix(lp[lp$month >= as.Date("2009-06-01"), all_items])
set.seed(2); sim <- exp(simulate_paths(apply(past, 2, diff), 13, 10000, scaled = TRUE))[1:2000, 1:12, ]   # same method and seed as R/12_decisions.R
history <- sweep(exp(tail(as.matrix(lp[all_items]), 19)), 2, exp(unlist(lp[nrow(lp), all_items])), "/")   # last 19 months, today = 1

# Ready-made cases come from what prices have done, not from guesses.
yearly <- \(k, y) mean(exp(lp[[k]][format(lp$month, "%Y") == y]))
rise <- \(k) { g <- exp(diff(lp[[k]], 12)) - 1; m <- lp$month[-(1:12)]; ok <- m >= as.Date("2009-06-01"); i <- which.max(g[ok]); list(pct = 100 * g[ok][i], month = m[ok][i]) }
low <- apply(sim[, 12, ], 2, quantile, 0.1)
none <- setNames(rep(0, length(all_items)), all_items); set <- \(k, v) replace(none, k, round(v))
sugar <- rise("sugar"); coffee <- rise("coffee")
cases <- list(
  "Base Case: Prices Stay Where They Are" = none,
  "Cocoa Repeats Its 2024 Jump" = set("cocoa", 100 * (yearly("cocoa", "2024") / yearly("cocoa", "2023") - 1)),
  "Sugar Spike" = set("sugar", sugar$pct),
  "Coffee Spike" = set("coffee", coffee$pct),
  "Every Price Rises 10%" = none + 10,
  "Prices Fall to the Low End of the Range" = round(100 * (low - 1)))
notes <- c("No ingredient price changes from today. This is the published price forecast.",
  "Cocoa's average price rose this much from 2023 to 2024.",
  sprintf("The largest 12-month rise in US sugar since 2009, in the year to %s.", format(sugar$month, "%B %Y")),
  sprintf("The largest 12-month rise in Arabica coffee since 2009, in the year to %s.", format(coffee$month, "%B %Y")),
  "Every ingredient, packaging, and freight price rises by the same amount.",
  "Each price falls to a level the model gives a 10% chance of going below in 12 months.")
saveRDS(list(last_month = last, forecast_date = as.Date("2026-12-30"), items = all_items, history = history, sim = round(sim, 4), cases = cases, case_notes = setNames(notes, names(cases))),
        "app/data/planner_data.rds", compress = "xz")
rng <- read.csv("data/processed/price_ranges.csv")
print(round(cbind(app_low = low, full_low = rng$nov27_lo, app_high = apply(sim[, 12, ], 2, quantile, 0.9), full_high = rng$nov27_hi), 3))
print(do.call(rbind, cases)); print(notes); cat("last month", format(last), " file KB", round(file.size("app/data/planner_data.rds") / 1024), "\n"); print(round(history[, c("cocoa", "sugar", "coffee")], 2))
