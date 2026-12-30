# Part B. The cost basket: a quarterly index of six costs, and what each one added.
# Weights are illustrative shares of the basket at 2022 prices. They are not Hershey's recipe or costs.
source("R/model_helpers.R")
base_weights <- c(cocoa = 0.35, sugar = 0.17, dairy = 0.15, corn_sweetener = 0.05, packaging = 0.18, freight = 0.10)
reweight <- function(cocoa) c(cocoa = cocoa, base_weights[-1] / sum(base_weights[-1]) * (1 - cocoa))
relative_prices <- function() {                  # each price divided by its 2022 average
  lp <- monthly_log_prices(); p <- exp(lp[basket_items])
  y22 <- format(lp$month, "%Y") == "2022"
  data.frame(month = lp$month, sweep(as.matrix(p), 2, colMeans(p[y22, ]), "/"))
}
quarter_of <- \(d) paste0(format(d, "%Y"), " Q", (as.integer(format(d, "%m")) + 2) %/% 3)
quarterly_relatives <- function(r = relative_prices()) r |> mutate(quarter = quarter_of(month)) |> group_by(quarter) |>
  summarise(months = n(), across(all_of(basket_items), mean), .groups = "drop")
basket_index <- function(q, w = base_weights) as.numeric(as.matrix(q[names(w)]) %*% w) * 100
