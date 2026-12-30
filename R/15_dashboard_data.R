# Writes the small cleaned tables the Power BI dashboard reads, into dashboard/data.
# Run this after the other scripts, then push the tables so that Refresh in Power BI picks them up.
suppressPackageStartupMessages(library(dplyr))
out <- "dashboard/data"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read_csv <- function(name) read.csv(file.path("data/processed", name))
save_csv <- function(x, name) {
  con <- file(file.path(out, name), "wb")        # keeps line endings the same on every computer
  on.exit(close(con))
  write.csv(x, con, row.names = FALSE, na = "", eol = "\n")
}

used <- c("Cocoa", "Sugar, US", "Dairy products", "Corn sweeteners", "Plastic packaging",
          "Paper boxes and containers", "Truck freight")
read_csv("prices.csv") |>
  filter(ingredient %in% used, month >= "2009-01-01", !is.na(value)) |>
  select(month, ingredient, value, unit, source, series_id) |>
  save_csv("prices.csv")

read_csv("basket.csv") |> filter(month >= "2009-07-01") |> save_csv("basket.csv")

read_csv("margin.csv") |>
  select(quarter, revenue, gross_profit, hedge_loss, reported_margin, adjusted_margin) |>
  save_csv("margin.csv")

read_csv("holdout_margin.csv") |>
  filter(how == "Chosen From Past Data", grepl(" Q", period), !is.na(actual)) |>
  select(start, period, estimate, lower, upper, actual, naive) |>
  save_csv("past_margin_tests.csv")

read_csv("backtest.csv") |>
  filter(item != "coffee", !is.na(actual), !is.na(forecast)) |>
  save_csv("past_price_tests.csv")
