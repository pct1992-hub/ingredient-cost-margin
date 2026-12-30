# Build the quarterly margin table: data/processed/margin.csv
# Rule for repeated or restated values: use the latest filing that reports the period.
source("R/config.R")
suppressPackageStartupMessages({library(jsonlite); library(dplyr); library(tidyr)})
facts <- fromJSON(file.path(latest_raw("sec"), "companyfacts.json"))$facts$`us-gaap`

pull <- function(tags) {
  bind_rows(lapply(seq_along(tags), \(i) facts[[tags[i]]]$units$USD |> mutate(tag = tags[i], pref = i))) |>
    mutate(start = as.Date(start), end = as.Date(end), days = as.integer(end - start), val = val / 1e6)
}
latest <- function(x) x |> arrange(end, start, desc(filed), pref) |> distinct(start, end, .keep_all = TRUE)

gp   <- pull("GrossProfit")
cogs <- pull(c("CostOfGoodsAndServicesSold", "CostOfGoodsSold"))
rev  <- pull(c("RevenueFromContractWithCustomerExcludingAssessedTax", "SalesRevenueNet", "Revenues"))

label <- function(end) {                           # fiscal quarters end within days of the calendar quarter
  mid <- end - 15
  paste0(format(mid, "%Y"), " Q", (as.integer(format(mid, "%m")) + 2) %/% 3)
}
three_month <- function(x) latest(x) |> filter(days < 100) |> mutate(quarter = label(end)) |>
  arrange(desc(filed)) |> distinct(quarter, .keep_all = TRUE) |> select(quarter, end, val)
full_year <- function(x) latest(x) |> filter(days > 350) |> mutate(year = format(end, "%Y")) |>
  arrange(desc(filed)) |> distinct(year, .keep_all = TRUE) |> select(year, end, val)

# Gross profit is not tagged for the full years before 2014, so use revenue less cost of sales there.
add_from_cogs <- function(g, r, k, by) {
  d <- inner_join(r, k, by = by, suffix = c("_r", "_k"))
  d <- d |> mutate(end = end_r, val = val_r - val_k) |> select(all_of(names(g)))
  bind_rows(g, anti_join(d, g, by = by))
}
q_rev <- three_month(rev); fy_rev <- full_year(rev)
q_gp  <- add_from_cogs(three_month(gp), q_rev, three_month(cogs), "quarter")
fy_gp <- add_from_cogs(full_year(gp), fy_rev, full_year(cogs), "year")

# Fourth quarter: use the three-month figure when an annual report gives one. Otherwise take the full year
# less the three quarters above, not the nine-month total, so restated and original figures never mix.
fill_q4 <- function(q, fy) {
  first3 <- q |> filter(!grepl("Q4", quarter)) |> mutate(year = substr(quarter, 1, 4)) |>
    group_by(year) |> summarise(n = n(), first3 = sum(val)) |> filter(n == 3)
  q4 <- inner_join(fy, first3, by = "year") |> transmute(quarter = paste(year, "Q4"), end, val = val - first3)
  bind_rows(q, anti_join(q4, q, by = "quarter")) |> arrange(quarter)
}
margin <- inner_join(fill_q4(q_gp, fy_gp) |> rename(gross_profit = val),
                     fill_q4(q_rev, fy_rev) |> select(quarter, revenue = val), by = "quarter") |>
  filter(quarter >= "2009")

# Paper hedge gains and losses, again taking the latest release that reports the quarter.
rel <- read.csv("data/processed/release_reconciliation.csv") |> mutate(filed = as.Date(filed))
q_end <- function(filed, back = 0) {               # the quarter a release reports on
  q <- (as.integer(format(filed, "%m")) - 1) %/% 3        # 0 means the fourth quarter of last year
  y <- as.integer(format(filed, "%Y")) - back
  ifelse(q == 0, paste0(y - 1, " Q4"), paste0(y, " Q", q))
}
lines <- rel |> mutate(kind = case_when(grepl("mark-to-market", line, ignore.case = TRUE) ~ "m2m",
                                        grepl("^non-gaap", line, ignore.case = TRUE) ~ "company_adjusted",
                                        grepl("^reported", line, ignore.case = TRUE) ~ "release_gp")) |>
  filter(!is.na(kind))
long <- bind_rows(lines |> transmute(quarter = q_end(filed), kind, value = current / 1e3, filed),
                  lines |> transmute(quarter = q_end(filed, 1), kind, value = prior_year / 1e3, filed)) |>
  filter(!is.na(value))
wide <- long |> arrange(desc(filed)) |> distinct(quarter, kind, .keep_all = TRUE) |>
  select(-filed) |> pivot_wider(names_from = kind, values_from = value)

margin <- margin |>
  left_join(wide, by = "quarter") |>
  mutate(
         # Hershey later moved $23.358M of hedge losses into Q3 2015 (and out of Q4), so match its restated figure.
         m2m = ifelse(quarter == "2015 Q3", 23.358, m2m),
         hedge_loss = coalesce(m2m, 0),            # a loss is positive and is added back
         adjusted_gross_profit = gross_profit + hedge_loss,
         reported_margin = gross_profit / revenue, adjusted_margin = adjusted_gross_profit / revenue,
         company_adjusted_margin = company_adjusted / revenue) |>
  select(quarter, quarter_end = end, revenue, gross_profit, hedge_loss, adjusted_gross_profit,
         reported_margin, adjusted_margin, company_adjusted, company_adjusted_margin, release_gp)
write.csv(margin, "data/processed/margin.csv", row.names = FALSE, na = "")
