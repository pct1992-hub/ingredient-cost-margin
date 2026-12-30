# Data, number formats, and charts for the report. Everything is read from saved results; nothing is refitted here.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork)})
root <- if (dir.exists("data/processed")) "." else ".."
rd <- \(name) read.csv(file.path(root, "data/processed", name))

# ---- Number formats ----
pct <- \(x, d = 1) paste0(formatC(x, format = "f", digits = d), "%")
num <- \(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")
usd <- \(x, d = 2) paste0("$", num(x, d))
signed <- \(x, d = 1) { x <- round(x, d); paste0(ifelse(x > 0, "+", ""), num(x, d)) }
span <- \(lo, hi, f = pct) paste(f(lo), "to", f(hi))

# ---- Saved results ----
prices <- rd("prices.csv"); margin <- rd("margin.csv") |> mutate(year = substr(quarter, 1, 4))
published <- read.csv(file.path(root, "forecasts/2026-12-30/forecast.csv"))
lag <- rd("lag_results.csv"); sens <- rd("weight_sensitivity.csv"); holdout <- rd("holdout_margin.csv") |> filter(how == "Chosen From Past Data")
backtest <- rd("backtest.csv"); ranges <- rd("backtest_ranges.csv") |> filter(scaled, !is.na(actual)) |> mutate(hit = actual >= lo & actual <= hi)
price_cases <- rd("price_increase_cases.csv"); hedging <- rd("hedging_cases.csv"); risk <- rd("risk_ranking.csv")
contrib <- rd("basket_contributions.csv"); basket <- rd("basket.csv"); price_volume <- rd("price_volume.csv")
labels <- c(cocoa = "Cocoa", sugar = "US Sugar", dairy = "Dairy", corn_sweetener = "Corn Sweetener", packaging = "Packaging", freight = "Freight")
at <- \(q) as.integer(substr(q, 1, 4)) + (as.integer(substr(q, 7, 7)) - 0.5) / 4
stopifnot(isTRUE(all.equal(published, rd("forecast.csv"))))     # the report must use the published forecast

# ---- Look: orange is cost, blue is margin, gray is everything else ----
ink <- "#1f1f1f"; soft <- "#5f5f5f"; cost <- "#c4500c"; blue <- "#1f6fd0"; gray <- "#8c8c8c"; pale <- "#c9c9c9"; ff <- "Segoe UI"
look <- theme_minimal(base_size = 10, base_family = ff) + theme(
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e8e8e8", linewidth = 0.3),
  axis.title = element_text(size = 9, colour = soft), axis.text = element_text(size = 8.5, colour = soft), strip.text = element_text(size = 9.5, colour = ink, hjust = 0),
  plot.title = element_text(size = 11.5, face = "bold", colour = ink), plot.title.position = "plot", plot.subtitle = element_text(size = 9.5, colour = soft), plot.margin = margin(4, 6, 4, 4))
note <- \(x, y, label, h = 0, colour = ink, ...) annotate("text", x = x, y = y, label = label, hjust = h, size = 3, colour = colour, family = ff, lineheight = 0.95, ...)
as_pct <- \(v) paste0(v, "%")
# Year labels sit under the middle of each year, and a faint line marks where each year starts.
years <- \(from, to, limits = NULL) scale_x_continuous(breaks = from:to + 0.5, labels = from:to, minor_breaks = from:(to + 1), limits = limits, expand = c(0.005, 0))
year_lines <- theme(panel.grid.minor.x = element_line(colour = "#efefef", linewidth = 0.3))

chart_story <- function() {
  c1 <- prices |> filter(ingredient == "Cocoa", month >= "2019-01-01") |> mutate(t = as.integer(substr(month, 1, 4)) + (as.integer(substr(month, 6, 7)) - 0.5) / 12)
  m <- margin |> filter(quarter >= "2019") |> mutate(t = at(quarter)); top <- c1[which.max(c1$value), ]; low <- m[which.min(m$adjusted_margin), ]; end <- tail(m, 1)
  x <- list(years(2019, 2026, c(2019, 2028)))
  a <- ggplot(c1, aes(t, value)) + geom_line(colour = cost, linewidth = 0.9) + geom_point(data = top, colour = cost, size = 2) + x + look + year_lines +
    note(top$t + 0.12, top$value + 0.35, paste0("Peak: ", usd(top$value), " in January 2025")) + scale_y_continuous(limits = c(0, 12), breaks = c(0, 4, 8, 12), labels = \(v) paste0("$", v)) +
    labs(title = "Cocoa Price ($ per Kilogram)", x = NULL, y = NULL)
  b <- ggplot(m, aes(t)) + geom_line(aes(y = 100 * reported_margin), colour = gray, linewidth = 0.7) + geom_line(aes(y = 100 * adjusted_margin), colour = blue, linewidth = 1) +
    geom_point(data = low, aes(y = 100 * adjusted_margin), colour = blue, size = 2) + x + look + year_lines +
    note(end$t + 0.12, 100 * end$reported_margin + 0.8, "Reported", colour = soft) + note(end$t + 0.12, 100 * end$adjusted_margin - 0.8, "Without Paper\nHedge Gains\nand Losses", vjust = 0.8) +
    note(low$t + 0.14, 100 * low$adjusted_margin - 0.6, paste0("Low: ", pct(100 * low$adjusted_margin), "\nThird Quarter 2025")) +
    scale_y_continuous(limits = c(28, 56), breaks = c(30, 40, 50), labels = as_pct) + labs(title = "Hershey Gross Margin by Quarter", x = NULL, y = NULL)
  a / b + plot_layout(heights = c(1, 1.35))
}
chart_contributions <- function() {
  d <- contrib |> transmute(year = factor(year), Cocoa = cocoa, `The Other Five Costs` = total - cocoa) |> pivot_longer(-year) |> mutate(name = factor(name, c("Cocoa", "The Other Five Costs")))
  ggplot(d, aes(year, value, fill = name)) + geom_hline(yintercept = 0, colour = gray, linewidth = 0.4) + geom_col(position = position_dodge(0.76), width = 0.68) +
    geom_text(aes(label = signed(value), vjust = ifelse(value >= 0, -0.5, 1.4)), position = position_dodge(0.76), size = 2.7, colour = ink, family = ff) +
    scale_fill_manual(values = c(cost, pale), name = NULL) + scale_y_continuous(limits = c(-32, 60), breaks = c(-20, 0, 20, 40, 60)) + look +
    theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = 9, colour = ink), legend.key.size = unit(0.35, "cm")) +
    labs(title = "What Cocoa and the Other Costs Added to the Basket Each Year", x = NULL, y = "Percentage Points")
}
chart_delay <- function() {
  d <- lag |> filter(type == "Four-Quarter Average", measure %in% c("Margin, All Quarters", "Unit Cost, Price Increases Removed")) |> group_by(measure) |> mutate(best = r2 == max(r2)) |> ungroup() |>
    mutate(measure = ifelse(grepl("Margin", measure), paste0("Gross Margin (", quarters, " Quarters)"), paste0("Cost per Unit, Price Increases Removed (", quarters, " Quarters)")),
           measure = factor(measure, unique(measure)))
  ggplot(d, aes(delay, 100 * r2, fill = best)) + geom_col(width = 0.62) + geom_text(aes(label = pct(100 * r2, 0)), vjust = -0.5, size = 3, colour = ink, family = ff) + facet_wrap(~measure) +
    scale_fill_manual(values = c(pale, blue), guide = "none") + scale_y_continuous(limits = c(0, 62), breaks = c(0, 20, 40, 60), labels = as_pct) + look +
    labs(title = "How Much of the Yearly Change Each Delay Explains", x = "Quarters Since the Cost Basket Moved", y = "Share Explained")
}
chart_tests <- function() {
  f <- holdout |> filter(!grepl("Average", period), !is.na(actual)) |> mutate(t = at(period))
  name <- c("End of 2023" = "Made at the End of 2023", "End of 2024" = "Made at the End of 2024", "End of 2025" = "Made at the End of 2025")
  a <- do.call(rbind, lapply(unique(f$start), \(s) { g <- f[f$start == s, ]; margin |> mutate(t = at(quarter), start = s) |> filter(t >= min(g$t) - 1.01, t <= max(g$t) + 0.01) }))
  f$panel <- name[f$start]; a$panel <- name[a$start]; n <- f |> group_by(panel) |> summarise(t0 = min(t), t1 = max(t), naive = first(naive))
  ggplot() + geom_linerange(data = f, aes(t, ymin = lower, ymax = upper), colour = blue, alpha = 0.3, linewidth = 3) + geom_segment(data = n, aes(x = t0 - 0.1, xend = t1 + 0.1, y = naive, yend = naive), colour = gray, linetype = "22", linewidth = 0.6) +
    geom_line(data = a, aes(t, 100 * adjusted_margin), colour = ink, linewidth = 0.8) + geom_point(data = f, aes(t, estimate), colour = blue, size = 1.9) +
    facet_wrap(~panel, scales = "free_x") + scale_x_continuous(breaks = 2022:2026 + 0.5, labels = 2022:2026, minor_breaks = 2022:2027) +
    scale_y_continuous(limits = c(28, 50.5), breaks = c(30, 40, 50), labels = as_pct) + look + year_lines + theme(panel.spacing = unit(0.5, "cm")) + labs(title = "Three Past Forecasts of Adjusted Gross Margin Against What Happened",
      subtitle = "Black: actual. Blue: forecast and its first range. Dashed: same as the last four quarters.", x = NULL, y = NULL)
}
chart_forecast <- function() {
  m <- margin |> filter(quarter >= "2019") |> mutate(t = at(quarter), v = 100 * adjusted_margin); f <- published |> filter(grepl("Q", period)) |> mutate(t = at(period)); end <- tail(m, 1); nv <- published$estimate[grepl("Same as", published$item)]
  ggplot() + geom_ribbon(data = f, aes(t, ymin = lower, ymax = upper), fill = blue, alpha = 0.16) + geom_line(data = m, aes(t, v), colour = ink, linewidth = 0.9) +
    geom_line(data = rbind(data.frame(t = end$t, estimate = end$v), f[c("t", "estimate")]), aes(t, estimate), colour = blue, linewidth = 1) + geom_point(data = f, aes(t, estimate), colour = blue, size = 1.7) +
    geom_segment(aes(x = min(f$t), xend = max(f$t), y = nv, yend = nv), colour = gray, linetype = "22", linewidth = 0.6) + note(2020.6, 47.2, "Actual") + note(max(f$t) + 0.08, tail(f$estimate, 1) + 1.1, "Forecast", colour = blue) +
    note(max(f$t) + 0.08, nv - 1.2, "Same as Last\nFour Quarters", colour = soft) + note(2027.4, 38.3, "80% Range", 0.5, colour = blue) + years(2019, 2027, c(2019, 2029.2)) +
    scale_y_continuous(limits = c(30, 50), labels = as_pct) + look + year_lines + labs(title = "Hershey Adjusted Gross Margin, with the Forecast Dated December 30, 2026", x = NULL, y = NULL)
}
chart_risk <- function() {
  d <- risk |> mutate(item = factor(labels[item], rev(labels[item]))) |> pivot_longer(c(margin_if_high, margin_if_low)) |> mutate(name = ifelse(name == "margin_if_high", "If the Price Is High", "If the Price Is Low"))
  ggplot(d, aes(value, item, fill = name)) + geom_vline(xintercept = 0, colour = gray, linewidth = 0.4) + geom_col(width = 0.6, position = "identity") + geom_text(aes(label = signed(value), hjust = ifelse(value < 0, 1.15, -0.15)), size = 3, colour = ink, family = ff) +
    scale_fill_manual(values = c(cost, blue), name = NULL) + scale_x_continuous(limits = c(-9.4, 5), breaks = c(-8, -4, 0, 4), labels = \(v) signed(v, 0)) + look +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e8e8e8", linewidth = 0.3), legend.position = "top", legend.justification = "left", legend.text = element_text(size = 9, colour = ink), legend.key.size = unit(0.35, "cm"), axis.text.y = element_text(colour = ink)) +
    labs(title = "How Far Each Cost Could Move Margin in 2027", x = "Change in Margin, in Points", y = NULL)
}
chart_hedging <- function() {
  d <- hedging |> mutate(who = factor(paste0(covered, "% Covered"), rev(paste0(covered, "% Covered"))))
  ggplot(d, aes(y = who)) + geom_segment(aes(x = low, xend = high, yend = who), colour = blue, alpha = 0.3, linewidth = 6) + geom_point(aes(x = middle), colour = blue, size = 2.6) + geom_text(aes(x = low, label = pct(low)), hjust = 1.25, size = 3, colour = ink, family = ff) +
    geom_text(aes(x = high, label = pct(high)), hjust = -0.25, size = 3, colour = ink, family = ff) + scale_x_continuous(limits = c(30.5, 47), breaks = c(32, 36, 40, 44), labels = as_pct) + look +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e8e8e8", linewidth = 0.3), axis.text.y = element_text(colour = ink)) + labs(title = "2027 Margin Range by Share of Cocoa Covered at November's Price", x = "Gross Margin", y = NULL)
}
