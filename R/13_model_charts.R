# Two figures for the results: the margin forecast with its range, and where the delay shows up.
suppressPackageStartupMessages({library(dplyr); library(ggplot2); library(patchwork)})
ink <- "#191919"; soft <- "#666666"; blue <- "#257de0"; ff <- "Segoe UI"
base <- theme_minimal(base_size = 11, base_family = ff) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(colour = "#e8e8e8", linewidth = 0.3), axis.title = element_text(size = 9.5, colour = soft),
  axis.text = element_text(colour = soft), plot.title = element_text(size = 11, face = "bold", colour = ink), strip.text = element_text(size = 10, colour = ink, hjust = 0))
at <- \(q) as.integer(substr(q, 1, 4)) + (as.integer(substr(q, 7, 7)) - 0.5) / 4
m <- read.csv("data/processed/margin.csv") |> filter(quarter >= "2019") |> mutate(t = at(quarter), v = 100 * adjusted_margin)
fc <- read.csv("data/processed/forecast.csv"); f <- fc |> filter(grepl("Q", period)) |> mutate(t = at(period)); nv <- fc$estimate[grepl("Same as", fc$item)]
lab <- \(x, y, s, h = 0) annotate("text", x = x, y = y, label = s, hjust = h, size = 3.1, colour = ink, family = ff)
end <- tail(m, 1)
a <- ggplot() + geom_ribbon(data = f, aes(t, ymin = lower, ymax = upper), fill = blue, alpha = 0.16) +
  geom_line(data = m, aes(t, v), colour = ink, linewidth = 0.9) +
  geom_line(data = rbind(data.frame(t = end$t, estimate = end$v), f[c("t", "estimate")]), aes(t, estimate), colour = blue, linewidth = 1) +
  geom_segment(aes(x = min(f$t), xend = max(f$t), y = nv, yend = nv), colour = soft, linetype = "22", linewidth = 0.6) +
  lab(max(f$t) + 0.07, tail(f$estimate, 1) + 0.9, "Delay model") + lab(max(f$t) + 0.07, nv - 0.9, "Same as last\nfour quarters") + lab(2021, 47.3, "Actual") +
  scale_x_continuous(breaks = 2019:2027, limits = c(2019, 2028.75), expand = c(0.01, 0)) + scale_y_continuous(limits = c(30, 50), labels = \(v) paste0(v, "%")) +
  base + labs(x = NULL, y = NULL, title = "Hershey Adjusted Gross Margin, with Forecast and Range")
l <- read.csv("data/processed/lag_results.csv") |> filter(type == "Four-Quarter Average", measure %in% c("Margin, All Quarters", "Unit Cost, Price Increases Removed")) |>
  mutate(best = r2 == ave(r2, measure, FUN = max), measure = ifelse(grepl("Margin", measure), "Gross Margin (57 Quarters)", "Cost per Unit, Price Increases Removed (17 Quarters)"))
b <- ggplot(l, aes(delay, 100 * r2, fill = best)) + geom_col(width = 0.62) + geom_text(aes(label = paste0(round(100 * r2), "%")), vjust = -0.5, size = 3.1, colour = ink, family = ff) +
  facet_wrap(~measure) + scale_fill_manual(values = c("#c9c9c9", blue), guide = "none") + scale_y_continuous(limits = c(0, 62), breaks = c(0, 20, 40, 60), labels = \(v) paste0(v, "%")) +
  base + labs(x = "Quarters Since the Cost Basket Moved", y = "Share of Yearly Change Explained", title = "Where the Delay Shows Up")
fig <- a / b + plot_layout(heights = c(1.25, 1)) + plot_annotation(title = "Margin May Hold Near 42% in 2027, but the Downside Is Wider",
  subtitle = "Draft Forecast Dated December 30, 2026",
  caption = paste("Shaded area is an 80% range, widened after testing because the first version held only half the time. The margin axis starts at 30%.",
    "The delay rests mostly on one cocoa spike. The cost basket uses example weights, not Hershey's recipe or costs.",
    "Sources: World Bank Commodity Price Data; US Bureau of Labor Statistics; Hershey SEC filings. BLS.gov cannot vouch for analyses derived from its data after retrieval.",
    "Independent analysis by Peter Thompson. Not investment advice.", sep = "\n"),
  theme = theme(text = element_text(family = ff), plot.title = element_text(size = 15, face = "bold", colour = ink), plot.subtitle = element_text(size = 11, colour = soft),
    plot.caption = element_text(size = 7.6, colour = soft, hjust = 0, lineheight = 1.15)))
ggsave("output/margin_forecast_and_delay.png", fig, device = ragg::agg_png, width = 9.5, height = 8.2, dpi = 200, bg = "white")
