# Quarterly prices next to reported and adjusted gross margin: one table and one figure. No model.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(ggplot2); library(patchwork)})
p <- read.csv("data/processed/prices.csv"); m <- read.csv("data/processed/margin.csv")

quarterly <- p |> filter(ingredient %in% c("Cocoa", "Sugar, US", "Sugar, world", "Dairy products")) |>
  mutate(quarter = paste0(substr(month, 1, 4), " Q", (as.integer(substr(month, 6, 7)) + 2) %/% 3)) |>
  group_by(quarter, ingredient) |> summarise(value = mean(value), .groups = "drop") |>
  pivot_wider(names_from = ingredient, values_from = value) |>
  rename(cocoa_usd_kg = Cocoa, sugar_us_usd_kg = `Sugar, US`, sugar_world_usd_kg = `Sugar, world`,
         dairy_index_1982_100 = `Dairy products`)
view <- inner_join(quarterly, m |> select(quarter, reported_margin, adjusted_margin, hedge_loss), by = "quarter")
write.csv(view, "data/processed/quarterly_view.csv", row.names = FALSE)

d <- view |> filter(quarter >= "2016") |>
  mutate(t = as.integer(substr(quarter, 1, 4)) + (as.integer(substr(quarter, 7, 7)) - 0.5) / 4)
ink <- "#191919"; soft <- "#666666"; blue <- "#257de0"; orange <- "#f47230"; end <- max(d$t)
base <- theme_minimal(base_size = 11, base_family = "Segoe UI") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e8e8e8", linewidth = 0.3),
        plot.title = element_text(size = 11, face = "bold", colour = ink), axis.title = element_blank(),
        axis.text = element_text(colour = soft), plot.margin = margin(4, 8, 4, 4))
x <- scale_x_continuous(breaks = 2016:2026, limits = c(2016, 2027.7), expand = c(0.005, 0))
shade <- annotate("rect", xmin = 2024, xmax = 2025, ymin = -Inf, ymax = Inf, fill = "#f1f1f1")
tag <- function(y, text) annotate("text", x = end + 0.12, y = y, label = text, hjust = 0, size = 3.1, colour = ink, family = "Segoe UI")
last <- \(v) d[[v]][which.max(d$t)]
hide <- theme(axis.text.x = element_blank())

a <- ggplot(d, aes(t, cocoa_usd_kg)) + shade + geom_line(colour = ink, linewidth = 0.8) + x + base + hide +
  scale_y_continuous(limits = c(0, 10), breaks = c(0, 5, 10), labels = \(v) paste0("$", v)) +
  tag(last("cocoa_usd_kg"), "Cocoa") + labs(title = "Cocoa Price ($ per Kilogram)")
b <- ggplot(d, aes(t)) + shade + geom_line(aes(y = sugar_us_usd_kg), colour = ink, linewidth = 0.8) +
  geom_line(aes(y = sugar_world_usd_kg), colour = "#999999", linewidth = 0.8) + x + base + hide +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1), labels = \(v) sprintf("$%.2f", v)) +
  tag(last("sugar_us_usd_kg"), "US") + tag(last("sugar_world_usd_kg"), "World") + labs(title = "Sugar Price ($ per Kilogram)")
c <- ggplot(d, aes(t, dairy_index_1982_100)) + shade + geom_line(colour = ink, linewidth = 0.8) + x + base + hide +
  scale_y_continuous(limits = c(150, 260), breaks = c(150, 200, 250)) +
  tag(last("dairy_index_1982_100"), "Dairy") + labs(title = "US Dairy Producer Price Index (1982 = 100)")
g <- ggplot(d, aes(t)) + shade + geom_line(aes(y = reported_margin), colour = orange, linewidth = 0.8) +
  geom_line(aes(y = adjusted_margin), colour = blue, linewidth = 1.1) + x + base +
  scale_y_continuous(limits = c(0.28, 0.56), breaks = c(0.3, 0.4, 0.5), labels = \(v) paste0(100 * v, "%")) +
  tag(last("reported_margin") + 0.006, "Reported") + tag(last("adjusted_margin") - 0.006, "Adjusted") +
  annotate("text", x = 2024.5, y = 0.555, label = "2024", size = 3.1, colour = soft, family = "Segoe UI") +
  labs(title = "Hershey Gross Margin: Reported and Without Paper Hedge Gains and Losses")
fig <- a / b / c / g + plot_layout(heights = c(1, 0.8, 0.8, 1.7)) +
  plot_annotation(title = "Without Paper Hedge Gains, Hershey's Margin Was Already Falling in 2024",
    subtitle = "Quarterly Average Prices and Gross Margin, 2016 to Third Quarter 2026",
    caption = paste("Margin axis starts at 28% and dairy axis at 150. Shaded area is 2024. Moving together does not prove cause: price increases, volume, and hedging also matter.",
      "Sources: World Bank Commodity Price Data, downloaded December 29, 2026 (CC BY 4.0); US Bureau of Labor Statistics, December 30, 2026; Hershey SEC filings.",
      "BLS.gov cannot vouch for the data or analyses derived from these data after retrieval. Independent analysis by Peter Thompson. Not investment advice.", sep = "\n"),
    theme = theme(text = element_text(family = "Segoe UI"), plot.title = element_text(size = 15, face = "bold", colour = ink),
      plot.subtitle = element_text(size = 11, colour = soft), plot.caption = element_text(size = 7.6, colour = soft, hjust = 0, lineheight = 1.15)))
dir.create("output", showWarnings = FALSE)
ggsave("output/prices_and_margin.png", fig, device = ragg::agg_png, width = 9.5, height = 9, dpi = 200, bg = "white")
