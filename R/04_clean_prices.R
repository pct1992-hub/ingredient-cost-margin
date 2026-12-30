# Turn the saved World Bank and BLS copies into one tidy table: data/processed/prices.csv
source("R/config.R")
suppressPackageStartupMessages({library(readxl); library(dplyr); library(tidyr); library(jsonlite)})

wb_file <- file.path(latest_raw("worldbank"), "CMO-Historical-Data-Monthly.xlsx")
wb_raw <- suppressMessages(read_excel(wb_file, sheet = "Monthly Prices", col_names = FALSE, col_types = "text"))
hdr <- which(apply(wb_raw, 1, \(r) any(r == "Cocoa", na.rm = TRUE)))[1]
wb_names <- trimws(gsub("\\*+$", "", trimws(unlist(wb_raw[hdr, ]))))
wb_units <- gsub("^\\(|\\)$", "", trimws(unlist(wb_raw[hdr + 1, ])))

wb_keep <- c("Cocoa", "Sugar, US", "Sugar, world", "Coffee, Arabica", "Coffee, Robusta", "Maize",
             "Wheat, US SRW", "Wheat, US HRW", "Palm oil", "Soybean oil", "Coconut oil", "Orange",
             "Aluminum", "Crude oil, average", "Natural gas, US")
cols <- match(wb_keep, wb_names)
if (anyNA(cols)) stop("Missing from the World Bank file: ", paste(wb_keep[is.na(cols)], collapse = "; "))

wb_data <- wb_raw[(hdr + 2):nrow(wb_raw), ]
wb <- bind_rows(lapply(seq_along(cols), \(i) tibble(
  month = as.Date(paste0(sub("M", "-", wb_data[[1]]), "-01")),
  ingredient = wb_keep[i],
  value = suppressWarnings(as.numeric(wb_data[[cols[i]]])),   # the file marks gaps with a "…"
  unit = wb_units[cols[i]], source = "World Bank")))

ppi_dir <- latest_raw("bls_ppi")
ppi <- bind_rows(lapply(list.files(ppi_dir, "\\.json$", full.names = TRUE), \(f) {
  s <- fromJSON(f, simplifyVector = FALSE)$Results$series
  bind_rows(lapply(s, \(x) bind_rows(lapply(x$data, \(d) tibble(
    series_id = x$seriesID, year = d$year, period = d$period, value = d$value,
    note = paste(unlist(lapply(d$footnotes, `[[`, "text")), collapse = "; "))))))
})) |>
  filter(period != "M13") |>                                  # M13 is an annual average
  mutate(month = as.Date(paste(year, sub("M", "", period), "01", sep = "-")),
         value = suppressWarnings(as.numeric(value))) |>
  left_join(ppi_series, by = "series_id") |>
  transmute(month, ingredient = item, value, unit = "index", source = "BLS PPI", series_id, note)

prices <- bind_rows(wb, ppi) |> filter(month >= as.Date("2005-01-01")) |> arrange(source, ingredient, month)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
write.csv(prices, "data/processed/prices.csv", row.names = FALSE, na = "")
