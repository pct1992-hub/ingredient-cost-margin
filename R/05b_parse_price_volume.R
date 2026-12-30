# Read Hershey's own split of sales growth into price and volume from each release (2022 Q3 onward).
source("R/config.R")
suppressPackageStartupMessages({library(dplyr); library(rvest); library(stringr)})
files <- list.files(file.path(latest_raw("sec"), "releases"), "^20.*991.*\\.htm$", full.names = TRUE)
one <- function(f) {
  for (tab in html_elements(read_html(f), "table")) {
    r <- str_squish(html_text(html_elements(tab, "tr")))
    i <- grep("^Total Company", r)
    if (!length(i) || !any(grepl("Organic Price", r))) next
    n <- str_extract_all(str_remove(r[i[1]], "Total Company"), "\\(?[0-9.]+\\)?(?= ?%)|\u2014(?= ?%)")[[1]]
    v <- as.numeric(str_replace_all(n, c("\u2014" = "0", "\\(" = "-", "\\)" = "")))
    filed <- as.Date(substr(basename(f), 1, 10)); q <- (as.integer(format(filed, "%m")) - 1) %/% 3
    y <- as.integer(format(filed, "%Y"))
    return(tibble(quarter = if (q == 0) paste0(y - 1, " Q4") else paste0(y, " Q", q),
                  sales_growth = v[1], price = v[length(v) - 1], volume_mix = v[length(v)]))
  }
}
pv <- bind_rows(lapply(files, one))
stopifnot(all(abs(pv$price + pv$volume_mix - pv$sales_growth) < 4.5))   # the rest is acquisitions and currency
write.csv(pv, "data/processed/price_volume.csv", row.names = FALSE)
