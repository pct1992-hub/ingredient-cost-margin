# Read the gross profit reconciliation from each saved earnings release:
# reported gross profit, the paper hedge gains and losses, and the company's own adjusted figure.
source("R/config.R")
suppressPackageStartupMessages({library(dplyr); library(rvest); library(stringr)})
files <- list.files(file.path(latest_raw("sec"), "releases"), "\\.htm$", full.names = TRUE)

numbers <- function(cells) {                      # "(113,352)" becomes -113352; "—" becomes 0
  x <- str_squish(cells); x <- x[!x %in% c("", "$", "%", ")", ")%")]
  x <- str_replace_all(x, c("^[—–-]+$" = "0", "[$,%)]" = "", "\\(" = "-", "\\s" = ""))
  suppressWarnings(as.numeric(x)) |> (\(v) v[!is.na(v)])()
}
rows_of <- function(tab) {
  r <- html_elements(tab, "tr")
  cells <- lapply(r, \(i) str_squish(html_text(html_elements(i, "td"))))
  label <- vapply(cells, \(x) {x <- x[x != ""]; if (length(x)) x[1] else ""}, "")
  list(label = label, cells = cells)
}
read_release <- function(f) {
  page <- read_html(f)
  out <- list()
  for (tab in html_elements(page, "table")) {
    r <- rows_of(tab)
    start <- grep("^(as )?reported gross profit|^gross profit.*as reported", r$label, ignore.case = TRUE)
    if (!length(start)) next
    end <- grep("^(non-gaap|adjusted) gross profit", r$label, ignore.case = TRUE)
    end <- end[end > start[1]][1]
    if (is.na(end)) next
    for (i in start[1]:end) {
      v <- numbers(setdiff(r$cells[[i]], r$label[i]))
      if (length(v)) out[[length(out) + 1]] <- tibble(file = basename(f), line = r$label[i], current = v[1],
                                                      prior_year = v[2], n = length(v))
    }
    break
  }
  bind_rows(out)
}
recon <- bind_rows(lapply(files, read_release)) |> mutate(filed = as.Date(substr(file, 1, 10)))
write.csv(recon, "data/processed/release_reconciliation.csv", row.names = FALSE)
