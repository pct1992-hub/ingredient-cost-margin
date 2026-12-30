# One table of Hershey's filings, built from the saved SEC lists.
suppressPackageStartupMessages({library(jsonlite); library(dplyr)})
sec_filings <- function(dir = latest_raw("sec")) {
  keep <- c("accessionNumber", "filingDate", "reportDate", "form", "items", "primaryDocument")
  now <- fromJSON(file.path(dir, "submissions.json"))$filings$recent
  old <- fromJSON(file.path(dir, "submissions-001.json"))
  bind_rows(as.data.frame(now[keep]), as.data.frame(old[keep])) |>
    mutate(folder = paste0("https://www.sec.gov/Archives/edgar/data/47111/", gsub("-", "", accessionNumber), "/"))
}
