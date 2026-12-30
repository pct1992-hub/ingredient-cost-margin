# Save the full text of the filings needed for the hedging, acquisition, and price-and-volume checks:
# the latest annual reports and the two amended first-quarter 2025 reports.
source("R/config.R"); source("R/sec_request.R"); source("R/sec_filings.R")
out <- file.path(latest_raw("sec"), "reports"); dir.create(out, showWarnings = FALSE)
f <- sec_filings() |> filter((form == "10-K" & filingDate >= "2023-01-01") | form == "10-Q/A" & filingDate >= "2025-01-01" |
                               (form == "10-Q" & filingDate >= "2026-10-01"))
for (i in seq_len(nrow(f))) sec_save(paste0(f$folder[i], f$primaryDocument[i]),
  file.path(out, paste0(f$reportDate[i], "_", sub("/", "", f$form[i]), "_", f$filingDate[i], ".htm")))
print(list.files(out))
