# Save Hershey's quarterly earnings releases (8-K, item 2.02, exhibit 99.1) for the company's own
# adjusted margin, and its figures on price and volume.
source("R/config.R"); source("R/sec_request.R"); source("R/sec_filings.R")
out <- file.path(latest_raw("sec"), "releases"); dir.create(out, showWarnings = FALSE)
f <- sec_filings() |> filter(form == "8-K", grepl("2.02", items, fixed = TRUE), filingDate >= "2015-01-01")
for (i in seq_len(nrow(f))) {
  idx <- file.path(out, paste0(f$filingDate[i], "_index.json"))
  sec_save(paste0(f$folder[i], "index.json"), idx)
  item <- fromJSON(idx)$directory$item$name
  hit <- grep("99.*\\.htm$", item, value = TRUE)
  hit <- hit[!grepl("^R[0-9]+\\.htm$|index", hit)]
  if (!length(hit)) cat("No exhibit found:", f$filingDate[i], "\n")
  for (h in hit) sec_save(paste0(f$folder[i], h), file.path(out, paste0(f$filingDate[i], "_", h)))
}
cat(nrow(f), "releases,", length(list.files(out)), "files\n")
