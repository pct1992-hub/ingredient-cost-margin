# Hershey reports the paper gains and losses on commodity contracts in its segment note.
# That line is not in the SEC's summary data, so save the segment tables from each filing.
source("R/config.R"); source("R/sec_request.R"); source("R/sec_filings.R")
library(xml2)
out <- file.path(latest_raw("sec"), "segments"); dir.create(out, showWarnings = FALSE)
f <- sec_filings() |> filter(form %in% c("10-K", "10-Q", "10-K/A", "10-Q/A"), filingDate >= "2015-01-01")
for (i in seq_len(nrow(f))) {
  stub <- file.path(out, paste(f$reportDate[i], sub("/", "", f$form[i]), f$filingDate[i], sep = "_"))
  s <- paste0(stub, "_FilingSummary.xml")
  ok <- tryCatch({sec_save(paste0(f$folder[i], "FilingSummary.xml"), s); TRUE},
                 error = \(e) {cat("No summary:", stub, conditionMessage(e), "\n"); FALSE})
  if (!ok) next
  r <- xml_find_all(read_xml(s), "//Report")
  name <- xml_text(xml_find_first(r, "ShortName")); page <- xml_text(xml_find_first(r, "HtmlFileName"))
  hit <- which(grepl("segment", name, ignore.case = TRUE) & grepl("detail", name, ignore.case = TRUE) & !is.na(page))
  for (j in hit) sec_save(paste0(f$folder[i], page[j]), paste0(stub, "_", page[j]))
}
cat(nrow(f), "filings,", length(list.files(out)), "files\n")
