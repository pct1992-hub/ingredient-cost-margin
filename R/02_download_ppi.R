# Save dated copies of the producer price indexes from the BLS public API (no key needed).
# The API allows 10 years per request, so the history comes in three pieces.
source("R/config.R")
library(httr2)

out <- raw_dir("bls_ppi")
spans <- list(c(2005, 2014), c(2015, 2024), c(2025, 2026))
files <- file.path(out, sprintf("ppi_%d_%d.json", sapply(spans, `[`, 1), sapply(spans, `[`, 2)))
for (i in seq_along(spans)) {
  if (file.exists(files[i])) next
  resp <- request("https://api.bls.gov/publicAPI/v1/timeseries/data/") |>
    req_body_json(list(seriesid = ppi_series$series_id,
                       startyear = as.character(spans[[i]][1]),
                       endyear = as.character(spans[[i]][2]))) |>
    req_timeout(40) |> req_perform()
  if (resp_body_json(resp)$status != "REQUEST_SUCCEEDED") stop("BLS refused the request")
  writeBin(resp_body_raw(resp), files[i])
}
write.csv(cbind(ppi_series, downloaded = data_date), file.path(out, "series.csv"), row.names = FALSE)
print(basename(files))
