# Save a dated copy of the World Bank monthly prices and its latest price forecasts.
source("R/config.R")
library(httr2)
library(rvest)

page <- "https://www.worldbank.org/en/research/commodity-markets"
links <- request(page) |> req_timeout(40) |> req_perform() |> resp_body_html() |>
  html_elements("a") |> html_attr("href")
pick <- function(pattern) {
  hit <- unique(grep(pattern, links, value = TRUE))
  if (length(hit) != 1) stop("Expected one link for ", pattern, ", found ", length(hit))
  hit
}
urls <- c(pick("CMO-Historical-Data-Monthly\\.xlsx$"), pick("CMO-[A-Za-z]+-[0-9]{4}-Forecasts\\.pdf$"))

out <- raw_dir("worldbank")
files <- file.path(out, basename(urls))
todo <- !file.exists(files)                       # a dated copy is never overwritten
if (any(todo)) {
  req_perform_parallel(lapply(urls[todo], \(u) request(u) |> req_timeout(45)), paths = files[todo])
}
write.csv(data.frame(file = basename(files), url = urls, downloaded = data_date,
                     bytes = file.size(files), md5 = unname(tools::md5sum(files))),
          file.path(out, "source.csv"), row.names = FALSE)
print(basename(files))
