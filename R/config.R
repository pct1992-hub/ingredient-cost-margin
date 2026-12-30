# Shared settings for the data steps. Run every script from the project folder.

# The date stamped on saved copies. Defaults to today, or set DATA_DATE=YYYY-MM-DD.
data_date <- Sys.getenv("DATA_DATE", unset = format(Sys.Date(), "%Y-%m-%d"))

raw_dir <- function(source) {
  path <- file.path("data", "raw", source, data_date)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

# Newest dated copy for a source, so later steps never touch the internet.
latest_raw <- function(source) {
  dirs <- list.dirs(file.path("data", "raw", source), recursive = FALSE)
  if (!length(dirs)) stop("No saved copy for ", source, ". Run its download script first.")
  sort(dirs, decreasing = TRUE)[1]
}

# Producer price indexes from the Bureau of Labor Statistics. Indexes, not prices.
ppi_series <- data.frame(
  series_id = c("WPU016", "WPU023", "WPU02540107", "WPU072A", "WPU091503", "WPU3012"),
  item = c("Raw milk", "Dairy products", "Corn sweeteners", "Plastic packaging",
           "Paper boxes and containers", "Truck freight")
)
