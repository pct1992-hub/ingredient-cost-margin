# The SEC asks automated users to give a name and email and to go slowly.
# Put these two lines in a file called .Renviron in the project folder (it is git-ignored):
#   SEC_CONTACT_NAME="Your Name"
#   SEC_CONTACT_EMAIL="you@example.com"
library(httr2)

sec_contact <- function() {
  who <- Sys.getenv(c("SEC_CONTACT_NAME", "SEC_CONTACT_EMAIL"))
  if (any(who == "")) stop("Add SEC_CONTACT_NAME and SEC_CONTACT_EMAIL to .Renviron first.")
  paste(who, collapse = " ")
}

# Save one SEC file. A saved copy is never downloaded twice or overwritten.
sec_save <- function(url, path) {
  if (file.exists(path)) return(invisible(path))
  Sys.sleep(0.25)                                 # at most four requests a second per script; the SEC limit is ten
  part <- paste0(path, ".part")
  request(url) |> req_user_agent(sec_contact()) |> req_timeout(45) |>
    req_retry(max_tries = 2) |> req_perform(path = part)
  file.rename(part, path)
  invisible(path)
}
