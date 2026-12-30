# Save dated copies of Hershey's reported figures and its list of filings from the SEC.
source("R/config.R")
source("R/sec_request.R")
out <- raw_dir("sec")
sec_save("https://data.sec.gov/api/xbrl/companyfacts/CIK0000047111.json", file.path(out, "companyfacts.json"))
sec_save("https://data.sec.gov/submissions/CIK0000047111.json", file.path(out, "submissions.json"))
print(file.size(list.files(out, full.names = TRUE)))
sec_save("https://data.sec.gov/submissions/CIK0000047111-submissions-001.json", file.path(out, "submissions-001.json"))
