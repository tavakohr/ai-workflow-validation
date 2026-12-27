# Download the public CDISC pilot files listed in data-raw/sources.csv, and
# check that each one is the exact source file.
# Run from the project root: Rscript data-raw/download_sources.R
#
# Source:       CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01
# Attribution:  Data provided by CDISC. This project is not endorsed by CDISC.
# Repository:   https://github.com/cdisc-org/sdtm-adam-pilot-project
# Terms of use: see the note in data-raw/download_adsl.R
#
# The files stay on the local computer. They are used unmodified and are not
# redistributed in this repository.

# This gets adsl.xpt and sets the source commit.
source(file.path("data-raw", "download_adsl.R"))

sources <- read.csv(file.path("data-raw", "sources.csv"))
for (i in seq_len(nrow(sources))) {
  dest <- file.path("data-raw", sources$file[i])
  is_exact <- function(path) {
    identical(unname(tools::sha256sum(path)), sources$sha256[i])
  }
  if (!file.exists(dest)) {
    # Check the download in a temporary place first, so a bad file is never kept.
    tmp <- tempfile()
    url <- paste0("https://raw.githubusercontent.com/cdisc-org/",
                  "sdtm-adam-pilot-project/", source_commit,
                  "/updated-pilot-submission-package/900172/m5/",
                  sources$source_path[i])
    if (download.file(url, tmp, mode = "wb", quiet = TRUE) != 0 || !is_exact(tmp)) {
      stop("Download failed or wrong checksum: ", sources$file[i], call. = FALSE)
    }
    if (!file.copy(tmp, dest)) stop("Could not save ", dest, call. = FALSE)
  }
  if (!is_exact(dest)) {
    stop(dest, " has the wrong checksum. Move it away and run again.", call. = FALSE)
  }
  message("Checksum is correct: ", dest)
}
