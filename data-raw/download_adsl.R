# Download the public CDISC pilot ADSL file and check it is the exact source file.
# Run from the project root: Rscript data-raw/download_adsl.R
#
# Source:         CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01
# Attribution:    Data provided by CDISC. This project is not endorsed by CDISC.
# Repository:     https://github.com/cdisc-org/sdtm-adam-pilot-project
# Source version: commit in source_commit below, dated 2024-12-20
# First download: 2026-12-27
#
# Terms of use: the source repository has no standard open source license.
# Its README sets the terms. They do not allow changing the data, sharing it
# for a fee, or sharing it without attribution to CDISC. Read them before use:
# https://github.com/cdisc-org/sdtm-adam-pilot-project/blob/master/README.md
#
# The raw file holds subject level data. It is used unmodified, stays on the
# local computer, and is not redistributed in this repository.

source_commit <- "667511d4b183871d74392ba691c935c38d431d39"
source_url <- paste0(
  "https://raw.githubusercontent.com/cdisc-org/sdtm-adam-pilot-project/",
  source_commit,
  "/updated-pilot-submission-package/900172/m5/datasets/cdiscpilot01",
  "/analysis/adam/datasets/adsl.xpt"
)
expected_sha256 <- "c5139f873a93ef6add77bc4297beb6460a398bbdd036874382a9f39dfc92091d"
dest <- file.path("data-raw", "adsl.xpt")

if (!dir.exists("data-raw")) {
  stop("Run this script from the project root.", call. = FALSE)
}

has_expected_checksum <- function(path) {
  identical(unname(tools::sha256sum(path)), expected_sha256)
}

if (file.exists(dest)) {
  if (!has_expected_checksum(dest)) {
    stop(dest, " exists but its checksum is wrong. Move it away and run again.",
         call. = FALSE)
  }
  message("Already downloaded. Checksum is correct: ", dest)
} else {
  # Check the download in a temporary place first, so a bad file is never kept.
  tmp <- tempfile(fileext = ".xpt")
  if (download.file(source_url, tmp, mode = "wb", quiet = TRUE) != 0) {
    stop("Download failed.", call. = FALSE)
  }
  if (!has_expected_checksum(tmp)) {
    stop("Downloaded file has the wrong checksum. Nothing was saved.",
         call. = FALSE)
  }
  if (!file.copy(tmp, dest)) {
    stop("Could not save ", dest, call. = FALSE)
  }
  message("Downloaded on ", Sys.Date(), ". Checksum is correct: ", dest)
}
