# Build two input packs for each table, one for production and one for the QC draft.
# They are the same, except for the package rule in the instructions.
# Run from the project root: Rscript drafts/build_packs.R
#
# Input:  drafts/shared/, drafts/packages.csv, drafts/<table>/2_shell.md, and the
#         local source files
# Output: the other pack files, full_input_<role>.md, and drafts/packs.csv with
#         checksums
#
# The reference tables are read only to prove that no CSR result is in a pack.
# Needs R 4.5 or later for tools::sha256sum(). The project uses R 4.6.1.

source(file.path("data-raw", "download_sources.R"))
source(file.path("R", "helpers.R"))
source(file.path("drafts", "draft_functions.R"))

roles <- c("production", "qc_draft")

# Exact phrases with a section or visit number that looks like a CSR value. Only
# these phrases are left out of the leak check. The same number elsewhere stops it.
known_phrases <- c("11.3, and 15.5", "Appendix 15.5", "## 15.5. Coding",
                   "SAP, Section 7.1", "7.1 = UNSCHEDULED 7.1", "UNSCHEDULED 7.1")

shared <- function(name) readLines(file.path("drafts", "shared", name))
settings <- read.csv(file.path("data", "table_settings.csv"))
scoring <- read.csv(file.path("data", "scoring_settings.csv"))
# The first line of define.xml names its encoding.
define_lines <- readLines(file.path("data-raw", "define.xml"), warn = FALSE)
define_encoding <- sub('^.*encoding="([^"]+)".*$', "\\1", define_lines[1])
define_text <- iconv(paste(define_lines, collapse = "\n"), define_encoding, "UTF-8")
stopifnot(!is.na(define_text))

# The SAP text must be word for word. SAP page headers and footers are left out.
csr_text <- unlist(strsplit(pdftools::pdf_text(file.path("data-raw", "csr.pdf")), "\n"))
csr_text <- csr_text[!grepl("FINAL SAP *- *[0-9]+|^ *CDISC SDTM/ADaM Pilot Project", csr_text)]

build_pack <- function(i, role) {
  table <- as.list(settings[i, ])
  data_files <- strsplit(table$data_files, " ")[[1]]
  values <- list(
    csr_table = table$csr_table, table_id = table$table_id,
    package_rule = package_rule(role_packages(file.path("drafts", "packages.csv"), role)),
    data_files = paste0("`", data_files, "`", collapse = " and ")
  )
  sap <- shared("ae_sap_sections.md")
  changed <- not_verbatim(sap[-(1:4)], csr_text)
  if (length(changed) > 0) stop("SAP text is not word for word: ", changed[1], call. = FALSE)

  variables <- unlist(lapply(sub("\\.xpt$", "", data_files), function(x) {
    variable_table(define_text, toupper(x))
  }))
  parts <- list(
    "1_instructions" = fill_text(shared("instructions.md"), values),
    "2_shell.md" = shell_with_rule(
      readLines(file.path("drafts", table$table_id, "2_shell.md")),
      shared("small_p_values.md"), table$small_p_rule),
    "3_spec.md" = c("# Document: Table specification", "", "## Input data", "",
                    "Variable definitions from the study define.xml.", "", variables,
                    fill_text(shared("ae_output.md"), values)),
    "4_sap_sections.md" = sap
  )
  pack <- unlist(lapply(parts, function(x) c(x, "")), use.names = FALSE)

  reference_file <- scoring$reference_file[scoring$table_id == table$table_id]
  to_check <- pack
  for (phrase in known_phrases) to_check <- gsub(phrase, "", to_check, fixed = TRUE)
  leaked <- leaked_values(to_check, read_table_csv(reference_file))
  if (length(leaked) > 0) {
    stop(table$table_id, " has CSR values: ", paste(leaked, collapse = ", "), call. = FALSE)
  }
  if (any(grepl("ResultDisplay|AnalysisResult|\\.sas", pack, ignore.case = TRUE))) {
    stop(table$table_id, " names a results file or a SAS program.", call. = FALSE)
  }
  names(parts)[1] <- paste0("1_instructions_", role, ".md")
  parts[[paste0("full_input_", role, ".md")]] <- pack
  parts
}

# Build every pack in a temporary folder first. Copy them only if all are good.
staging <- tempfile("packs_")
jobs <- expand.grid(role = roles, i = seq_len(nrow(settings)), stringsAsFactors = FALSE)
index <- do.call(rbind, Map(function(i, role) {
  files <- build_pack(i, role)
  folder <- file.path(staging, settings$table_id[i])
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (name in names(files)) writeLines(files[[name]], file.path(folder, name))
  pack_name <- paste0("full_input_", role, ".md")
  checksum <- file_checksum(file.path(folder, pack_name))
  stopifnot(grepl("^[0-9a-f]{64}$", checksum))
  data.frame(table_id = settings$table_id[i], role = role, sha256 = checksum,
             words = length(unlist(strsplit(files[[pack_name]], "[[:space:]]+"))))
}, jobs$i, jobs$role))
rownames(index) <- NULL
for (table_id in settings$table_id) {
  files <- setdiff(list.files(file.path(staging, table_id)), "2_shell.md")
  stopifnot(file.copy(file.path(staging, table_id, files), file.path("drafts", table_id),
                      overwrite = TRUE))
}
write.csv(index, file.path("drafts", "packs.csv"), row.names = FALSE)
unlink(staging, recursive = TRUE)
print(index, row.names = FALSE)
