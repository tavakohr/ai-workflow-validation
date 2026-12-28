# Build two input packs for each table, one for production and one for the QC draft.
# They are the same, except for the package rule and the setup limit.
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

# The leak check has two parts. Text written for this project is compared with every
# CSR value. Text copied from the SAP and define.xml has many section and visit
# numbers, such as 8.3. They look like CSR means with one decimal. So that text is
# compared with N and the values with two or more decimals.
#
# Exact phrases with a number that looks like a CSR value. Only these phrases are
# left out. The same number elsewhere stops the build.
known_phrases <- c("as -0.0.", "significance level of 0.05")
# The same, for copied text only. They look like N: the dose and the BMI classes in
# define.xml, one window row in SAP section 8.2, and the missing item rule in 14.2.
known_source_phrases <- c("81 = Xanomeline High Dose", "81mg per day", "25-<30", ">30",
                          "BMIBL <30", "BMIBL >=30", "| Week 4 | 22-35 | 28 |",
                          "more than 30%")

# The shared files of each rule set: the output file rules, and the SAP sections.
shared_files <- function(rule_set) {
  if (rule_set == "adverse_events") return(c("ae_output.md", "ae_sap_sections.md"))
  if (rule_set %in% c("eff_adas", "eff_cibic", "eff_npix")) {
    return(c("eff_output_ancova.md", "eff_sap_sections.md"))
  }
  if (startsWith(rule_set, "sum_")) {
    # The two tables of vital signs have the same output file.
    kind <- if (rule_set == "sum_vital_change") "vital_signs" else sub("^sum_", "", rule_set)
    return(c(paste0("sum_output_", kind, ".md"), "sum_sap_sections.md"))
  }
  if (rule_set %in% c("eff_mmrm", "eff_time", "eff_category")) {
    return(c(sub("^eff_", "eff_output_", paste0(rule_set, ".md")), "eff_sap_sections.md"))
  }
  stopifnot(startsWith(rule_set, "lab_"))
  c(sub("^lab_", "lab_output_", paste0(rule_set, ".md")), "lab_sap_sections.md")
}

shared <- function(name) readLines(file.path("drafts", "shared", name))
settings <- read.csv(file.path("data", "table_settings.csv"))
scoring <- read.csv(file.path("data", "scoring_settings.csv"))
# The first line of define.xml names its encoding.
read_define <- function(name) {
  lines <- readLines(file.path("data-raw", name), warn = FALSE)
  encoding <- sub('^.*encoding="([^"]+)".*$', "\\1", lines[1])
  text <- iconv(paste(lines, collapse = "\n"), encoding, "UTF-8")
  stopifnot(!is.na(text))
  text
}
# The medications are in an SDTM file. It has its own define.xml.
adam_define <- read_define("define.xml")
sdtm_define <- read_define("sdtm_define.xml")
define_of <- function(data_file) if (data_file == "cm.xpt") sdtm_define else adam_define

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
  use <- shared_files(table$rule_set)
  sap <- shared(use[2])
  changed <- not_verbatim(sap[-(1:4)], csr_text)
  if (length(changed) > 0) stop("SAP text is not word for word: ", changed[1], call. = FALSE)

  variables <- unlist(lapply(data_files, function(x) {
    dataset <- toupper(sub("\\.xpt$", "", x))
    c(variable_table(define_of(x), dataset), value_level_table(define_of(x), dataset))
  }))
  parts <- list(
    "1_instructions" = with_setup_limit(fill_text(shared("instructions.md"), values),
                                        shared("setup_limit.md"), role, table$table_id),
    "2_shell.md" = shell_with_rule(
      readLines(file.path("drafts", table$table_id, "2_shell.md")),
      shared("small_p_values.md"), table$small_p_rule),
    "3_spec.md" = c("# Document: Table specification", "", "## Input data", "",
                    "Variable definitions from the study define.xml.", "", variables,
                    fill_text(shared(use[1]), values)),
    "4_sap_sections.md" = sap
  )
  pack <- unlist(lapply(parts, function(x) c(x, "")), use.names = FALSE)

  reference_file <- scoring$reference_file[scoring$table_id == table$table_id]
  reference <- read_table_csv(reference_file)
  copied <- c(variables, sap)
  own <- pack[!pack %in% copied]
  # The number of the table itself is not a value.
  without <- function(text, more = NULL) {
    for (phrase in c(known_phrases, more, paste("Table", table$csr_table))) {
      text <- gsub(phrase, "", text, fixed = TRUE)
    }
    text
  }
  leaked <- union(leaked_values(without(own), reference),
                  leaked_values(without(copied, known_source_phrases), reference,
                                decimals = 2))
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

# The first demographics table already has its production draft, from the Level 3 test in
# simulation/. Its production pack is the pack of that test, unchanged. The QC pack is
# the same, except for the name of the output file and the package rule.
build_demog_pack <- function(role) {
  pack <- readLines(file.path("simulation", "ai_draft_level3", "full_input.md"))
  if (role == "qc_draft") {
    pack <- demog_qc_pack(pack, package_rule(role_packages(
      file.path("drafts", "packages.csv"), role)))
  }
  setNames(list(pack), paste0("full_input_", role, ".md"))
}

# Build every pack in a temporary folder first. Copy them only if all are good.
staging <- tempfile("packs_")
jobs <- expand.grid(role = roles, i = seq_len(nrow(settings)), stringsAsFactors = FALSE)
index <- do.call(rbind, Map(function(i, role) {
  is_demog <- settings$table_id[i] == "demog"
  files <- if (is_demog) build_demog_pack(role) else build_pack(i, role)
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
