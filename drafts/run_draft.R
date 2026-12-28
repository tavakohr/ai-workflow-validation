# Get one AI draft and run its code once, unchanged.
# Run from the project root:
#   Rscript drafts/run_draft.R <table> <production or qc_draft> <pack checksum>
#
# The checksum is the one that was approved, from drafts/packs.csv. The script
# stops if the pack has changed, or if this draft already exists.
#
# Each draft is a new session in an empty folder, with tools, memory, and project
# files off. It sees only its input pack. The packs of production and the QC draft
# differ only in the package rule. The two drafts never see each other.
#
# Output: drafts/<table>/<role>/

source(file.path("drafts", "draft_functions.R"))
model <- "claude-opus-5-6"
system_prompt <- "You are a helpful assistant."

given <- commandArgs(trailingOnly = TRUE)
if (length(given) != 3 || !given[2] %in% c("production", "qc_draft")) {
  stop("Give the table, production or qc_draft, and the pack checksum.", call. = FALSE)
}
settings <- read.csv(file.path("data", "table_settings.csv"))
settings <- settings[settings$table_id == given[1], ]
stopifnot("Unknown table" = nrow(settings) == 1)
pack <- normalizePath(file.path("drafts", given[1], paste0("full_input_", given[2], ".md")))
if (!identical(unname(tools::sha256sum(pack)), given[3])) {
  stop("The pack is not the approved one.", call. = FALSE)
}
# Every allowed package must be installed, or a draft could fail for our reason.
packages <- role_packages(file.path("drafts", "packages.csv"), given[2])
allowed <- packages$allowed
needed <- c(allowed, packages$helpers)
absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(absent) > 0) {
  stop("Install first: ", paste(absent, collapse = ", "), call. = FALSE)
}
folder <- file.path("drafts", given[1], given[2])
if (dir.exists(folder)) stop("This draft already exists: ", folder, call. = FALSE)
dir.create(folder)
folder <- normalizePath(folder)
project <- getwd()

# Send the pack once.
empty <- tempfile("empty_")
dir.create(empty)
raw <- file.path(folder, "raw_response.json")
setwd(empty)
started <- Sys.time()
status <- system2(
  "claude",
  c("-p", "--safe-mode", "--tools", shQuote(""), "--strict-mcp-config",
    "--disable-slash-commands", "--no-session-persistence", "--model", model,
    "--system-prompt", shQuote(system_prompt), "--output-format", "json"),
  stdin = pack, stdout = raw, stderr = file.path(folder, "run_stderr.txt")
)
setwd(project)
unlink(empty, recursive = TRUE)
if (status != 0) {
  stop("The session failed before a reply. Look at ", folder, call. = FALSE)
}
response <- jsonlite::fromJSON(raw, simplifyVector = FALSE)
if (isTRUE(response$is_error)) stop("The session reported an error.", call. = FALSE)
writeLines(response$result, file.path(folder, "reply.md"))

# Run the code once.
code <- extract_code(response$result)
code_file <- file.path(folder, "draft_code.R")
if (is.null(code)) {
  run <- list(reason = "the reply has no single R code block", log = character())
} else {
  writeLines(code, code_file)
  data_files <- file.path("data-raw", strsplit(settings$data_files, " ")[[1]])
  run <- run_code(code_file, data_files)
}
writeLines(run$log, file.path(folder, "draft_run_log.txt"))
if (!is.null(run$output)) writeLines(run$output, file.path(folder, "draft_output.csv"))
if (run$reason != "") writeLines(run$reason, file.path(folder, "code_failed.txt"))

found <- packages_in_code(if (is.null(code)) "" else code)
tool_version <- system2("claude", "--version", stdout = TRUE)
record <- c(
  item = "value", table = given[1], role = given[2], started = format(started),
  model_requested = model,
  models_reported = paste(names(response$modelUsage), collapse = " "),
  tool = tool_version[1], system_prompt = system_prompt, times_sent = "1",
  output_tokens = as.character(response$usage$output_tokens),
  pack_sha256 = given[3],
  code_sha256 = if (is.null(code)) "no code" else unname(tools::sha256sum(code_file)),
  code_runs = if (is.null(code)) "0" else "1, unchanged",
  packages_allowed = paste(allowed, collapse = " "),
  packages_loaded = paste(found$loaded, collapse = " "),
  packages_used = paste(found$used, collapse = " "),
  # Only a direct call to a package outside the list is without permission.
  packages_not_allowed = paste(setdiff(found$used, allowed), collapse = " "),
  # Named in the code with library(), outside the list, but never called.
  packages_outside_not_called = paste(setdiff(found$loaded, c(found$used, allowed)),
                                      collapse = " "),
  # Packages that other packages brought in, such as broom for cardx. Allowed.
  packages_dependencies = paste(setdiff(run$packages, union(found$loaded, found$used)),
                                collapse = " "),
  result = if (run$reason == "") "gave a table" else run$reason
)
write.table(data.frame(names(record), record), file.path(folder, "run_settings.csv"),
            sep = ",", row.names = FALSE, col.names = FALSE, qmethod = "double")
message(given[1], " ", given[2], ": ", record[["result"]])
