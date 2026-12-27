# Run the checker on every seeded table and count planted errors caught.
# Run from the project root: Rscript simulation/run_detection.R
#
# A planted error is caught only if a failed result has the planted error type,
# the planted risk class, and the planted place. Other flags do not count.
#
# Output: simulation/detection_by_plant.csv, one row per planted error
#         simulation/detection_table.csv, planted and caught by type and risk
#         simulation/run_log.csv, the audit trail

for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

git_lines <- function(...) {
  suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
}
# The version is the last commit that changed the checker code.
checker_version <- function() {
  version <- git_lines("log", "-1", "--format=%h", "--", "R")
  if (length(version) != 1) return("unknown")
  changed <- length(git_lines("status", "--porcelain", "--", "R")) > 0
  if (changed) paste(version, "with uncommitted changes") else version
}

reference_file <- file.path("data", "reference_demog.csv")
reference <- read_table_csv(reference_file)
key <- read.csv(file.path("simulation", "seeded_errors_key.csv"),
                colClasses = "character", na.strings = character())
files <- file.path("simulation", "seeded_tables", paste0(key$error_id, ".csv"))

flags_for <- function(path) {
  results <- run_checks(reference, read_table_csv(path))
  results[results$result == "fail", ]
}

clean_flags <- nrow(flags_for(reference_file))
flags <- lapply(files, flags_for)

# An empty place in the key means the error is not tied to one row or one arm.
same_place <- function(planted, found) planted == "" | planted == found
key$caught <- vapply(seq_len(nrow(key)), function(i) {
  any(flags[[i]]$error_type == key$error_type[i] &
        flags[[i]]$risk_class == key$risk_class[i] &
        same_place(key$row_id[i], flags[[i]]$row_id) &
        same_place(key$arm[i], flags[[i]]$arm))
}, logical(1))
key$flags_raised <- vapply(flags, nrow, integer(1))
write.csv(key, file.path("simulation", "detection_by_plant.csv"), row.names = FALSE)

groups <- unique(key[c("error_type", "risk_class")])
detection <- do.call(rbind, lapply(seq_len(nrow(groups)), function(g) {
  caught <- key$caught[key$error_type == groups$error_type[g] &
                         key$risk_class == groups$risk_class[g]]
  data.frame(groups[g, ], planted = length(caught), caught = sum(caught),
             missed = sum(!caught))
}))
write.csv(detection, file.path("simulation", "detection_table.csv"), row.names = FALSE)

run_log <- data.frame(
  date = as.character(Sys.Date()),
  input_file = c(reference_file, files),
  checker_version = checker_version(),
  flags_raised = c(clean_flags, key$flags_raised),
  result = ifelse(c(clean_flags, key$flags_raised) == 0, "pass", "fail")
)
write.csv(run_log, file.path("simulation", "run_log.csv"), row.names = FALSE)

message("Clean reference: ", clean_flags, " flags.")
print(detection, row.names = FALSE)
if (clean_flags > 0) stop("The clean reference has flags.", call. = FALSE)
