# Build the results tables, chart, and report from saved result files.
# Run from the project root: Rscript report/build_results.R
#
# Output: report/seeded_results.csv, report/ai_draft_results.csv,
#         report/detection_chart.png, report/results.md

read_saved <- function(...) read.csv(file.path("simulation", ...))

# Part 1: planted errors
seeded <- read_saved("detection_table.csv")
plants <- read_saved("detection_by_plant.csv")
run_log <- read_saved("run_log.csv")
clean_flags <- run_log$flags_raised[run_log$input_file == "data/reference_demog.csv"]
stopifnot(length(clean_flags) == 1, sum(seeded$planted) == nrow(plants),
          sum(seeded$caught) == sum(plants$caught))
write.csv(seeded, file.path("report", "seeded_results.csv"), row.names = FALSE)

# Part 2: AI drafts, from the first check with the frozen checker
draft_flags <- function(level) {
  saved <- read_saved(paste0("ai_draft_level", level), "flags_by_type.csv")
  by_risk <- function(risk) sum(saved$flags[saved$risk_class == risk])
  data.frame(level = level, results = sum(saved$results), blocking_flags = by_risk("Blocking"),
             medium_flags = by_risk("Medium"), low_flags = by_risk("Low"))
}
drafts <- rbind(draft_flags(3), draft_flags(2))
drafts$inputs <- c("Shell, spec, SAP sections", "Shell, spec")
write.csv(drafts, file.path("report", "ai_draft_results.csv"), row.names = FALSE)

# Chart: one dot per planted error, so the small sample is plain to see
ink <- "#191919"; muted <- "#666666"; blue <- "#257de0"
rows <- nrow(seeded)
png(file.path("report", "detection_chart.png"), width = 2000, height = 1150, res = 200)
par(mar = c(3.2, 1, 4.4, 1), family = "sans", bg = "white")
plot(NULL, xlim = c(-4.6, max(seeded$planted) + 1.6), ylim = c(rows + 0.5, 0.2),
     axes = FALSE, xlab = "", ylab = "")
for (i in seq_len(rows)) {
  caught <- sort(plants$caught[plants$error_type == seeded$error_type[i]], decreasing = TRUE)
  points(seq_along(caught), rep(i, length(caught)), pch = 21, cex = 3, lwd = 2,
         col = blue, bg = ifelse(caught, blue, "white"))
  text(-4.6, i, seeded$error_type[i], adj = 0, col = ink)
  text(-1.2, i, seeded$risk_class[i], adj = 0, col = muted)
  text(length(caught) + 0.8, i, paste(seeded$caught[i], "of", seeded$planted[i]), adj = 0, col = ink)
}
text(c(-4.6, -1.2, 1, max(seeded$planted) + 0.8), 0.3, c("Error type", "Risk class", "Planted errors", "Caught"),
     adj = c(0, 0.5), col = muted, cex = 0.85)
mtext(sprintf("The checker caught %d of %d planted errors", sum(seeded$caught), sum(seeded$planted)),
      side = 3, line = 2.4, adj = 0, font = 2, cex = 1.3, col = ink)
mtext("One dot is one planted error. Filled is caught, open is missed.",
      side = 3, line = 1, adj = 0, cex = 0.95, col = muted)
mtext("Each table was compared with a correct reference, so full detection is expected. Data: CDISC pilot, CDISCPILOT01.",
      side = 1, line = 1.4, adj = 0, cex = 0.75, col = muted)
invisible(dev.off())

# Report
table_lines <- function(data, header) {
  c(paste0("| ", paste(header, collapse = " | "), " |"),
    paste0("|", strrep(" --- |", length(header))),
    apply(data, 1, function(row) paste0("| ", paste(trimws(row), collapse = " | "), " |")))
}
blocking <- seeded[seeded$risk_class == "Blocking", ]
report <- c(
  "# Results",
  "",
  "Data: CDISC SDTM/ADaM Pilot Project, CDISCPILOT01. One demographics table, safety population.",
  "The two parts below answer different questions. Do not combine them.",
  "",
  "## Part 1: does the checker catch errors?",
  "",
  sprintf("The checker caught %d of %d planted errors. It caught %d of %d Blocking errors. The clean table gave %d flags.",
          sum(seeded$caught), sum(seeded$planted), sum(blocking$caught), sum(blocking$planted), clean_flags),
  "",
  table_lines(seeded, c("Error type", "Risk class", "Planted", "Caught", "Missed")),
  "",
  "![One dot per planted error, by error type and risk class](detection_chart.png)",
  "",
  "A planted error counts as caught only if a flag has the right error type, risk class, and place.",
  "",
  "## Part 2: can an AI draft be correct with complete inputs?",
  "",
  "Claude Opus 5.6 wrote R code from each input pack. Each pack was sent once. The code ran once, unchanged.",
  "",
  table_lines(drafts[c("level", "inputs", "results", "blocking_flags", "medium_flags", "low_flags")],
              c("Level", "Inputs", "Checker results", "Blocking flags", "Medium flags", "Low flags")),
  "",
  "Both drafts gave the same output file. Neither draft had an error for the checker to find.",
  "Human review still found cases handled without a warning: missing ethnicity in both drafts, and unknown sex in Level 2. These cases do not occur in this dataset, so the checker could not see them.",
  "",
  "## Limits",
  "",
  "- Full detection is expected in Part 1, because each table is compared with a correct reference. It shows the checker works as designed. It does not show how it would do on a new table with no reference.",
  "- The sample is small: one table, five planted errors for each type.",
  "- The random draw was uneven. Three of the five changed digits fell on section totals.",
  "- Each AI level had one run. The comparison is a contrast, not proof. It does not show that a SAP is unnecessary.",
  "- The CSR is public, so the model may have seen it in training.",
  "- The same model wrote the drafts and helped write the checker.",
  "- The shell was adapted from the SAP template, and the spec was partly written for this project.",
  "- The second model QC layer of the framework was not tested.",
  "- The checker did not test row order when the drafts were first checked. That check was added later, and the reference order was changed to follow the shell. The later pass on row order is not independent evidence.",
  "- The CSR table uses the ITT population and our table uses the safety population. All 254 subjects are in both.",
  "- Percentages are whole numbers, as in the CSR, so a small count error may not change them. The checker compares counts directly too.",
  "- Public pilot data is cleaner than real study data."
)
writeLines(report, file.path("report", "results.md"))
message("Report built.")
