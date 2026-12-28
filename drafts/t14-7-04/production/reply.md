```r
# ------------------------------------------------------------------------------
# Study  : CDISCPILOT01
# Output : Table 14-7.04 Summary of Concomitant Medications (Number of Subjects)
# Input  : adsl.xpt, cm.xpt (working directory)
# Result : draft_output.csv (working directory)
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
})
options(warn = 1)  # print warnings as they occur

# ---- Constants from the shell and specification ------------------------------
table_id    <- "t14-7-04"
study_id    <- "CDISCPILOT01"
arm_codes   <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
arm_names   <- names(arm_codes)
txt_pop     <- "Population: Safety"
txt_title   <- "Summary of Concomitant Medications (Number of Subjects)"
txt_any     <- "Patients receiving at least one concomitant medication"
txt_uncoded <- "UNCODED"

# ---- Helpers -----------------------------------------------------------------
read_input <- function(file, need) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  dat <- haven::read_xpt(file)
  names(dat) <- toupper(names(dat))
  miss <- setdiff(need, names(dat))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  dat <- dat[need]
  # Plain, trimmed character variables; missing text becomes ""
  for (v in names(dat)) {
    if (is.character(dat[[v]])) {
      x <- trimws(as.character(dat[[v]]))
      x[is.na(x)] <- ""
      dat[[v]] <- x
    }
  }
  dat
}

show_values <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  out <- paste(head(x, max_n), collapse = "; ")
  if (length(x) > max_n) out <- paste0(out, "; ... (", length(x), " in total)")
  out
}

warn_name_variants <- function(x, var) {
  x   <- unique(x)
  key <- toupper(gsub("\\s+", " ", x))
  dup <- x[key %in% key[duplicated(key)]]
  if (length(dup) > 0) {
    warning(var, " has names that differ only in case or spacing; they are kept as separate rows: ",
            show_values(sort(dup)), call. = FALSE)
  }
}

# Level of a given variable in each ARD row, wherever cards has stored it
level_of <- function(ard, var) {
  out <- rep(NA_character_, nrow(ard))
  for (nm in intersect(c("group1", "group2", "group3", "variable"), names(ard))) {
    hit <- which(ard[[nm]] %in% var)
    out[hit] <- vapply(ard[[paste0(nm, "_level")]][hit],
                       function(x) as.character(x)[1], character(1))
  }
  out
}

# Number of distinct subjects by arm and level of `vars`, calculated with cards
count_subjects <- function(data, vars, denominator) {
  data <- distinct(data[c("USUBJID", "TRT01A", vars)])
  ard <- cards::ard_hierarchical(
    data        = data,
    variables   = all_of(vars),
    by          = all_of("TRT01A"),
    id          = all_of("USUBJID"),
    denominator = denominator
  )
  if ("error" %in% names(ard)) {
    failed <- !vapply(ard$error, is.null, logical(1))
    if (any(failed)) {
      stop("cards reported an error: ",
           paste(unique(unlist(ard$error[failed])), collapse = "; "), call. = FALSE)
    }
  }
  ard <- as_tibble(ard)
  ard <- ard[ard$stat_name == "n", ]
  out <- tibble(
    arm = level_of(ard, "TRT01A"),
    n   = vapply(ard$stat, function(x) as.numeric(x)[1], numeric(1))
  )
  for (v in vars) out[[v]] <- level_of(ard, v)
  # Each input row is one subject in one row of the table, so totals must agree
  if (anyNA(out) || sum(out$n) != nrow(data)) {
    stop("Counts from cards do not reconcile with the input for: ",
         paste(vars, collapse = ", "), call. = FALSE)
  }
  out
}

# Whole-number percentage, round half up, in exact integer arithmetic
pct_half_up <- function(n, N) (200 * n + N) %/% (2 * N)

# ---- Read data ---------------------------------------------------------------
adsl <- read_input("adsl.xpt", c("STUDYID", "USUBJID", "TRT01P", "TRT01A", "TRT01AN",
                                 "TRTSDT", "SAFFL"))
cm   <- read_input("cm.xpt", c("STUDYID", "USUBJID", "CMSEQ", "CMTRT", "CMDECOD",
                               "CMCLAS", "CMENDTC"))

# ---- Check ADSL --------------------------------------------------------------
if (any(adsl$STUDYID != study_id)) {
  warning("adsl.xpt has unexpected STUDYID values: ",
          show_values(adsl$STUDYID[adsl$STUDYID != study_id]), call. = FALSE)
}
if (any(adsl$USUBJID == "")) {
  warning(sum(adsl$USUBJID == ""), " adsl.xpt record(s) have no USUBJID and are excluded.",
          call. = FALSE)
  adsl <- adsl[adsl$USUBJID != "", ]
}
if (anyDuplicated(adsl$USUBJID) > 0) {
  warning("adsl.xpt has more than one record for some subjects; the first record is used: ",
          show_values(adsl$USUBJID[duplicated(adsl$USUBJID)]), call. = FALSE)
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
bad <- !adsl$SAFFL %in% c("Y", "N")
if (any(bad)) {
  warning("SAFFL has values other than Y or N; these ", sum(bad),
          " subject(s) are not in the Safety population: ",
          show_values(adsl$SAFFL[bad]), call. = FALSE)
}

adsl_saf <- adsl[adsl$SAFFL == "Y", ]

if (anyNA(adsl_saf$TRTSDT)) {
  warning(sum(is.na(adsl_saf$TRTSDT)),
          " subject(s) have SAFFL = Y but no TRTSDT; they are kept in the Safety population.",
          call. = FALSE)
}
if (any(adsl_saf$TRT01A != adsl_saf$TRT01P)) {
  warning(sum(adsl_saf$TRT01A != adsl_saf$TRT01P),
          " Safety subject(s) have TRT01A different from TRT01P; TRT01A is used.",
          call. = FALSE)
}
bad <- !adsl_saf$TRT01A %in% arm_names
if (any(bad)) {
  warning(sum(bad), " Safety subject(s) have a TRT01A value that is not in the shell ",
          "and are excluded: ", show_values(adsl_saf$TRT01A[bad]), call. = FALSE)
  adsl_saf <- adsl_saf[!bad, ]
}
code_ok <- as.numeric(adsl_saf$TRT01AN) == unname(arm_codes[adsl_saf$TRT01A])
if (any(!(code_ok %in% TRUE))) {
  warning(sum(!(code_ok %in% TRUE)),
          " Safety subject(s) have TRT01AN that does not match TRT01A; TRT01A is used.",
          call. = FALSE)
}
if (nrow(adsl_saf) == 0) stop("No Safety subjects found in adsl.xpt.", call. = FALSE)

adsl_saf$TRT01A <- factor(adsl_saf$TRT01A, levels = arm_names)
denom <- adsl_saf[c("USUBJID", "TRT01A")]

# ---- Check CM ----------------------------------------------------------------
if (any(cm$STUDYID != study_id)) {
  warning("cm.xpt has unexpected STUDYID values: ",
          show_values(cm$STUDYID[cm$STUDYID != study_id]), call. = FALSE)
}
not_in_adsl <- !cm$USUBJID %in% adsl$USUBJID
if (any(not_in_adsl)) {
  warning(sum(not_in_adsl), " cm.xpt record(s) from ",
          length(unique(cm$USUBJID[not_in_adsl])),
          " subject(s) not in adsl.xpt (for example, screen failures) are excluded.",
          call. = FALSE)
}

# Safety subjects only; this join also adds the treatment arm
cm_saf <- inner_join(cm, adsl_saf[c("USUBJID", "TRT01A", "TRTSDT")], by = "USUBJID")

if (anyDuplicated(cm_saf[c("USUBJID", "CMSEQ")]) > 0) {
  warning("cm.xpt has repeated CMSEQ values within a subject; subjects are still counted once per row.",
          call. = FALSE)
}

# Records that name no medication at all
empty_rec <- cm_saf$CMTRT == "" & cm_saf$CMDECOD == "" & cm_saf$CMCLAS == ""
if (any(empty_rec)) {
  warning(sum(empty_rec), " cm.xpt record(s) have no CMTRT, CMDECOD, or CMCLAS and are excluded.",
          call. = FALSE)
  cm_saf <- cm_saf[!empty_rec, ]
}

# Missing coded terms are treated as uncoded (SAP section 11.6)
for (v in c("CMCLAS", "CMDECOD")) {
  blank <- cm_saf[[v]] == ""
  if (any(blank)) {
    warning(sum(blank), " cm.xpt record(s) from ", length(unique(cm_saf$USUBJID[blank])),
            " Safety subject(s) have missing ", v, "; they are shown as '", txt_uncoded, "'.",
            call. = FALSE)
    cm_saf[[v]][blank] <- txt_uncoded
  }
}
if (nrow(cm_saf) == 0) {
  stop("No concomitant medication records found for Safety subjects.", call. = FALSE)
}

warn_name_variants(cm_saf$CMCLAS, "CMCLAS")
warn_name_variants(cm_saf$CMDECOD, "CMDECOD")

# Information only: records that ended before first dose are kept
trtsdt <- cm_saf$TRTSDT
if (!inherits(trtsdt, "Date")) trtsdt <- as.Date(as.numeric(trtsdt), origin = "1960-01-01")
cmendt <- as.Date(substr(as.character(cm_saf$CMENDTC), 1, 10), format = "%Y-%m-%d")
n_prior <- sum(cmendt < trtsdt, na.rm = TRUE)
if (n_prior > 0) {
  message("Note: ", n_prior, " cm.xpt record(s) ended before first dose. ",
          "They are included, because the documents define no time window.")
}

# ---- Calculate counts with cards ---------------------------------------------
pop_n <- count_subjects(adsl_saf, "SAFFL", denom)
big_n <- setNames(pop_n$n[match(arm_names, pop_n$arm)], arm_names)
big_n[is.na(big_n)] <- 0
if (any(big_n == 0)) {
  warning("No Safety subjects in arm(s): ",
          paste(arm_names[big_n == 0], collapse = "; "), call. = FALSE)
}

cm_saf$ANYCM <- "Y"
any_n <- count_subjects(cm_saf, "ANYCM", denom) |>
  transmute(row_id = "any", arm, n)
class_n <- count_subjects(cm_saf, "CMCLAS", denom) |>
  transmute(row_id = CMCLAS, arm, n)
med_n <- count_subjects(cm_saf, c("CMCLAS", "CMDECOD"), denom) |>
  transmute(row_id = paste(CMCLAS, CMDECOD, sep = " | "), arm, n)
counts <- bind_rows(any_n, class_n, med_n)

# ---- Row order ---------------------------------------------------------------
# Classes: alphabetical. Medications: Placebo count descending, then alphabetical.
# method = "radix" sorts text the same way in every locale.
classes <- unique(cm_saf$CMCLAS)
classes <- classes[order(toupper(classes), classes, method = "radix")]

placebo_n <- med_n |>
  filter(arm == "Placebo") |>
  select(row_id, placebo_n = n)

meds <- distinct(cm_saf[c("CMCLAS", "CMDECOD")]) |>
  mutate(row_id = paste(CMCLAS, CMDECOD, sep = " | ")) |>
  left_join(placebo_n, by = "row_id") |>
  mutate(placebo_n = coalesce(placebo_n, 0))
meds <- meds[order(-meds$placebo_n, toupper(meds$CMDECOD), meds$CMDECOD, method = "radix"), ]

class_blocks <- lapply(classes, function(cl) {
  m <- meds[meds$CMCLAS == cl, ]
  tibble(
    row_id  = c(cl, m$row_id),
    section = cl,
    label   = c(cl, m$CMDECOD)
  )
})
table_rows <- bind_rows(
  tibble(row_id = "any", section = txt_any, label = txt_any),
  class_blocks
)

# ---- Table body --------------------------------------------------------------
n_arm <- length(arm_names)
body  <- table_rows[rep(seq_len(nrow(table_rows)), each = n_arm), ]
body$arm <- rep(arm_names, times = nrow(table_rows))
body <- body |>
  left_join(counts, by = c("row_id", "arm")) |>
  mutate(
    n   = coalesce(n, 0),            # combination not observed = 0 subjects
    N   = unname(big_n[arm]),
    ord = row_number()
  )

n_part <- body |>
  mutate(stat = "n", stat_ord = 1, value = sprintf("%.0f", n))
pct_part <- body |>
  filter(n > 0) |>                   # a count of 0 has no percentage
  mutate(stat = "pct", stat_ord = 2, value = sprintf("%.0f", pct_half_up(n, N)))

body_long <- bind_rows(n_part, pct_part) |>
  arrange(ord, stat_ord) |>
  select(row_id, section, label, arm, stat, value)

# ---- Titles and column header N ----------------------------------------------
header <- bind_rows(
  tibble(row_id = "population", section = "Title", label = "", arm = "",
         stat = "text", value = txt_pop),
  tibble(row_id = "title", section = "Title", label = "", arm = "",
         stat = "text", value = txt_title),
  tibble(row_id = "pop_n", section = "Population", label = "N", arm = arm_names,
         stat = "denom", value = sprintf("%.0f", unname(big_n)))
)

# ---- Write output ------------------------------------------------------------
final <- bind_rows(header, body_long) |>
  mutate(table_id = table_id) |>
  select(table_id, row_id, section, label, arm, stat, value) |>
  mutate(across(everything(), as.character))

if (anyDuplicated(final[c("row_id", "arm", "stat")]) > 0) {
  stop("Output has duplicate row_id / arm / stat combinations.", call. = FALSE)
}

write.csv(as.data.frame(final), "draft_output.csv",
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

1. **Sort order:** The shell overrides SAP section 11.6. Classes are alphabetical, and medications are sorted by Placebo count. An `UNCODED` class is sorted alphabetically like any other.
2. **Time window:** The documents define no window for "concomitant". All `cm.xpt` records for Safety subjects are counted, including medications that ended before first dose. The script prints how many such records it finds.
3. **Population and arms:** The Safety population is `SAFFL = "Y"`, and columns use actual treatment (`TRT01A`).
4. **Class and medication names:** The class is `CMCLAS` and the medication is `CMDECOD`. Leading and trailing spaces are removed. Names that differ only in case or spacing stay as separate rows, with a warning.
5. **Missing codes:** A blank `CMCLAS` or `CMDECOD` is shown as `UNCODED`, based on SAP section 11.6, with a warning. Records with `CMTRT`, `CMDECOD`, and `CMCLAS` all blank are excluded, with a warning.
6. **Medications in several classes:** A medication recorded under more than one class is counted in each of them.
7. **Subjects not in ADSL:** Their `cm.xpt` records are excluded with a warning. They may be screen failures.
8. **Invalid ADSL data:** Safety subjects with a treatment not in the shell are excluded. For duplicate subjects, the first record is used. Both cases give a warning.
9. **Title row:** The `title` value is the descriptive title only, without "Table 14-7.04". The protocol line is not written because the specification has no row for it.
10. **Small percentages:** A count above 0 whose percentage rounds to 0 is shown with a percentage of `0`.
11. **Data checks:** Only the variables this table uses are checked against the documents. Others, such as `CMROUTE` and `CMDOSFRQ`, are not.
12. **Packages:** All subject counts come from `cards::ard_hierarchical()`. The table has no statistical tests, so `cardx` is not needed, and the shell's p-value notes do not apply.
