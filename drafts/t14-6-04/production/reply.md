```r
# ============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-6.04 - Shifts of Laboratory Values During Treatment,
#           Categorized Based on Threshold Ranges, by Visit
# Input   : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Creates : draft_output.csv (working directory)
# ============================================================================

suppressPackageStartupMessages({
  library(cards)
  library(dplyr)
  library(tidyr)
})

options(warn = 1)  # print warnings when they occur

# ---- 1. Table definitions from the shell and specification -----------------

table_id  <- "t14-6-04"
pop_line  <- "Population: Safety"
title_txt <- paste(
  "Shifts of Laboratory Values During Treatment, Categorized Based on",
  "Threshold Ranges, by Visit"
)
note_baseline <- "Only subjects with baseline results are included in the summary."
note_no_low   <- "There were no subjects with abnormal low values at baseline."

arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

# Shell weeks and the planned visit number for each (define.xml, SAP 11.5)
visit_map <- data.frame(
  AVISITN    = c(2, 4, 6, 8, 12, 16, 20, 24, 26),
  PLAN_VISIT = c(4, 5, 7, 8, 9, 10, 11, 12, 13)
)
visit_map$WEEK <- paste("Week", visit_map$AVISITN)
week_levels <- visit_map$WEEK

# Category order in the shell: Normal, Low, High
cat_map <- c(N = "Normal", L = "Low", H = "High")

param_map <- rbind(
  data.frame(
    section = "CHEMISTRY",
    PARAMCD = c("ALT", "ALB", "ALP", "AST", "BILI", "CA", "CL", "CHOL", "CK",
                "CREAT", "GGT", "GLUC", "PHOS", "K", "PROT", "SODIUM",
                "URATE", "BUN"),
    TABROW  = c("ALANINE AMINOTRANSFERASE", "ALBUMIN", "ALKALINE PHOSPHATASE",
                "ASPARTATE AMINOTRANSFERASE", "BILIRUBIN", "CALCIUM",
                "CHLORIDE", "CHOLESTEROL", "CREATINE KINASE", "CREATININE",
                "GAMMA GLUTAMYL TRANSFERASE", "GLUCOSE", "PHOSPHATE",
                "POTASSIUM", "PROTEIN", "SODIUM", "URATE", "UREA NITROGEN")
  ),
  data.frame(
    section = "HEMATOLOGY",
    PARAMCD = c("BASO", "EOS", "MCHC", "MCH", "MCV", "RBC", "HCT", "HGB",
                "WBC", "LYM", "MONO", "PLAT"),
    TABROW  = c("BASOPHILS", "EOSINOPHILS",
                "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
                "ERY. MEAN CORPUSCULAR HEMOGLOBIN",
                "ERY. MEAN CORPUSCULAR VOLUME", "ERYTHROCYTES", "HEMATOCRIT",
                "HEMOGLOBIN", "LEUKOCYTES", "LYMPHOCYTES", "MONOCYTES",
                "PLATELET")
  )
)
param_map$row_ord <- seq_len(nrow(param_map))

# Documented codes that are not table rows
other_codes <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

# ---- 2. Helper functions ---------------------------------------------------

# Give a warning when at least one record or value is affected
warn_if <- function(count, ...) {
  if (isTRUE(count > 0)) warning(..., call. = FALSE)
  invisible(NULL)
}

# Read a transport file, keep the needed variables, trim text, blank to NA
read_clean <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(vars, names(d))
  if (length(absent) > 0) {
    stop(file, " does not have variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  d <- d[vars]
  d[] <- lapply(d, function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- trimws(as.character(x))
      x[x %in% ""] <- NA_character_
      x
    } else {
      as.numeric(x)
    }
  })
  d
}

# Turn ARD list columns into plain vectors
lvl_chr <- function(x) {
  vapply(x, function(z) if (length(z) == 0) NA_character_ else as.character(z)[1],
         character(1), USE.NAMES = FALSE)
}
lvl_num <- function(x) {
  vapply(x, function(z) if (length(z) == 0) NA_real_ else as.numeric(z)[1],
         numeric(1), USE.NAMES = FALSE)
}

# Round half up to a whole number; the small term protects exact halves
round_half_up <- function(x) floor(x + 0.5 + 1e-9)

fmt_int <- function(x) sprintf("%d", as.integer(round(x)))

# cards renamed ard_categorical() to ard_tabulate(); use the one installed
ard_tab <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# ---- 3. ADSL: safety population --------------------------------------------

adsl <- read_clean("adsl.xpt", c("USUBJID", "SAFFL", "TRT01A"))

n_dup <- sum(duplicated(adsl$USUBJID))
warn_if(n_dup, "ADSL: ", n_dup,
        " duplicate USUBJID record(s); the first record is kept.")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

n_bad <- sum(!adsl$SAFFL %in% c("Y", "N"))
warn_if(n_bad, "ADSL: ", n_bad,
        " subject(s) with SAFFL not Y or N; they are excluded.")

adsl_saf <- adsl[adsl$SAFFL %in% "Y", ]

bad_arm <- !adsl_saf$TRT01A %in% arm_levels
warn_if(sum(bad_arm), "ADSL: ", sum(bad_arm),
        " safety subject(s) with missing or undocumented TRT01A (",
        paste(unique(adsl_saf$TRT01A[bad_arm]), collapse = ", "),
        "); they are excluded.")
adsl_saf <- adsl_saf[!bad_arm, ]
if (nrow(adsl_saf) == 0) stop("No safety subjects found in ADSL.", call. = FALSE)

adsl_saf$ARM <- factor(adsl_saf$TRT01A, levels = arm_levels)

# ---- 4. Laboratory data ----------------------------------------------------

lab_vars <- c("USUBJID", "SAFFL", "TRTA", "TRTSDT", "AVISIT", "AVISITN", "ADT",
              "VISITNUM", "PARAMCD", "AVAL", "BASE", "A1LO", "A1HI", "ANRIND",
              "BNRIND", "ABLFL", "LBSEQ")

lab_all <- bind_rows(
  mutate(read_clean("adlbc.xpt", lab_vars), section = "CHEMISTRY"),
  mutate(read_clean("adlbh.xpt", lab_vars), section = "HEMATOLOGY")
)

# Parameter codes
codes   <- unique(sub("^_", "", lab_all$PARAMCD))
unknown <- setdiff(codes, c(param_map$PARAMCD, other_codes))
warn_if(length(unknown), "ADLBC/ADLBH: undocumented PARAMCD value(s) ignored: ",
        paste(unknown, collapse = ", "))

# Analysis visits
bad_vis <- setdiff(unique(lab_all$AVISITN), c(NA, 0, seq(2, 26, by = 2), 98, 99))
warn_if(length(bad_vis), "ADLBC/ADLBH: undocumented AVISITN value(s) ignored: ",
        paste(bad_vis, collapse = ", "))

# Subjects that are not in ADSL
no_adsl <- setdiff(unique(lab_all$USUBJID), adsl$USUBJID)
warn_if(length(no_adsl), "ADLBC/ADLBH: ", length(no_adsl),
        " subject(s) not found in ADSL; they are excluded.")

# Keep the 30 shell tests and the safety subjects; treatment comes from ADSL
lab <- lab_all %>%
  inner_join(param_map, by = c("section", "PARAMCD")) %>%
  inner_join(adsl_saf[c("USUBJID", "ARM")], by = "USUBJID")

n_bad <- n_distinct(lab$USUBJID[!(lab$TRTA == as.character(lab$ARM)) %in% TRUE])
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " subject(s) with TRTA different from ADSL.TRT01A; ADSL is used.")

n_bad <- n_distinct(lab$USUBJID[!lab$SAFFL %in% "Y"])
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " subject(s) with SAFFL different from ADSL.SAFFL; ADSL is used.")

# ---- 5. Baseline records: checks and Low at Baseline columns ---------------

base_rec <- lab %>% filter(ABLFL %in% "Y")

n_bad <- sum(!base_rec$VISITNUM %in% 1)
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " baseline record(s) (ABLFL = Y) with VISITNUM not equal to 1.")

n_dup <- sum(duplicated(base_rec[c("USUBJID", "PARAMCD")]))
warn_if(n_dup, "ADLBC/ADLBH: ", n_dup,
        " duplicate baseline record(s) per subject and parameter.")

base_one <- base_rec %>%
  distinct(USUBJID, PARAMCD, .keep_all = TRUE) %>%
  transmute(USUBJID, PARAMCD, BL_AVAL = AVAL, BL_ANRIND = ANRIND)

# Low at Baseline columns are shown if any safety subject has a low baseline
# result in any of the shell tests
show_low <- any(lab$BNRIND %in% "L" & !is.na(lab$BASE)) ||
  any(base_rec$ANRIND %in% "L" & !is.na(base_rec$AVAL))

base_map <- c(L = "Low at Baseline", N = "Normal at Baseline",
              H = "High at Baseline")
if (!show_low) base_map <- base_map[c("N", "H")]

# ---- 6. Analysis records ---------------------------------------------------

vis <- lab %>% inner_join(visit_map, by = "AVISITN")

n_bad <- sum(!(vis$AVISIT == vis$WEEK) %in% TRUE)
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " record(s) with AVISIT text that does not match AVISITN; ",
        "AVISITN is used.")

# Only planned values from scheduled visits are used (SAP 8.3)
bad <- is.na(vis$VISITNUM) | abs(vis$VISITNUM - vis$PLAN_VISIT) > 1e-6
warn_if(sum(bad), "ADLBC/ADLBH: ", sum(bad),
        " record(s) in a shell week with a VISITNUM that is not the planned ",
        "visit for that week; they are excluded.")
vis <- vis[!bad, ]

# Results missing at the visit
no_res <- is.na(vis$AVAL)
n_bad  <- sum(no_res & !is.na(vis$ANRIND))
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " record(s) with missing AVAL but a populated ANRIND; ",
        "they are excluded.")
vis <- vis[!no_res, ]

# Results missing at baseline (excluded by the first shell note)
n_bad <- sum(is.na(vis$BASE) != is.na(vis$BNRIND))
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " record(s) with only one of BASE and BNRIND populated; ",
        "they are excluded.")
no_base <- is.na(vis$BASE) | is.na(vis$BNRIND)
if (any(no_base)) {
  message(sum(no_base), " record(s) without a baseline result are excluded.")
}
vis <- vis[!no_base, ]

# Indicator values
bad <- !vis$ANRIND %in% names(cat_map)
warn_if(sum(bad), "ADLBC/ADLBH: ", sum(bad),
        " record(s) with a result but ANRIND not L, N, or H (",
        paste(unique(vis$ANRIND[bad]), collapse = ", "),
        "); they are excluded.")
vis <- vis[!bad, ]

bad <- !vis$BNRIND %in% names(cat_map)
warn_if(sum(bad), "ADLBC/ADLBH: ", sum(bad),
        " record(s) with BNRIND not L, N, or H (",
        paste(unique(vis$BNRIND[bad]), collapse = ", "),
        "); they are excluded.")
vis <- vis[!bad, ]

# BNRIND must agree with ANRIND on the baseline record
chk <- vis %>% left_join(base_one, by = c("USUBJID", "PARAMCD"))
n_bad <- sum(!(chk$BNRIND == chk$BL_ANRIND) %in% TRUE)
warn_if(n_bad, "ADLBC/ADLBH: ", n_bad,
        " record(s) with BNRIND that does not match ANRIND on the baseline ",
        "record, or with no baseline record; BNRIND is used.")

# ANRIND must agree with the documented threshold rule
thr <- bind_rows(vis, base_rec) %>%
  filter(!is.na(AVAL), !is.na(ANRIND), !is.na(A1LO) | !is.na(A1HI)) %>%
  mutate(
    lo   = 0.5 * A1LO,
    hi   = 1.5 * A1HI,
    edge = (abs(AVAL - lo) < 1e-8) %in% TRUE | (abs(AVAL - hi) < 1e-8) %in% TRUE,
    expected = case_when(
      !is.na(lo) & AVAL < lo ~ "L",
      !is.na(hi) & AVAL > hi ~ "H",
      TRUE ~ "N"
    )
  ) %>%
  filter(!edge, ANRIND != expected)
warn_if(nrow(thr), "ADLBC/ADLBH: ", nrow(thr),
        " record(s) with ANRIND that does not match the threshold rule ",
        "(<0.5*LLN, >1.5*ULN) for: ",
        paste(unique(thr$PARAMCD), collapse = ", "), "; ANRIND is used.")

# One record per subject, parameter, and week
n_dup <- sum(duplicated(vis[c("USUBJID", "PARAMCD", "AVISITN")]))
warn_if(n_dup, "ADLBC/ADLBH: ", n_dup,
        " extra record(s) for the same subject, parameter, and week; the ",
        "record closest to the target day is kept (the earlier one if tied).")

anl <- vis %>%
  mutate(dist = abs((ADT - TRTSDT) - 7 * AVISITN)) %>%
  arrange(USUBJID, PARAMCD, AVISITN, dist, ADT, LBSEQ) %>%
  distinct(USUBJID, PARAMCD, AVISITN, .keep_all = TRUE) %>%
  mutate(
    WEEK    = factor(WEEK, levels = week_levels),
    BASEGRP = factor(unname(base_map[BNRIND]), levels = unname(base_map)),
    SHIFT   = factor(unname(cat_map[ANRIND]), levels = unname(cat_map))
  )

if (nrow(anl) == 0) stop("No laboratory records to analyze.", call. = FALSE)

if (show_low && !any(anl$BNRIND == "L")) {
  warning("A subject has a low value at baseline but no result in a shell ",
          "week; the Low at Baseline columns are shown with zero counts.",
          call. = FALSE)
}

# ---- 7. Counts and percentages with cards ----------------------------------

# Column header N
ard_pop <- ard_tab(adsl_saf, variables = "ARM")
ard_pop <- ard_pop[ard_pop$stat_name == "n", ]
pop_n   <- data.frame(ARM = lvl_chr(ard_pop$variable_level),
                      N   = lvl_num(ard_pop$stat))
pop_n   <- pop_n[match(arm_levels, pop_n$ARM), ]

# n, N, and p for each arm, week, and baseline group, one ARD per parameter
shift_list <- lapply(param_map$PARAMCD, function(cd) {
  d <- anl[anl$PARAMCD == cd, c("ARM", "WEEK", "BASEGRP", "SHIFT")]
  if (nrow(d) == 0) {
    warning("No analysis records for PARAMCD ", cd,
            "; its n rows are shown as 0.", call. = FALSE)
    return(NULL)
  }
  ard <- ard_tab(d, variables = "SHIFT", by = c("ARM", "WEEK", "BASEGRP"))
  ard <- ard[ard$stat_name %in% c("n", "N", "p"), ]
  data.frame(
    PARAMCD   = cd,
    ARM       = lvl_chr(ard$group1_level),
    WEEK      = lvl_chr(ard$group2_level),
    BASEGRP   = lvl_chr(ard$group3_level),
    SHIFT     = lvl_chr(ard$variable_level),
    stat_name = ard$stat_name,
    stat      = lvl_num(ard$stat)
  )
})

shift_stats <- bind_rows(shift_list) %>%
  pivot_wider(names_from = stat_name, values_from = stat)

# Full grid, so that empty combinations are shown as 0
grid <- expand_grid(
  param_map,
  WEEK    = week_levels,
  SHIFT   = unname(cat_map),
  BASEGRP = unname(base_map),
  ARM     = arm_levels
) %>%
  left_join(shift_stats,
            by = c("PARAMCD", "WEEK", "SHIFT", "BASEGRP", "ARM")) %>%
  mutate(
    n        = coalesce(n, 0),
    N        = coalesce(N, 0),
    week_ord = match(WEEK, week_levels),
    cat_ord  = match(SHIFT, cat_map),
    base_ord = match(BASEGRP, base_map),
    arm_ord  = match(ARM, arm_levels)
  ) %>%
  group_by(PARAMCD, WEEK, SHIFT) %>%
  mutate(show_cat = sum(n) > 0) %>%
  ungroup()

# Every analysis record must be counted once
if (sum(grid$n) != nrow(anl)) {
  stop("Shift counts do not add up to the number of analysis records.",
       call. = FALSE)
}

empty_wk <- grid %>%
  group_by(PARAMCD, WEEK) %>%
  summarise(total = sum(n), .groups = "drop") %>%
  filter(total == 0, PARAMCD %in% anl$PARAMCD)
warn_if(nrow(empty_wk), "No analysis records for: ",
        paste(empty_wk$PARAMCD, empty_wk$WEEK, collapse = "; "),
        "; the n rows are shown as 0.")

# ---- 8. Build the output rows ----------------------------------------------

denom_rows <- grid %>%
  filter(cat_ord == 1) %>%
  transmute(row_ord, week_ord, block = 0, base_ord, arm_ord, stat_ord = 1,
            row_id = paste(TABROW, WEEK, BASEGRP, sep = " | "),
            section, label = "n", arm = ARM, stat = "denom",
            value = fmt_int(N))

cat_grid <- grid %>%
  filter(show_cat) %>%
  mutate(row_id = paste(TABROW, WEEK, BASEGRP, SHIFT, sep = " | "))

n_rows <- cat_grid %>%
  transmute(row_ord, week_ord, block = cat_ord, base_ord, arm_ord, stat_ord = 1,
            row_id, section, label = SHIFT, arm = ARM, stat = "n",
            value = fmt_int(n))

# A count of 0 has no percentage
pct_rows <- cat_grid %>%
  filter(n > 0) %>%
  transmute(row_ord, week_ord, block = cat_ord, base_ord, arm_ord, stat_ord = 2,
            row_id, section, label = SHIFT, arm = ARM, stat = "pct",
            value = fmt_int(round_half_up(100 * p)))

body_rows <- bind_rows(denom_rows, n_rows, pct_rows) %>%
  arrange(row_ord, week_ord, block, base_ord, arm_ord, stat_ord) %>%
  select(row_id, section, label, arm, stat, value)

head_rows <- bind_rows(
  data.frame(row_id = c("population", "title"), section = "Title",
             label = "", arm = "", stat = "text",
             value = c(pop_line, title_txt)),
  data.frame(row_id = "pop_n", section = "Population", label = "N",
             arm = pop_n$ARM, stat = "denom", value = fmt_int(pop_n$N))
)

notes <- c(note_baseline, if (!show_low) note_no_low)
foot_rows <- data.frame(row_id = paste0("footnote_", seq_along(notes)),
                        section = "Footnote", label = "", arm = "",
                        stat = "text", value = notes)

out <- bind_rows(head_rows, body_rows, foot_rows) %>%
  mutate(table_id = table_id, .before = 1) %>%
  mutate(across(everything(), as.character)) %>%
  as.data.frame()

# ---- 9. Write the file -----------------------------------------------------

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(out), " rows.")
```

## Assumptions

- **Not run:** I have not run this script, because I cannot see the data. Check the log for warnings at the first run.
- **Categories:** `ANRIND` and `BNRIND` are used as stored. Their threshold definition (<0.5\*LLN, >1.5\*ULN) matches the table title, while the L/N/H definition in SAP 8.3 uses the normal range. The script warns if `ANRIND` does not match the threshold rule.
- **Treatment:** Arms and the header N come from `ADSL.TRT01A` for subjects with `SAFFL = "Y"`.
- **The n row:** It counts subjects in the baseline group who also have a result at that week. It is not the number of all subjects with a baseline result.
- **Baseline results:** A subject needs both `BASE` and `BNRIND` for a test to be included.
- **Visits:** Weeks come from `AVISITN`, and only records from the matching planned `VISITNUM` are used. Unscheduled, retrieval, and End of Treatment records are not used.
- **Duplicates:** If a subject has more than one record for a test and week, the one closest to the target day (7 × week after `TRTSDT`) is kept. The earlier one is kept if tied.
- **Low at Baseline columns:** If any safety subject has a low baseline value in any of the 30 tests, these columns are shown for all table rows and arms. The second note is then left out.
- **Category rows:** The rule for showing a Normal, Low, or High row is applied across all arms and baseline groups together.
- **Weeks with no data:** The n rows are still written, with 0, and the script gives a warning.
- **Title row:** It holds only the descriptive title, without "Table 14-6.04".
- **Row order:** Within each `row_id`, arms are in shell order, with `n` before `pct`.
- **cardx:** It is not loaded, because this table has no statistical tests. The p-value notes in the shell do not apply for the same reason.
