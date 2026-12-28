```r
# =============================================================================
# Study   : CDISCPILOT01
# Table   : 14-6.01 Summary Statistics for Continuous Laboratory Values
# Input   : adlbc.xpt, adlbh.xpt  (working directory)
# Output  : draft_output.csv      (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
})

options(warn = 1)  # show each warning as it occurs

flag_issue <- function(...) warning(paste0(...), call. = FALSE)

# Shell metadata --------------------------------------------------------------

table_id <- "t14-6-01"

shell_rows <- tribble(
  ~section,     ~row_label,                               ~PARAMCD,
  "CHEMISTRY",  "ALANINE AMINOTRANSFERASE",               "ALT",
  "CHEMISTRY",  "ALBUMIN",                                "ALB",
  "CHEMISTRY",  "ALKALINE PHOSPHATASE",                   "ALP",
  "CHEMISTRY",  "ASPARTATE AMINOTRANSFERASE",             "AST",
  "CHEMISTRY",  "BILIRUBIN",                              "BILI",
  "CHEMISTRY",  "CALCIUM",                                "CA",
  "CHEMISTRY",  "CHLORIDE",                               "CL",
  "CHEMISTRY",  "CHOLESTEROL",                            "CHOL",
  "CHEMISTRY",  "CREATINE KINASE",                        "CK",
  "CHEMISTRY",  "CREATININE",                             "CREAT",
  "CHEMISTRY",  "GAMMA GLUTAMYL TRANSFERASE",             "GGT",
  "CHEMISTRY",  "GLUCOSE",                                "GLUC",
  "CHEMISTRY",  "PHOSPHATE",                              "PHOS",
  "CHEMISTRY",  "POTASSIUM",                              "K",
  "CHEMISTRY",  "PROTEIN",                                "PROT",
  "CHEMISTRY",  "SODIUM",                                 "SODIUM",
  "CHEMISTRY",  "URATE",                                  "URATE",
  "CHEMISTRY",  "UREA NITROGEN",                          "BUN",
  "HEMATOLOGY", "BASOPHILS",                              "BASO",
  "HEMATOLOGY", "EOSINOPHILS",                            "EOS",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR HB CONCENTRATION", "MCHC",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR HEMOGLOBIN",       "MCH",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR VOLUME",           "MCV",
  "HEMATOLOGY", "ERYTHROCYTES",                           "RBC",
  "HEMATOLOGY", "HEMATOCRIT",                             "HCT",
  "HEMATOLOGY", "HEMOGLOBIN",                             "HGB",
  "HEMATOLOGY", "LEUKOCYTES",                             "WBC",
  "HEMATOLOGY", "LYMPHOCYTES",                            "LYM",
  "HEMATOLOGY", "MONOCYTES",                              "MONO",
  "HEMATOLOGY", "PLATELET",                               "PLAT"
)

# Planned VISITNUM comes from SAP section 11.5. target_day is used only to
# choose between duplicate records.
shell_visits <- tribble(
  ~AVISITN, ~visit,   ~planned_visitnum, ~target_day,
   0,       "Bsln",    1,                -14,
   2,       "Wk 2",    4,                 14,
   4,       "Wk 4",    5,                 28,
   6,       "Wk 6",    7,                 42,
   8,       "Wk 8",    8,                 56,
  12,       "Wk 12",   9,                 84,
  16,       "Wk 16",  10,                112,
  20,       "Wk 20",  11,                140,
  24,       "Wk 24",  12,                168,
  26,       "Wk 26",  13,                182,
  99,       "End[1]", NA,                 NA
)

arm_map <- tibble(
  arm   = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose"),
  TRTAN = c(0, 54, 81)
)

avisit_doc <- tibble(AVISITN = c(0, seq(2, 26, by = 2), 98, 99)) %>%
  mutate(avisit_expected = case_when(
    AVISITN == 0  ~ "Baseline",
    AVISITN == 98 ~ "Weeks 4-24",
    AVISITN == 99 ~ "End of Treatment",
    TRUE          ~ paste("Week", AVISITN)
  ))

# Read data -------------------------------------------------------------------

char_vars <- c("USUBJID", "TRTA", "SAFFL", "AVISIT", "PARAMCD",
               "ABLFL", "AENTMTFL")
num_vars  <- c("TRTAN", "AVISITN", "VISITNUM", "ADY", "AVAL", "BASE",
               "CHG", "LBSEQ")

read_lab <- function(file, section_name, other_codes = character(0)) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)

  d <- read_xpt(file)
  names(d) <- toupper(names(d))

  absent <- setdiff(c(char_vars, num_vars), names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }

  # Plain vectors; trim blanks, since AVISIT can be padded
  d <- d %>%
    select(all_of(c(char_vars, num_vars))) %>%
    mutate(
      across(all_of(char_vars),
             ~ replace_na(trimws(as.character(.x)), "")),
      across(all_of(num_vars), ~ as.numeric(.x))
    )

  wanted  <- shell_rows$PARAMCD[shell_rows$section == section_name]
  unknown <- setdiff(unique(sub("^_", "", d$PARAMCD)), c(wanted, other_codes))
  if (length(unknown) > 0) {
    flag_issue(file, ": PARAMCD value(s) not in the specification, not used: ",
               paste(shQuote(unknown), collapse = ", "))
  }
  not_found <- setdiff(wanted, d$PARAMCD)
  if (length(not_found) > 0) {
    flag_issue(file, ": no records for shell lab test code(s): ",
               paste(not_found, collapse = ", "))
  }

  d %>% filter(PARAMCD %in% wanted) %>% mutate(source_file = file)
}

lab <- bind_rows(
  read_lab("adlbc.xpt", "CHEMISTRY"),
  read_lab("adlbh.xpt", "HEMATOLOGY",
           other_codes = c("ANISO", "MACROCY", "MICROCY",
                           "POIKILO", "POLYCHR"))
)

# Population and treatment ----------------------------------------------------

bad_saf <- !lab$SAFFL %in% c("Y", "N")
if (any(bad_saf)) {
  flag_issue(sum(bad_saf), " record(s) have a SAFFL value other than Y or N ",
             "and are excluded.")
}
lab <- lab %>% filter(SAFFL == "Y")

bad_arm <- !lab$TRTA %in% arm_map$arm
if (any(bad_arm)) {
  flag_issue(sum(bad_arm), " safety record(s) have an unexpected TRTA value ",
             "and are excluded: ",
             paste(shQuote(unique(lab$TRTA[bad_arm])), collapse = ", "))
  lab <- lab[!bad_arm, ]
}

expected_trtan <- arm_map$TRTAN[match(lab$TRTA, arm_map$arm)]
bad_trtan <- is.na(lab$TRTAN) | lab$TRTAN != expected_trtan
if (any(bad_trtan)) {
  flag_issue(sum(bad_trtan), " record(s) have a TRTAN that does not match ",
             "TRTA. TRTA is used.")
}

multi_arm <- lab %>%
  distinct(USUBJID, TRTA) %>%
  count(USUBJID) %>%
  filter(n > 1)
if (nrow(multi_arm) > 0) {
  flag_issue(nrow(multi_arm), " subject(s) have more than one TRTA value: ",
             paste(multi_arm$USUBJID, collapse = ", "))
}

# Flags and visits ------------------------------------------------------------

for (v in c("ABLFL", "AENTMTFL")) {
  bad_flag <- !lab[[v]] %in% c("Y", "")
  if (any(bad_flag)) {
    flag_issue(sum(bad_flag), " record(s) have a ", v,
               " value other than Y or blank; treated as not flagged.")
  }
}

no_visit <- is.na(lab$AVISITN)
if (any(no_visit)) {
  flag_issue(sum(no_visit), " record(s) have a missing AVISITN (for example ",
             "unscheduled visits) and are not summarised by visit.")
}

bad_visit <- !no_visit & !lab$AVISITN %in% avisit_doc$AVISITN
if (any(bad_visit)) {
  flag_issue(sum(bad_visit), " record(s) have an AVISITN not in the ",
             "specification and are excluded: ",
             paste(sort(unique(lab$AVISITN[bad_visit])), collapse = ", "))
}

expected_avisit <- avisit_doc$avisit_expected[match(lab$AVISITN,
                                                    avisit_doc$AVISITN)]
bad_avisit <- !is.na(expected_avisit) & lab$AVISIT != expected_avisit
if (any(bad_avisit)) {
  flag_issue(sum(bad_avisit), " record(s) have an AVISIT that does not match ",
             "AVISITN. AVISITN is used. AVISIT value(s): ",
             paste(shQuote(unique(lab$AVISIT[bad_avisit])), collapse = ", "))
}

# Scheduled visits: planned laboratory visits only (SAP 8.3, 11.5) ------------

by_visit <- lab %>%
  filter(AVISITN %in% setdiff(shell_visits$AVISITN, 99)) %>%
  left_join(select(shell_visits, AVISITN, planned_visitnum), by = "AVISITN")

unplanned <- is.na(by_visit$VISITNUM) |
  abs(by_visit$VISITNUM - by_visit$planned_visitnum) > 1e-6
if (any(unplanned)) {
  flag_issue(sum(unplanned), " record(s) have a table visit in AVISITN but a ",
             "VISITNUM that is not the planned visit. They are excluded.")
}
by_visit <- by_visit[!unplanned, ] %>% select(-planned_visitnum)

# End of treatment ------------------------------------------------------------

end_all     <- lab %>% filter(AVISITN %in% 99)
flagged_vis <- lab %>% filter(AENTMTFL == "Y", !AVISITN %in% c(98, 99))

if (nrow(end_all) > 0) {
  end_rec <- end_all %>% filter(AENTMTFL == "Y")
  n_unflagged <- nrow(end_all) - nrow(end_rec)
  if (n_unflagged > 0) {
    flag_issue(n_unflagged, " End of Treatment record(s) (AVISITN = 99) do ",
               "not have AENTMTFL = Y and are excluded.")
  }
  if (nrow(flagged_vis) > 0) {
    in_visit_only <- anti_join(distinct(flagged_vis, USUBJID, PARAMCD),
                               end_rec, by = c("USUBJID", "PARAMCD"))
    in_end_only   <- anti_join(distinct(end_rec, USUBJID, PARAMCD),
                               flagged_vis, by = c("USUBJID", "PARAMCD"))
    if (nrow(in_visit_only) + nrow(in_end_only) > 0) {
      flag_issue("AENTMTFL = Y at visit records and at AVISITN = 99 records ",
                 "do not agree: ", nrow(in_visit_only),
                 " subject/parameter pair(s) only at visits, ",
                 nrow(in_end_only), " only at AVISITN = 99. ",
                 "AVISITN = 99 records are used.")
    }
  }
} else {
  flag_issue("No End of Treatment records (AVISITN = 99) found. Records with ",
             "AENTMTFL = Y are used for the End[1] row.")
  end_rec <- flagged_vis %>% mutate(AVISITN = 99)
}

off_trt <- is.na(end_rec$VISITNUM) | end_rec$VISITNUM <= 3 |
  end_rec$VISITNUM > 12
if (any(off_trt)) {
  flag_issue(sum(off_trt), " End of Treatment record(s) have a VISITNUM ",
             "outside the treatment period (after Visit 3, up to Visit 12). ",
             "They are kept because the data flag them as the last ",
             "on-treatment value.")
}

# Analysis records ------------------------------------------------------------

ana <- bind_rows(by_visit, end_rec)

n_missing <- sum(is.na(ana$AVAL))
if (n_missing > 0) {
  flag_issue(n_missing, " record(s) at table visits have a missing AVAL and ",
             "are not counted in N.")
}
ana <- ana %>% filter(!is.na(AVAL))

# One record per subject, parameter, and visit
dups <- ana %>%
  count(PARAMCD, USUBJID, AVISITN) %>%
  filter(n > 1)
if (nrow(dups) > 0) {
  flag_issue(nrow(dups), " subject/parameter/visit combination(s) have more ",
             "than one record. The record closest to the target day is used ",
             "(the latest record for End of Treatment).")
}
ana <- ana %>%
  left_join(select(shell_visits, AVISITN, target_day), by = "AVISITN") %>%
  mutate(pick = if_else(AVISITN == 99, -ADY, abs(ADY - target_day))) %>%
  arrange(PARAMCD, USUBJID, AVISITN, pick, ADY, LBSEQ) %>%
  distinct(PARAMCD, USUBJID, AVISITN, .keep_all = TRUE) %>%
  select(-pick, -target_day)

# Baseline and change checks --------------------------------------------------

bsln <- ana %>% filter(AVISITN == 0)
n_noflag <- sum(bsln$ABLFL != "Y")
if (n_noflag > 0) {
  flag_issue(n_noflag, " Baseline record(s) do not have ABLFL = Y. They are ",
             "kept in the Bsln row.")
}

post <- ana %>%
  filter(AVISITN != 0) %>%
  left_join(bsln %>% select(PARAMCD, USUBJID, bsln_aval = AVAL),
            by = c("PARAMCD", "USUBJID"))

n_base_diff <- sum(abs(post$BASE - post$bsln_aval) > 1e-6, na.rm = TRUE)
if (n_base_diff > 0) {
  flag_issue(n_base_diff, " record(s) have a BASE that differs from the ",
             "subject's Baseline AVAL. CHG is used as supplied.")
}

n_chg_diff <- sum(abs(post$CHG - (post$AVAL - post$BASE)) > 1e-6,
                  na.rm = TRUE)
if (n_chg_diff > 0) {
  flag_issue(n_chg_diff, " record(s) have a CHG that differs from ",
             "AVAL - BASE. CHG is used as supplied.")
}

n_chg_miss <- sum(is.na(post$CHG) & !is.na(post$BASE))
if (n_chg_miss > 0) {
  flag_issue(n_chg_miss, " post-baseline record(s) have AVAL and BASE but a ",
             "missing CHG. They are left out of the change statistics.")
}

# Statistics ------------------------------------------------------------------

# Round half away from zero. A negative value that rounds to zero keeps its
# minus sign. Values within floating-point noise of zero count as zero.
fmt_num <- function(x, digits) {
  out <- rep(NA_character_, length(x))
  ok  <- !is.na(x)
  v   <- x[ok]
  v[abs(v) < 1e-10] <- 0
  r   <- floor(abs(v) * 10^digits + 0.5 + 1e-9) / 10^digits
  out[ok] <- paste0(ifelse(v < 0, "-", ""),
                    formatC(r, format = "f", digits = digits))
  out
}

stats <- ana %>%
  group_by(PARAMCD, AVISITN, arm = TRTA) %>%
  summarise(
    n_subj  = n_distinct(USUBJID),
    m_aval  = mean(AVAL),
    s_aval  = sd(AVAL),
    m_chg   = mean(CHG, na.rm = TRUE),
    s_chg   = sd(CHG, na.rm = TRUE),
    .groups = "drop"
  )

body_wide <- expand_grid(
  shell_rows,
  select(shell_visits, AVISITN, visit),
  select(arm_map, arm)
) %>%
  left_join(stats, by = c("PARAMCD", "AVISITN", "arm")) %>%
  mutate(
    n        = as.character(coalesce(as.integer(n_subj), 0L)),
    mean     = fmt_num(m_aval, 1),
    sd       = fmt_num(s_aval, 2),
    chg_mean = fmt_num(m_chg, 1),
    chg_sd   = fmt_num(s_chg, 2)
  )

body_long <- body_wide %>%
  transmute(
    AVISITN,
    row_id = paste(row_label, visit, sep = " | "),
    section, label = visit, arm,
    n, mean, sd, chg_mean, chg_sd
  ) %>%
  pivot_longer(c(n, mean, sd, chg_mean, chg_sd),
               names_to = "stat", values_to = "value") %>%
  # The Bsln row has no change from baseline
  filter(!(AVISITN == 0 & stat %in% c("chg_mean", "chg_sd")))

not_calc <- is.na(body_long$value)
if (any(not_calc)) {
  cells <- unique(paste0(body_long$row_id, " / ", body_long$arm)[not_calc])
  flag_issue(sum(not_calc), " statistic(s) cannot be calculated (too few ",
             "values) and have no output row. Affected cells: ",
             paste(head(cells, 10), collapse = "; "),
             if (length(cells) > 10) "; and others" else "")
}

body <- body_long %>%
  filter(!is.na(value)) %>%
  select(row_id, section, label, arm, stat, value)

# Titles and footnote ---------------------------------------------------------

text_row <- function(row_id, section, value) {
  tibble(row_id = row_id, section = section, label = "", arm = "",
         stat = "text", value = value)
}

final <- bind_rows(
  text_row("population", "Title", "Population: Safety"),
  text_row("title", "Title",
           "Summary Statistics for Continuous Laboratory Values"),
  body,
  text_row("footnote_1", "Footnote",
           paste("[1] Last observed value while on treatment",
                 "(prior to or at Week 24)"))
) %>%
  mutate(table_id = table_id, .before = 1) %>%
  mutate(across(everything(), as.character))

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")

message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

I have not run this script, because I cannot see the data.

- **Treatment arm:** Arms use actual treatment (`TRTA`), because the table is for the safety population. The population is `SAFFL = "Y"`.
- **Row names:** "TABLE ROW 1" in the shell is a placeholder. The `row_id` uses the real row name, such as `ALANINE AMINOTRANSFERASE | Wk 2`.
- **Title:** The `title` row holds only "Summary Statistics for Continuous Laboratory Values". It leaves out the "Table 14-6.01" line.
- **Visits:** Visits come from `AVISITN`. Only the planned visits in SAP section 11.5 are used. Records from any other `VISITNUM` are excluded with a warning.
- **Missing `AVISITN`:** These records are treated as unscheduled and left out of the visit rows, with a warning.
- **End[1]:** This row uses records with `AVISITN = 99` and `AENTMTFL = "Y"`.
    - If no `AVISITN = 99` records exist, it uses the visit records with `AENTMTFL = "Y"`.
    - Flagged records from outside the treatment period are kept, with a warning.
- **Baseline:** The Bsln row uses `AVISITN = 0` at Visit 1. A baseline record without `ABLFL = "Y"` is kept, with a warning.
- **Change from baseline:** `CHG` is used as supplied and checked against `AVAL - BASE`. Subjects with no `CHG` count in N but not in the change statistics.
- **Duplicates:** If a subject has several records for one test and visit, the one closest to the target day is used, and the earlier one if tied. Target days are 7 × the week number, with day -14 for baseline. End[1] uses the latest record.
- **Statistics that cannot be calculated:** These get no output row, for example an SD from one subject. N is still written, as 0 if there are no subjects. A warning lists the affected cells.
- **Minus sign on zero:** A mean within 1e-10 of zero is treated as exactly zero and shown as 0.0. Other negative means that round to zero are shown as -0.0.
- **P-values:** The shell notes on p-values are not used, because this table has none.
