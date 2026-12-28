```r
# ---------------------------------------------------------------------------
# Study:   CDISCPILOT01
# Output:  Table 14-3.10
#          ADAS Cog (11) - Mean and Mean Change from Baseline over Time
# Input:   adsl.xpt, adqsadas.xpt (working directory)
# Result:  draft_output.csv (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(cards)
})

options(warn = 1)

# --- Constants from the shell, specification and SAP -----------------------

trt_map <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
arms    <- names(trt_map)

post_visits <- c(8, 16, 24)
all_visits  <- c(0, post_visits)

row_labels <- c("Baseline",
                paste0("Week ", post_visits, " (Windowed)"),
                paste0("Week ", post_visits, " LOCF"))

# AVISIT code list from define.xml
avisit_map <- c("Baseline" = 0,
                setNames(seq(2, 26, by = 2), paste("Week", seq(2, 26, by = 2))),
                "Weeks 4-24" = 98, "End of Treatment" = 99)

# SAP section 8.2 windows for ADAS-Cog
windows <- data.frame(
  AVISITN = c(0, 8, 16, 24),
  WLO     = c(-Inf, 2, 85, 141),
  WHI     = c(1, 84, 140, Inf),
  TARGET  = c(1, 56, 112, 168)
)

# --- Helpers ---------------------------------------------------------------

# Issue one warning that lists the affected subjects (first 10)
warn_ids <- function(ids, msg) {
  ids <- unique(ids)
  if (length(ids) > 0) {
    warning(msg, " [", length(ids), " subject(s): ",
            paste(head(ids, 10), collapse = ", "),
            if (length(ids) > 10) ", ..." else "", "]", call. = FALSE)
  }
}

read_clean <- function(file, vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- read_xpt(file)
  names(d) <- toupper(names(d))
  absent <- setdiff(vars, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks variable(s): ", paste(absent, collapse = ", "), call. = FALSE)
  }
  d %>%
    select(all_of(vars)) %>%
    zap_label() %>%
    zap_formats() %>%
    mutate(across(where(is.character), ~ trimws(coalesce(.x, ""))))
}

# TRUE where the text value and its numeric code do not match the code list
code_mismatch <- function(text, code, map) {
  !((unname(map[text]) == code) %in% TRUE)
}

# Round half away from zero; a negative value that rounds to zero keeps "-"
fmt <- function(x, digits) {
  ok <- is.finite(x)
  x  <- ifelse(ok, x, 0)
  x  <- ifelse(abs(x) < 1e-9, 0, x)          # remove floating point noise
  r  <- floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
  out <- paste0(ifelse(x < 0, "-", ""), sprintf(paste0("%.", digits, "f"), r))
  ifelse(ok, out, "")
}

# One record per subject and visit: closest to target, then the earlier one
pick_one <- function(d, what) {
  dup <- d %>% count(USUBJID, AVISITN) %>% filter(n > 1)
  warn_ids(dup$USUBJID,
           paste0("More than one ", what, " ACTOT record per subject and visit; ",
                  "the record closest to the target day (then the earlier) is used"))
  d %>%
    arrange(USUBJID, AVISITN, abs(ADY - TARGET), ADT) %>%
    distinct(USUBJID, AVISITN, .keep_all = TRUE)
}

# --- Read data -------------------------------------------------------------

adsl <- read_clean("adsl.xpt",
                   c("USUBJID", "TRT01P", "TRT01PN", "ITTFL", "SAFFL", "EFFFL"))

adas <- read_clean("adqsadas.xpt",
                   c("USUBJID", "TRTP", "TRTPN", "EFFFL", "PARAMCD", "AVISIT",
                     "AVISITN", "ADY", "ADT", "AVAL", "BASE", "CHG", "ABLFL",
                     "ANL01FL", "DTYPE"))

# --- Checks on ADSL --------------------------------------------------------

warn_ids(adsl$USUBJID[duplicated(adsl$USUBJID)],
         "ADSL has more than one record per subject; the first is used")
adsl <- adsl %>% distinct(USUBJID, .keep_all = TRUE)

warn_ids(adsl$USUBJID[code_mismatch(adsl$TRT01P, adsl$TRT01PN, trt_map)],
         "ADSL TRT01P/TRT01PN values do not fit the code list")
warn_ids(adsl$USUBJID[!adsl$EFFFL %in% c("Y", "N")],
         "ADSL EFFFL is not Y or N; these subjects are not in the efficacy population")
warn_ids(adsl$USUBJID[adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")],
         "ADSL EFFFL is Y but SAFFL or ITTFL is not Y")
warn_ids(adsl$USUBJID[adsl$EFFFL == "Y" & !adsl$TRT01P %in% arms],
         "Efficacy subjects with an unknown treatment are left out of the table")

eff <- adsl %>%
  filter(EFFFL == "Y", TRT01P %in% arms) %>%
  select(USUBJID, ARM = TRT01P)

if (nrow(eff) == 0) stop("No subjects in the efficacy population.", call. = FALSE)

for (a in setdiff(arms, eff$ARM)) {
  warning("No efficacy subjects in treatment group: ", a, call. = FALSE)
}

# --- Checks on ADQSADAS, total score ---------------------------------------

bad_param <- setdiff(unique(adas$PARAMCD), c(sprintf("ACITM%02d", 1:14), "ACTOT"))
if (length(bad_param) > 0) {
  warning("ADQSADAS has PARAMCD values outside the code list: ",
          paste0("'", bad_param, "'", collapse = ", "), call. = FALSE)
}

actot <- adas %>% filter(PARAMCD == "ACTOT")
if (nrow(actot) == 0) stop("ADQSADAS has no ACTOT records.", call. = FALSE)

warn_ids(setdiff(actot$USUBJID, adsl$USUBJID),
         "ADQSADAS subjects are not in ADSL and are left out")

flag_chk <- actot %>%
  inner_join(adsl %>% select(USUBJID, TRT01P, SL_EFFFL = EFFFL), by = "USUBJID")
warn_ids(flag_chk$USUBJID[flag_chk$EFFFL != flag_chk$SL_EFFFL],
         "EFFFL differs between ADQSADAS and ADSL; ADSL is used")
warn_ids(flag_chk$USUBJID[flag_chk$TRTP != flag_chk$TRT01P],
         "TRTP in ADQSADAS differs from TRT01P in ADSL; ADSL is used")
warn_ids(actot$USUBJID[code_mismatch(actot$TRTP, actot$TRTPN, trt_map)],
         "ADQSADAS TRTP/TRTPN values do not fit the code list")

actot_eff <- actot %>%
  inner_join(eff, by = "USUBJID") %>%
  left_join(windows, by = "AVISITN")

warn_ids(actot_eff$USUBJID[code_mismatch(actot_eff$AVISIT, actot_eff$AVISITN, avisit_map)],
         "ACTOT records have AVISIT/AVISITN values that do not fit the code list; AVISITN is used")
warn_ids(actot_eff$USUBJID[!actot_eff$AVISITN %in% all_visits],
         "ACTOT records at visits other than Baseline, Week 8, 16 and 24 are not used")
warn_ids(actot_eff$USUBJID[!actot_eff$DTYPE %in% c("", "LOCF")],
         "ACTOT records have a DTYPE other than blank or LOCF and are not used")
warn_ids(actot_eff$USUBJID[!actot_eff$ANL01FL %in% c("", "Y")],
         "ACTOT records have an ANL01FL other than blank or Y; they are treated as not flagged")
warn_ids(actot_eff$USUBJID[!is.na(actot_eff$AVAL) &
                             (actot_eff$AVAL < 0 | actot_eff$AVAL > 70)],
         "ACTOT values are outside the 0-70 scale; they are kept")
warn_ids(actot_eff$USUBJID[actot_eff$AVISITN %in% 0 & actot_eff$DTYPE == "LOCF"],
         "Baseline ACTOT records are marked LOCF; they are not used")
warn_ids(actot_eff$USUBJID[actot_eff$AVISITN %in% 0 &
                             (actot_eff$ANL01FL == "Y") != (actot_eff$ABLFL == "Y")],
         "Baseline ACTOT records where ANL01FL and ABLFL disagree; a record with either flag is used")
warn_ids(actot_eff$USUBJID[actot_eff$AVISITN %in% post_visits & actot_eff$ABLFL == "Y"],
         "Post-baseline ACTOT records have ABLFL = Y")
warn_ids(actot_eff$USUBJID[actot_eff$AVISITN %in% post_visits &
                             actot_eff$DTYPE == "LOCF" & actot_eff$ANL01FL != "Y"],
         "LOCF records without ANL01FL = Y; they are used in the LOCF rows")
warn_ids(actot_eff$USUBJID[actot_eff$AVISITN %in% all_visits & is.na(actot_eff$AVAL) &
                             (actot_eff$ANL01FL == "Y" | actot_eff$DTYPE == "LOCF")],
         "Analysis records with a missing ACTOT value are left out")

# Was the flagged record the one closest to the target day?
closest <- actot_eff %>%
  filter(DTYPE == "", AVISITN %in% post_visits, !is.na(AVAL), !is.na(ADY)) %>%
  mutate(DIFF = abs(ADY - TARGET), FL = ANL01FL == "Y") %>%
  group_by(USUBJID, AVISITN) %>%
  summarise(any_fl = any(FL),
            not_closest = any(FL) && min(DIFF[FL]) > min(DIFF),
            .groups = "drop")
warn_ids(closest$USUBJID[!closest$any_fl],
         "Observed ACTOT records exist in a visit window but none has ANL01FL = Y")
warn_ids(closest$USUBJID[closest$not_closest],
         "The ACTOT record with ANL01FL = Y is not the closest to the target day; the flag is followed")

# --- Select the analysis records -------------------------------------------

observed <- actot_eff %>%
  filter(DTYPE == "", AVISITN %in% all_visits, !is.na(AVAL),
         ANL01FL == "Y" | (AVISITN == 0 & ABLFL == "Y")) %>%
  pick_one("observed")

locf_rec <- actot_eff %>%
  filter(DTYPE == "LOCF", AVISITN %in% post_visits, !is.na(AVAL)) %>%
  pick_one("LOCF")

warn_ids(observed$USUBJID[!is.na(observed$ADY) &
                            (observed$ADY < observed$WLO | observed$ADY > observed$WHI)],
         "Analysis day is outside the SAP window of the assigned visit; AVISITN is followed")
warn_ids(observed$USUBJID[is.na(observed$ADY)],
         "Observed analysis records have a missing ADY")

warn_ids(semi_join(locf_rec, observed, by = c("USUBJID", "AVISITN"))$USUBJID,
         "Both an observed and an LOCF record exist for a visit; the observed record is used")

baseline_set <- observed %>% filter(AVISITN == 0)
windowed_set <- observed %>% filter(AVISITN %in% post_visits)
locf_set     <- bind_rows(
  windowed_set,
  anti_join(locf_rec, observed, by = c("USUBJID", "AVISITN"))
)

if (nrow(baseline_set) == 0) stop("No baseline ACTOT records to summarize.", call. = FALSE)
if (nrow(locf_set) == 0) stop("No post-baseline ACTOT records to summarize.", call. = FALSE)

# --- Checks on the analysis records ----------------------------------------

warn_ids(setdiff(eff$USUBJID, baseline_set$USUBJID),
         "Efficacy subjects have no baseline ACTOT value")
for (v in post_visits) {
  warn_ids(setdiff(eff$USUBJID, locf_set$USUBJID[locf_set$AVISITN == v]),
           paste0("Efficacy subjects have neither an observed nor an LOCF value at Week ", v))
}

warn_ids(locf_set$USUBJID[is.na(locf_set$BASE) | is.na(locf_set$CHG)],
         "BASE or CHG is missing in post-baseline records; they are left out of those statistics only")
warn_ids(locf_set$USUBJID[(abs(locf_set$CHG - (locf_set$AVAL - locf_set$BASE)) > 1e-6) %in% TRUE],
         "CHG is not equal to AVAL - BASE; CHG from the data is used")

base_chk <- locf_set %>%
  inner_join(baseline_set %>% select(USUBJID, BL_AVAL = AVAL), by = "USUBJID")
warn_ids(base_chk$USUBJID[(abs(base_chk$BASE - base_chk$BL_AVAL) > 1e-6) %in% TRUE],
         "BASE differs from the baseline ACTOT record; BASE from the data is used")

# LOCF value should equal the last earlier targeted assessment
if (nrow(locf_rec) > 0) {
  locf_chk <- merge(
    as.data.frame(locf_rec)[, c("USUBJID", "AVISITN", "AVAL")],
    data.frame(USUBJID = observed$USUBJID, PVISIT = observed$AVISITN, PVAL = observed$AVAL),
    by = "USUBJID"
  ) %>%
    filter(PVISIT < AVISITN) %>%
    arrange(USUBJID, AVISITN, desc(PVISIT)) %>%
    distinct(USUBJID, AVISITN, .keep_all = TRUE)
  warn_ids(locf_chk$USUBJID[abs(locf_chk$AVAL - locf_chk$PVAL) > 1e-6],
           "LOCF value differs from the last earlier flagged assessment; the LOCF record is used")
}

# --- Statistics with cards -------------------------------------------------

# ard_continuous() was renamed to ard_summary() in newer versions of cards
ard_fun <- if ("ard_summary" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_summary")
} else {
  getExportedValue("cards", "ard_continuous")
}

run_ard <- function(d, vars) {
  ard <- ard_fun(
    d,
    by        = all_of(c("ARM", "ROW")),
    variables = all_of(vars),
    statistic = everything() ~ continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max"))
  )
  tibble(
    arm       = vapply(ard$group1_level, as.character, character(1)),
    label     = vapply(ard$group2_level, as.character, character(1)),
    variable  = as.character(ard$variable),
    stat_name = as.character(ard$stat_name),
    num       = vapply(ard$stat,
                       function(x) if (length(x) == 1) as.numeric(x) else NA_real_,
                       numeric(1))
  )
}

post_data <- bind_rows(
  windowed_set %>% mutate(ROW = paste0("Week ", AVISITN, " (Windowed)")),
  locf_set     %>% mutate(ROW = paste0("Week ", AVISITN, " LOCF"))
) %>%
  select(ARM, ROW, AVAL, BASE, CHG)

base_data <- baseline_set %>%
  mutate(ROW = "Baseline") %>%
  select(ARM, ROW, AVAL)

results <- bind_rows(
  run_ard(base_data, "AVAL"),
  run_ard(post_data, c("AVAL", "BASE", "CHG"))
)

# --- Build the output in shell order ---------------------------------------

stat_map <- tribble(
  ~stat,        ~variable, ~stat_name, ~digits,
  "n",          "AVAL",    "N",        0,
  "mean",       "AVAL",    "mean",     1,
  "sd",         "AVAL",    "sd",       2,
  "median",     "AVAL",    "median",   1,
  "min",        "AVAL",    "min",      0,
  "max",        "AVAL",    "max",      0,
  "base_mean",  "BASE",    "mean",     1,
  "base_sd",    "BASE",    "sd",       2,
  "chg_mean",   "CHG",     "mean",     1,
  "chg_sd",     "CHG",     "sd",       2,
  "chg_median", "CHG",     "median",   1,
  "chg_min",    "CHG",     "min",      0,
  "chg_max",    "CHG",     "max",      0
)

body <- expand_grid(arm = arms, label = row_labels, stat_map) %>%
  filter(!(label == "Baseline" & variable != "AVAL")) %>%
  left_join(results, by = c("arm", "label", "variable", "stat_name")) %>%
  mutate(num = ifelse(stat == "n" & is.na(num), 0, num))

not_calc <- body %>% filter(!is.finite(num))
if (nrow(not_calc) > 0) {
  warning("Statistics that could not be calculated are written as empty values: ",
          paste(not_calc$arm, not_calc$label, not_calc$stat, sep = " | ", collapse = "; "),
          call. = FALSE)
}

body_out <- body %>%
  transmute(
    table_id = "t14-3-10",
    row_id   = paste(arm, label, sep = " | "),
    section  = arm,
    label    = label,
    arm      = arm,
    stat     = stat,
    value    = fmt(num, digits)
  )

title_out <- tibble(
  table_id = "t14-3-10",
  row_id   = c("population", "title"),
  section  = "Title",
  label    = "",
  arm      = "",
  stat     = "text",
  value    = c("Population: Efficacy",
               "ADAS Cog (11) - Mean and Mean Change from Baseline over Time")
)

output <- bind_rows(title_out, body_out) %>%
  mutate(across(everything(), as.character))

write.csv(output, "draft_output.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
```

## Assumptions

- **Population and treatment:** Efficacy subjects are those with `EFFFL = "Y"` in ADSL. The treatment group is `TRT01P` from ADSL. If ADQSADAS disagrees, the script warns and uses ADSL.
- **Windowed rows:** These use observed `ACTOT` records (blank `DTYPE`) with `ANL01FL = "Y"` at `AVISITN` 8, 16, and 24.
- **LOCF rows:** These use the same observed records plus the `DTYPE = "LOCF"` records already in the data. An observed record takes priority over an LOCF record at the same visit. The script does not create missing LOCF records, but it warns if a subject has no value at a visit.
- **Baseline row:** This uses observed `ACTOT` records at `AVISITN = 0` with `ANL01FL = "Y"` or `ABLFL = "Y"`. It includes all efficacy subjects with a baseline value, even if they have no later value.
- **nc:** This is the number of subjects with a non-missing `AVAL`. Subjects with a missing `BASE` or `CHG` still count in nc, and the script warns about them.
- **Values used as supplied:** `AVAL`, `BASE`, `CHG`, the visit windows, and `ANL01FL` come from the data. The script checks them against the documents where possible and warns about differences, but does not correct them. It does not recalculate the total score from the item scores.
- **Duplicate records:** If a subject has more than one eligible record at a visit, the script warns and applies the SAP rule: closest to the target day, then the earlier record.
- **Minus sign on zero:** The "-0.0" rule also applies to whole numbers, so a minimum of -0.3 would show as "-0".
- **Statistics that cannot be calculated:** For example, the Std of a single subject is written as an empty value with a warning.
- **Title row:** The value is only the descriptive title, without "Table 14-3.10". The protocol line is not written because the specification lists no row for it.
- **Packages:** All statistics come from cards. The table has no models or tests, so cardx is not needed. The script uses `ard_summary()` if the installed version of cards has it, and `ard_continuous()` otherwise.
