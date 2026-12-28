```r
# Study CDISCPILOT01 - Table 14-3.10
# ADAS Cog (11) - Mean and Mean Change from Baseline over Time
# Input : adsl.xpt, adqsadas.xpt (working directory)
# Output: draft_output.csv       (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---------------------------------------------------------------------------
# Constants from the shell, the specification and the SAP
# ---------------------------------------------------------------------------
table_id   <- "t14-3-10"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
visits     <- c(0, 8, 16, 24)
post       <- c(8, 16, 24)
visit_text <- c("Baseline", "Week 8", "Week 16", "Week 24")
# SAP section 8.2 windows (day 1 is accepted as baseline, as it is the target)
win_lo     <- c(-Inf, 2, 85, 141)
win_hi     <- c(1, 84, 140, Inf)
win_target <- c(1, 56, 112, 168)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
# Warn when any element of 'bad' is TRUE, and list the subjects concerned
check <- function(bad, ids, msg) {
  bad <- !is.na(bad) & bad
  if (any(bad)) {
    u <- unique(as.character(ids[bad]))
    shown <- paste(head(u, 10), collapse = ", ")
    if (length(u) > 10) shown <- paste0(shown, ", ...")
    warning(sprintf("%s [%d record(s), %d subject(s): %s]",
                    msg, sum(bad), length(u), shown), call. = FALSE)
  }
  invisible(NULL)
}

read_data <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(read_xpt(file))
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  d <- d[required]
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      x <- trimws(as.character(d[[v]]))
      x[is.na(x)] <- ""
      d[[v]] <- x
    } else {
      d[[v]] <- as.numeric(d[[v]])
    }
  }
  d
}

# Round half away from zero; negative values that round to zero keep the sign
fmt <- function(x, d) {
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("")
  if (abs(x) < 1e-9) x <- 0
  r <- floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d
  paste0(if (x < 0) "-" else "", sprintf("%.*f", as.integer(d), r))
}

# Displayed statistics for one variable
stats5 <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  c(mean   = fmt(if (n > 0) mean(x) else NA_real_, 1),
    sd     = fmt(if (n > 1) sd(x) else NA_real_, 2),
    median = fmt(if (n > 0) median(x) else NA_real_, 1),
    min    = fmt(if (n > 0) min(x) else NA_real_, 0),
    max    = fmt(if (n > 0) max(x) else NA_real_, 0))
}

# ---------------------------------------------------------------------------
# ADSL: efficacy population and planned treatment
# ---------------------------------------------------------------------------
adsl <- read_data("adsl.xpt",
                  c("USUBJID", "TRT01P", "TRT01PN", "SAFFL", "EFFFL"))

check(duplicated(adsl$USUBJID), adsl$USUBJID,
      "ADSL has more than one record per subject; the first is used")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

check(!adsl$EFFFL %in% c("Y", "N"), adsl$USUBJID,
      "ADSL.EFFFL is not Y or N; these subjects are not in the efficacy population")
check(adsl$EFFFL == "Y" & adsl$SAFFL != "Y", adsl$USUBJID,
      "ADSL.EFFFL is Y but SAFFL is not Y; EFFFL is used")
check(!adsl$TRT01P %in% arms, adsl$USUBJID,
      "ADSL.TRT01P holds an undocumented treatment; these subjects are excluded")
exp_code <- arm_codes[match(adsl$TRT01P, arms)]
check(!is.na(exp_code) & (is.na(adsl$TRT01PN) | adsl$TRT01PN != exp_code),
      adsl$USUBJID, "ADSL.TRT01PN does not match TRT01P; TRT01P is used")

eff <- adsl %>%
  filter(EFFFL == "Y", TRT01P %in% arms) %>%
  select(USUBJID, ARM = TRT01P)
if (nrow(eff) == 0) stop("No efficacy subjects found in ADSL", call. = FALSE)

# ---------------------------------------------------------------------------
# ADQSADAS: ADAS-Cog (11) total score
# ---------------------------------------------------------------------------
adqs <- read_data("adqsadas.xpt",
                  c("USUBJID", "TRTP", "EFFFL", "PARAMCD", "AVISIT", "AVISITN",
                    "ADY", "ADT", "AVAL", "BASE", "CHG", "ABLFL", "ANL01FL",
                    "DTYPE"))

ac <- adqs %>% filter(PARAMCD == "ACTOT")
if (nrow(ac) == 0) stop("ADQSADAS has no PARAMCD = ACTOT records", call. = FALSE)

check(!ac$USUBJID %in% adsl$USUBJID, ac$USUBJID,
      "ADQSADAS subjects are not in ADSL; they are excluded")
m <- match(ac$USUBJID, adsl$USUBJID)
check(ac$EFFFL != adsl$EFFFL[m], ac$USUBJID,
      "ADQSADAS.EFFFL differs from ADSL.EFFFL; ADSL is used")
check(ac$TRTP != adsl$TRT01P[m], ac$USUBJID,
      "ADQSADAS.TRTP differs from ADSL.TRT01P; ADSL is used")

ac <- ac %>% inner_join(eff, by = "USUBJID")
if (nrow(ac) == 0) stop("No ACTOT records for efficacy subjects", call. = FALSE)

# Checks against the documented values
vi <- match(ac$AVISITN, visits)
check(is.na(vi), ac$USUBJID,
      "ACTOT records have an AVISITN other than 0, 8, 16 or 24; they are not used")
check(!is.na(vi) & ac$AVISIT != visit_text[vi], ac$USUBJID,
      "AVISIT does not match AVISITN; AVISITN is used")
check(!ac$DTYPE %in% c("", "LOCF"), ac$USUBJID,
      "ACTOT records have a DTYPE other than blank or LOCF; they are not used")
check(!ac$ANL01FL %in% c("", "Y"), ac$USUBJID,
      "ANL01FL holds a value other than blank or Y; it is treated as not flagged")
check(is.na(ac$AVAL), ac$USUBJID,
      "ACTOT records have a missing AVAL; they are not counted")
check(ac$AVAL < 0 | ac$AVAL > 70, ac$USUBJID,
      "ACTOT AVAL is outside the 0-70 scale; values are kept")
check(abs(ac$AVAL - round(ac$AVAL)) > 1e-8, ac$USUBJID,
      "ACTOT AVAL is not a whole number; values are kept")
check(abs(ac$CHG - (ac$AVAL - ac$BASE)) > 1e-8, ac$USUBJID,
      "CHG differs from AVAL - BASE; change is recalculated")
check(ac$DTYPE == "LOCF" & ac$AVISITN == 0, ac$USUBJID,
      "LOCF records exist at baseline; they are not used")
check(ac$DTYPE == "" & !is.na(vi) &
        (ac$ADY < win_lo[vi] | ac$ADY > win_hi[vi]), ac$USUBJID,
      "ADY is outside the SAP window of the analysis visit; AVISITN is used")

# ---------------------------------------------------------------------------
# Observed (windowed) records: one per subject and visit
# ---------------------------------------------------------------------------
obs_all <- ac %>%
  filter(DTYPE == "", AVISITN %in% visits) %>%
  mutate(DIST = abs(ADY - win_target[match(AVISITN, visits)]),
         FLAGGED = ANL01FL == "Y") %>%
  group_by(USUBJID, AVISITN) %>%
  mutate(
    N_FLAG    = sum(FLAGGED),
    FLAG_DIST = if (any(FLAGGED & !is.na(DIST)))
      min(DIST[FLAGGED & !is.na(DIST)]) else NA_real_
  ) %>%
  ungroup()

check(obs_all$N_FLAG > 1 & obs_all$FLAGGED, obs_all$USUBJID,
      "More than one ANL01FL = Y record in a visit window; the closest to target is used")
check(obs_all$N_FLAG == 0 & !is.na(obs_all$AVAL), obs_all$USUBJID,
      "No ANL01FL = Y record in a visit window with data; the record closest to target is used")
check(!obs_all$FLAGGED & !is.na(obs_all$AVAL) & obs_all$DIST < obs_all$FLAG_DIST,
      obs_all$USUBJID,
      "An unflagged record is closer to target than the ANL01FL = Y record; the flag is used")

obs <- obs_all %>%
  filter(FLAGGED | (N_FLAG == 0 & !is.na(AVAL))) %>%
  arrange(USUBJID, AVISITN, is.na(AVAL), DIST, ADY, ADT) %>%
  group_by(USUBJID, AVISITN) %>%
  slice(1) %>%
  ungroup() %>%
  filter(!is.na(AVAL))

check(obs$AVISITN == 0 & obs$ABLFL != "Y", obs$USUBJID,
      "The selected baseline record does not have ABLFL = Y; it is still used")

# ---------------------------------------------------------------------------
# Baseline value per subject
# ---------------------------------------------------------------------------
base_rec <- obs %>%
  filter(AVISITN == 0) %>%
  select(USUBJID, BASE_REC = AVAL)

base_var <- ac %>%
  filter(!is.na(BASE)) %>%
  group_by(USUBJID) %>%
  summarise(BASE_VAR = first(BASE), N_BASE = n_distinct(BASE),
            .groups = "drop")

baseline <- eff %>%
  left_join(base_rec, by = "USUBJID") %>%
  left_join(base_var, by = "USUBJID") %>%
  mutate(BASEVAL = coalesce(BASE_REC, BASE_VAR))

check(baseline$N_BASE > 1, baseline$USUBJID,
      "BASE is not constant within subject; the baseline record is used")
check(abs(baseline$BASE_REC - baseline$BASE_VAR) > 1e-8, baseline$USUBJID,
      "BASE differs from the baseline record; the baseline record is used")
check(is.na(baseline$BASE_REC) & !is.na(baseline$BASE_VAR), baseline$USUBJID,
      "No baseline record, but BASE is present; BASE is used for change only")
check(is.na(baseline$BASEVAL), baseline$USUBJID,
      "Efficacy subjects have no baseline ADAS-Cog (11) value")

# ---------------------------------------------------------------------------
# LOCF: observed value, else LOCF record, else value derived per the SAP
# ---------------------------------------------------------------------------
locf_all <- ac %>%
  filter(DTYPE == "LOCF", AVISITN %in% post, !is.na(AVAL))

check(locf_all$ANL01FL != "Y", locf_all$USUBJID,
      "LOCF records do not have ANL01FL = Y; they are still used")
check(duplicated(locf_all[c("USUBJID", "AVISITN")]), locf_all$USUBJID,
      "More than one LOCF record per subject and visit; the flagged, latest one is used")

locf_rec <- locf_all %>%
  arrange(USUBJID, AVISITN, desc(ANL01FL == "Y"), desc(ADT)) %>%
  group_by(USUBJID, AVISITN) %>%
  slice(1) %>%
  ungroup() %>%
  select(USUBJID, AVISITN, AVAL_LOCF = AVAL)

locf <- expand_grid(USUBJID = eff$USUBJID, AVISITN = post) %>%
  left_join(obs %>% select(USUBJID, AVISITN, AVAL_OBS = AVAL),
            by = c("USUBJID", "AVISITN")) %>%
  left_join(locf_rec, by = c("USUBJID", "AVISITN")) %>%
  arrange(USUBJID, AVISITN) %>%
  mutate(AVAL_SAP = AVAL_OBS) %>%
  group_by(USUBJID) %>%
  fill(AVAL_SAP, .direction = "down") %>%
  ungroup() %>%
  mutate(AVAL = coalesce(AVAL_OBS, AVAL_LOCF, AVAL_SAP))

check(!is.na(locf$AVAL_OBS) & !is.na(locf$AVAL_LOCF), locf$USUBJID,
      "Both an observed and an LOCF record exist for a visit; the observed one is used")
check(is.na(locf$AVAL_OBS) & !is.na(locf$AVAL_LOCF) & is.na(locf$AVAL_SAP),
      locf$USUBJID,
      "LOCF record has no earlier post-baseline windowed value; the record is used")
check(is.na(locf$AVAL_OBS) & abs(locf$AVAL_LOCF - locf$AVAL_SAP) > 1e-8,
      locf$USUBJID,
      "LOCF record differs from the last windowed value; the record is used")
check(is.na(locf$AVAL_OBS) & is.na(locf$AVAL_LOCF) & !is.na(locf$AVAL_SAP),
      locf$USUBJID,
      "LOCF record is missing from the data; the last windowed value is carried forward")
for (v in post) {
  check(locf$AVISITN == v & is.na(locf$AVAL), locf$USUBJID,
        paste0("Efficacy subjects have no Week ", v, " value after LOCF"))
}

# ---------------------------------------------------------------------------
# Analysis data: one record per subject and table row
# ---------------------------------------------------------------------------
subj <- baseline %>% select(USUBJID, ARM, BASEVAL)

analysis <- bind_rows(
  obs %>%
    filter(AVISITN == 0) %>%
    transmute(USUBJID, AVAL, LABEL = "Baseline"),
  obs %>%
    filter(AVISITN %in% post) %>%
    transmute(USUBJID, AVAL, LABEL = paste0("Week ", AVISITN, " (Windowed)")),
  locf %>%
    filter(!is.na(AVAL)) %>%
    transmute(USUBJID, AVAL, LABEL = paste0("Week ", AVISITN, " LOCF"))
) %>%
  inner_join(subj, by = "USUBJID") %>%
  mutate(CHGVAL = AVAL - BASEVAL)

check(is.na(analysis$BASEVAL), analysis$USUBJID,
      "Subjects counted in nc have no baseline; they are left out of Bsln and change")

# ---------------------------------------------------------------------------
# Build the output
# ---------------------------------------------------------------------------
row_labels <- c("Baseline",
                paste0("Week ", post, " (Windowed)"),
                paste0("Week ", post, " LOCF"))

make_row <- function(arm, label) {
  d <- analysis[analysis$ARM == arm & analysis$LABEL == label, ]
  vals <- c(n = as.character(nrow(d)), stats5(d$AVAL))
  if (label != "Baseline") {
    b <- stats5(d$BASEVAL)[c("mean", "sd")]
    names(b) <- paste0("base_", names(b))
    ch <- stats5(d$CHGVAL)
    names(ch) <- paste0("chg_", names(ch))
    vals <- c(vals, b, ch)
  }
  data.frame(table_id = table_id,
             row_id   = paste(arm, label, sep = " | "),
             section  = arm,
             label    = label,
             arm      = arm,
             stat     = names(vals),
             value    = unname(vals))
}

text_rows <- data.frame(
  table_id = table_id,
  row_id   = c("population", "title"),
  section  = "Title",
  label    = "",
  arm      = "",
  stat     = "text",
  value    = c("Population: Efficacy",
               "ADAS Cog (11) - Mean and Mean Change from Baseline over Time")
)

body <- list()
for (a in arms) {
  for (l in row_labels) {
    body[[length(body) + 1]] <- make_row(a, l)
  }
}
out <- bind_rows(text_rows, bind_rows(body))

if (any(out$value == "")) {
  warning("Some statistics could not be calculated and are blank: ",
          paste(unique(out$row_id[out$value == ""]), collapse = "; "),
          call. = FALSE)
}

out[] <- lapply(out, as.character)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "", quote = TRUE)
```

I have not run this script, because I cannot see the data.

## Assumptions

- **Population and treatment:** `EFFFL` = "Y" and `TRT01P` come from ADSL. Differences in ADQSADAS trigger a warning. The specification gives ADSL.FASFL as the source of ADQSADAS `EFFFL`, but ADSL has no such variable, so I read it as `EFFFL`.
- **Windowed rows:** These use observed `ACTOT` records (blank `DTYPE`) with `ANL01FL` = "Y". If a window has data but no flagged record, the script uses the record closest to target, then the earlier one, and warns.
- **Observed cases:** SAP section 15.1 drops observed-case analyses, but the shell shows the windowed rows, so they are included.
- **LOCF rows:** These use the observed value if present, otherwise the dataset's LOCF record. If neither exists, the script carries forward the last windowed post-baseline value and warns. It never carries baseline forward itself.
- **Baseline window:** The SAP gives the interval as "<1" but the target as day 1, so day 1 is accepted as baseline.
- **Analysis day:** Window checks use `ADY` as defined in the specification, not the SAP formula, which has no "+1".
- **Baseline and change:** Baseline is the selected baseline record, with `BASE` as a fallback. Change is recalculated as `AVAL` minus baseline, and differences from `CHG` trigger a warning.
- **nc:** This counts subjects with a non-missing score in the row. Anyone without a baseline stays in nc but is left out of the Bsln and change columns, with a warning.
- **Unexpected values:** Out-of-range or non-integer scores are kept with a warning. Records with undocumented treatments, visits, or `DTYPE` values are excluded with a warning.
- **Blank statistics:** A statistic that cannot be calculated, such as Std with one subject, is written as an empty value with a warning.
- **Output text:** `section` uses the full treatment names, as in `arm`. The `title` row holds only the descriptive title, without "Table 14-3.10".
