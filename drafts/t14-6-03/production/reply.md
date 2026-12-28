```r
# =============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-6.03 - Frequency of Normal and Abnormal (Clinically
#           Significant Change from Previous Visit) Laboratory Values
#           During Treatment
# Input   : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Creates : draft_output.csv (working directory)
# =============================================================================

library(haven)
library(dplyr)
library(cards)
library(cardx)

options(warn = 1)

# -----------------------------------------------------------------------------
# 1. Constants from the shell and the specification
# -----------------------------------------------------------------------------
table_id   <- "t14-6-03"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
cat_levels <- c("Low", "Normal", "High")

txt_population <- "Population: Safety"
txt_title <- paste(
  "Frequency of Normal and Abnormal (Clinically Significant Change from",
  "Previous Visit) Laboratory Values During Treatment"
)
txt_footnote <- paste(
  "Percentages are based on the number of subjects with non-missing",
  "assessments (i.e., the total of the subjects in the low, normal, and high",
  "categories) within each treatment group."
)

shell_rows <- dplyr::tribble(
  ~section,     ~row_label,                               ~code,
  "CHEMISTRY",  "ALBUMIN",                                "ALB",
  "CHEMISTRY",  "ALKALINE PHOSPHATASE",                   "ALP",
  "CHEMISTRY",  "ALANINE AMINOTRANSFERASE",               "ALT",
  "CHEMISTRY",  "ASPARTATE AMINOTRANSFERASE",             "AST",
  "CHEMISTRY",  "BILIRUBIN",                              "BILI",
  "CHEMISTRY",  "UREA NITROGEN",                          "BUN",
  "CHEMISTRY",  "CALCIUM",                                "CA",
  "CHEMISTRY",  "CHOLESTEROL",                            "CHOL",
  "CHEMISTRY",  "CREATINE KINASE",                        "CK",
  "CHEMISTRY",  "CHLORIDE",                               "CL",
  "CHEMISTRY",  "CREATININE",                             "CREAT",
  "CHEMISTRY",  "GAMMA GLUTAMYL TRANSFERASE",             "GGT",
  "CHEMISTRY",  "GLUCOSE",                                "GLUC",
  "CHEMISTRY",  "POTASSIUM",                              "K",
  "CHEMISTRY",  "SODIUM",                                 "SODIUM",
  "CHEMISTRY",  "PHOSPHATE",                              "PHOS",
  "CHEMISTRY",  "PROTEIN",                                "PROT",
  "CHEMISTRY",  "URATE",                                  "URATE",
  "HEMATOLOGY", "BASOPHILS",                              "BASO",
  "HEMATOLOGY", "EOSINOPHILS",                            "EOS",
  "HEMATOLOGY", "HEMATOCRIT",                             "HCT",
  "HEMATOLOGY", "HEMOGLOBIN",                             "HGB",
  "HEMATOLOGY", "LYMPHOCYTES",                            "LYM",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR HEMOGLOBIN",       "MCH",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR HB CONCENTRATION", "MCHC",
  "HEMATOLOGY", "ERY. MEAN CORPUSCULAR VOLUME",           "MCV",
  "HEMATOLOGY", "MONOCYTES",                              "MONO",
  "HEMATOLOGY", "PLATELET",                               "PLAT",
  "HEMATOLOGY", "ERYTHROCYTES",                           "RBC",
  "HEMATOLOGY", "LEUKOCYTES",                             "WBC"
)

# Codes that the define.xml allows but the shell does not show
other_hem_codes <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

# Scheduled on-treatment laboratory visits (after Visit 3, up to Visit 12)
sched_visits <- c(4, 5, 7, 8, 9, 10, 11, 12)

# Visit numbers in the define.xml codelist
known_visits <- c(1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6,
                  6.1, 7, 7.1, 8, 8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2,
                  11, 11.1, 11.2, 12, 12.1, 13, 13.1, 101, 201, 501)

# -----------------------------------------------------------------------------
# 2. Helper functions
# -----------------------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

show_vals <- function(x) {
  paste(ifelse(is.na(x), "<missing>", as.character(x)), collapse = ", ")
}

# Read a transport file: upper-case names, plain vectors, blanks set to NA
read_clean <- function(file, needed) {
  if (!file.exists(file)) {
    stop("Input file not found in the working directory: ", file, call. = FALSE)
  }
  dat <- as.data.frame(haven::read_xpt(file))
  names(dat) <- toupper(names(dat))
  absent <- setdiff(needed, names(dat))
  if (length(absent) > 0) {
    stop(file, " does not have the variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  dat <- dat[, needed, drop = FALSE]
  dat[] <- lapply(dat, function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- trimws(as.character(x))
      x[x == ""] <- NA_character_
      x
    } else {
      as.numeric(x)
    }
  })
  dplyr::as_tibble(dat)
}

# Round half up; the small offset protects exact halves from binary error
round_half_up <- function(x, digits = 0) {
  floor(x * 10^digits + 0.5 + 1e-8) / 10^digits
}
fmt_pct  <- function(p) sprintf("%.0f", round_half_up(100 * p, 0))
fmt_pval <- function(p) sprintf("%.3f", round_half_up(pmin(p, 1), 3))

# Convert the list columns of an ARD to plain vectors
ard_chr <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_character_ else as.character(v[[1]])
  }, character(1), USE.NAMES = FALSE)
}
ard_num <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[[1]]))
  }, numeric(1), USE.NAMES = FALSE)
}

# ard_categorical() was renamed ard_tabulate() in later versions of cards
ard_count <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value), stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# 3. ADSL: safety population
# -----------------------------------------------------------------------------
adsl <- read_clean("adsl.xpt", c("USUBJID", "SAFFL", "TRT01A"))

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("adsl.xpt has more than one record for ",
       length(unique(adsl$USUBJID[duplicated(adsl$USUBJID)])),
       " subject(s). The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad_saf <- setdiff(unique(adsl$SAFFL), c("Y", "N"))
if (length(bad_saf) > 0) {
  warn("adsl.xpt: unexpected SAFFL value(s): ", show_vals(bad_saf),
       ". These subjects are not in the safety population.")
}

adsl_saf <- adsl %>% filter(SAFFL %in% "Y")

bad_arm <- setdiff(unique(adsl_saf$TRT01A), arm_levels)
if (length(bad_arm) > 0) {
  warn("adsl.xpt: unexpected TRT01A value(s) in the safety population: ",
       show_vals(bad_arm), ". ", sum(!adsl_saf$TRT01A %in% arm_levels),
       " subject(s) are excluded from the table.")
}

adsl_saf <- adsl_saf %>%
  filter(TRT01A %in% arm_levels) %>%
  transmute(USUBJID, ARM_A = factor(TRT01A, levels = arm_levels))

if (nrow(adsl_saf) == 0) {
  stop("No safety subjects were found in adsl.xpt.", call. = FALSE)
}

# Column header N
ard_n <- ard_count(adsl_saf, variables = ARM_A)
pop_n <- data.frame(
  arm  = ard_chr(ard_n$variable_level),
  stat = ard_n$stat_name,
  val  = ard_num(ard_n$stat),
  stringsAsFactors = FALSE
) %>%
  filter(stat == "n")

# -----------------------------------------------------------------------------
# 4. Laboratory data: "change from previous visit" parameters
# -----------------------------------------------------------------------------
lab_vars <- c("USUBJID", "SAFFL", "TRTA", "PARAMCD", "AVISITN", "VISITNUM",
              "AVAL", "ANRIND", "ANL01FL")

read_lab <- function(file, section_name, extra_codes = character(0)) {
  dat <- read_clean(file, lab_vars) %>%
    mutate(USUBJID  = as.character(USUBJID),
           SAFFL    = as.character(SAFFL),
           TRTA     = as.character(TRTA),
           PARAMCD  = as.character(PARAMCD),
           ANRIND   = as.character(ANRIND),
           ANL01FL  = as.character(ANL01FL),
           VISITNUM = round(as.numeric(VISITNUM), 1),
           section  = section_name)

  codes   <- c(shell_rows$code[shell_rows$section == section_name], extra_codes)
  bad_cod <- setdiff(unique(dat$PARAMCD), c(codes, paste0("_", codes)))
  if (length(bad_cod) > 0) {
    warn(file, ": unexpected PARAMCD value(s): ", show_vals(bad_cod),
         ". These records are not used.")
  }
  bad_vis <- setdiff(unique(dat$VISITNUM), known_visits)
  if (length(bad_vis) > 0) {
    warn(file, ": VISITNUM value(s) not in the codelist: ", show_vals(bad_vis),
         ". These records are not used.")
  }
  bad_flag <- setdiff(unique(dat$ANL01FL), c("Y", NA))
  if (length(bad_flag) > 0) {
    warn(file, ": unexpected ANL01FL value(s): ", show_vals(bad_flag), ".")
  }
  dat
}

lab_all <- bind_rows(
  read_lab("adlbc.xpt", "CHEMISTRY"),
  read_lab("adlbh.xpt", "HEMATOLOGY", other_hem_codes)
)

# Consistency of the laboratory data with ADSL
not_in_adsl <- setdiff(unique(lab_all$USUBJID), adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn(length(not_in_adsl), " subject(s) in the laboratory data are not in ",
       "adsl.xpt. Their records are not used.")
}
chk_adsl <- lab_all %>%
  distinct(USUBJID, SAFFL, TRTA) %>%
  inner_join(adsl %>% select(USUBJID, SAFFL_SL = SAFFL, TRT01A),
             by = "USUBJID")
n_trt <- n_distinct(chk_adsl$USUBJID[!(chk_adsl$TRTA == chk_adsl$TRT01A) %in% TRUE])
n_saf <- n_distinct(chk_adsl$USUBJID[!(chk_adsl$SAFFL == chk_adsl$SAFFL_SL) %in% TRUE])
if (n_trt > 0) {
  warn(n_trt, " subject(s) have a laboratory TRTA that is missing or differs ",
       "from ADSL.TRT01A. ADSL.TRT01A is used.")
}
if (n_saf > 0) {
  warn(n_saf, " subject(s) have a laboratory SAFFL that is missing or differs ",
       "from ADSL.SAFFL. ADSL.SAFFL is used.")
}

# Keep safety subjects and the change parameters shown in the table
lab_chg <- lab_all %>%
  filter(startsWith(coalesce(PARAMCD, ""), "_")) %>%
  mutate(code = substring(PARAMCD, 2)) %>%
  inner_join(shell_rows %>% select(section, code), by = c("section", "code")) %>%
  inner_join(adsl_saf, by = "USUBJID")

if (nrow(lab_chg) == 0) {
  stop("No 'change from previous visit' records (PARAMCD starting with '_') ",
       "were found for safety subjects.", call. = FALSE)
}

# Whole-number visits in the treatment period that are not planned lab visits
n_odd <- sum(lab_chg$VISITNUM %in% setdiff(4:12, sched_visits) &
               !is.na(lab_chg$AVAL))
if (n_odd > 0) {
  warn(n_odd, " laboratory record(s) are at a visit from 4 to 12 that is not a ",
       "planned laboratory visit in SAP section 11.5. They are not used.")
}

lab_sched <- lab_chg %>% filter(VISITNUM %in% sched_visits)

# --- Category of each record -------------------------------------------------
n_incons <- sum(is.na(lab_sched$AVAL) & !is.na(lab_sched$ANRIND))
if (n_incons > 0) {
  warn(n_incons, " scheduled record(s) have ANRIND but a missing AVAL. They ",
       "are treated as missing assessments.")
}

lab_sched <- lab_sched %>%
  filter(!is.na(AVAL)) %>%
  mutate(
    cat_data = case_when(
      toupper(ANRIND) %in% c("L", "LOW")    ~ "Low",
      toupper(ANRIND) %in% c("N", "NORMAL") ~ "Normal",
      toupper(ANRIND) %in% c("H", "HIGH")   ~ "High",
      TRUE                                  ~ NA_character_
    ),
    cat_rule = case_when(
      AVAL < -1 ~ "Low",
      AVAL > 1  ~ "High",
      TRUE      ~ "Normal"
    )
  )

bad_ind <- setdiff(unique(lab_sched$ANRIND), c("L", "N", "H", NA))
if (length(bad_ind) > 0) {
  warn("ANRIND value(s) not in the codelist (L, N, H): ", show_vals(bad_ind),
       ". LOW, NORMAL, and HIGH are read as L, N, and H. Any other value is ",
       "replaced by the category derived from AVAL.")
}
n_noind <- sum(is.na(lab_sched$ANRIND))
if (n_noind > 0) {
  warn(n_noind, " scheduled record(s) have AVAL but a missing ANRIND. The ",
       "category is derived from AVAL (< -1 Low, > 1 High, otherwise Normal).")
}
n_diff <- sum(!is.na(lab_sched$cat_data) &
                lab_sched$cat_data != lab_sched$cat_rule &
                abs(abs(lab_sched$AVAL) - 1) > 1e-8)
if (n_diff > 0) {
  warn(n_diff, " scheduled record(s) have an ANRIND that does not agree with ",
       "the rule for AVAL in the specification. ANRIND is used.")
}

lab_sched <- lab_sched %>% mutate(category = coalesce(cat_data, cat_rule))

# --- Repeated records at one visit (derived visits 98 and 99 are expected) ---
dup_rec <- lab_sched %>%
  filter(!AVISITN %in% c(98, 99)) %>%
  count(USUBJID, section, code, VISITNUM, name = "n_rec") %>%
  filter(n_rec > 1)
if (nrow(dup_rec) > 0) {
  warn(nrow(dup_rec), " subject/parameter/visit combination(s) have more than ",
       "one record. All of them are considered when the subject is categorized.")
}

# --- One observation per subject and parameter -------------------------------
# An abnormal record comes before a normal one, then the largest absolute
# change, then the earliest visit.
subj_cat <- lab_sched %>%
  arrange(section, code, USUBJID, category == "Normal", desc(abs(AVAL)),
          VISITNUM) %>%
  distinct(section, code, USUBJID, .keep_all = TRUE) %>%
  mutate(
    CODE     = factor(code, levels = shell_rows$code),
    CATEGORY = factor(category, levels = cat_levels)
  ) %>%
  select(USUBJID, ARM_A, CODE, CATEGORY)

# --- Cross-check with the analysis flag in the data --------------------------
flagged <- lab_chg %>%
  filter(ANL01FL %in% "Y") %>%
  mutate(
    flag_cat = case_when(
      toupper(ANRIND) %in% c("L", "LOW")    ~ "Low",
      toupper(ANRIND) %in% c("N", "NORMAL") ~ "Normal",
      toupper(ANRIND) %in% c("H", "HIGH")   ~ "High",
      TRUE                                  ~ NA_character_
    )
  )

n_flag_unsched <- sum(!flagged$VISITNUM %in% sched_visits)
if (n_flag_unsched > 0) {
  warn(n_flag_unsched, " record(s) with ANL01FL = 'Y' are not at a scheduled ",
       "visit from 4 to 12. The table uses scheduled visits only.")
}

flag_cmp <- full_join(
  subj_cat %>%
    transmute(USUBJID, code = as.character(CODE),
              tab_cat = as.character(CATEGORY)),
  flagged %>%
    distinct(USUBJID, code, flag_cat),
  by = c("USUBJID", "code"),
  relationship = "many-to-many"
)
n_flag_diff <- sum(!(flag_cmp$tab_cat == flag_cmp$flag_cat) %in% TRUE)
if (n_flag_diff > 0) {
  warn(n_flag_diff, " subject/parameter result(s) differ between the category ",
       "from all scheduled visits and the record with ANL01FL = 'Y' (or exist ",
       "in only one of them). The category from all scheduled visits is used.")
}

# --- Parameters or arms without data -----------------------------------------
no_data <- setdiff(shell_rows$code, as.character(unique(subj_cat$CODE)))
if (length(no_data) > 0) {
  warn("No usable on-treatment records for table row code(s): ",
       show_vals(no_data), ". Their counts are 0 and the p-value is blank.")
}

# -----------------------------------------------------------------------------
# 5. Counts and percentages (cards)
# -----------------------------------------------------------------------------
ard_cat <- ard_count(subj_cat, by = c(CODE, ARM_A), variables = CATEGORY)

g1 <- ard_chr(ard_cat$group1_level)
g2 <- ard_chr(ard_cat$group2_level)

res_cat <- data.frame(
  code     = ifelse(ard_cat$group1 == "CODE", g1, g2),
  arm      = ifelse(ard_cat$group1 == "CODE", g2, g1),
  category = ard_chr(ard_cat$variable_level),
  stat     = ard_cat$stat_name,
  val      = ard_num(ard_cat$stat),
  stringsAsFactors = FALSE
)

get_cat <- function(code, arm, category, stat) {
  v <- res_cat$val[res_cat$code == code & res_cat$arm == arm &
                     res_cat$category == category & res_cat$stat == stat]
  if (length(v) == 0) NA_real_ else v[1]
}

# -----------------------------------------------------------------------------
# 6. Fisher's exact test (cardx)
# -----------------------------------------------------------------------------
get_pvalue <- function(code_i) {
  # Character variables, so that only observed categories enter the test
  dat <- subj_cat %>%
    filter(CODE == code_i) %>%
    transmute(ARM_A = as.character(ARM_A), CATEGORY = as.character(CATEGORY))

  # All subjects in one category: the p-value is blank
  if (n_distinct(dat$CATEGORY) < 2) return(NA_real_)
  if (n_distinct(dat$ARM_A) < 2) {
    warn(code_i, ": fewer than two treatment groups have data. ",
         "The p-value is blank.")
    return(NA_real_)
  }

  p <- tryCatch({
    ard <- cardx::ard_stats_fisher_test(
      dat, by = ARM_A, variables = CATEGORY, workspace = 2e7
    )
    ard_num(ard$stat[ard$stat_name == "p.value"])
  }, error = function(e) NA_real_)

  if (length(p) != 1 || is.na(p)) {
    warn(code_i, ": cardx did not return a Fisher p-value. ",
         "stats::fisher.test() is used.")
    p <- tryCatch(
      stats::fisher.test(table(dat$ARM_A, dat$CATEGORY),
                         workspace = 2e7)$p.value,
      error = function(e) {
        warn(code_i, ": Fisher's exact test failed: ", conditionMessage(e),
             ". The p-value is blank.")
        NA_real_
      }
    )
  }
  p
}

# -----------------------------------------------------------------------------
# 7. Build the output in shell order
# -----------------------------------------------------------------------------
out <- list(
  out_row("population", "Title", "", "", "text", txt_population),
  out_row("title", "Title", "", "", "text", txt_title)
)

for (a in arm_levels) {
  n_arm <- pop_n$val[pop_n$arm == a]
  if (length(n_arm) == 0 || is.na(n_arm[1])) n_arm <- 0
  if (n_arm[1] == 0) warn("No safety subjects in treatment group: ", a, ".")
  out[[length(out) + 1]] <- out_row("pop_n", "Population", "N", a, "denom",
                                    sprintf("%.0f", n_arm[1]))
}

for (i in seq_len(nrow(shell_rows))) {
  sec  <- shell_rows$section[i]
  lab  <- shell_rows$row_label[i]
  code <- shell_rows$code[i]

  for (ct in cat_levels) {
    for (a in arm_levels) {
      n_i <- get_cat(code, a, ct, "n")
      p_i <- get_cat(code, a, ct, "p")
      if (is.na(n_i)) n_i <- 0
      rid <- paste(lab, ct, sep = " | ")

      out[[length(out) + 1]] <- out_row(rid, sec, ct, a, "n",
                                        sprintf("%.0f", n_i))
      # A count of 0 is shown without a percentage
      if (n_i > 0) {
        out[[length(out) + 1]] <- out_row(rid, sec, ct, a, "pct", fmt_pct(p_i))
      }
    }
  }

  pv <- get_pvalue(code)
  if (!is.na(pv)) {
    out[[length(out) + 1]] <- out_row(lab, sec, lab, "Overall", "pvalue",
                                      fmt_pval(pv))
  }
}

out[[length(out) + 1]] <- out_row("footnote_1", "Footnote", "", "", "text",
                                  txt_footnote)

final <- bind_rows(out)

# -----------------------------------------------------------------------------
# 8. Write the file
# -----------------------------------------------------------------------------
write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I had no access to the data.

1. **Parameters:** The table uses the "change from previous visit" parameters (`PARAMCD` starting with `_`). `ANRIND` gives the category: L = Low, N = Normal, H = High.
2. **Treatment period:** "During treatment" means scheduled visits 4, 5, 7, 8, 9, 10, 11, and 12 (Weeks 2 to 24). Unscheduled visits, Week 26, and follow-up visits are left out.
3. **One category per subject:** A subject with any abnormal scheduled value is counted as abnormal. If a subject has both low and high values, the largest absolute change decides, and the earliest visit breaks a tie.
4. **`ANL01FL`:** This flag is used only as a cross-check, because the shell asks for scheduled assessments. The script warns if the flag gives a different result.
5. **Previous visit:** The change values in `AVAL` are used as supplied. The script does not check that "previous" always meant the previous scheduled visit.
6. **Missing or inconsistent `ANRIND`:**
   - If `ANRIND` is missing or not recognized, the category comes from `AVAL` (below -1 is Low, above 1 is High), with a warning.
   - If `ANRIND` and `AVAL` disagree, `ANRIND` is used, with a warning.
7. **Fisher's exact test:** The test compares the three treatment groups across the Low, Normal, and High categories as displayed. The SAP wording could also mean normal versus abnormal (low and high combined), which would give different p-values.
8. **Population and treatment:** The safety population and actual treatment come from ADSL (`SAFFL`, `TRT01A`). The header N counts all safety subjects, while percentages use only subjects with a non-missing on-treatment assessment for that test.
9. **Blank p-values:** When all subjects are in one category, no `pvalue` row is written.
10. **Title row:** The `title` row holds only the descriptive title. "Table 14-6.03" and the protocol line are left out because the output list has no row for them.
11. **Fisher's test note:** The "[1]" explanation is not written as a footnote, because the specification lists only `footnote_1`.
12. **Packages:** `cardx` may need the `broom` package installed to run the test. If `cardx` returns no p-value, the script warns and uses `stats::fisher.test()` from base R.
