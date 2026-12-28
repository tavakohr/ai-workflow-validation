```r
# =============================================================================
# Study   : CDISCPILOT01
# Output  : Table 14-6.02 - Frequency of Normal and Abnormal (Beyond Normal
#           Range) Laboratory Values During Treatment
# Inputs  : adsl.xpt, adlbc.xpt, adlbh.xpt (working directory)
# Result  : draft_output.csv (working directory)
# =============================================================================

library(haven)
library(dplyr)
library(cards)
library(cardx)

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and the specification --------------------------

table_id   <- "t14-6-02"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
cat_levels <- c("Low", "Normal", "High")

# Planned laboratory visits after Visit 3, up to and including Visit 12
lab_visits <- c(4, 5, 7, 8, 9, 10, 11, 12)

# Visit numbers listed in define.xml
known_visits <- c(
  1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6, 6.1, 7, 7.1, 8,
  8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2, 11, 11.1, 11.2, 12, 12.1, 13,
  13.1, 101, 201, 501
)

# Planned visits in the treatment period that are not laboratory visits
nonlab_visits <- c(3.5, 6, 8.1, 9.1, 10.1, 11.1)

# Hematology codes in define.xml that the shell does not display
not_displayed <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

row_map <- data.frame(
  SECTION = c(rep("CHEMISTRY", 18), rep("HEMATOLOGY", 12)),
  ROWLBL = c(
    "ALBUMIN", "ALKALINE PHOSPHATASE", "ALANINE AMINOTRANSFERASE",
    "ASPARTATE AMINOTRANSFERASE", "BILIRUBIN", "UREA NITROGEN", "CALCIUM",
    "CHOLESTEROL", "CREATINE KINASE", "CHLORIDE", "CREATININE",
    "GAMMA GLUTAMYL TRANSFERASE", "GLUCOSE", "POTASSIUM", "SODIUM",
    "PHOSPHATE", "PROTEIN", "URATE",
    "BASOPHILS", "EOSINOPHILS", "HEMATOCRIT", "HEMOGLOBIN", "LYMPHOCYTES",
    "ERY. MEAN CORPUSCULAR HEMOGLOBIN",
    "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
    "ERY. MEAN CORPUSCULAR VOLUME", "MONOCYTES", "PLATELET", "ERYTHROCYTES",
    "LEUKOCYTES"
  ),
  PARAMCD = c(
    "ALB", "ALP", "ALT", "AST", "BILI", "BUN", "CA", "CHOL", "CK", "CL",
    "CREAT", "GGT", "GLUC", "K", "SODIUM", "PHOS", "PROT", "URATE",
    "BASO", "EOS", "HCT", "HGB", "LYM", "MCH", "MCHC", "MCV", "MONO", "PLAT",
    "RBC", "WBC"
  )
)

txt_population <- "Population: Safety"
txt_title <- paste(
  "Frequency of Normal and Abnormal (Beyond Normal Range)",
  "Laboratory Values During Treatment"
)
txt_footnote <- paste(
  "Percentages are based on the number of subjects with non-missing",
  "assessments (i.e., the total of the subjects in the low, normal, and high",
  "categories) within each treatment group."
)

# ---- Helper functions --------------------------------------------------------

# Round half up; the small constant protects against floating-point error
fmt_half_up <- function(x, digits = 0) {
  r <- floor(x * 10^digits + 0.5 + 1e-9) / 10^digits
  sprintf(paste0("%.", digits, "f"), r)
}

read_input <- function(file, required) {
  if (!file.exists(file)) {
    stop("Input file not found in the working directory: ", file)
  }
  d <- haven::read_xpt(file)
  d <- haven::zap_label(haven::zap_formats(d))
  names(d) <- toupper(names(d))
  missing_vars <- setdiff(required, names(d))
  if (length(missing_vars) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(missing_vars, collapse = ", "))
  }
  d <- as.data.frame(d)
  is_chr <- vapply(d, is.character, logical(1))
  d[is_chr] <- lapply(d[is_chr], trimws)
  d
}

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value)
  )
}

# cards 0.7.0 renamed ard_categorical() to ard_tabulate(); support both
tabulate_ard <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

list_chr <- function(x) vapply(x, function(v) as.character(v)[1], character(1))
list_num <- function(x) vapply(x, function(v) as.numeric(v)[1], numeric(1))

# ---- ADSL: Safety population -------------------------------------------------

adsl <- read_input("adsl.xpt", c("USUBJID", "SAFFL", "TRT01A"))

if (anyDuplicated(adsl$USUBJID) > 0) {
  warning("ADSL has more than one record for ",
          length(unique(adsl$USUBJID[duplicated(adsl$USUBJID)])),
          " subject(s). The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

if (any(!adsl$SAFFL %in% c("Y", "N"))) {
  warning("ADSL.SAFFL has values other than Y or N for ",
          sum(!adsl$SAFFL %in% c("Y", "N")),
          " subject(s). These subjects are excluded.")
}

adsl_saf <- adsl %>% filter(SAFFL == "Y")

bad_trt <- !adsl_saf$TRT01A %in% arm_levels
if (any(bad_trt)) {
  warning("ADSL.TRT01A has unexpected value(s) in the Safety population: ",
          paste(unique(sQuote(adsl_saf$TRT01A[bad_trt])), collapse = ", "),
          ". ", sum(bad_trt), " subject(s) are excluded.")
}

adsl_saf <- adsl_saf %>%
  filter(TRT01A %in% arm_levels) %>%
  transmute(USUBJID, TRT = factor(TRT01A, levels = arm_levels))

if (nrow(adsl_saf) == 0) stop("No Safety population subjects found in ADSL.")

ard_pop <- tabulate_ard(data = adsl_saf, variables = "TRT")
ard_pop <- ard_pop[ard_pop$stat_name == "n", ]
pop_n <- setNames(list_num(ard_pop$stat), list_chr(ard_pop$variable_level))

if (any(pop_n[arm_levels] == 0)) {
  warning("No Safety population subjects in arm(s): ",
          paste(arm_levels[pop_n[arm_levels] == 0], collapse = ", "))
}

# ---- Laboratory data ---------------------------------------------------------

lab_vars <- c("USUBJID", "TRTA", "PARAMCD", "AVISITN", "VISITNUM", "AVAL",
              "A1LO", "A1HI", "ALBTRVAL", "LBNRIND", "LBSEQ")

read_lab <- function(file, section) {
  d <- read_input(file, lab_vars)[, lab_vars]
  shown <- row_map$PARAMCD[row_map$SECTION == section]

  base_codes <- unique(d$PARAMCD[!startsWith(d$PARAMCD, "_")])
  unexpected <- setdiff(
    base_codes,
    c(shown, if (section == "HEMATOLOGY") not_displayed)
  )
  if (length(unexpected) > 0) {
    warning(file, " has PARAMCD value(s) that are not in the documents: ",
            paste(sQuote(unexpected), collapse = ", "),
            ". These records are not used.")
  }

  absent <- setdiff(shown, base_codes)
  if (length(absent) > 0) {
    warning(file, " has no records for shell lab test code(s): ",
            paste(absent, collapse = ", "))
  }

  d %>%
    filter(PARAMCD %in% shown) %>%
    mutate(SECTION = section)
}

lab_all <- bind_rows(
  read_lab("adlbc.xpt", "CHEMISTRY"),
  read_lab("adlbh.xpt", "HEMATOLOGY")
) %>%
  mutate(VISITNUM = round(VISITNUM, 1))

not_in_adsl <- setdiff(unique(lab_all$USUBJID), adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warning(length(not_in_adsl), " subject(s) in the laboratory data are not in ",
          "ADSL. Their records are excluded.")
}

# Population and treatment come from ADSL
lab <- lab_all %>% inner_join(adsl_saf, by = "USUBJID")

trt_diff <- lab$TRTA != as.character(lab$TRT)
if (any(trt_diff, na.rm = TRUE)) {
  warning("TRTA in the laboratory data differs from ADSL.TRT01A for ",
          length(unique(lab$USUBJID[which(trt_diff)])),
          " subject(s). ADSL.TRT01A is used.")
}

if (anyNA(lab$VISITNUM)) {
  warning(sum(is.na(lab$VISITNUM)),
          " laboratory record(s) have a missing VISITNUM and are excluded.")
}

odd_visits <- setdiff(unique(lab$VISITNUM[!is.na(lab$VISITNUM)]), known_visits)
if (length(odd_visits) > 0) {
  warning("VISITNUM value(s) that are not in define.xml: ",
          paste(sort(odd_visits), collapse = ", "),
          ". These records are excluded.")
}

n_nonlab <- sum(lab$VISITNUM %in% nonlab_visits)
if (n_nonlab > 0) {
  warning(n_nonlab, " laboratory record(s) are at visits with no planned ",
          "laboratory assessment (VISITNUM ",
          paste(sort(unique(lab$VISITNUM[lab$VISITNUM %in% nonlab_visits])),
                collapse = ", "),
          "). These records are excluded.")
}

# Scheduled on-treatment records only
trt_lab <- lab %>% filter(VISITNUM %in% lab_visits)

if (nrow(trt_lab) == 0) {
  stop("No scheduled on-treatment laboratory records were found.")
}

# Duplicates, ignoring the derived analysis visits 98 and 99
dup_check <- trt_lab %>%
  filter(!AVISITN %in% c(98, 99)) %>%
  count(USUBJID, PARAMCD, VISITNUM, name = "NREC") %>%
  filter(NREC > 1)
if (nrow(dup_check) > 0) {
  warning(nrow(dup_check), " subject/parameter/visit combination(s) have more ",
          "than one scheduled record. All of these records are considered.")
}

# ---- Categorize each record against the normal range -------------------------

tol <- 1e-8

trt_lab <- trt_lab %>%
  mutate(
    CAT_IND = case_when(
      LBNRIND == "LOW"    ~ "Low",
      LBNRIND == "NORMAL" ~ "Normal",
      LBNRIND == "HIGH"   ~ "High",
      TRUE                ~ NA_character_
    ),
    CAT_RNG = case_when(
      AVAL < A1LO - tol ~ "Low",
      AVAL > A1HI + tol ~ "High",
      !is.na(AVAL) & !is.na(A1LO) & !is.na(A1HI) ~ "Normal",
      TRUE ~ NA_character_
    ),
    CAT = coalesce(CAT_IND, CAT_RNG),
    EXTREME = coalesce(
      ALBTRVAL,
      pmax(AVAL - 1.5 * A1HI, 0.5 * A1LO - AVAL)
    )
  )

bad_ind <- !is.na(trt_lab$LBNRIND) &
  !trt_lab$LBNRIND %in% c("", "LOW", "NORMAL", "HIGH")
if (any(bad_ind)) {
  warning("LBNRIND has unexpected value(s): ",
          paste(unique(sQuote(trt_lab$LBNRIND[bad_ind])), collapse = ", "),
          " in ", sum(bad_ind), " record(s). The category is derived from ",
          "AVAL, A1LO and A1HI where possible.")
}

n_fallback <- sum(is.na(trt_lab$CAT_IND) & !is.na(trt_lab$CAT_RNG) & !bad_ind)
if (n_fallback > 0) {
  warning(n_fallback, " record(s) have a result but a missing LBNRIND. The ",
          "category is derived from AVAL, A1LO and A1HI.")
}

n_disagree <- sum(trt_lab$CAT_IND != trt_lab$CAT_RNG, na.rm = TRUE)
if (n_disagree > 0) {
  warning(n_disagree, " record(s) have an LBNRIND that disagrees with AVAL ",
          "compared with A1LO and A1HI. LBNRIND is used.")
}

n_no_aval <- sum(is.na(trt_lab$AVAL) & !is.na(trt_lab$CAT_IND))
if (n_no_aval > 0) {
  warning(n_no_aval, " record(s) have a missing AVAL but a valid LBNRIND. ",
          "LBNRIND is used.")
}

n_uncat <- sum(!is.na(trt_lab$AVAL) & is.na(trt_lab$CAT))
if (n_uncat > 0) {
  warning(n_uncat, " record(s) have a result that cannot be categorized ",
          "(no usable LBNRIND or normal range). These records are excluded.")
}

trt_lab <- trt_lab %>% filter(!is.na(CAT))

# ---- One observation per subject and parameter -------------------------------

both <- trt_lab %>%
  group_by(SECTION, PARAMCD, USUBJID) %>%
  summarise(BOTH = any(CAT == "Low") && any(CAT == "High"),
            .groups = "drop") %>%
  filter(BOTH)
if (nrow(both) > 0) {
  per_param <- table(both$PARAMCD)
  warning(nrow(both), " subject/parameter combination(s) have both low and ",
          "high scheduled values (",
          paste0(names(per_param), ": ", as.integer(per_param),
                 collapse = ", "),
          "). Each is counted once, using the most extreme abnormal value ",
          "(largest ALBTRVAL).")
}

# Abnormal before normal, then most extreme, then earliest
subj_cat <- trt_lab %>%
  arrange(SECTION, PARAMCD, USUBJID, CAT == "Normal", desc(EXTREME),
          VISITNUM, LBSEQ) %>%
  distinct(SECTION, PARAMCD, USUBJID, .keep_all = TRUE) %>%
  mutate(CAT = factor(CAT, levels = cat_levels)) %>%
  select(SECTION, PARAMCD, USUBJID, TRT, CAT)

# ---- Statistics for one table row --------------------------------------------

build_param <- function(section, rowlbl, paramcd) {
  d <- subj_cat[subj_cat$SECTION == section & subj_cat$PARAMCD == paramcd,
                c("TRT", "CAT")]
  if (nrow(d) == 0) {
    warning("No scheduled on-treatment assessments for ", rowlbl, " (", paramcd,
            "). No rows are written for this parameter.")
    return(NULL)
  }

  # Counts and denominators
  ard <- tabulate_ard(data = d, by = "TRT", variables = "CAT")
  ard <- ard[ard$stat_name %in% c("n", "N"), ]
  res <- data.frame(
    arm  = list_chr(ard$group1_level),
    cat  = list_chr(ard$variable_level),
    stat = ard$stat_name,
    val  = list_num(ard$stat)
  )
  get_val <- function(a, k, s) {
    v <- res$val[res$arm == a & res$cat == k & res$stat == s]
    if (length(v) == 0 || is.na(v[1])) 0 else v[1]
  }

  rows <- list()
  for (k in cat_levels) {
    for (a in arm_levels) {
      n_val <- get_val(a, k, "n")
      d_val <- get_val(a, k, "N")
      rid   <- paste(rowlbl, k, sep = " | ")
      rows[[length(rows) + 1]] <-
        make_rows(rid, section, k, a, "n", fmt_half_up(n_val))
      # A count of 0 has no percentage
      if (n_val > 0) {
        rows[[length(rows) + 1]] <-
          make_rows(rid, section, k, a, "pct",
                    fmt_half_up(100 * n_val / d_val))
      }
    }
  }

  # Fisher's exact test; blank when all subjects are in the same category
  if (length(unique(d$CAT)) > 1) {
    if (length(unique(d$TRT)) < 2) {
      warning("Fisher's exact test is not possible for ", rowlbl,
              ": only one treatment group has data.")
    } else {
      fish <- cardx::ard_stats_fisher_test(
        data = d, by = "TRT", variables = "CAT", workspace = 2e7
      )
      p <- unlist(fish$stat[fish$stat_name == "p.value"])
      if (length(p) != 1 || is.na(p)) {
        warning("Fisher's exact test gave no p-value for ", rowlbl, ": ",
                paste(unique(unlist(fish$error)), collapse = "; "))
      } else {
        rows[[length(rows) + 1]] <-
          make_rows(rowlbl, section, rowlbl, "Overall", "pvalue",
                    fmt_half_up(min(as.numeric(p), 1), 3))
      }
    }
  }

  bind_rows(rows)
}

# ---- Assemble and write the output -------------------------------------------

body_rows <- bind_rows(lapply(seq_len(nrow(row_map)), function(i) {
  build_param(row_map$SECTION[i], row_map$ROWLBL[i], row_map$PARAMCD[i])
}))

out <- bind_rows(
  make_rows("population", "Title", "", "", "text", txt_population),
  make_rows("title", "Title", "", "", "text", txt_title),
  make_rows("pop_n", "Population", "N", arm_levels, "denom",
            fmt_half_up(unname(pop_n[arm_levels]))),
  body_rows,
  make_rows("footnote_1", "Footnote", "", "", "text", txt_footnote)
)

out[] <- lapply(out, as.character)

write.csv(out, "draft_output.csv", row.names = FALSE, na = "",
          quote = TRUE, fileEncoding = "UTF-8")
```

## Assumptions

- **Abnormality variable:** I used `LBNRIND`, not `ANRIND`. The table is about values beyond the normal range, and `ANRIND` uses the wider limits of 0.5 × LLN and 1.5 × ULN.
- **Missing or unexpected `LBNRIND`:** The category is derived from `AVAL`, `A1LO`, and `A1HI`, with a warning. Low means below LLN and high means above ULN, as in SAP 11.5 and the table title. SAP 8.3 instead counts values equal to a limit as abnormal.
- **"During treatment" and "scheduled":** I used the planned lab visits after Visit 3 up to Week 24 (`VISITNUM` 4, 5, 7, 8, 9, 10, 11, and 12). Baseline, unscheduled, Week 26, follow-up, and retrieval records are excluded.
- **Subjects with both low and high values:** The documents give no rule for this case. Each subject is counted once, using the abnormal value with the largest `ALBTRVAL`. Ties go to the earliest visit, and a warning gives the counts.
- **Fisher's exact test:** The test uses the full table of three treatments by Low, Normal, and High. SAP 11.5 could also be read as normal versus abnormal, which would give different p-values.
- **Treatment and population:** Both come from ADSL (`TRT01A` and `SAFFL = "Y"`). The header N counts all safety subjects, including those with no on-treatment lab data.
- **Percentage denominator:** This is the number of subjects in the arm with at least one categorized, scheduled on-treatment result for that lab test.
- **Rows not written:** There is no `pct` row when the count is 0, and no `pvalue` row when all subjects are in one category. A lab test with no usable data gets a warning and no rows.
- **Title row:** `title` holds only the descriptive title, without "Table 14-6.02". The "Protocol" line is not written because the specification has no row for it.
- **Order within a category:** Rows run Placebo, Low Dose, High Dose, with `n` before `pct` in each arm.

I have not run this script, because the data are not available to me.
