```r
# =============================================================================
# Study:   CDISCPILOT01
# Table:   14-6.03  Frequency of Normal and Abnormal (Clinically Significant
#          Change from Previous Visit) Laboratory Values During Treatment
# Input:   adsl.xpt, adlbc.xpt, adlbh.xpt  (working directory)
# Output:  draft_output.csv                (working directory)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

options(warn = 1, stringsAsFactors = FALSE)

# -----------------------------------------------------------------------------
# 1. Constants from the shell and specification
# -----------------------------------------------------------------------------
table_id <- "t14-6-03"

arms    <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_num <- c(0, 54, 81)

cat_codes  <- c("L", "N", "H")
cat_labels <- c("Low", "Normal", "High")

# Scheduled on-treatment laboratory visits: Weeks 2, 4, 6, 8, 12, 16, 20, 24
sched_visits <- c(4, 5, 7, 8, 9, 10, 11, 12)

doc_visits <- c(1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6, 6.1,
                7, 7.1, 8, 8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2, 11,
                11.1, 11.2, 12, 12.1, 13, 13.1, 101, 201, 501)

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

row_spec <- rbind(
  data.frame(
    section = "CHEMISTRY",
    row = c("ALBUMIN", "ALKALINE PHOSPHATASE", "ALANINE AMINOTRANSFERASE",
            "ASPARTATE AMINOTRANSFERASE", "BILIRUBIN", "UREA NITROGEN",
            "CALCIUM", "CHOLESTEROL", "CREATINE KINASE", "CHLORIDE",
            "CREATININE", "GAMMA GLUTAMYL TRANSFERASE", "GLUCOSE",
            "POTASSIUM", "SODIUM", "PHOSPHATE", "PROTEIN", "URATE"),
    code = c("ALB", "ALP", "ALT", "AST", "BILI", "BUN", "CA", "CHOL", "CK",
             "CL", "CREAT", "GGT", "GLUC", "K", "SODIUM", "PHOS", "PROT",
             "URATE")
  ),
  data.frame(
    section = "HEMATOLOGY",
    row = c("BASOPHILS", "EOSINOPHILS", "HEMATOCRIT", "HEMOGLOBIN",
            "LYMPHOCYTES", "ERY. MEAN CORPUSCULAR HEMOGLOBIN",
            "ERY. MEAN CORPUSCULAR HB CONCENTRATION",
            "ERY. MEAN CORPUSCULAR VOLUME", "MONOCYTES", "PLATELET",
            "ERYTHROCYTES", "LEUKOCYTES"),
    code = c("BASO", "EOS", "HCT", "HGB", "LYM", "MCH", "MCHC", "MCV", "MONO",
             "PLAT", "RBC", "WBC")
  )
)
row_spec$PARAMCD <- paste0("_", row_spec$code)

# Documented hematology tests that are not displayed in this table
hem_not_shown <- c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR")

# -----------------------------------------------------------------------------
# 2. Helper functions
# -----------------------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

show_vals <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  x[is.na(x) | x == ""] <- "<missing>"
  out <- paste(head(x, max_n), collapse = ", ")
  if (length(x) > max_n) out <- paste0(out, ", ... (", length(x), " in total)")
  out
}

read_adam <- function(file, chr_vars, num_vars) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- as.data.frame(haven::read_xpt(file))
  names(d) <- toupper(names(d))
  miss <- setdiff(c(chr_vars, num_vars), names(d))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  d <- d[c(chr_vars, num_vars)]
  for (v in chr_vars) {
    x <- trimws(as.character(d[[v]]))
    x[is.na(x)] <- ""
    d[[v]] <- x
  }
  for (v in num_vars) d[[v]] <- as.numeric(d[[v]])
  d
}

# Round half up. The small constant protects exact halves from binary error.
round_half_up <- function(x, digits = 0) {
  m <- 10^digits
  floor(x * m + 0.5 + 1e-9) / m
}
fmt_pct  <- function(n, d) sprintf("%.0f", round_half_up(100 * n / d, 0))
fmt_pval <- function(p) sprintf("%.3f", round_half_up(p, 3))

# Fisher's exact test, arm by category. Returns NA when it is not defined.
fisher_p <- function(tab, row_name) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (ncol(tab) < 2) return(NA_real_)          # all in one category: blank
  if (nrow(tab) < 2) {
    warn(row_name, ": fewer than two arms have data; p-value left blank.")
    return(NA_real_)
  }
  msg <- ""
  for (ws in c(2e5, 2e6, 2e7, 1e8)) {
    res <- tryCatch(fisher.test(tab, workspace = ws)$p.value,
                    error = function(e) e)
    if (!inherits(res, "error")) return(min(res, 1))
    msg <- conditionMessage(res)
  }
  warn(row_name, ": Fisher's exact test failed (", msg,
       "); p-value left blank.")
  NA_real_
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

# -----------------------------------------------------------------------------
# 3. ADSL: safety population and column N
# -----------------------------------------------------------------------------
adsl <- read_adam("adsl.xpt",
                  chr_vars = c("USUBJID", "SAFFL", "TRT01A"),
                  num_vars = "TRT01AN")

if (any(duplicated(adsl$USUBJID))) {
  warn("ADSL has more than one record for subject(s): ",
       show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". The first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad <- !(adsl$SAFFL %in% c("Y", "N"))
if (any(bad)) {
  warn("ADSL.SAFFL has undocumented value(s): ", show_vals(adsl$SAFFL[bad]),
       " in ", sum(bad), " record(s). These subjects are excluded.")
}

safe <- adsl[adsl$SAFFL == "Y", ]

bad <- !(safe$TRT01A %in% arms)
if (any(bad)) {
  warn("ADSL.TRT01A has undocumented value(s): ", show_vals(safe$TRT01A[bad]),
       " for ", sum(bad), " safety subject(s). These subjects are excluded.")
  safe <- safe[!bad, ]
}

expected_num <- arm_num[match(safe$TRT01A, arms)]
bad <- is.na(safe$TRT01AN) | safe$TRT01AN != expected_num
if (any(bad)) {
  warn("ADSL.TRT01AN does not match TRT01A for ", sum(bad),
       " safety subject(s): ", show_vals(safe$USUBJID[bad]),
       ". TRT01A is used.")
}

safe <- data.frame(USUBJID = safe$USUBJID, arm = safe$TRT01A)
pop_n <- as.integer(table(factor(safe$arm, levels = arms)))
if (any(pop_n == 0)) {
  warn("No safety subjects in arm(s): ", show_vals(arms[pop_n == 0]))
}

# -----------------------------------------------------------------------------
# 4. Laboratory data: read and check
# -----------------------------------------------------------------------------
lab_chr <- c("USUBJID", "TRTA", "SAFFL", "PARAMCD", "ANL01FL", "ANRIND")
lab_num <- c("AVISITN", "VISITNUM", "AVAL")

read_lab <- function(file, section, extra_codes = character(0)) {
  d <- read_adam(file, lab_chr, lab_num)
  d$section <- section

  codes <- c(row_spec$code[row_spec$section == section], extra_codes)
  bad <- !(d$PARAMCD %in% c(codes, paste0("_", codes)))
  if (any(bad)) {
    warn(file, ": undocumented PARAMCD value(s): ", show_vals(d$PARAMCD[bad]),
         " in ", sum(bad), " record(s). They are not used.")
  }

  bad <- is.na(d$VISITNUM) | !(round(d$VISITNUM, 1) %in% round(doc_visits, 1))
  if (any(bad)) {
    warn(file, ": missing or undocumented VISITNUM value(s): ",
         show_vals(d$VISITNUM[bad]), " in ", sum(bad),
         " record(s). They are not used.")
  }

  bad <- !(d$ANL01FL %in% c("Y", ""))
  if (any(bad)) {
    warn(file, ": undocumented ANL01FL value(s): ", show_vals(d$ANL01FL[bad]),
         " in ", sum(bad), " record(s).")
  }

  bad <- !(d$USUBJID %in% adsl$USUBJID)
  if (any(bad)) {
    warn(file, ": subject(s) not found in ADSL: ", show_vals(d$USUBJID[bad]),
         ". Their records are excluded.")
  }
  d
}

lab <- bind_rows(
  read_lab("adlbc.xpt", "CHEMISTRY"),
  read_lab("adlbh.xpt", "HEMATOLOGY", hem_not_shown)
)

# Population flag in the lab data against ADSL (ADSL is used)
in_adsl <- lab$USUBJID %in% adsl$USUBJID
bad <- in_adsl & lab$SAFFL != adsl$SAFFL[match(lab$USUBJID, adsl$USUBJID)]
if (any(bad)) {
  warn("SAFFL in the lab data differs from ADSL for subject(s): ",
       show_vals(lab$USUBJID[bad]), ". ADSL is used.")
}

# Keep safety subjects and the "change from previous visit" parameters
chg <- lab %>%
  inner_join(safe, by = "USUBJID") %>%
  inner_join(row_spec, by = c("section", "PARAMCD"))

bad <- chg$TRTA != chg$arm
if (any(bad)) {
  warn("TRTA in the lab data differs from ADSL.TRT01A for subject(s): ",
       show_vals(chg$USUBJID[bad]), ". ADSL is used.")
}

# Scheduled on-treatment visits only
ontrt <- chg %>% filter(VISITNUM %in% sched_visits)

# -----------------------------------------------------------------------------
# 5. Category of each assessment
# -----------------------------------------------------------------------------
# Documented rule: AVAL < -1 is L, AVAL > 1 is H, otherwise N
ontrt$rule_cat <- ifelse(is.na(ontrt$AVAL), NA_character_,
                  ifelse(ontrt$AVAL < -1, "L",
                  ifelse(ontrt$AVAL > 1, "H", "N")))

bad <- !(ontrt$ANRIND %in% c(cat_codes, ""))
if (any(bad)) {
  warn("Undocumented ANRIND value(s): ", show_vals(ontrt$ANRIND[bad]), " in ",
       sum(bad), " on-treatment record(s). The category is taken from AVAL.")
}

bad <- !is.na(ontrt$AVAL) & ontrt$ANRIND == ""
if (any(bad)) {
  warn("ANRIND is missing although AVAL is present in ", sum(bad),
       " on-treatment record(s), parameter(s): ", show_vals(ontrt$PARAMCD[bad]),
       ". The category is taken from AVAL.")
}

bad <- is.na(ontrt$AVAL) & ontrt$ANRIND != ""
if (any(bad)) {
  warn("ANRIND is present although AVAL is missing in ", sum(bad),
       " on-treatment record(s), parameter(s): ", show_vals(ontrt$PARAMCD[bad]),
       ". These records are treated as missing assessments.")
}

# Values at the +/-1 boundary are left out of this check (binary precision)
bad <- !is.na(ontrt$AVAL) & ontrt$ANRIND %in% cat_codes &
  ontrt$ANRIND != ontrt$rule_cat & abs(abs(ontrt$AVAL) - 1) > 1e-8
if (any(bad)) {
  warn("ANRIND does not agree with the documented AVAL rule in ", sum(bad),
       " on-treatment record(s), parameter(s): ", show_vals(ontrt$PARAMCD[bad]),
       ". ANRIND is used as stored.")
}

ontrt$cat <- ifelse(is.na(ontrt$AVAL), NA_character_,
             ifelse(ontrt$ANRIND %in% cat_codes, ontrt$ANRIND, ontrt$rule_cat))

valid <- ontrt %>% filter(!is.na(cat))

# End of Treatment rows may copy a visit row. Copies must hold the same value.
conflicts <- valid %>%
  group_by(USUBJID, PARAMCD, VISITNUM) %>%
  summarise(differs = (max(AVAL) - min(AVAL)) > 1e-8 | n_distinct(cat) > 1,
            .groups = "drop") %>%
  filter(differs)
if (nrow(conflicts) > 0) {
  warn(nrow(conflicts), " subject/parameter/visit combination(s) have more ",
       "than one record with different results, subject(s): ",
       show_vals(conflicts$USUBJID),
       ". All records are considered when the subject is categorized.")
}

# -----------------------------------------------------------------------------
# 6. One observation per subject and parameter
# -----------------------------------------------------------------------------
# Abnormal if any scheduled assessment is abnormal. The largest absolute change
# decides between low and high; the earliest visit breaks a tie.
subj <- valid %>%
  mutate(is_abn = cat != "N", abs_aval = round(abs(AVAL), 8)) %>%
  arrange(USUBJID, PARAMCD, desc(is_abn), desc(abs_aval), VISITNUM) %>%
  distinct(USUBJID, PARAMCD, .keep_all = TRUE)

both <- valid %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(both = any(cat == "L") & any(cat == "H"), .groups = "drop")
message("Subject/parameter pairs with both low and high changes: ",
        sum(both$both))

# Cross-check against the analysis flag ANL01FL
flagged <- chg %>% filter(ANL01FL == "Y")
if (nrow(flagged) == 0) {
  warn("No change-from-previous-visit record has ANL01FL = 'Y'. ",
       "The check against this flag was not possible.")
} else {
  bad <- !(flagged$VISITNUM %in% sched_visits)
  if (any(bad)) {
    warn("ANL01FL = 'Y' in ", sum(bad), " record(s) outside the scheduled ",
         "on-treatment visits, VISITNUM: ", show_vals(flagged$VISITNUM[bad]),
         ". These records are not used.")
  }

  multi <- flagged %>%
    distinct(USUBJID, PARAMCD, VISITNUM) %>%
    count(USUBJID, PARAMCD) %>%
    filter(n > 1)
  if (nrow(multi) > 0) {
    warn(nrow(multi), " subject/parameter pair(s) have ANL01FL = 'Y' at more ",
         "than one visit, subject(s): ", show_vals(multi$USUBJID))
  }

  flag_one <- flagged %>%
    arrange(USUBJID, PARAMCD, VISITNUM) %>%
    distinct(USUBJID, PARAMCD, .keep_all = TRUE) %>%
    select(USUBJID, PARAMCD, flag_cat = ANRIND)

  cmp <- full_join(subj %>% select(USUBJID, PARAMCD, cat), flag_one,
                   by = c("USUBJID", "PARAMCD"))

  k <- sum(!is.na(cmp$cat) & is.na(cmp$flag_cat))
  if (k > 0) {
    warn(k, " subject/parameter pair(s) have scheduled on-treatment results ",
         "but no ANL01FL = 'Y' record. They are included in the table.")
  }
  k <- sum(is.na(cmp$cat) & !is.na(cmp$flag_cat))
  if (k > 0) {
    warn(k, " subject/parameter pair(s) have an ANL01FL = 'Y' record but no ",
         "usable scheduled on-treatment result. They are not included.")
  }
  k <- sum(!is.na(cmp$cat) & !is.na(cmp$flag_cat) & cmp$cat != cmp$flag_cat)
  if (k > 0) {
    warn(k, " subject/parameter pair(s) have a derived category that differs ",
         "from ANRIND on the ANL01FL = 'Y' record. The derived category is ",
         "used.")
  }
}

# -----------------------------------------------------------------------------
# 7. Build the output
# -----------------------------------------------------------------------------
out <- list(
  make_row("population", "Title", "", "", "text", txt_population),
  make_row("title", "Title", "", "", "text", txt_title),
  make_row("pop_n", "Population", "N", arms, "denom", pop_n)
)

for (i in seq_len(nrow(row_spec))) {
  rs <- row_spec[i, ]
  d  <- subj[subj$PARAMCD == rs$PARAMCD & subj$section == rs$section, ]

  if (nrow(d) == 0) {
    warn(rs$row, ": no scheduled on-treatment results for PARAMCD ",
         rs$PARAMCD, ". Counts are shown as 0.")
  }

  tab <- table(factor(d$arm, levels = arms), factor(d$cat, levels = cat_codes))
  denom <- rowSums(tab)

  for (j in seq_along(cat_codes)) {
    id <- paste(rs$row, cat_labels[j], sep = " | ")
    for (a in seq_along(arms)) {
      n <- as.integer(tab[a, j])
      out[[length(out) + 1]] <-
        make_row(id, rs$section, cat_labels[j], arms[a], "n", n)
      if (n > 0) {                              # a count of 0 has no percentage
        out[[length(out) + 1]] <-
          make_row(id, rs$section, cat_labels[j], arms[a], "pct",
                   fmt_pct(n, denom[a]))
      }
    }
  }

  if (nrow(d) > 0) {
    p <- fisher_p(unclass(tab), rs$row)
    if (!is.na(p)) {
      out[[length(out) + 1]] <-
        make_row(rs$row, rs$section, rs$row, "Overall", "pvalue", fmt_pval(p))
    }
  }
}

out[[length(out) + 1]] <-
  make_row("footnote_1", "Footnote", "", "", "text", txt_footnote)

final <- bind_rows(out)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

1. **Parameters:** The table uses the "change from previous visit" parameters (`_ALB`, `_ALP`, and so on). `ANRIND` gives the category: `L` for AVAL below -1, `H` for AVAL above 1, and `N` otherwise. I use the stored `AVAL` as the change from the previous scheduled visit and do not recalculate it.
2. **Treatment period:** "During treatment" means the scheduled lab visits at Weeks 2, 4, 6, 8, 12, 16, 20, and 24 (VISITNUM 4, 5, 7, 8, 9, 10, 11, and 12). Unscheduled visits, Week 26, and retrieval or follow-up visits are excluded.
3. **Low and high in the same subject:** The largest absolute change decides the category, and the earliest visit breaks a tie. This follows the definition of `ANL01FL`.
4. **Use of `ANL01FL`:** The script derives the one record per subject directly from the scheduled visits, because the shell comes first. It uses `ANL01FL` only as a check and warns about any difference.
5. **Missing or conflicting values:** If `AVAL` is missing, the assessment counts as missing. If `ANRIND` is missing or not valid but `AVAL` is present, the category comes from `AVAL`, with a warning. If both are present but disagree, `ANRIND` is used, with a warning.
6. **Population and arms:** Both come from ADSL (`SAFFL = "Y"` and `TRT01A`). The column N counts all safety subjects, while percentages use only subjects with a non-missing on-treatment assessment for that test.
7. **Fisher's exact test:** The two-sided test uses the arm by Low/Normal/High table (3 x 3), leaving out empty rows and columns. The SAP wording could also mean normal versus abnormal, but the shell shows three categories.
8. **Blank p-values:** When all subjects are in one category, no `pvalue` row is written.
9. **Title:** The `title` row holds only the descriptive title, without "Table 14-6.03". The `[1]` p-value note has no row, because the specification lists only `footnote_1`.
10. **Order within a category:** Rows run by arm (Placebo, Low Dose, High Dose), with `n` before `pct`.
