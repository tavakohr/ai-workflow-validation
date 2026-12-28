```r
# ---------------------------------------------------------------------------
# Study   : CDISCPILOT01
# Table   : 14-6.06  Shifts of Hy's Law Values During Treatment
# Input   : adsl.xpt, adlbhy.xpt   (working directory)
# Output  : draft_output.csv       (working directory)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
  library(cardx)
})
options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and specification ---------------------------
table_id    <- "t14-6-06"
arms        <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes   <- c(0, 54, 81)
base_groups <- c("Normal at Baseline", "High at Baseline")
categories  <- c("Normal", "High")

table_rows <- data.frame(
  PARAMCD = c("TRANSHY", "HYLAW"),
  label   = c("Transaminase 1.5 x ULN",
              "Total Bili 1.5 x ULN and Transaminase 1.5 x ULN")
)

# Planned visits after Visit 3, up to and including Visit 12.
# VISITNUM is multiplied by 10 to avoid floating point comparisons.
planned_visit10 <- c(35L, 40L, 50L, 60L, 70L, 80L, 81L, 90L, 91L,
                     100L, 101L, 110L, 111L, 120L)
planned_avisitn <- seq(2, 24, by = 2)

population_line <- "Population: Safety"
title_line      <- "Shifts of Hy's Law Values During Treatment"
footnotes <- c(
  "Only subjects with baseline results are included in the summary.",
  paste(
    "[1] A subject is counted only once for each analyte. A change will be",
    "considered shifting from normal at baseline to abnormal or from abnormal",
    "at baseline to normal at any visit during the treatment. The treatment",
    "period is defined as any planned visit after Week 0 (Visit 3), up to and",
    "including Week 24 (Visit 12)."
  ),
  "[2] CMH test for general association, controlling for status at baseline."
)

# ---- Helper functions -----------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- haven::read_xpt(file)
  names(d) <- toupper(names(d))
  missing_vars <- setdiff(required, names(d))
  if (length(missing_vars) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(missing_vars, collapse = ", "), call. = FALSE)
  }
  d |>
    select(all_of(required)) |>
    mutate(across(where(is.character), trimws))
}

check_values <- function(x, allowed, what) {
  bad <- !(x %in% allowed)
  if (any(bad)) {
    warn(what, ": ", sum(bad), " record(s) with undocumented value(s): ",
         paste(utils::head(unique(as.character(x[bad])), 10), collapse = "; "))
  }
  invisible(NULL)
}

# The single valid 0/1 value in x, or NA if there is none or more than one
one_flag <- function(x) {
  u <- unique(x[x %in% c(0, 1)])
  if (length(u) == 1) as.numeric(u) else NA_real_
}

# Round half up
fmt_pct <- function(n, N) sprintf("%d", as.integer(floor(100 * n / N + 0.5)))
fmt_p   <- function(p) sprintf("%.3f", floor(p * 1000 + 0.5 + 1e-9) / 1000)

# cards renamed ard_categorical() to ard_tabulate(); use whichever is present
tabulate_fn <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

level_chr <- function(x) {
  vapply(x, function(e) {
    if (length(e) == 0) NA_character_ else as.character(e)[1]
  }, character(1))
}

# Keep the "n" statistics of a cards result and make the levels plain text
ard_counts <- function(ard) {
  ard <- dplyr::as_tibble(ard)
  ard <- ard[ard$stat_name == "n", ]
  out <- data.frame(
    level = level_chr(ard$variable_level),
    count = vapply(ard$stat, function(e) as.numeric(e)[1], numeric(1))
  )
  if ("group1_level" %in% names(ard)) out$g1 <- level_chr(ard$group1_level)
  if ("group2_level" %in% names(ard)) out$g2 <- level_chr(ard$group2_level)
  out
}

pick <- function(counts, keep) {
  v <- counts$count[which(keep)]
  if (length(v) == 0 || is.na(v[1])) 0L else as.integer(v[1])
}

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

# CMH general association test: treatment by status, stratified by baseline.
# Returns NA when all subjects are in the same category (blank in the shell).
cmh_pvalue <- function(d, row_label) {
  if (n_distinct(d$STATUS) < 2) return(NA_real_)

  # A stratum with one subject, one arm, or one category adds exactly zero to
  # the CMH numerator and variance. Removing it leaves the statistic unchanged
  # and prevents mantelhaen.test() from failing on very small strata.
  informative <- d |>
    mutate(across(c(ARM, BASEGRP, STATUS), as.character)) |>
    group_by(BASEGRP) |>
    filter(n() > 1, n_distinct(STATUS) > 1, n_distinct(ARM) > 1) |>
    ungroup()

  if (nrow(informative) == 0) {
    warn(row_label, ": the CMH statistic is undefined (zero variance in every ",
         "baseline stratum), so no p-value can be written although both ",
         "categories occur.")
    return(NA_real_)
  }
  if (n_distinct(informative$ARM) < n_distinct(as.character(d$ARM))) {
    warn(row_label, ": not all treatment groups are present in the ",
         "informative baseline strata; CMH degrees of freedom are reduced.")
  }

  p <- tryCatch({
    ard <- cardx::ard_stats_mantelhaen_test(
      data      = informative,
      by        = "ARM",
      variables = "STATUS",
      strata    = "BASEGRP",
      correct   = FALSE
    )
    val <- ard$stat[ard$stat_name == "p.value"]
    if (length(val) == 0 || length(val[[1]]) == 0) {
      NA_real_
    } else {
      as.numeric(val[[1]])[1]
    }
  }, error = function(e) {
    warn(row_label, ": cardx CMH call failed: ", conditionMessage(e))
    NA_real_
  })

  if (is.na(p)) {
    warn(row_label, ": no p-value from cardx; using stats::mantelhaen.test().")
    p <- tryCatch(
      stats::mantelhaen.test(x = informative$STATUS, y = informative$ARM,
                             z = informative$BASEGRP, correct = FALSE)$p.value,
      error = function(e) {
        warn(row_label, ": CMH test failed: ", conditionMessage(e))
        NA_real_
      }
    )
  }
  as.numeric(p)
}

# ---- Read data ------------------------------------------------------------
adsl <- read_adam("adsl.xpt",
                  c("STUDYID", "USUBJID", "SAFFL", "TRT01A", "TRT01AN"))
adlbhy <- read_adam("adlbhy.xpt",
                    c("STUDYID", "USUBJID", "SAFFL", "TRTA", "AVISITN",
                      "VISIT", "VISITNUM", "PARAM", "PARAMCD",
                      "AVAL", "BASE", "ABLFL"))

# ---- ADSL checks and safety population ------------------------------------
check_values(adsl$STUDYID, "CDISCPILOT01", "ADSL.STUDYID")
check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL: more than one record for some subjects; first record is used.")
  adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)
}

adsl_saf <- filter(adsl, SAFFL == "Y")
check_values(adsl_saf$TRT01A, arms, "ADSL.TRT01A (safety population)")

code_mismatch <- adsl_saf$TRT01A %in% arms &
  !(adsl_saf$TRT01AN == arm_codes[match(adsl_saf$TRT01A, arms)]) %in% TRUE
if (any(code_mismatch)) {
  warn("ADSL: TRT01AN does not match TRT01A for ", sum(code_mismatch),
       " subject(s); TRT01A is used.")
}

adsl_saf <- adsl_saf |>
  filter(TRT01A %in% arms) |>
  mutate(ARM = factor(TRT01A, levels = arms))
if (nrow(adsl_saf) == 0) stop("No safety subjects found in ADSL.", call. = FALSE)

# ---- ADLBHY checks --------------------------------------------------------
check_values(adlbhy$STUDYID, "CDISCPILOT01", "ADLBHY.STUDYID")
check_values(adlbhy$PARAMCD,
             c("ALT", "AST", "BILI", "BILIHY", "TRANSHY", "HYLAW"),
             "ADLBHY.PARAMCD")

hy <- filter(adlbhy, PARAMCD %in% table_rows$PARAMCD)

param_expected <- table_rows$label[match(hy$PARAMCD, table_rows$PARAMCD)]
if (any(hy$PARAM != param_expected)) {
  warn("ADLBHY: PARAM text differs from the documents for PARAMCD ",
       paste(unique(hy$PARAMCD[hy$PARAM != param_expected]), collapse = ", "),
       "; PARAMCD is used for selection.")
}

not_in_adsl <- setdiff(hy$USUBJID, adsl$USUBJID)
if (length(not_in_adsl) > 0) {
  warn("ADLBHY: ", length(not_in_adsl),
       " subject(s) not found in ADSL; they are excluded.")
}

saffl_check <- inner_join(
  distinct(hy, USUBJID, SAFFL),
  select(adsl, USUBJID, SAFFL_ADSL = SAFFL),
  by = "USUBJID"
)
if (any(saffl_check$SAFFL != saffl_check$SAFFL_ADSL)) {
  warn("SAFFL differs between ADLBHY and ADSL for ",
       sum(saffl_check$SAFFL != saffl_check$SAFFL_ADSL),
       " subject(s); ADSL is used.")
}

hy <- inner_join(hy, select(adsl_saf, USUBJID, ARM), by = "USUBJID")

if (any(hy$TRTA != as.character(hy$ARM))) {
  warn("ADLBHY.TRTA differs from ADSL.TRT01A for ",
       n_distinct(hy$USUBJID[hy$TRTA != as.character(hy$ARM)]),
       " subject(s); ADSL is used.")
}

check_values(hy$AVAL[!is.na(hy$AVAL)], c(0, 1), "ADLBHY.AVAL (TRANSHY, HYLAW)")
check_values(hy$BASE[!is.na(hy$BASE)], c(0, 1), "ADLBHY.BASE (TRANSHY, HYLAW)")
check_values(hy$ABLFL, c("Y", "", NA), "ADLBHY.ABLFL")

# ---- On-treatment records: planned visits after Visit 3 to Visit 12 -------
if (anyNA(hy$VISITNUM)) {
  warn("ADLBHY: ", sum(is.na(hy$VISITNUM)),
       " record(s) with missing VISITNUM; AVISITN is used for these records.")
}

hy <- hy |>
  mutate(
    VIS10       = as.integer(round(VISITNUM * 10)),
    UNSCHEDULED = grepl("^UNSCHEDULED", toupper(VISIT)),
    IN_WINDOW   = !is.na(VISITNUM) & VISITNUM > 3 & VIS10 <= 120L,
    ON_TRT      = if_else(is.na(VISITNUM),
                          AVISITN %in% planned_avisitn & !UNSCHEDULED,
                          IN_WINDOW & VIS10 %in% planned_visit10 & !UNSCHEDULED)
  )

visit_conflict <- hy$IN_WINDOW &
  ((hy$VIS10 %in% planned_visit10) == hy$UNSCHEDULED)
if (any(visit_conflict)) {
  warn("ADLBHY: VISIT and VISITNUM do not agree on planned/unscheduled status ",
       "for ", sum(visit_conflict), " record(s); these are not used: ",
       paste(utils::head(unique(paste0(hy$VISITNUM[visit_conflict], "=",
                                       hy$VISIT[visit_conflict])), 10),
             collapse = "; "))
}

if (any(hy$ON_TRT & is.na(hy$AVAL))) {
  warn("ADLBHY: ", sum(hy$ON_TRT & is.na(hy$AVAL)),
       " on-treatment record(s) with missing AVAL are not used.")
}

same_visit <- hy |>
  filter(ON_TRT, AVAL %in% c(0, 1), !is.na(VISITNUM)) |>
  group_by(USUBJID, PARAMCD, VIS10) |>
  summarise(n_values = n_distinct(AVAL), .groups = "drop")
if (any(same_visit$n_values > 1)) {
  warn("ADLBHY: ", sum(same_visit$n_values > 1),
       " subject/parameter/visit combination(s) have conflicting AVAL values; ",
       "all values are used.")
}

# ---- Baseline status ------------------------------------------------------
baseline <- hy |>
  group_by(USUBJID, ARM, PARAMCD) |>
  summarise(
    base_var    = one_flag(BASE),
    base_rec    = one_flag(AVAL[ABLFL %in% "Y"]),
    n_base_vals = n_distinct(BASE[!is.na(BASE)]),
    .groups     = "drop"
  ) |>
  mutate(BASEV = coalesce(base_var, base_rec))

if (any(baseline$n_base_vals > 1)) {
  warn("ADLBHY: BASE is not constant within subject and parameter for ",
       sum(baseline$n_base_vals > 1), " combination(s).")
}
base_differs <- !is.na(baseline$base_var) & !is.na(baseline$base_rec) &
  baseline$base_var != baseline$base_rec
if (any(base_differs)) {
  warn("ADLBHY: BASE differs from AVAL on the ABLFL='Y' record for ",
       sum(base_differs), " subject/parameter combination(s); BASE is used.")
}
base_fallback <- is.na(baseline$base_var) & !is.na(baseline$base_rec)
if (any(base_fallback)) {
  warn("ADLBHY: no single valid BASE for ", sum(base_fallback),
       " subject/parameter combination(s); AVAL on the ABLFL='Y' record is used.")
}

# ---- On-treatment status, one record per subject and parameter ------------
on_treatment <- hy |>
  filter(ON_TRT, AVAL %in% c(0, 1)) |>
  group_by(USUBJID, PARAMCD) |>
  summarise(any_high   = any(AVAL == 1),
            any_normal = any(AVAL == 0),
            .groups    = "drop")

shift_all <- baseline |>
  filter(!is.na(BASEV)) |>
  left_join(on_treatment, by = c("USUBJID", "PARAMCD"))

for (i in seq_len(nrow(table_rows))) {
  n_no_post <- sum(shift_all$PARAMCD == table_rows$PARAMCD[i] &
                     is.na(shift_all$any_high))
  if (n_no_post > 0) {
    warn(table_rows$label[i], ": ", n_no_post, " subject(s) with a baseline ",
         "result but no planned on-treatment result are excluded.")
  }
}

# Footnote [1]: a shift in either direction at any planned visit counts.
shift <- shift_all |>
  filter(!is.na(any_high)) |>
  mutate(
    STATUS = case_when(
      BASEV == 0 & any_high   ~ "High",
      BASEV == 0              ~ "Normal",
      BASEV == 1 & any_normal ~ "Normal",
      BASEV == 1              ~ "High"
    ),
    STATUS  = factor(STATUS, levels = categories),
    BASEGRP = factor(if_else(BASEV == 1, base_groups[2], base_groups[1]),
                     levels = base_groups)
  )

for (i in seq_len(nrow(table_rows))) {
  n_mixed <- sum(shift$PARAMCD == table_rows$PARAMCD[i] & shift$BASEV == 1 &
                   shift$any_high & shift$any_normal)
  message(table_rows$label[i], ": ", n_mixed, " subject(s) High at baseline ",
          "had both High and Normal planned visits. They are shown as Normal ",
          "(footnote [1]); the SAP 'most extreme value' rule would show High.")
}

# ---- Build output ---------------------------------------------------------
pop_counts <- ard_counts(
  tabulate_fn(as.data.frame(adsl_saf), variables = dplyr::all_of("ARM"))
)

out <- list(
  out_row("population", "Title", "", "", "text", population_line),
  out_row("title", "Title", "", "", "text", title_line)
)
for (a in arms) {
  out[[length(out) + 1]] <- out_row("pop_n", "Population", "N", a, "denom",
                                    pick(pop_counts, pop_counts$level == a))
}

for (i in seq_len(nrow(table_rows))) {
  row_label <- table_rows$label[i]
  d <- shift |>
    filter(PARAMCD == table_rows$PARAMCD[i]) |>
    select(USUBJID, ARM, BASEGRP, STATUS) |>
    as.data.frame()

  if (nrow(d) == 0) {
    warn(row_label, ": no evaluable subjects; no rows are written.")
    next
  }

  # Subjects in each baseline group, by treatment
  denom <- ard_counts(
    tabulate_fn(d, by = dplyr::all_of("ARM"),
                variables = dplyr::all_of("BASEGRP"))
  )
  # Subjects in each category, by treatment and baseline group
  cells <- ard_counts(
    tabulate_fn(d, by = dplyr::all_of(c("ARM", "BASEGRP")),
                variables = dplyr::all_of("STATUS"))
  )

  # n row
  for (b in base_groups) {
    for (a in arms) {
      out[[length(out) + 1]] <- out_row(
        paste(row_label, b, sep = " | "), row_label, "n", a, "denom",
        pick(denom, denom$g1 == a & denom$level == b)
      )
    }
  }

  # p-value
  p <- cmh_pvalue(d, row_label)
  if (!is.na(p)) {
    out[[length(out) + 1]] <- out_row(row_label, row_label, row_label,
                                      "Overall", "pvalue", fmt_p(p))
  }

  # Normal and High rows, shown only if the category occurs in the table row
  for (s in categories) {
    if (sum(cells$count[cells$level == s], na.rm = TRUE) == 0) next
    for (b in base_groups) {
      for (a in arms) {
        n_cell <- pick(cells, cells$g1 == a & cells$g2 == b & cells$level == s)
        n_base <- pick(denom, denom$g1 == a & denom$level == b)
        id <- paste(row_label, b, s, sep = " | ")
        out[[length(out) + 1]] <- out_row(id, row_label, s, a, "n", n_cell)
        if (n_cell > 0) {
          out[[length(out) + 1]] <- out_row(id, row_label, s, a, "pct",
                                            fmt_pct(n_cell, n_base))
        }
      }
    }
  }
}

for (k in seq_along(footnotes)) {
  out[[length(out) + 1]] <- out_row(paste0("footnote_", k), "Footnote",
                                    "", "", "text", footnotes[k])
}

final <- bind_rows(out) |>
  mutate(across(everything(), as.character))

utils::write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

1. **Status during treatment (please review):** The shell and the SAP conflict, so I followed footnote [1] in the shell.
   - A subject who is Normal at baseline is High if any planned visit is High. A subject who is High at baseline is Normal if any planned visit is Normal.
   - The SAP's "most extreme value" rule would keep a High-at-baseline subject as High if any visit is High. The script prints how many subjects this affects.
2. **Subjects with no on-treatment result:** Subjects with a baseline result but no planned on-treatment result are left out of the n row, percentages, and p-value. Their shift cannot be determined, and the SAP does not impute missing safety data. The script warns with the count.
3. **Treatment period:** I used `VISITNUM` above 3 and up to 12, without unscheduled visits. "End of Treatment" records count only if their `VISITNUM` is a planned visit in this range, and a repeated value does not change the result. `AVISITN` is used only if `VISITNUM` is missing.
4. **Visit assignment:** Visits are used as collected. The SAP's window table has no laboratory row, so no date windowing was applied.
5. **Baseline:** Status comes from `BASE` (0 = Normal, 1 = High). If `BASE` has no single valid value, `AVAL` on the `ABLFL = "Y"` record is used, with a warning.
6. **Population and treatment:** The safety population and actual treatment (`TRT01A`) come from ADSL. The header N counts all safety subjects, including those with no laboratory data.
7. **CMH test:** Baseline strata with only one subject, one treatment group, or one category are dropped before the test. They add nothing to the statistic, but can make the R function fail. If this leaves only two treatment groups, the test has 1 degree of freedom and the script warns.
8. **Undefined p-value:** If both categories occur but every stratum has zero variance, the CMH test has no result. The script then warns and writes no p-value row, although the shell does not expect a blank here.
9. **Title:** The `title` row holds only "Shifts of Hy's Law Values During Treatment", without the "Table 14-6.06" line.
10. **Empty baseline groups:** If a baseline group has no subjects in an arm, n and the category counts are shown as 0, with no percentage.
11. **Installed packages:** `cardx` may need `broom` installed for its CMH function. The script does not call `broom` itself, and it falls back to base R `mantelhaen.test()` with a warning if the `cardx` call fails.
