```r
# ---------------------------------------------------------------------------
# Study:   CDISCPILOT01
# Output:  Table 14-6.01 Summary Statistics for Continuous Laboratory Values
# Input:   adlbc.xpt, adlbh.xpt (working directory)
# Result:  draft_output.csv (working directory)
# ---------------------------------------------------------------------------

options(warn = 1)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(cards)
})

warn <- function(...) warning(paste0(...), call. = FALSE)

# ---- 1. Shell definitions --------------------------------------------------

table_id <- "t14-6-01"

row_map <- tribble(
  ~section,     ~row_label,                               ~code,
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

# Planned visit numbers come from SAP section 11.5
visit_map <- data.frame(
  avisitn  = c(0, 2, 4, 6, 8, 12, 16, 20, 24, 26, 99),
  visitnum = c(1, 4, 5, 7, 8, 9, 10, 11, 12, 13, NA),
  avisit   = c("Baseline", "Week 2", "Week 4", "Week 6", "Week 8", "Week 12",
               "Week 16", "Week 20", "Week 24", "Week 26", "End of Treatment"),
  visit    = c("Bsln", "Wk 2", "Wk 4", "Wk 6", "Wk 8", "Wk 12",
               "Wk 16", "Wk 20", "Wk 24", "Wk 26", "End[1]"),
  stringsAsFactors = FALSE
)

documented_avisitn <- c(0, seq(2, 26, by = 2), 98, 99)

arm_map <- data.frame(
  trtan = c(0, 54, 81),
  arm   = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose"),
  stringsAsFactors = FALSE
)

# ---- 2. Read, check, and select records ------------------------------------

char_vars <- c("USUBJID", "TRTA", "SAFFL", "AVISIT", "PARAMCD", "ABLFL",
               "AENTMTFL")
num_vars  <- c("TRTAN", "AVISITN", "VISITNUM", "ADT", "LBSEQ", "AVAL", "BASE",
               "CHG", "LBSTRESN")

# Keep one record per subject, parameter, and visit
keep_one <- function(d, file, what) {
  key <- paste(d$USUBJID, d$PARAMCD, d$AVISITN, sep = "|")
  dup <- duplicated(key)
  if (any(dup)) {
    warn(file, ": ", sum(dup), " extra ", what, " record(s) for the same ",
         "subject, parameter, and visit. Only one record is kept for each.")
  }
  d[!dup, , drop = FALSE]
}

read_lab <- function(file, section_name, other_codes = character(0)) {

  if (!file.exists(file)) {
    stop("Input file not found in the working directory: ", file, call. = FALSE)
  }
  raw <- as.data.frame(read_xpt(file))
  names(raw) <- toupper(names(raw))

  absent <- setdiff(c(char_vars, num_vars), names(raw))
  if (length(absent) > 0) {
    stop(file, ": required variable(s) missing: ",
         paste(absent, collapse = ", "), call. = FALSE)
  }

  d <- raw[, c(char_vars, num_vars)]
  d[char_vars] <- lapply(d[char_vars], function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  })
  d[num_vars] <- lapply(d[num_vars], as.numeric)

  # Population
  bad <- !d$SAFFL %in% c("Y", "N")
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have SAFFL other than Y or N. ",
         "They are excluded.")
  }
  d <- d[d$SAFFL == "Y", , drop = FALSE]
  if (nrow(d) == 0) stop(file, ": no safety population records.", call. = FALSE)

  # Treatment
  bad <- !d$TRTA %in% arm_map$arm
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have an undocumented TRTA value (",
         paste(unique(d$TRTA[bad]), collapse = "; "), "). They are excluded.")
    d <- d[!bad, , drop = FALSE]
  }
  expected_n <- arm_map$trtan[match(d$TRTA, arm_map$arm)]
  bad <- is.na(d$TRTAN) | d$TRTAN != expected_n
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have TRTAN that does not match ",
         "TRTA. TRTA is used.")
  }

  # Parameters
  codes      <- row_map$code[row_map$section == section_name]
  documented <- c(codes, other_codes)
  documented <- c(documented, paste0("_", documented))
  bad <- setdiff(unique(d$PARAMCD), documented)
  if (length(bad) > 0) {
    warn(file, ": undocumented PARAMCD value(s): ",
         paste(bad, collapse = ", "), ". They are not in the table.")
  }
  absent <- setdiff(codes, d$PARAMCD)
  if (length(absent) > 0) {
    warn(file, ": no records for table parameter(s): ",
         paste(absent, collapse = ", "), ".")
  }
  d <- d[d$PARAMCD %in% codes, , drop = FALSE]

  # Analysis visits
  bad <- !is.na(d$AVISITN) & !d$AVISITN %in% documented_avisitn
  if (any(bad)) {
    warn(file, ": undocumented AVISITN value(s): ",
         paste(sort(unique(d$AVISITN[bad])), collapse = ", "),
         ". These records are not used.")
  }
  bad <- is.na(d$AVISITN) & d$VISITNUM %in% visit_map$visitnum[1:10]
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) from planned visits have missing ",
         "AVISITN. They are not used in the visit rows.")
  }
  expected_visit <- visit_map$avisit[match(d$AVISITN, visit_map$avisitn)]
  bad <- !is.na(expected_visit) & toupper(d$AVISIT) != toupper(expected_visit)
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have AVISIT that does not match ",
         "AVISITN. AVISITN is used.")
  }

  # Flags
  for (v in c("ABLFL", "AENTMTFL")) {
    bad <- !d[[v]] %in% c("", "Y")
    if (any(bad)) {
      warn(file, ": ", sum(bad), " record(s) have ", v,
           " other than Y or blank. They are treated as not flagged.")
    }
  }

  # Values
  bad <- xor(is.na(d$AVAL), is.na(d$LBSTRESN)) |
    (!is.na(d$AVAL) & !is.na(d$LBSTRESN) & abs(d$AVAL - d$LBSTRESN) > 1e-6)
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have AVAL different from LBSTRESN. ",
         "AVAL is used.")
  }
  d <- d[!is.na(d$AVAL), , drop = FALSE]

  # --- Scheduled visit rows (Bsln to Wk 26) ---
  wk <- d[d$AVISITN %in% visit_map$avisitn[1:10], , drop = FALSE]

  unscheduled <- !is.na(wk$VISITNUM) &
    abs(wk$VISITNUM - round(wk$VISITNUM)) > 1e-6
  if (any(unscheduled)) {
    warn(file, ": ", sum(unscheduled), " record(s) from unscheduled visits ",
         "have a scheduled AVISITN. They are excluded (SAP 8.3).")
    wk <- wk[!unscheduled, , drop = FALSE]
  }

  planned     <- visit_map$visitnum[match(wk$AVISITN, visit_map$avisitn)]
  wk$OFF_PLAN <- is.na(wk$VISITNUM) | wk$VISITNUM != planned
  if (any(wk$OFF_PLAN)) {
    warn(file, ": ", sum(wk$OFF_PLAN), " record(s) have a VISITNUM that is ",
         "not the planned visit for AVISITN. AVISITN is used.")
  }
  bad <- wk$AVISITN == 0 & wk$ABLFL != "Y"
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) with AVISITN = 0 do not have ",
         "ABLFL = Y. They are kept as baseline.")
  }

  wk <- wk %>%
    arrange(USUBJID, PARAMCD, AVISITN, OFF_PLAN, ADT, LBSEQ) %>%
    keep_one(file, "scheduled visit") %>%
    select(-OFF_PLAN)

  # --- End of treatment row ---
  is_99   <- d$AVISITN %in% 99
  flagged <- d$AENTMTFL == "Y"

  if (any(is_99 & flagged)) {
    eot <- d[is_99 & flagged, , drop = FALSE]
    if (any(is_99 & !flagged)) {
      warn(file, ": ", sum(is_99 & !flagged), " record(s) with AVISITN = 99 ",
           "do not have AENTMTFL = Y. They are excluded.")
    }
    lost <- setdiff(
      unique(paste(d$USUBJID, d$PARAMCD, sep = "|")[flagged]),
      unique(paste(eot$USUBJID, eot$PARAMCD, sep = "|"))
    )
    if (length(lost) > 0) {
      warn(file, ": ", length(lost), " subject and parameter pair(s) have ",
           "AENTMTFL = Y but no AVISITN = 99 record. They are not in End[1].")
    }
  } else if (any(is_99)) {
    warn(file, ": no AVISITN = 99 record has AENTMTFL = Y. ",
         "All AVISITN = 99 records are used for End[1].")
    eot <- d[is_99, , drop = FALSE]
  } else {
    warn(file, ": no AVISITN = 99 records. ",
         "Records with AENTMTFL = Y are used for End[1].")
    eot <- d[flagged, , drop = FALSE]
  }
  eot$AVISITN <- rep(99, nrow(eot))

  bad <- !is.na(eot$VISITNUM) & (eot$VISITNUM <= 3 | eot$VISITNUM > 12)
  if (any(bad)) {
    warn(file, ": ", sum(bad), " End[1] record(s) come from a visit at or ",
         "before Week 0, or after Week 24. They are kept as flagged.")
  }

  eot <- eot %>%
    arrange(USUBJID, PARAMCD, desc(ADT), desc(LBSEQ)) %>%
    keep_one(file, "end of treatment")

  out <- bind_rows(wk, eot)

  # Change from baseline, checked on post-baseline records
  post <- out$AVISITN != 0
  bad <- post & !is.na(out$BASE) &
    (is.na(out$CHG) | abs(out$CHG - (out$AVAL - out$BASE)) > 1e-6)
  bad[is.na(bad)] <- FALSE
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have CHG that is missing or not ",
         "equal to AVAL - BASE. CHG is used as supplied.")
  }
  bad <- post & is.na(out$BASE) & !is.na(out$CHG)
  if (any(bad)) {
    warn(file, ": ", sum(bad), " record(s) have CHG but no BASE. ",
         "CHG is used as supplied.")
  }

  out %>%
    transmute(
      USUBJID,
      ARM     = TRTA,
      PARAMCD,
      VISITL  = visit_map$visit[match(AVISITN, visit_map$avisitn)],
      AVAL,
      CHG
    )
}

lab <- bind_rows(
  read_lab("adlbc.xpt", "CHEMISTRY"),
  read_lab("adlbh.xpt", "HEMATOLOGY",
           other_codes = c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR"))
)

# ---- 3. Statistics with cards ----------------------------------------------

# ard_continuous() is named ard_summary() in newer versions of cards
ard_fun_name <- if ("ard_summary" %in% getNamespaceExports("cards")) {
  "ard_summary"
} else {
  "ard_continuous"
}
ard_fun <- getExportedValue("cards", ard_fun_name)

ard <- ard_fun(
  data      = lab,
  variables = c("AVAL", "CHG"),
  strata    = c("ARM", "PARAMCD", "VISITL"),
  statistic = everything() ~ continuous_summary_fns(c("N", "mean", "sd"))
)

if ("error" %in% names(ard)) {
  failed <- !vapply(ard$error, is.null, logical(1))
  if (any(failed)) {
    warn("cards reported an error for ", sum(failed), " statistic(s).")
  }
}

# Get the level of one grouping variable from the ARD
get_group <- function(ard, var) {
  out <- rep(NA_character_, nrow(ard))
  for (i in 1:3) {
    grp <- as.character(ard[[paste0("group", i)]])
    lev <- vapply(
      ard[[paste0("group", i, "_level")]],
      function(z) if (length(z) == 0) NA_character_ else as.character(z)[1],
      character(1)
    )
    hit <- !is.na(grp) & grp == var
    out[hit] <- lev[hit]
  }
  out
}

ard_values <- vapply(
  ard$stat,
  function(z) if (length(z) == 0) NA_real_ else as.numeric(z)[1],
  numeric(1)
)
ard_keys <- paste(get_group(ard, "ARM"), get_group(ard, "PARAMCD"),
                  get_group(ard, "VISITL"), ard$variable, ard$stat_name,
                  sep = "|")

# ---- 4. Format and build the output ----------------------------------------

# Round half away from zero. A negative value keeps its sign, as in -0.0.
# The small tolerances only remove floating point noise.
fmt_num <- function(x, digits) {
  out <- rep(NA_character_, length(x))
  ok  <- !is.na(x)
  v   <- x[ok]
  v[abs(v) < 1e-12] <- 0
  rounded <- floor(abs(v) * 10^digits + 0.5 + 1e-9) / 10^digits
  out[ok] <- paste0(ifelse(v < 0, "-", ""),
                    sprintf(paste0("%.", digits, "f"), rounded))
  out
}

stat_map <- data.frame(
  stat     = c("n", "mean", "sd", "chg_mean", "chg_sd"),
  variable = c("AVAL", "AVAL", "AVAL", "CHG", "CHG"),
  ard_stat = c("N", "mean", "sd", "mean", "sd"),
  digits   = c(0, 1, 2, 1, 2),
  stringsAsFactors = FALSE
)

# The first column varies fastest, so rows follow the shell order
grid <- expand.grid(
  stat  = stat_map$stat,
  arm   = arm_map$arm,
  visit = visit_map$visit,
  code  = row_map$code,
  stringsAsFactors = FALSE
)
grid <- grid[!(grid$visit == "Bsln" & grid$stat %in% c("chg_mean", "chg_sd")), ]

s <- match(grid$stat, stat_map$stat)
grid$raw <- ard_values[match(
  paste(grid$arm, grid$code, grid$visit, stat_map$variable[s],
        stat_map$ard_stat[s], sep = "|"),
  ard_keys
)]
grid$raw[grid$stat == "n" & is.na(grid$raw)] <- 0

grid$value <- NA_character_
for (dg in unique(stat_map$digits)) {
  idx <- stat_map$digits[s] == dg
  grid$value[idx] <- fmt_num(grid$raw[idx], dg)
}

# Statistics that cannot be calculated get no row
grid <- grid[!is.na(grid$value), ]

r <- match(grid$code, row_map$code)
body <- data.frame(
  table_id = table_id,
  row_id   = paste(row_map$row_label[r], grid$visit, sep = " | "),
  section  = row_map$section[r],
  label    = grid$visit,
  arm      = grid$arm,
  stat     = grid$stat,
  value    = grid$value,
  stringsAsFactors = FALSE
)

text_row <- function(row_id, section, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = "", arm = "", stat = "text", value = value,
             stringsAsFactors = FALSE)
}

final <- bind_rows(
  text_row("population", "Title", "Population: Safety"),
  text_row("title", "Title",
           "Summary Statistics for Continuous Laboratory Values"),
  body,
  text_row("footnote_1", "Footnote",
           "[1] Last observed value while on treatment (prior to or at Week 24)")
)
final[] <- lapply(final, as.character)

write.csv(final, "draft_output.csv", row.names = FALSE, na = "", quote = TRUE)
```

## Assumptions

I have not run this script, because the data were not available.

- **Treatment:** Columns use actual treatment (`TRTA`), because the table is for the safety population (`SAFFL = "Y"`).
- **Visits:** Rows use `AVISITN`. SAP section 8.2 mentions windows based on actual dates, but I did not derive visits again. Records from unscheduled visits are excluded, as SAP section 8.3 requires.
- **Baseline:** The Bsln row uses `AVISITN = 0`, which should be Visit 1. A record without `ABLFL = "Y"` triggers a warning but is kept.
- **End[1]:** This row uses records with `AVISITN = 99` and `AENTMTFL = "Y"`. If a file has no such records, the script warns and uses all `AVISITN = 99` records. If there are none of those, it uses records with `AENTMTFL = "Y"`.
- **End[1] visit timing:** Flagged records from Week 0 or earlier, or from after Week 24, trigger a warning but are kept.
- **Duplicates:** The script keeps one record per subject, parameter, and visit, and warns. For scheduled visits it prefers the planned visit number, then the earliest date. For End[1] it takes the latest date.
- **Change from baseline:** `CHG` is used as supplied and checked against `AVAL - BASE`. Subjects with no baseline value count in N but not in the change statistics.
- **Empty cells:** If no subject has a value, `n` is written as 0 and the other statistics get no row. If only one subject has a value, the standard deviation gets no row.
- **Negative zero:** A mean within 1e-12 of zero is treated as exactly zero and shown as 0.0. Any other negative mean that rounds to zero is shown as -0.0.
- **Title:** The `title` row holds only the descriptive title, without "Table 14-6.01".
- **Row IDs:** "TABLE ROW 1" in the shell is a placeholder, so the lab test name replaces it, as in `ALBUMIN | Wk 2`.
- **P-values:** The shell notes on p-values are not used, because this table has none.
- **Packages:** `cards` calculates all the statistics. `cardx` is not loaded, because the table has no statistical tests or models.
