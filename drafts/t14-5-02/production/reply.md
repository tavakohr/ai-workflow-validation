```r
# ============================================================================
# Study   : CDISCPILOT01
# Table   : 14-5.02  Incidence of Treatment Emergent Serious Adverse Events
#                    by Treatment Group (Safety population)
# Input   : adsl.xpt, adae.xpt   (working directory)
# Output  : draft_output.csv     (working directory)
# ============================================================================

suppressPackageStartupMessages({
  library(cards)
  library(cardx)
  library(dplyr)
  library(tidyr)
  library(haven)
})

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants from the shell and specification -----------------------------
table_id  <- "t14-5-02"
placebo   <- "Placebo"
low_dose  <- "Xanomeline Low Dose"
high_dose <- "Xanomeline High Dose"
arms      <- c(placebo, low_dose, high_dose)
arm_codes <- c(0, 54, 81)            # TRT01AN / TRTAN codes, same order as arms
any_label <- "ANY BODY SYSTEM"

txt_population <- "Population: Safety"
txt_title <- paste(
  "Incidence of Treatment Emergent Serious Adverse Events by Treatment Group"
)
txt_footnotes <- c(
  "Treatment emergent events are defined as events which start on or after the start of treatment.",
  "Adverse events are coded using MedDRA.",
  "Percentages are based on the number of subjects in the safety population within each treatment group.",
  "P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.",
  "The column [AE] represents the total number of times an event was recorded."
)

# ---- Helpers: input and data checks -----------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE)

show_ids <- function(x, max_n = 10) {
  x <- unique(as.character(x))
  paste0(paste(utils::head(x, max_n), collapse = ", "),
         if (length(x) > max_n) ", ..." else "")
}

read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  d <- haven::read_xpt(file)
  names(d) <- toupper(names(d))
  absent <- setdiff(required, names(d))
  if (length(absent) > 0) {
    stop(file, " lacks required variable(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }
  d <- haven::zap_formats(haven::zap_label(d))
  # Remove trailing blanks only; blank text becomes missing
  for (v in names(d)) {
    if (is.character(d[[v]])) {
      x <- trimws(d[[v]], which = "right")
      x[!is.na(x) & x == ""] <- NA_character_
      d[[v]] <- x
    }
  }
  d
}

check_values <- function(d, var, allowed, file, allow_missing = FALSE) {
  x <- d[[var]]
  bad <- !(x %in% allowed)
  if (allow_missing) bad <- bad & !is.na(x)
  if (any(bad)) {
    vals <- unique(ifelse(is.na(x[bad]), "<missing>", as.character(x[bad])))
    warn(file, ": ", var, " has ", sum(bad),
         " record(s) with value(s) not in the specification: ",
         paste(vals, collapse = "; "))
  }
  invisible(NULL)
}

check_arm_code <- function(d, var, code_var, file) {
  if (!code_var %in% names(d)) return(invisible(NULL))
  expected <- arm_codes[match(d[[var]], arms)]
  bad <- !is.na(expected) & !(as.numeric(d[[code_var]]) == expected) %in% TRUE
  if (any(bad)) {
    warn(file, ": ", code_var, " does not agree with ", var, " in ",
         sum(bad), " record(s). ", var, " is used.")
  }
  invisible(NULL)
}

# Dates on one scale (SAS days), whether or not haven converted them to Date
sas_day <- function(x) {
  if (inherits(x, "Date")) {
    as.numeric(x) - as.numeric(as.Date("1960-01-01"))
  } else {
    as.numeric(x)
  }
}

# ---- Read data ---------------------------------------------------------------
adsl <- read_adam("adsl.xpt", c("USUBJID", "TRT01A", "SAFFL", "TRTSDT"))
adae <- read_adam("adae.xpt", c("USUBJID", "TRTA", "AEBODSYS", "AEDECOD",
                                "AESER", "TRTEMFL", "ASTDT", "TRTSDT"))

# ---- ADSL checks and safety population ---------------------------------------
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("adsl.xpt: more than one record for subject(s) ",
       show_ids(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". Only the first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
check_values(adsl, "SAFFL", c("Y", "N"), "adsl.xpt")
check_values(adsl, "TRT01A", arms, "adsl.xpt")
check_arm_code(adsl, "TRT01A", "TRT01AN", "adsl.xpt")

if ("TRT01P" %in% names(adsl)) {
  bad <- !(adsl$TRT01A == adsl$TRT01P) %in% TRUE
  if (any(bad)) {
    warn("adsl.xpt: TRT01A differs from TRT01P for ", sum(bad),
         " subject(s), but the specification says they are equal. TRT01A is used.")
  }
}

bad <- adsl$SAFFL %in% "Y" & is.na(adsl$TRTSDT)
if (any(bad)) {
  warn("adsl.xpt: SAFFL is Y but TRTSDT is missing for subject(s) ",
       show_ids(adsl$USUBJID[bad]), ". SAFFL is used as given.")
}

bad <- adsl$SAFFL %in% "Y" & !(adsl$TRT01A %in% arms)
if (any(bad)) {
  warn("adsl.xpt: safety subject(s) without a valid TRT01A are excluded: ",
       show_ids(adsl$USUBJID[bad]))
}

adsl_saf <- adsl |>
  dplyr::filter(SAFFL %in% "Y", TRT01A %in% arms) |>
  dplyr::mutate(TRT01A = factor(TRT01A, levels = arms)) |>
  dplyr::select(USUBJID, TRT01A)

if (any(table(adsl_saf$TRT01A) == 0)) {
  stop("At least one treatment group has no safety subjects in adsl.xpt.",
       call. = FALSE)
}

# ---- ADAE checks ---------------------------------------------------------------
check_values(adae, "TRTEMFL", c("Y", "N"), "adae.xpt")
check_values(adae, "AESER", c("Y", "N"), "adae.xpt")
check_values(adae, "TRTA", arms, "adae.xpt")
check_arm_code(adae, "TRTA", "TRTAN", "adae.xpt")
if ("SAFFL" %in% names(adae)) {
  check_values(adae, "SAFFL", c("Y", "N"), "adae.xpt")
}

idx <- match(adae$USUBJID, adsl$USUBJID)

bad <- is.na(idx)
if (any(bad)) {
  warn("adae.xpt: ", sum(bad), " record(s) for subject(s) not in adsl.xpt: ",
       show_ids(adae$USUBJID[bad]), ". These records are excluded.")
}

bad <- !is.na(idx) & !(adae$TRTA == adsl$TRT01A[idx]) %in% TRUE
if (any(bad)) {
  warn("adae.xpt: TRTA differs from ADSL.TRT01A in ", sum(bad),
       " record(s), subject(s) ", show_ids(adae$USUBJID[bad]),
       ". ADSL.TRT01A is used.")
}

if ("SAFFL" %in% names(adae)) {
  bad <- !is.na(idx) & !(adae$SAFFL == adsl$SAFFL[idx]) %in% TRUE
  if (any(bad)) {
    warn("adae.xpt: SAFFL differs from ADSL.SAFFL in ", sum(bad),
         " record(s). ADSL.SAFFL is used.")
  }
}

adae_trtsdt <- sas_day(adae$TRTSDT)
adae_astdt  <- sas_day(adae$ASTDT)
adsl_trtsdt <- sas_day(adsl$TRTSDT)[idx]

bad <- !is.na(idx) &
  !(adae_trtsdt == adsl_trtsdt | (is.na(adae_trtsdt) & is.na(adsl_trtsdt))) %in% TRUE
if (any(bad)) {
  warn("adae.xpt: TRTSDT differs from ADSL.TRTSDT in ", sum(bad), " record(s).")
}

# TRTEMFL against its definition: ASTDT >= TRTSDT > missing
expected_te <- ifelse((adae_astdt >= adae_trtsdt) %in% TRUE, "Y", "N")
bad <- !(adae$TRTEMFL == expected_te) %in% TRUE
if (any(bad)) {
  warn("adae.xpt: TRTEMFL does not agree with ASTDT >= TRTSDT in ", sum(bad),
       " record(s), of which ", sum(bad & adae$AESER %in% "Y"),
       " serious. TRTEMFL is used as given.")
}

bad <- adae$AESER %in% "Y" & is.na(adae_astdt)
if (any(bad)) {
  warn("adae.xpt: ", sum(bad), " serious record(s) have a missing ASTDT, subject(s) ",
       show_ids(adae$USUBJID[bad]), ". TRTEMFL is used as given.")
}

# Seriousness criteria against AESER
crit_vars <- intersect(c("AESCAN", "AESCONG", "AESDISAB", "AESDTH",
                         "AESHOSP", "AESLIFE", "AESOD"), names(adae))
if (length(crit_vars) > 0) {
  for (v in crit_vars) {
    check_values(adae, v, c("Y", "N"), "adae.xpt", allow_missing = TRUE)
  }
  any_crit <- Reduce(`|`, lapply(crit_vars, function(v) adae[[v]] %in% "Y"))
  bad <- any_crit & !(adae$AESER %in% "Y")
  if (any(bad)) {
    warn("adae.xpt: ", sum(bad), " record(s) have a seriousness criterion of Y ",
         "but AESER is not Y, subject(s) ", show_ids(adae$USUBJID[bad]),
         ". AESER is used as given.")
  }
  bad <- !any_crit & adae$AESER %in% "Y"
  if (any(bad)) {
    warn("adae.xpt: ", sum(bad), " record(s) have AESER of Y but no seriousness ",
         "criterion of Y, subject(s) ", show_ids(adae$USUBJID[bad]),
         ". AESER is used as given.")
  }
}

if ("AESEQ" %in% names(adae)) {
  dup <- duplicated(adae[c("USUBJID", "AESEQ")])
  if (any(dup)) {
    warn("adae.xpt: ", sum(dup), " record(s) repeat a USUBJID/AESEQ key, subject(s) ",
         show_ids(adae$USUBJID[dup]), ". All records are counted as events.")
  }
}

# ---- Serious treatment emergent events in the safety population ---------------
sae_all <- adae |>
  dplyr::filter(TRTEMFL %in% "Y", AESER %in% "Y")

not_saf <- sae_all$USUBJID %in% adsl$USUBJID &
  !(sae_all$USUBJID %in% adsl_saf$USUBJID)
if (any(not_saf)) {
  warn("adae.xpt: ", sum(not_saf), " serious treatment emergent record(s) belong to ",
       "subject(s) outside the safety population and are excluded: ",
       show_ids(sae_all$USUBJID[not_saf]))
}

sae <- sae_all |>
  dplyr::filter(USUBJID %in% adsl_saf$USUBJID)
sae$TRT01A <- adsl_saf$TRT01A[match(sae$USUBJID, adsl_saf$USUBJID)]
sae$ANYSAE <- rep(any_label, nrow(sae))

for (v in c("AEBODSYS", "AEDECOD")) {
  bad <- is.na(sae[[v]])
  if (any(bad)) {
    warn("adae.xpt: ", v, " is missing in ", sum(bad),
         " serious treatment emergent record(s), subject(s) ",
         show_ids(sae$USUBJID[bad]), ". They are shown as UNCODED.")
    sae[[v]][bad] <- "UNCODED"
  }
}

if ("AESOC" %in% names(sae)) {
  bad <- !(sae$AEBODSYS == sae$AESOC) %in% TRUE
  if (any(bad)) {
    warn("adae.xpt: AEBODSYS differs from AESOC in ", sum(bad),
         " serious treatment emergent record(s). AEBODSYS is used.")
  }
}

# First-occurrence flags in ADAE as an independent check of subject counts
occ_flags <- list(AOCC02FL = "USUBJID",
                  AOCC03FL = c("USUBJID", "AEBODSYS"),
                  AOCC04FL = c("USUBJID", "AEBODSYS", "AEDECOD"))
for (f in names(occ_flags)) {
  if (f %in% names(sae)) {
    n_flag <- sum(sae[[f]] %in% "Y")
    n_data <- nrow(unique(sae[occ_flags[[f]]]))
    if (n_flag != n_data) {
      warn("adae.xpt: ", f, " flags ", n_flag, " record(s), but the data give ",
           n_data, " first occurrence(s). Counts are taken from the records.")
    }
  }
}

if (nrow(sae) == 0) {
  warn("adae.xpt: no serious treatment emergent events in the safety population. ",
       "Only the ", any_label, " row is created.")
}

# ---- Helpers: read values from ARD objects -------------------------------------
# Level of variable v on each ARD row, wherever cards stores it
ard_level <- function(ard, v) {
  out <- rep(NA_character_, nrow(ard))
  for (nm in grep("^(group[0-9]+|variable)$", names(ard), value = TRUE)) {
    hit <- which(ard[[nm]] %in% v)
    if (length(hit) > 0) {
      out[hit] <- vapply(
        ard[[paste0(nm, "_level")]][hit],
        function(x) if (length(x) == 0) NA_character_ else as.character(x)[1],
        character(1)
      )
    }
  }
  out
}

ard_stat <- function(ard, by_var, vars, stat, new_name) {
  ard <- dplyr::filter(ard, .data$stat_name %in% stat)
  out <- data.frame(arm = ard_level(ard, by_var))
  for (v in vars) out[[v]] <- ard_level(ard, v)
  out[[new_name]] <- vapply(
    ard$stat,
    function(x) if (length(x) == 0) NA_real_ else as.numeric(x)[1],
    numeric(1)
  )
  out
}

# ---- Column header N -------------------------------------------------------------
# ard_categorical() was renamed ard_tabulate() in newer cards versions
tabulate_fun <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}
ard_pop <- tabulate_fun(adsl_saf, variables = "TRT01A")
pop_n   <- ard_stat(ard_pop, "TRT01A", character(0), "n", "N")
pop_n   <- pop_n$N[match(arms, pop_n$arm)]
if (anyNA(pop_n) || sum(pop_n) != nrow(adsl_saf)) {
  stop("Header counts could not be read from the cards result.", call. = FALSE)
}

# ---- Subject and event counts by level --------------------------------------------
count_level <- function(vars) {
  subj <- sae |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c("USUBJID", "TRT01A", vars))))
  events <- sae |>
    dplyr::select(dplyr::all_of(c("USUBJID", "TRT01A", vars)))

  ard_n <- cards::ard_hierarchical(
    data        = subj,
    variables   = dplyr::all_of(vars),
    by          = "TRT01A",
    id          = "USUBJID",
    denominator = adsl_saf
  )
  ard_e <- cards::ard_hierarchical_count(
    data      = events,
    variables = dplyr::all_of(vars),
    by        = "TRT01A"
  )

  # Every observed term crossed with every arm; absent combinations are zero
  terms <- dplyr::distinct(sae, dplyr::across(dplyr::all_of(vars)))
  keys  <- c("arm", vars)
  res <- tidyr::crossing(terms, arm = arms) |>
    dplyr::left_join(ard_stat(ard_n, "TRT01A", vars, "n", "n"), by = keys) |>
    dplyr::left_join(ard_stat(ard_n, "TRT01A", vars, "p", "p"), by = keys) |>
    dplyr::left_join(ard_stat(ard_e, "TRT01A", vars, "n", "events"), by = keys) |>
    dplyr::mutate(
      n      = dplyr::coalesce(n, 0),
      p      = dplyr::coalesce(p, 0),
      events = dplyr::coalesce(events, 0)
    )

  # Guard against a changed ARD layout producing false zeros
  if (nrow(res) != nrow(terms) * length(arms) ||
      sum(res$n) != nrow(subj) || sum(res$events) != nrow(sae)) {
    stop("Counts from cards do not reconcile with the input records for: ",
         paste(vars, collapse = " / "), call. = FALSE)
  }
  res
}

# ---- Fisher's exact test, placebo versus one active group ---------------------------
fisher_p <- function(ids, active) {
  d <- adsl_saf |>
    dplyr::filter(TRT01A %in% c(placebo, active)) |>
    dplyr::mutate(
      TRT01A = factor(as.character(TRT01A), levels = c(placebo, active)),
      EVENT  = factor(ifelse(USUBJID %in% ids, "Y", "N"), levels = c("N", "Y"))
    )
  if (!any(d$EVENT == "Y")) return(NA_real_)   # both groups 0: blank

  ard <- cardx::ard_stats_fisher_test(d, by = "TRT01A", variables = "EVENT")
  p   <- ard$stat[ard$stat_name %in% "p.value"]
  if (length(p) != 1 || length(p[[1]]) != 1) {
    stop("Fisher's exact test returned no p-value for placebo versus ", active,
         call. = FALSE)
  }
  as.numeric(p[[1]])
}

# ---- Display formats -------------------------------------------------------------------
round_half_up <- function(x, digits) {
  floor(x * 10^digits + 0.5 + 1e-8) / 10^digits
}
fmt_int <- function(x) sprintf("%d", as.integer(round(x)))
fmt_pct <- function(p) sprintf("%.1f", round_half_up(100 * p, 1))
fmt_p <- function(p) {
  if (p > 0.99) return(">0.99")
  paste0(sprintf("%.3f", round_half_up(p, 3)), if (p < 0.15) "*" else "")
}

# ---- Output row builders ------------------------------------------------------------------
out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value)
}

term_rows <- function(row_id, section, label, counts, ids) {
  rows <- list()
  for (a in arms) {
    x <- counts[counts$arm == a, ]
    rows[[length(rows) + 1]] <-
      out_row(row_id, section, label, a, "n", fmt_int(x$n))
    if (x$n > 0) {
      rows[[length(rows) + 1]] <-
        out_row(row_id, section, label, a, "pct", fmt_pct(x$p))
      rows[[length(rows) + 1]] <-
        out_row(row_id, section, label, a, "events", fmt_int(x$events))
    }
  }
  for (a in c(low_dose, high_dose)) {
    p <- fisher_p(ids, a)
    if (!is.na(p)) {
      rows[[length(rows) + 1]] <-
        out_row(row_id, section, label, a, "pvalue", fmt_p(p))
    }
  }
  dplyr::bind_rows(rows)
}

# ---- Assemble the table in shell order -------------------------------------------------------
out <- list(
  out_row("population", "Title", "", "", "text", txt_population),
  out_row("title", "Title", "", "", "text", txt_title),
  out_row("pop_n", "Population", "N", arms, "denom", fmt_int(pop_n))
)

if (nrow(sae) == 0) {
  zero <- data.frame(arm = arms, n = 0, p = 0, events = 0)
  out[[length(out) + 1]] <-
    term_rows("any", any_label, any_label, zero, character(0))
} else {
  cnt_any <- count_level("ANYSAE")
  cnt_soc <- count_level("AEBODSYS")
  cnt_pt  <- count_level(c("AEBODSYS", "AEDECOD"))

  out[[length(out) + 1]] <-
    term_rows("any", any_label, any_label, cnt_any, unique(sae$USUBJID))

  # Organ classes: alphabetical (radix gives a locale-independent order)
  socs <- sort(unique(sae$AEBODSYS), method = "radix")

  for (s in socs) {
    in_soc <- sae$AEBODSYS == s
    out[[length(out) + 1]] <-
      term_rows(s, s, s, cnt_soc[cnt_soc$AEBODSYS == s, ],
                unique(sae$USUBJID[in_soc]))

    # Preferred terms: descending High Dose n, then Low Dose n, then name
    soc_pt <- cnt_pt[cnt_pt$AEBODSYS == s, ]
    pts    <- unique(soc_pt$AEDECOD)
    n_in   <- function(a) {
      x <- soc_pt[soc_pt$arm == a, ]
      x$n[match(pts, x$AEDECOD)]
    }
    pts <- pts[order(-n_in(high_dose), -n_in(low_dose), pts, method = "radix")]

    for (pt in pts) {
      out[[length(out) + 1]] <-
        term_rows(paste(s, pt, sep = " | "), s, pt,
                  soc_pt[soc_pt$AEDECOD == pt, ],
                  unique(sae$USUBJID[in_soc & sae$AEDECOD == pt]))
    }
  }
}

out[[length(out) + 1]] <-
  out_row(paste0("footnote_", seq_along(txt_footnotes)), "Footnote", "", "",
          "text", txt_footnotes)

final <- dplyr::bind_rows(out)
final[] <- lapply(final, as.character)

# ---- Write output -------------------------------------------------------------------------------
utils::write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
                 fileEncoding = "UTF-8")
```

## Assumptions

I have not run this script, because I have no access to the data.

1. **Treatment emergent:** I use `TRTEMFL = "Y"`, which matches the shell footnote (start on or after the start of treatment). The SAP's wider definition, which adds events that worsen or recur, is not applied because the shell comes first.
2. **Serious events:** I use `AESER = "Y"` as given. Disagreement with the seriousness criteria only triggers a warning.
3. **Treatment group and population:** Both come from ADSL (`TRT01A`, `SAFFL = "Y"`) for numerators and denominators. Differences in ADAE trigger a warning.
4. **Organ class variable:** I use `AEBODSYS`, not `AESOC`, because the occurrence flags in the specification are built on it.
5. **Rows shown:** Only organ classes and preferred terms with at least one serious treatment emergent event in any group appear.
6. **Remaining ties:** Preferred terms tied on both High Dose and Low Dose counts are sorted alphabetically.
7. **P-value display:** The `<0.15` and `>0.99` rules use the unrounded p-value, so a value such as 0.1497 would show as `0.150*`. The shell has no rule for very small values, so a p-value below 0.0005 would show as `0.000*`.
8. **P-value tests:** Tests are two-sided on the number of subjects, with no multiplicity adjustment. The 0.15 asterisk threshold comes from the shell, not the SAP's 0.05 level.
9. **Missing coded terms:** Events with no organ class or preferred term are kept, shown as `UNCODED`, and trigger a warning.
10. **Duplicate records:** Repeated `USUBJID`/`AESEQ` keys in ADAE trigger a warning, and all records are counted as events. For duplicate subjects in ADSL, only the first record is kept.
11. **Title rows:** The `title` row holds only the descriptive title. "Table 14-5.02" and the protocol line are left out because the specification has no `row_id` for them.
