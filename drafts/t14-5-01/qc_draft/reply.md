```r
# Table 14-5.01: Incidence of Treatment Emergent Adverse Events by Treatment Group
# Study: CDISCPILOT01   Population: Safety
# Input : adsl.xpt, adae.xpt (working directory)
# Output: draft_output.csv   (working directory)

library(haven)

# ---------------------------------------------------------------------------
# Constants from the shell and specification
# ---------------------------------------------------------------------------
TABLE_ID  <- "t14-5-01"
ARMS      <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
ARM_CODES <- c(0, 54, 81)
PBO       <- ARMS[1]
ACTIVE    <- ARMS[2:3]
HIGH      <- ARMS[3]

POPULATION_TXT <- "Population: Safety"
TITLE_TXT <- "Incidence of Treatment Emergent Adverse Events by Treatment Group"
FOOTNOTES <- c(
  "Treatment emergent events are defined as events which start on or after the start of treatment.",
  "Adverse events are coded using MedDRA.",
  "Percentages are based on the number of subjects in the safety population within each treatment group.",
  "P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.",
  "The column [AE] represents the total number of times an event was recorded."
)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
warn <- function(...) warning(paste0(...), call. = FALSE, immediate. = TRUE)

# Character vector with missing values as ""
chr <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}

# Short list of values for warning messages
show_vals <- function(x, max_n = 10) {
  x <- unique(x)
  x[x == ""] <- "<missing>"
  out <- paste(head(x, max_n), collapse = "; ")
  if (length(x) > max_n) out <- paste0(out, "; ...")
  out
}

check_vars <- function(d, vars, name) {
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
}

check_values <- function(x, allowed, name) {
  bad <- !(x %in% allowed)
  if (any(bad)) {
    warn(name, ": ", sum(bad), " record(s) with value(s) outside the specification: ",
         show_vals(x[bad]))
  }
}

# Terms that differ only by case or spacing would be split over several rows
check_variants <- function(x, name) {
  u    <- unique(x[x != ""])
  norm <- toupper(trimws(gsub("[[:space:]]+", " ", u)))
  dup  <- norm %in% norm[duplicated(norm)]
  if (any(dup)) {
    warn(name, ": terms that differ only by case or spacing are kept as separate rows: ",
         show_vals(u[dup]))
  }
}

# Percentage, one decimal, round half up (integer arithmetic, so ties are exact)
fmt_pct <- function(n, N) {
  tenths <- (2000 * as.numeric(n) + as.numeric(N)) %/% (2 * as.numeric(N))
  sprintf("%.1f", tenths / 10)
}

# P-value, three decimals; thresholds are applied to the unrounded value
fmt_p <- function(p) {
  if (p > 0.99) return(">0.99")
  txt <- sprintf("%.3f", floor(p * 1000 + 0.5 + 1e-9) / 1000)
  if (p < 0.15) txt <- paste0(txt, "*")
  txt
}

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = TABLE_ID, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = as.character(value),
             stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------------------
# Read data
# ---------------------------------------------------------------------------
adsl <- as.data.frame(read_xpt("adsl.xpt"))
adae <- as.data.frame(read_xpt("adae.xpt"))
names(adsl) <- toupper(names(adsl))
names(adae) <- toupper(names(adae))

check_vars(adsl, c("STUDYID", "USUBJID", "TRT01P", "TRT01A", "TRT01AN",
                   "SAFFL", "TRTSDT"), "ADSL")
check_vars(adae, c("STUDYID", "USUBJID", "TRTA", "TRTAN", "SAFFL", "TRTSDT",
                   "ASTDT", "AEDECOD", "AEBODSYS", "AESEQ", "TRTEMFL"), "ADAE")

for (v in c("STUDYID", "USUBJID", "TRT01P", "TRT01A", "SAFFL")) adsl[[v]] <- chr(adsl[[v]])
for (v in c("STUDYID", "USUBJID", "TRTA", "SAFFL", "AEDECOD", "AEBODSYS", "TRTEMFL")) {
  adae[[v]] <- chr(adae[[v]])
}
adsl$TRTSDT <- as.numeric(adsl$TRTSDT)
adae$TRTSDT <- as.numeric(adae$TRTSDT)
adae$ASTDT  <- as.numeric(adae$ASTDT)

# ---------------------------------------------------------------------------
# ADSL checks
# ---------------------------------------------------------------------------
check_values(adsl$STUDYID, "CDISCPILOT01", "ADSL.STUDYID")
check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")

if (any(adsl$USUBJID == "")) {
  warn("ADSL: ", sum(adsl$USUBJID == ""), " record(s) with missing USUBJID.")
}
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn("ADSL: more than one record for subject(s): ",
       show_vals(adsl$USUBJID[duplicated(adsl$USUBJID)]),
       ". Only the first record is used.")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}

bad <- (adsl$SAFFL == "Y") & is.na(adsl$TRTSDT)
if (any(bad)) {
  warn("ADSL: SAFFL='Y' but TRTSDT is missing for: ", show_vals(adsl$USUBJID[bad]),
       ". SAFFL is used as is.")
}

safe <- adsl[adsl$SAFFL == "Y", ]

check_values(safe$TRT01A, ARMS, "ADSL.TRT01A (safety population)")
if (any(!(safe$TRT01A %in% ARMS))) {
  warn("ADSL: safety subjects with an unexpected TRT01A are left out of the table.")
}

bad <- safe$TRT01A %in% ARMS &
  !(as.numeric(safe$TRT01AN) %in% ARM_CODES &
      ARM_CODES[match(safe$TRT01A, ARMS)] == as.numeric(safe$TRT01AN))
bad[is.na(bad)] <- TRUE
if (any(bad)) {
  warn("ADSL: TRT01A and TRT01AN do not agree for: ", show_vals(safe$USUBJID[bad]),
       ". TRT01A is used.")
}

bad <- safe$TRT01A != safe$TRT01P
if (any(bad)) {
  warn("ADSL: TRT01A differs from TRT01P for: ", show_vals(safe$USUBJID[bad]),
       ". TRT01A is used.")
}

safe <- safe[safe$TRT01A %in% ARMS, ]

# Denominators
N <- vapply(ARMS, function(a) sum(safe$TRT01A == a), numeric(1))
if (any(N == 0)) {
  stop("No safety subjects in arm(s): ", paste(ARMS[N == 0], collapse = ", "),
       call. = FALSE)
}

# ---------------------------------------------------------------------------
# ADAE checks
# ---------------------------------------------------------------------------
check_values(adae$STUDYID, "CDISCPILOT01", "ADAE.STUDYID")
check_values(adae$SAFFL, c("Y", "N"), "ADAE.SAFFL")
check_values(adae$TRTEMFL, c("Y", "N"), "ADAE.TRTEMFL")
check_values(adae$TRTA, ARMS, "ADAE.TRTA")

bad <- adae$TRTA %in% ARMS &
  !(as.numeric(adae$TRTAN) %in% ARM_CODES &
      ARM_CODES[match(adae$TRTA, ARMS)] == as.numeric(adae$TRTAN))
bad[is.na(bad)] <- TRUE
if (any(bad)) {
  warn("ADAE: TRTA and TRTAN do not agree on ", sum(bad), " record(s).")
}

idx <- match(adae$USUBJID, adsl$USUBJID)
if (anyNA(idx)) {
  warn("ADAE: ", sum(is.na(idx)), " record(s) for subject(s) not in ADSL: ",
       show_vals(adae$USUBJID[is.na(idx)]), ". These records are left out.")
}

bad <- !is.na(idx) & adae$SAFFL != adsl$SAFFL[idx]
if (any(bad)) {
  warn("ADAE: SAFFL differs from ADSL for: ", show_vals(adae$USUBJID[bad]),
       ". ADSL.SAFFL is used.")
}

bad <- !is.na(idx) & adae$TRTA != adsl$TRT01A[idx]
if (any(bad)) {
  warn("ADAE: TRTA differs from ADSL.TRT01A for: ", show_vals(adae$USUBJID[bad]),
       ". ADSL.TRT01A is used.")
}

sdt_adsl <- adsl$TRTSDT[idx]
bad <- !is.na(idx) &
  (is.na(adae$TRTSDT) != is.na(sdt_adsl) |
     (!is.na(adae$TRTSDT) & !is.na(sdt_adsl) & adae$TRTSDT != sdt_adsl))
if (any(bad)) {
  warn("ADAE: TRTSDT differs from ADSL.TRTSDT for: ", show_vals(adae$USUBJID[bad]), ".")
}

# Treatment emergent flag against its documented derivation
te_dates <- !is.na(adae$ASTDT) & !is.na(adae$TRTSDT) & adae$ASTDT >= adae$TRTSDT
bad <- (adae$TRTEMFL == "Y") != te_dates
if (any(bad)) {
  warn("ADAE: TRTEMFL does not agree with ASTDT >= TRTSDT on ", sum(bad),
       " record(s), subject(s): ", show_vals(adae$USUBJID[bad]),
       ". TRTEMFL is used as is.")
}

key <- paste(adae$USUBJID, adae$AESEQ, sep = "|")
if (anyDuplicated(key) > 0) {
  warn("ADAE: ", sum(duplicated(key)),
       " record(s) repeat a USUBJID and AESEQ combination: ",
       show_vals(key[duplicated(key)]), ". All records are kept in the event counts.")
}

# ---------------------------------------------------------------------------
# Analysis records: treatment emergent events in the safety population
# ---------------------------------------------------------------------------
adae$ARM <- safe$TRT01A[match(adae$USUBJID, safe$USUBJID)]
te <- adae[!is.na(adae$ARM) & adae$TRTEMFL == "Y", ]

if (nrow(te) == 0) {
  warn("No treatment emergent adverse events were found in the safety population.")
}

if (any(te$AEBODSYS == "")) {
  warn("ADAE: ", sum(te$AEBODSYS == ""),
       " treatment emergent record(s) with missing AEBODSYS. ",
       "They are counted only in ANY BODY SYSTEM.")
}
if (any(te$AEBODSYS != "" & te$AEDECOD == "")) {
  warn("ADAE: ", sum(te$AEBODSYS != "" & te$AEDECOD == ""),
       " treatment emergent record(s) with missing AEDECOD. ",
       "They are counted in ANY BODY SYSTEM and the organ class, with no preferred term row.")
}
check_variants(te$AEBODSYS, "ADAE.AEBODSYS")
check_variants(te$AEDECOD, "ADAE.AEDECOD")

if ("AESOC" %in% names(te)) {
  bad <- chr(te$AESOC) != te$AEBODSYS
  if (any(bad)) {
    warn("ADAE: AESOC differs from AEBODSYS on ", sum(bad),
         " treatment emergent record(s). AEBODSYS is used.")
  }
}

# Cross-check of subject counts against the first-occurrence flags
check_flag <- function(flag, keys, what) {
  if (flag %in% names(te)) {
    n_flag <- sum(chr(te[[flag]]) == "Y")
    n_calc <- nrow(unique(te[, keys, drop = FALSE]))
    if (n_flag != n_calc) {
      warn("ADAE: ", flag, " marks ", n_flag, " record(s), but the data hold ",
           n_calc, " distinct ", what, ". Counts use distinct subjects, not the flag.")
    }
  }
}
check_flag("AOCCFL",  "USUBJID", "subjects")
check_flag("AOCCSFL", c("USUBJID", "AEBODSYS"), "subject and organ class pairs")
check_flag("AOCCPFL", c("USUBJID", "AEBODSYS", "AEDECOD"),
           "subject, organ class and preferred term combinations")

# ---------------------------------------------------------------------------
# Statistics for one table row
# ---------------------------------------------------------------------------
n_subj <- function(d, a) length(unique(d$USUBJID[d$ARM == a]))

table_row <- function(d, row_id, section, label) {
  n  <- vapply(ARMS, function(a) as.numeric(n_subj(d, a)), numeric(1))
  ev <- vapply(ARMS, function(a) as.numeric(sum(d$ARM == a)), numeric(1))
  out <- list()

  for (a in ARMS) {
    out[[length(out) + 1]] <- make_row(row_id, section, label, a, "n",
                                       sprintf("%.0f", n[[a]]))
    if (n[[a]] > 0) {
      out[[length(out) + 1]] <- make_row(row_id, section, label, a, "pct",
                                         fmt_pct(n[[a]], N[[a]]))
      out[[length(out) + 1]] <- make_row(row_id, section, label, a, "events",
                                         sprintf("%.0f", ev[[a]]))
    }
  }

  for (a in ACTIVE) {
    if (n[[PBO]] + n[[a]] > 0) {
      m <- matrix(c(n[[PBO]], N[[PBO]] - n[[PBO]],
                    n[[a]],   N[[a]]   - n[[a]]), nrow = 2)
      p <- fisher.test(m, alternative = "two.sided", conf.int = FALSE)$p.value
      out[[length(out) + 1]] <- make_row(row_id, section, label, a, "pvalue", fmt_p(p))
    }
  }
  do.call(rbind, out)
}

# ---------------------------------------------------------------------------
# Build the output in shell order
# ---------------------------------------------------------------------------
res <- list(
  make_row("population", "Title", "", "", "text", POPULATION_TXT),
  make_row("title", "Title", "", "", "text", TITLE_TXT)
)

for (a in ARMS) {
  res[[length(res) + 1]] <- make_row("pop_n", "Population", "N", a, "denom",
                                     sprintf("%.0f", N[[a]]))
}

res[[length(res) + 1]] <- table_row(te, "any", "ANY BODY SYSTEM", "ANY BODY SYSTEM")

# method = "radix" sorts in the C locale, so the order is the same on any machine
socs <- unique(te$AEBODSYS[te$AEBODSYS != ""])
socs <- socs[order(socs, method = "radix")]

for (s in socs) {
  d_soc <- te[te$AEBODSYS == s, ]
  res[[length(res) + 1]] <- table_row(d_soc, s, s, s)

  pts <- unique(d_soc$AEDECOD[d_soc$AEDECOD != ""])
  if (length(pts) == 0) next
  n_high <- vapply(pts, function(p) {
    as.numeric(n_subj(d_soc[d_soc$AEDECOD == p, ], HIGH))
  }, numeric(1))
  pts <- pts[order(-n_high, pts, method = "radix")]

  for (p in pts) {
    res[[length(res) + 1]] <- table_row(d_soc[d_soc$AEDECOD == p, ],
                                        paste(s, p, sep = " | "), s, p)
  }
}

for (i in seq_along(FOOTNOTES)) {
  res[[length(res) + 1]] <- make_row(paste0("footnote_", i), "Footnote", "", "",
                                     "text", FOOTNOTES[i])
}

final <- do.call(rbind, res)
rownames(final) <- NULL

dup <- duplicated(final[, c("row_id", "arm", "stat")])
if (any(dup)) {
  warn("Output: repeated row_id, arm and stat combination(s) for: ",
       show_vals(final$row_id[dup]))
}

write.csv(final, "draft_output.csv", row.names = FALSE, quote = TRUE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

1. **Treatment emergent definition:** I use `TRTEMFL = "Y"`, which matches the shell footnote (start on or after start of treatment). The SAP's wider definition, which adds events that worsen or recur, is not applied because the shell and specification take priority. The script warns if the flag disagrees with the dates.
2. **Population and arm:** The safety population is `ADSL.SAFFL = "Y"`, and the arm is `ADSL.TRT01A`. Both also apply to the adverse event records, so counts and denominators share one source.
3. **Organ class variable:** I use `AEBODSYS`, because the specification's occurrence flags are based on it. The script warns if `AESOC` differs.
4. **Rows shown:** Only organ classes and preferred terms with at least one treatment emergent event in any arm appear.
5. **Counts:** `n` counts distinct subjects, and `events` counts all treatment emergent records. Repeated records trigger a warning but are kept.
6. **P-value thresholds:** The `>0.99` and `< 0.15` rules use the unrounded p-value, so a value such as 0.1496 appears as `0.150*`.
7. **Very small p-values:** The shell has no "<0.001" format, so these appear as `0.000*`.
8. **P-value test and rounding:** Fisher's exact test is two-sided, per the SAP. P-values are rounded half up to three decimals, with no multiplicity adjustment.
9. **Missing terms:** Events with no organ class count only in ANY BODY SYSTEM. Events with no preferred term also count in their organ class but get no row of their own. Both cases trigger a warning.
10. **Term spelling:** Terms that differ only by case or spacing stay as separate rows, with a warning, because the specification asks for terms exactly as in the data.
11. **Title rows:** The `title` value is the descriptive title line only, without "Table 14-5.01". The `population` row comes first, as in the shell and the row list.
