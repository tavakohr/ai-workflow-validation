```r
# Table 14-5.02  Incidence of Treatment Emergent Serious Adverse Events
# Study CDISCPILOT01, Safety population
# Input : adsl.xpt, adae.xpt (working directory)
# Output: draft_output.csv   (working directory)

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1)

table_id <- "t14-5-02"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_code <- c(0, 54, 81)
pbo      <- arms[1]
low      <- arms[2]
high     <- arms[3]

# ---- Helpers ---------------------------------------------------------------

# Character value with missing as "" and outer blanks removed
clean <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  trimws(x)
}

need_vars <- function(df, vars, name) {
  miss <- setdiff(vars, names(df))
  if (length(miss) > 0) {
    stop(name, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
}

warn_if <- function(bad, msg) {
  k <- sum(bad, na.rm = TRUE)
  if (k > 0) warning(msg, " [", k, " record(s)]", call. = FALSE)
}

# Warn about values that are not in the documented value list
check_values <- function(x, allowed, name) {
  bad <- !(x %in% allowed)
  if (any(bad)) {
    vals <- unique(x[bad])
    vals[vals == ""] <- "<blank>"
    warning(name, " has value(s) outside the specification: ",
            paste(vals, collapse = "; "), " [", sum(bad), " record(s)]",
            call. = FALSE)
  }
}

# Percentage, one decimal, round half up (whole-number arithmetic)
fmt_pct <- function(n, N) {
  sprintf("%.1f", ((2000 * n + N) %/% (2 * N)) / 10)
}

# P-value, three decimals; thresholds use the unrounded value
fmt_p <- function(p) {
  if (p > 0.99) return(">0.99")
  txt <- if (p < 0.001) {
    "<0.001"
  } else {
    sprintf("%.3f", floor(p * 1000 + 0.5 + 1e-9) / 1000)
  }
  if (p < 0.15) paste0(txt, "*") else txt
}

out_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value), stringsAsFactors = FALSE)
}

# ---- Read data -------------------------------------------------------------

adsl <- as.data.frame(zap_labels(read_xpt("adsl.xpt")))
adae <- as.data.frame(zap_labels(read_xpt("adae.xpt")))
names(adsl) <- toupper(names(adsl))
names(adae) <- toupper(names(adae))

need_vars(adsl, c("USUBJID", "TRT01A", "TRT01AN", "SAFFL", "TRTSDT"), "ADSL")
need_vars(adae, c("USUBJID", "TRTA", "TRTAN", "SAFFL", "ASTDT", "TRTEMFL",
                  "AESER", "AEBODSYS", "AEDECOD", "AESEQ"), "ADAE")

# ---- ADSL checks and denominators ------------------------------------------

for (v in c("USUBJID", "TRT01A", "SAFFL")) adsl[[v]] <- clean(adsl[[v]])

check_values(adsl$SAFFL, c("Y", "N"), "ADSL.SAFFL")
check_values(adsl$TRT01A, arms, "ADSL.TRT01A")
warn_if(adsl$TRT01A %in% arms &
          !(as.numeric(adsl$TRT01AN) == arm_code[match(adsl$TRT01A, arms)]) %in% TRUE,
        "ADSL.TRT01AN does not agree with TRT01A; TRT01A is used")
warn_if(adsl$USUBJID == "", "ADSL has blank USUBJID")
if (anyDuplicated(adsl$USUBJID) > 0) {
  warn_if(duplicated(adsl$USUBJID),
          "ADSL has more than one record per subject; the first record is used")
  adsl <- adsl[!duplicated(adsl$USUBJID), ]
}
warn_if(adsl$SAFFL == "Y" & is.na(adsl$TRTSDT),
        "ADSL has safety subjects with a missing TRTSDT")
warn_if(adsl$SAFFL == "Y" & !(adsl$TRT01A %in% arms),
        "Safety subjects without a valid TRT01A are left out of the table")

safety <- adsl %>%
  filter(SAFFL == "Y", TRT01A %in% arms) %>%
  transmute(USUBJID, ARM_SL = TRT01A, TRTSDT_SL = as.numeric(TRTSDT))

N <- vapply(arms, function(a) sum(safety$ARM_SL == a), numeric(1))
if (any(N == 0)) {
  stop("No safety subjects in: ", paste(arms[N == 0], collapse = ", "),
       call. = FALSE)
}

# ---- ADAE checks -----------------------------------------------------------

for (v in c("USUBJID", "TRTA", "SAFFL", "TRTEMFL", "AESER")) {
  adae[[v]] <- clean(adae[[v]])
}
# Terms are kept as they are in the data
for (v in c("AEBODSYS", "AEDECOD")) {
  adae[[v]] <- as.character(adae[[v]])
  adae[[v]][is.na(adae[[v]])] <- ""
}

check_values(adae$TRTA, arms, "ADAE.TRTA")
check_values(adae$SAFFL, c("Y", "N"), "ADAE.SAFFL")
check_values(adae$TRTEMFL, c("Y", "N"), "ADAE.TRTEMFL")
check_values(adae$AESER, c("Y", "N"), "ADAE.AESER")
warn_if(adae$TRTA %in% arms &
          !(as.numeric(adae$TRTAN) == arm_code[match(adae$TRTA, arms)]) %in% TRUE,
        "ADAE.TRTAN does not agree with TRTA")
warn_if(!(adae$USUBJID %in% adsl$USUBJID),
        "ADAE has subjects that are not in ADSL; their events are left out")
warn_if(duplicated(adae[c("USUBJID", "AESEQ")]),
        "ADAE has duplicate USUBJID/AESEQ records; all records are counted")

sl <- match(adae$USUBJID, adsl$USUBJID)
warn_if(!is.na(sl) & adae$TRTA != adsl$TRT01A[sl],
        "ADAE.TRTA differs from ADSL.TRT01A; ADSL.TRT01A is used")
warn_if(!is.na(sl) & adae$SAFFL != adsl$SAFFL[sl],
        "ADAE.SAFFL differs from ADSL.SAFFL; ADSL.SAFFL is used")

# Treatment emergent flag against the dates
astdt   <- as.numeric(adae$ASTDT)
trtsdt  <- as.numeric(adsl$TRTSDT)[sl]
te_date <- !is.na(astdt) & !is.na(trtsdt) & astdt >= trtsdt
warn_if(is.na(astdt), "ADAE.ASTDT is missing")
warn_if(!is.na(sl) & (adae$TRTEMFL == "Y") != te_date,
        "ADAE.TRTEMFL does not agree with ASTDT >= TRTSDT; TRTEMFL is used")

# Seriousness criteria against AESER
crit <- intersect(c("AESCAN", "AESCONG", "AESDISAB", "AESDTH", "AESHOSP",
                    "AESLIFE", "AESOD"), names(adae))
any_crit <- rep(FALSE, nrow(adae))
for (v in crit) {
  x <- clean(adae[[v]])
  check_values(x, c("Y", "N"), paste0("ADAE.", v))
  any_crit <- any_crit | x == "Y"
}
if ("AEOUT" %in% names(adae)) {
  any_crit <- any_crit | clean(adae$AEOUT) == "FATAL"
}
warn_if(any_crit & adae$AESER != "Y",
        paste("ADAE has events with a seriousness criterion or fatal outcome",
              "but AESER is not Y; AESER is used, so they are left out"))

# ---- Select treatment emergent serious events ------------------------------

sae <- adae %>%
  filter(TRTEMFL == "Y", AESER == "Y") %>%
  inner_join(safety, by = "USUBJID")

if (nrow(sae) == 0) {
  warning("No treatment emergent serious adverse events were found",
          call. = FALSE)
}

if ("AESOC" %in% names(sae)) {
  warn_if(clean(sae$AESOC) != clean(sae$AEBODSYS),
          "AESOC differs from AEBODSYS for serious events; AEBODSYS is used")
}
for (v in c("AEBODSYS", "AEDECOD")) {
  warn_if(clean(sae[[v]]) == "",
          paste0("ADAE.", v, " is blank for serious events; shown as UNCODED"))
  sae[[v]][clean(sae[[v]]) == ""] <- "UNCODED"
  u <- unique(sae[[v]])
  if (length(unique(toupper(trimws(u)))) < length(u)) {
    warning("ADAE.", v, " has terms that differ only in case or blanks; ",
            "they are shown as separate rows", call. = FALSE)
  }
}

# First-occurrence flags against the derived subject counts
flag_keys <- list(AOCC02FL = "USUBJID",
                  AOCC03FL = c("USUBJID", "AEBODSYS"),
                  AOCC04FL = c("USUBJID", "AEBODSYS", "AEDECOD"))
for (f in intersect(names(flag_keys), names(sae))) {
  n_flag <- sum(clean(sae[[f]]) == "Y")
  n_calc <- nrow(unique(sae[flag_keys[[f]]]))
  if (n_flag != n_calc) {
    warning("ADAE.", f, " marks ", n_flag, " record(s) but ", n_calc,
            " first occurrence(s) were derived; the derived count is used",
            call. = FALSE)
  }
}

# ---- Table rows ------------------------------------------------------------

n_subj <- function(d, a) length(unique(d$USUBJID[d$ARM_SL == a]))

make_rows <- function(d, row_id, section, label) {
  n  <- vapply(arms, function(a) n_subj(d, a), numeric(1))
  ev <- vapply(arms, function(a) sum(d$ARM_SL == a), numeric(1))
  res <- list()
  for (a in arms) {
    res[[length(res) + 1]] <- out_row(row_id, section, label, a, "n", n[[a]])
    if (n[[a]] > 0) {
      res[[length(res) + 1]] <-
        out_row(row_id, section, label, a, "pct", fmt_pct(n[[a]], N[[a]]))
      res[[length(res) + 1]] <-
        out_row(row_id, section, label, a, "events", ev[[a]])
    }
  }
  for (a in c(low, high)) {
    if (n[[pbo]] + n[[a]] > 0) {
      m <- matrix(c(n[[pbo]], N[[pbo]] - n[[pbo]],
                    n[[a]],   N[[a]]   - n[[a]]), nrow = 2)
      p <- fisher.test(m, alternative = "two.sided")$p.value
      res[[length(res) + 1]] <-
        out_row(row_id, section, label, a, "pvalue", fmt_p(p))
    }
  }
  bind_rows(res)
}

rows <- list(
  out_row("population", "Title", "", "", "text", "Population: Safety"),
  out_row("title", "Title", "", "", "text",
          paste("Incidence of Treatment Emergent Serious Adverse Events",
                "by Treatment Group"))
)
for (a in arms) {
  rows[[length(rows) + 1]] <-
    out_row("pop_n", "Population", "N", a, "denom", N[[a]])
}

any_lab <- "ANY BODY SYSTEM"
rows[[length(rows) + 1]] <- make_rows(sae, "any", any_lab, any_lab)

# Radix sort gives the same alphabetical order in every locale
for (soc in sort(unique(sae$AEBODSYS), method = "radix")) {
  d_soc <- sae[sae$AEBODSYS == soc, ]
  rows[[length(rows) + 1]] <- make_rows(d_soc, soc, soc, soc)

  pts    <- sort(unique(d_soc$AEDECOD), method = "radix")
  n_high <- vapply(pts, function(p) n_subj(d_soc[d_soc$AEDECOD == p, ], high),
                   numeric(1))
  n_low  <- vapply(pts, function(p) n_subj(d_soc[d_soc$AEDECOD == p, ], low),
                   numeric(1))
  # Remaining ties stay alphabetical
  pts <- pts[order(-n_high, -n_low, seq_along(pts))]

  for (pt in pts) {
    rows[[length(rows) + 1]] <-
      make_rows(d_soc[d_soc$AEDECOD == pt, ], paste(soc, pt, sep = " | "),
                soc, pt)
  }
}

footnotes <- c(
  "Treatment emergent events are defined as events which start on or after the start of treatment.",
  "Adverse events are coded using MedDRA.",
  "Percentages are based on the number of subjects in the safety population within each treatment group.",
  "P-values are based on Fisher's Exact test for the comparison of placebo versus each active treatment group. An asterisk is appended to p-values that are less than 0.15.",
  "The column [AE] represents the total number of times an event was recorded."
)
for (i in seq_along(footnotes)) {
  rows[[length(rows) + 1]] <-
    out_row(paste0("footnote_", i), "Footnote", "", "", "text", footnotes[i])
}

# ---- Write output ----------------------------------------------------------

final <- bind_rows(rows)
write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

I have not run the script, because I do not have the data.

1. **Treatment emergent:** I use `TRTEMFL = "Y"`, which matches the shell footnote (start on or after the start of treatment). The SAP also counts events that worsen or recur after first dose, but the shell comes first. The script warns if the flag and the dates disagree.
2. **Serious:** I use `AESER = "Y"` only. Events with a seriousness criterion or a fatal outcome but without `AESER = "Y"` are left out, with a warning.
3. **Population and arm:** Both come from ADSL (`SAFFL = "Y"` and `TRT01A`). Differences in ADAE cause a warning, and ADSL is used.
4. **Organ class:** I use `AEBODSYS`, because the occurrence flags in the specification are based on it. The script warns if `AESOC` differs.
5. **Remaining ties:** Preferred terms that are tied on both High Dose and Low Dose counts are in alphabetical order.
6. **P-values:** Fisher's exact test is two-sided and uses the safety N as the denominator. The 0.15 and 0.99 limits are applied to the unrounded p-value.
7. **Very small p-values:** The shell gives no rule for values below 0.001, so they are shown as `<0.001*`.
8. **Zero counts:** A count of 0 gives only an `n` row with the value 0. No `pct` or `events` row is written.
9. **Title row:** The `title` value is the descriptive title only, without "Table 14-5.02".
10. **Blank terms:** A serious event with a blank organ class or preferred term is counted and shown as `UNCODED`, with a warning.
11. **Duplicates:** Repeated `USUBJID`/`AESEQ` records in ADAE are all counted as events, with a warning. For repeated subjects in ADSL, the first record is used, with a warning.
