```r
# =============================================================================
# Study:   CDISCPILOT01
# Table:   14-1.03  Summary of Number of Subjects By Site
# Input:   adsl.xpt          (working directory)
# Output:  draft_output.csv  (working directory)
# =============================================================================

library(haven)

options(warn = 1, stringsAsFactors = FALSE)

# ---- Constants taken from the shell and specification -----------------------

table_id   <- "t14-1-03"
study_id   <- "CDISCPILOT01"
arms       <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
total_arm  <- "Total"
pooled_id  <- "900"
min_per_arm <- 3    # SAP 7.1 pooling threshold

# Column name in the table -> ADSL flag (in shell order)
col_flags <- c(ITT = "ITTFL", Eff = "EFFFL", Com = "COMP24FL")

population_text <- "Population: All Subjects"
title_text      <- "Summary of Number of Subjects By Site"
footnote_text   <- paste0(
  "ITT: Number of subjects in the ITT population, ",
  "Eff: Number of subjects in the Efficacy population; ",
  "Com: Number of subjects completing Week 24."
)

# ---- Helpers ----------------------------------------------------------------

clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

show_vals <- function(x) {
  x <- sort(unique(x))
  x[x == ""] <- "<missing>"
  paste(x, collapse = ", ")
}

warn_data <- function(...) warning(paste0(...), call. = FALSE)

# Sort key: numeric order when every Id is numeric, otherwise text order
id_rank <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  u <- if (!anyNA(num)) {
    unique(x[order(num, x, method = "radix")])
  } else {
    sort(unique(x), method = "radix")
  }
  match(x, u)
}

# ---- Read data --------------------------------------------------------------

if (!file.exists("adsl.xpt")) {
  stop("adsl.xpt was not found in the working directory.", call. = FALSE)
}

adsl <- as.data.frame(haven::read_xpt("adsl.xpt"))
names(adsl) <- toupper(names(adsl))

required <- c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "ARM", "TRT01P",
              "TRT01PN", "SAFFL", unname(col_flags))
missing_vars <- setdiff(required, names(adsl))
if (length(missing_vars) > 0) {
  stop("adsl.xpt lacks required variable(s): ",
       paste(missing_vars, collapse = ", "), call. = FALSE)
}
if (nrow(adsl) == 0) stop("adsl.xpt has no records.", call. = FALSE)

adsl <- adsl[, required]
for (v in setdiff(required, "TRT01PN")) adsl[[v]] <- clean_chr(adsl[[v]])
adsl$TRT01PN <- suppressWarnings(as.numeric(adsl$TRT01PN))

# ---- Data checks ------------------------------------------------------------

# Study identifier
bad <- adsl$STUDYID != study_id
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a STUDYID other than ", study_id, ": ",
            show_vals(adsl$STUDYID[bad]), ". They are kept in the counts.")
}

# Subject identifier
bad <- adsl$USUBJID == ""
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a missing USUBJID. ",
            "Each is counted as a separate subject.")
  adsl$USUBJID[bad] <- paste0("<missing USUBJID, record ", which(bad), ">")
}
dup_ids <- unique(adsl$USUBJID[duplicated(adsl$USUBJID)])
if (length(dup_ids) > 0) {
  warn_data("ADSL should have one record per subject, but ", length(dup_ids),
            " subject(s) have more than one: ", show_vals(dup_ids),
            ". Distinct subjects are counted in each cell.")
}

# Planned treatment
bad <- !(adsl$TRT01P %in% arms)
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a TRT01P value that is not in the ",
            "specification: ", show_vals(adsl$TRT01P[bad]),
            ". They are excluded from every column, including Total.")
  adsl <- adsl[!bad, , drop = FALSE]
}
if (nrow(adsl) == 0) {
  stop("No records have a TRT01P value from the specification.", call. = FALSE)
}

empty_arms <- setdiff(arms, adsl$TRT01P)
if (length(empty_arms) > 0) {
  warn_data("No subjects found for treatment: ",
            paste(empty_arms, collapse = ", "), ". Counts are shown as 0.")
}

expected_code <- arm_codes[match(adsl$TRT01P, arms)]
bad <- is.na(adsl$TRT01PN) | adsl$TRT01PN != expected_code
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a TRT01PN that does not match TRT01P: ",
            show_vals(adsl$USUBJID[bad]), ". TRT01P is used.")
}

bad <- adsl$ARM != adsl$TRT01P
if (any(bad)) {
  warn_data(sum(bad), " record(s) have an ARM that differs from TRT01P: ",
            show_vals(adsl$USUBJID[bad]), ". TRT01P is used.")
}

# Flags: only Y and N are allowed
for (f in c("SAFFL", unname(col_flags))) {
  bad <- !(adsl[[f]] %in% c("Y", "N"))
  if (any(bad)) {
    warn_data(sum(bad), " record(s) have a ", f, " value other than Y or N: ",
              show_vals(adsl[[f]][bad]), ". They are not counted as Y.")
  }
}

# Consistency between flags
bad <- adsl$ITTFL != "Y"
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a planned treatment but ITTFL is not Y: ",
            show_vals(adsl$USUBJID[bad]),
            ". They are in the header N but not in the ITT column.")
}
bad <- adsl$EFFFL == "Y" & (adsl$SAFFL != "Y" | adsl$ITTFL != "Y")
if (any(bad)) {
  warn_data(sum(bad), " record(s) have EFFFL = Y but SAFFL or ITTFL is not Y: ",
            show_vals(adsl$USUBJID[bad]), ". EFFFL is used as given.")
}
bad <- adsl$COMP24FL == "Y" & adsl$EFFFL != "Y"
if (any(bad)) {
  warn_data(sum(bad), " record(s) have COMP24FL = Y but EFFFL is not Y, which ",
            "does not fit the SAP definition of Completers: ",
            show_vals(adsl$USUBJID[bad]),
            ". They are counted in the Com column, based on COMP24FL.")
}

# Site identifiers
for (v in c("SITEID", "SITEGR1")) {
  bad <- adsl[[v]] == ""
  if (any(bad)) {
    warn_data(sum(bad), " record(s) have a missing ", v, ": ",
              show_vals(adsl$USUBJID[bad]),
              ". They are shown under the Id 'Missing'.")
    adsl[[v]][bad] <- "Missing"
  }
}

bad <- adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != pooled_id
if (any(bad)) {
  warn_data(sum(bad), " record(s) have a SITEGR1 that is neither SITEID nor ",
            pooled_id, ". SITEID/SITEGR1 pairs: ",
            show_vals(paste(adsl$SITEID[bad], adsl$SITEGR1[bad], sep = "/")),
            ". SITEGR1 is used as given.")
}

# ---- Site rows, sorted by pooled site Id, then site Id ----------------------

sites <- unique(adsl[, c("SITEGR1", "SITEID")])
sites <- sites[order(id_rank(sites$SITEGR1), id_rank(sites$SITEID)), ,
               drop = FALSE]
rownames(sites) <- NULL

multi <- unique(sites$SITEID[duplicated(sites$SITEID)])
if (length(multi) > 0) {
  warn_data("Site(s) assigned to more than one pooled site Id: ",
            show_vals(multi), ". One row is shown for each combination.")
}

# SAP 7.1: an unpooled site should have at least 3 subjects in every arm
for (i in seq_len(nrow(sites))) {
  if (sites$SITEGR1[i] == pooled_id) next
  in_site <- adsl$SITEGR1 == sites$SITEGR1[i] & adsl$SITEID == sites$SITEID[i]
  n_arm <- vapply(arms, function(a) {
    length(unique(adsl$USUBJID[in_site & adsl$TRT01P == a]))
  }, integer(1))
  if (any(n_arm < min_per_arm)) {
    warn_data("Site ", sites$SITEID[i], " is not pooled but has fewer than ",
              min_per_arm, " subjects in: ",
              paste(arms[n_arm < min_per_arm], collapse = ", "),
              ". This does not fit SAP section 7.1. SITEGR1 is used as given.")
  }
}

# ---- Build output -----------------------------------------------------------

make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat,
             value = as.character(value))
}

in_arm <- function(a) {
  if (a == total_arm) rep(TRUE, nrow(adsl)) else adsl$TRT01P == a
}

count_subjects <- function(keep) length(unique(adsl$USUBJID[keep]))

# One table line: columns ITT, Eff, Com within each treatment
count_line <- function(section, in_row) {
  out <- list()
  for (a in c(arms, total_arm)) {
    for (cl in names(col_flags)) {
      keep <- in_row & in_arm(a) & adsl[[col_flags[[cl]]]] == "Y"
      out[[length(out) + 1]] <- make_row(
        row_id  = paste(section, cl, sep = " | "),
        section = section,
        label   = cl,
        arm     = a,
        stat    = "n",
        value   = count_subjects(keep)
      )
    }
  }
  do.call(rbind, out)
}

title_rows <- rbind(
  make_row("population", "Title", "", "", "text", population_text),
  make_row("title",      "Title", "", "", "text", title_text)
)

denom_rows <- do.call(rbind, lapply(c(arms, total_arm), function(a) {
  make_row("pop_n", "Population", "N", a, "denom", count_subjects(in_arm(a)))
}))

site_rows <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  count_line(
    section = paste(sites$SITEGR1[i], sites$SITEID[i], sep = " | "),
    in_row  = adsl$SITEGR1 == sites$SITEGR1[i] & adsl$SITEID == sites$SITEID[i]
  )
}))

total_rows <- count_line("TOTAL", rep(TRUE, nrow(adsl)))

footnote_rows <- make_row("footnote_1", "Footnote", "", "", "text",
                          footnote_text)

result <- rbind(title_rows, denom_rows, site_rows, total_rows, footnote_rows)

# ---- Cross-check: site rows must add up to TOTAL ----------------------------

for (a in c(arms, total_arm)) {
  for (cl in names(col_flags)) {
    s <- sum(as.integer(
      site_rows$value[site_rows$arm == a & site_rows$label == cl]))
    t <- as.integer(
      total_rows$value[total_rows$arm == a & total_rows$label == cl])
    if (s != t) {
      warn_data("Site counts add up to ", s, " but TOTAL is ", t, " for ", a,
                ", column ", cl, ". Check for subjects with several records.")
    }
  }
}

# ---- Write output -----------------------------------------------------------

result[] <- lapply(result, as.character)
write.csv(result, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Treatment:** Columns use planned treatment (`TRT01P`), since the table covers all randomized subjects. The specification says actual and planned treatment do not differ.
- **Header N:** N is the number of distinct subjects in ADSL with one of the three planned treatments, regardless of `ITTFL`. Total is the three arms combined.
- **Com column:** This uses `COMP24FL = "Y"` alone, following the shell footnote ("completing Week 24") and the specification. The SAP also requires completers to be in the efficacy population. The script warns if any subject has `COMP24FL = "Y"` without `EFFFL = "Y"`, but still counts them.
- **Eff column:** This uses `EFFFL = "Y"` as given, without re-deriving it.
- **Pooled sites:** `SITEGR1` is used as given. The script warns if an unpooled site has fewer than 3 subjects in any arm (SAP 7.1), but does not re-pool.
- **Site rows:** Only sites present in ADSL are shown. Ids sort numerically if all are numeric, otherwise as text.
- **Unexpected values:**
  - Records with a `TRT01P` outside the specification are excluded from all columns, with a warning.
  - Flags other than Y or N are not counted as Y, with a warning.
  - Missing site Ids are shown as `Missing`, with a warning.
- **Title rows:** `title` holds only the descriptive title, without "Table 14-1.03". The protocol line is not written, because the specification has no row for it.
- **Order of values:** Within each table row, values run left to right as in the shell: by treatment, then ITT, Eff, Com.
- **P-value notes:** The shell's p-value notes are not applied, because this table has no p-values.
