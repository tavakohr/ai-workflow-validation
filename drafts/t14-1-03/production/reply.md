```r
# ---------------------------------------------------------------------------
# Study   : CDISCPILOT01
# Table   : 14-1.03  Summary of Number of Subjects By Site
# Input   : adsl.xpt          (working directory)
# Output  : draft_output.csv  (working directory)
# Method  : counts come from the cards tabulation function
# ---------------------------------------------------------------------------

library(cards)
library(dplyr)
library(haven)

# ---- 1. Constants from the shell and specification -------------------------

table_id   <- "t14-1-03"
arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
arm_codes  <- c(0, 54, 81)
arm_all    <- c(arm_levels, "Total")

# Shell column -> ADSL flag, in shell order
col_flags <- c(ITT = "ITTFL", Eff = "EFFFL", Com = "COMP24FL")

txt_population <- "Population: All Subjects"
txt_title      <- "Summary of Number of Subjects By Site"
txt_footnote   <- paste0(
  "ITT: Number of subjects in the ITT population, ",
  "Eff: Number of subjects in the Efficacy population; ",
  "Com: Number of subjects completing Week 24."
)

# ---- 2. Read the data ------------------------------------------------------

adsl_raw <- haven::read_xpt("adsl.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))

need <- c("STUDYID", "USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
          unname(col_flags))
miss <- setdiff(need, names(adsl_raw))
if (length(miss) > 0) {
  stop("adsl.xpt lacks required variable(s): ", paste(miss, collapse = ", "))
}

clean_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

adsl <- data.frame(
  STUDYID  = clean_chr(adsl_raw$STUDYID),
  USUBJID  = clean_chr(adsl_raw$USUBJID),
  SITEID   = clean_chr(adsl_raw$SITEID),
  SITEGR1  = clean_chr(adsl_raw$SITEGR1),
  TRT01P   = clean_chr(adsl_raw$TRT01P),
  TRT01PN  = as.numeric(adsl_raw$TRT01PN),
  ITTFL    = clean_chr(adsl_raw$ITTFL),
  EFFFL    = clean_chr(adsl_raw$EFFFL),
  COMP24FL = clean_chr(adsl_raw$COMP24FL),
  stringsAsFactors = FALSE
)

if (nrow(adsl) == 0) stop("adsl.xpt has no records.")

# ---- 3. Data checks --------------------------------------------------------

warn <- function(...) warning(..., call. = FALSE)
show_vals <- function(x) paste0("'", sort(unique(x)), "'", collapse = ", ")

# Study identifier
bad <- adsl$STUDYID != "CDISCPILOT01"
if (any(bad)) {
  warn(sum(bad), " record(s) have an unexpected STUDYID: ",
       show_vals(adsl$STUDYID[bad]), ". They are kept.")
}

# One record per subject
if (any(adsl$USUBJID == "")) {
  warn(sum(adsl$USUBJID == ""),
       " record(s) have a missing USUBJID. Each is counted as one subject.")
}
dup <- adsl$USUBJID != "" & duplicated(adsl$USUBJID)
if (any(dup)) {
  warn(sum(dup), " duplicate USUBJID record(s) found. ",
       "Only the first record of each subject is kept: ",
       show_vals(adsl$USUBJID[dup]))
  adsl <- adsl[!dup, , drop = FALSE]
}

# Planned treatment
bad <- !(adsl$TRT01P %in% arm_levels)
if (any(bad)) {
  warn(sum(bad), " subject(s) have a missing or unexpected TRT01P: ",
       show_vals(adsl$TRT01P[bad]),
       ". They are excluded from all columns, including Total.")
  adsl <- adsl[!bad, , drop = FALSE]
}
if (nrow(adsl) == 0) stop("No subjects with a valid TRT01P value.")

bad <- is.na(adsl$TRT01PN) |
  adsl$TRT01PN != arm_codes[match(adsl$TRT01P, arm_levels)]
if (any(bad)) {
  warn(sum(bad), " subject(s) have a TRT01PN that does not match TRT01P. ",
       "TRT01P is used.")
}

# Flags
for (v in unname(col_flags)) {
  bad <- !(adsl[[v]] %in% c("Y", "N"))
  if (any(bad)) {
    warn(sum(bad), " subject(s) have a ", v, " value other than Y or N: ",
         show_vals(adsl[[v]][bad]), ". They are not counted for this flag.")
  }
}

bad <- adsl$ITTFL != "Y"
if (any(bad)) {
  warn(sum(bad), " subject(s) with a planned treatment do not have ",
       "ITTFL = 'Y'. They count in the header N but not in the ITT column.")
}
bad <- adsl$EFFFL == "Y" & adsl$ITTFL != "Y"
if (any(bad)) {
  warn(sum(bad), " subject(s) have EFFFL = 'Y' but not ITTFL = 'Y'.")
}
bad <- adsl$COMP24FL == "Y" & adsl$EFFFL != "Y"
if (any(bad)) {
  warn(sum(bad), " subject(s) have COMP24FL = 'Y' but not EFFFL = 'Y'. ",
       "The SAP defines completers within the efficacy population. ",
       "These subjects are counted in Com, as in the shell footnote.")
}

# Sites
for (v in c("SITEGR1", "SITEID")) {
  bad <- adsl[[v]] == ""
  if (any(bad)) {
    warn(sum(bad), " subject(s) have a missing ", v,
         ". They are shown under 'Missing'.")
    adsl[[v]][bad] <- "Missing"
  }
}

bad <- adsl$SITEGR1 != adsl$SITEID & adsl$SITEGR1 != "900"
if (any(bad)) {
  warn(sum(bad), " subject(s) have a SITEGR1 that is neither SITEID nor 900: ",
       show_vals(adsl$SITEGR1[bad]), ". The values are used as they are.")
}

site_map <- unique(adsl[, c("SITEGR1", "SITEID")])
if (anyDuplicated(site_map$SITEID) > 0) {
  warn("Site(s) with more than one SITEGR1 value: ",
       show_vals(site_map$SITEID[duplicated(site_map$SITEID)]),
       ". Each combination has its own row.")
}

site_by_arm <- table(adsl$SITEID, factor(adsl$TRT01P, levels = arm_levels))
small_sites <- rownames(site_by_arm)[apply(site_by_arm, 1, min) < 3]
not_pooled  <- site_map$SITEID[site_map$SITEID %in% small_sites &
                                 site_map$SITEGR1 == site_map$SITEID]
if (length(not_pooled) > 0) {
  warn("Site(s) with fewer than 3 subjects in a treatment group that are ",
       "not pooled, against SAP section 7.1: ", show_vals(not_pooled),
       ". SITEGR1 is used as it is.")
}

# ---- 4. Prepare the analysis data ------------------------------------------

# Sort by pooled site Id, then site Id (radix: does not depend on the locale)
site_map  <- site_map[order(site_map$SITEGR1, site_map$SITEID,
                            method = "radix"), ]
site_keys <- paste(site_map$SITEGR1, site_map$SITEID, sep = " | ")

yn <- function(x) factor(x, levels = c("Y", "N"))

adsl_an <- dplyr::tibble(
  ARMF     = factor(adsl$TRT01P, levels = arm_levels),
  SITEKEY  = factor(paste(adsl$SITEGR1, adsl$SITEID, sep = " | "),
                    levels = site_keys),
  ALLFL    = yn(rep("Y", nrow(adsl))),   # every subject, for the header N
  ITTFL    = yn(adsl$ITTFL),
  EFFFL    = yn(adsl$EFFFL),
  COMP24FL = yn(adsl$COMP24FL)
)

flag_vars <- c("ALLFL", unname(col_flags))

# ---- 5. Counts with cards --------------------------------------------------

# Newer cards versions use ard_tabulate(); older ones use ard_categorical()
tabulate_fn <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

# Turn an ARD list column into a character vector
list_chr <- function(x) {
  vapply(x, function(v) {
    if (length(v) == 0) NA_character_ else as.character(v)[1]
  }, character(1), USE.NAMES = FALSE)
}

count_flags <- function(by = character(0)) {
  ard <- tabulate_fn(
    data      = adsl_an,
    by        = dplyr::all_of(by),
    variables = dplyr::all_of(flag_vars),
    statistic = dplyr::everything() ~ "n"
  )
  ard <- ard[ard$stat_name == "n" & list_chr(ard$variable_level) %in% "Y", ]

  out <- data.frame(
    site = "TOTAL",
    arm  = "Total",
    flag = as.character(ard$variable),
    n    = as.integer(list_chr(ard$stat)),
    stringsAsFactors = FALSE
  )
  for (i in seq_along(by)) {
    group_var <- unique(as.character(ard[[paste0("group", i)]]))
    group_val <- list_chr(ard[[paste0("group", i, "_level")]])
    if (identical(group_var, "ARMF")) {
      out$arm <- group_val
    } else if (identical(group_var, "SITEKEY")) {
      out$site <- group_val
    } else {
      stop("Unexpected grouping structure in the cards result.")
    }
  }
  out
}

counts <- dplyr::bind_rows(
  count_flags(c("ARMF", "SITEKEY")),   # site by treatment
  count_flags("SITEKEY"),              # site, all treatments
  count_flags("ARMF"),                 # TOTAL row by treatment
  count_flags()                        # TOTAL row, all treatments
)

make_key   <- function(site, arm, flag) paste(site, arm, flag, sep = "||")
counts_key <- make_key(counts$site, counts$arm, counts$flag)

get_n <- function(site, arm, flag) {
  n <- counts$n[match(make_key(site, arm, flag), counts_key)]
  n[is.na(n)] <- 0L                    # no subjects: the shell shows 0
  n
}

# ---- 6. Build the output rows ----------------------------------------------

make_rows <- function(row_id, section, label, arm, stat, value) {
  data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value),
    stringsAsFactors = FALSE
  )
}

# Within each table row: treatments left to right, then ITT, Eff, Com
grid <- expand.grid(
  col  = names(col_flags),
  arm  = arm_all,
  site = c(site_keys, "TOTAL"),
  stringsAsFactors = FALSE
)
grid$n <- get_n(grid$site, grid$arm, unname(col_flags[grid$col]))

# Consistency checks: sites add up to TOTAL, treatments add up to Total
is_total_row <- grid$site == "TOTAL"
sum_sites <- tapply(grid$n[!is_total_row],
                    paste(grid$arm, grid$col)[!is_total_row], sum)
tot_sites <- tapply(grid$n[is_total_row],
                    paste(grid$arm, grid$col)[is_total_row], sum)
is_total_arm <- grid$arm == "Total"
sum_arms <- tapply(grid$n[!is_total_arm],
                   paste(grid$site, grid$col)[!is_total_arm], sum)
tot_arms <- tapply(grid$n[is_total_arm],
                   paste(grid$site, grid$col)[is_total_arm], sum)
if (!all(sum_sites == tot_sites[names(sum_sites)]) ||
    !all(sum_arms == tot_arms[names(sum_arms)])) {
  stop("Internal check failed: the counts do not add up to the totals.")
}

output <- dplyr::bind_rows(
  make_rows("population", "Title", "", "", "text", txt_population),
  make_rows("title", "Title", "", "", "text", txt_title),
  make_rows("pop_n", "Population", "N", arm_all, "denom",
            get_n("TOTAL", arm_all, "ALLFL")),
  make_rows(paste(grid$site, grid$col, sep = " | "), grid$site, grid$col,
            grid$arm, "n", grid$n),
  make_rows("footnote_1", "Footnote", "", "", "text", txt_footnote)
)

# ---- 7. Write the output ---------------------------------------------------

write.csv(output, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
```

## Assumptions

- **Treatment:** Columns use planned treatment (`TRT01P`), because the table reports the ITT population and all randomized subjects.
- **Header N:** N counts all ADSL subjects with a valid `TRT01P`, in line with "Population: All Subjects". It is not limited to `ITTFL = 'Y'`, and the script warns if the two differ.
- **Com column:** Com counts `COMP24FL = 'Y'`, following the shell footnote. The SAP also requires completers to be in the efficacy population. The script does not apply that condition, but warns if any subject fails it.
- **Pooled sites:** `SITEGR1` is used as supplied and pooling is not derived again. The script warns if a value is neither `SITEID` nor 900, or if a site with fewer than 3 subjects in a treatment group is not pooled.
- **Site order:** Site Ids are sorted as text, which matches numeric order when all Ids have the same number of digits.
- **Title row:** `title` holds only "Summary of Number of Subjects By Site". The table number and protocol line are left out because the specification gives them no row.
- **Output order:** Within each site row, values run left to right as in the shell: by treatment, then ITT, Eff, Com.
- **Problem records:** Each of these cases triggers a warning:
  - Subjects with an invalid treatment are excluded from all columns, including Total.
  - Only the first record of a duplicated subject is kept.
  - Missing site Ids are shown as "Missing".
  - Flag values other than Y or N are not counted.
- **Packages:** All counts come from cards. cardx is not loaded because the table has no statistical tests. The script uses `ard_tabulate()` if the installed cards version has it, and `ard_categorical()` otherwise.
- **P-value notes:** The shell notes on p-values are not used, because this table has none.
