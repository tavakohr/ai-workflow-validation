```r
# ------------------------------------------------------------------------------
# Study  : CDISCPILOT01
# Table  : 14-3.13  CIBIC+ - Categorical Analysis - LOCF
# Input  : adsl.xpt, adqscibc.xpt (working directory)
# Output : draft_output.csv       (working directory)
# ------------------------------------------------------------------------------

library(dplyr)
library(cards)
library(cardx)

options(warn = 1)

# ---- Constants taken from the shell and specification ------------------------
table_id <- "t14-3-13"
arms     <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
weeks    <- c("Week 8" = 8, "Week 16" = 16, "Week 24" = 24)
cats     <- c("Marked improvement", "Moderate improvement", "Minimal improvement",
              "No Change", "Minimal worsening", "Moderate worsening",
              "Marked worsening")                      # AVAL 1 to 7, in this order

txt_population <- "Population: Efficacy"
txt_title      <- "CIBIC+ - Categorical Analysis - LOCF"
txt_footnote   <- paste("[1] Overall comparison of treatments using CMH test",
                        "(Pearson Chi-Square), controlling for site group.")

# ---- Helpers -----------------------------------------------------------------
read_adam <- function(file, required) {
  if (!file.exists(file)) stop("Input file not found: ", file, call. = FALSE)
  x <- as.data.frame(haven::read_xpt(file))
  names(x) <- toupper(names(x))
  miss <- setdiff(required, names(x))
  if (length(miss) > 0) {
    stop(file, " lacks required variable(s): ", paste(miss, collapse = ", "),
         call. = FALSE)
  }
  is_chr <- vapply(x, is.character, logical(1))
  x[is_chr] <- lapply(x[is_chr], function(v) {
    v <- trimws(as.character(v))
    v[!is.na(v) & v == ""] <- NA_character_
    v
  })
  x
}

# Warn when any subject is affected; show how many and a few identifiers
warn_ids <- function(ids, msg) {
  ids <- unique(ids)
  if (length(ids) > 0) {
    warning(msg, " [", length(ids), " subject(s), e.g. ",
            paste(utils::head(ids, 5), collapse = ", "), "]", call. = FALSE)
  }
  invisible(NULL)
}

# NA-safe "not equal"
differs <- function(a, b) {
  (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & a != b)
}

round_half_up <- function(x, digits = 0) {
  floor(x * 10^digits + 0.5 + 1e-9) / 10^digits
}

fmt_int <- function(x) sprintf("%d", as.integer(round(x)))
fmt_pct <- function(p) sprintf("%.0f", round_half_up(100 * p, 0))
fmt_p4  <- function(p) {
  if (p < 0.0001) "<.0001" else sprintf("%.4f", round_half_up(p, 4))
}

# cards renamed ard_categorical() to ard_tabulate(); use whichever is available
ard_tab <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  getExportedValue("cards", "ard_tabulate")
} else {
  getExportedValue("cards", "ard_categorical")
}

level_chr <- function(x) {
  vapply(x, function(v) if (length(v) == 0) NA_character_ else as.character(v)[1],
         character(1))
}

# Extract one statistic from a tabulation ARD
get_stat <- function(ard, stat, level, group = NULL) {
  keep <- ard$stat_name == stat & level_chr(ard$variable_level) %in% level
  if (!is.null(group)) keep <- keep & level_chr(ard$group1_level) %in% group
  val <- unlist(ard$stat[keep])
  if (length(val) != 1) {
    stop("Could not find a unique '", stat, "' result for ", level, " / ", group,
         call. = FALSE)
  }
  as.numeric(val)
}

# CMH general association test with a generalized inverse. Used only when the
# cardx result is not available (e.g. singular covariance matrix, sparse data).
cmh_general <- function(row, col, strata) {
  row <- factor(row)
  col <- factor(col)
  nr  <- nlevels(row)
  nc  <- nlevels(col)
  if (nr < 2 || nc < 2) return(NA_real_)
  d <- numeric((nr - 1) * (nc - 1))
  V <- matrix(0, length(d), length(d))
  for (s in unique(strata)) {
    tab <- unclass(table(row[strata == s], col[strata == s]))
    n   <- sum(tab)
    if (n < 2) next
    rs  <- rowSums(tab)
    cs  <- colSums(tab)
    dif <- tab - outer(rs, cs) / n
    d   <- d + as.vector(dif[-nr, -nc, drop = FALSE])
    r1  <- rs[-nr]
    c1  <- cs[-nc]
    vr  <- n * diag(r1, nrow = length(r1)) - outer(r1, r1)
    vc  <- n * diag(c1, nrow = length(c1)) - outer(c1, c1)
    V   <- V + kronecker(vc, vr) / (n^2 * (n - 1))
  }
  sv  <- svd(V)
  pos <- sv$d > max(sv$d) * 1e-10
  if (!any(pos)) return(NA_real_)
  ginv <- sv$v[, pos, drop = FALSE] %*%
    diag(1 / sv$d[pos], nrow = sum(pos)) %*%
    t(sv$u[, pos, drop = FALSE])
  stat <- as.numeric(t(d) %*% ginv %*% d)
  stats::pchisq(stat, df = sum(pos), lower.tail = FALSE)
}

# ---- Read data ---------------------------------------------------------------
adsl <- read_adam("adsl.xpt",
                  c("USUBJID", "SITEID", "SITEGR1", "TRT01P", "TRT01PN",
                    "SAFFL", "EFFFL"))
adqs <- read_adam("adqscibc.xpt",
                  c("USUBJID", "SITEGR1", "TRTP", "TRTPN", "EFFFL", "PARAMCD",
                    "AVISIT", "AVISITN", "AVAL", "ANL01FL", "DTYPE",
                    "AWTDIFF", "ADT"))

adsl$SITEID  <- as.character(adsl$SITEID)
adsl$SITEGR1 <- as.character(adsl$SITEGR1)
adqs$SITEGR1 <- as.character(adqs$SITEGR1)

# ---- ADSL checks -------------------------------------------------------------
warn_ids(adsl$USUBJID[duplicated(adsl$USUBJID)],
         "ADSL has more than one record per subject; the first record is used")
adsl <- adsl[!duplicated(adsl$USUBJID), ]

warn_ids(adsl$USUBJID[!adsl$EFFFL %in% c("Y", "N")],
         "ADSL.EFFFL is not Y or N; subject is not counted as Efficacy")
warn_ids(adsl$USUBJID[adsl$EFFFL %in% "Y" & !adsl$SAFFL %in% "Y"],
         "ADSL.EFFFL is Y but SAFFL is not Y; subject is kept as Efficacy")

eff <- adsl[adsl$EFFFL %in% "Y", ]

warn_ids(eff$USUBJID[!eff$TRT01P %in% names(arms)],
         "ADSL.TRT01P is missing or not a documented value; subject is excluded")
eff <- eff[eff$TRT01P %in% names(arms), ]
if (nrow(eff) == 0) stop("No subjects in the Efficacy population.", call. = FALSE)

warn_ids(eff$USUBJID[differs(as.numeric(eff$TRT01PN), unname(arms[eff$TRT01P]))],
         "ADSL.TRT01PN does not match TRT01P; TRT01P is used")
warn_ids(eff$USUBJID[is.na(eff$SITEGR1)],
         "ADSL.SITEGR1 is missing; subject is left out of the CMH test")
warn_ids(eff$USUBJID[!is.na(eff$SITEGR1) & differs(eff$SITEGR1, eff$SITEID) &
                       eff$SITEGR1 != "900"],
         "ADSL.SITEGR1 is neither SITEID nor 900; the value is used as is")

eff <- eff |>
  mutate(TRT = factor(TRT01P, levels = names(arms)))

# ---- ADQSCIBC checks ---------------------------------------------------------
warn_ids(adqs$USUBJID[!adqs$USUBJID %in% adsl$USUBJID],
         "ADQSCIBC subject is not in ADSL; records are excluded")
warn_ids(adqs$USUBJID[!adqs$PARAMCD %in% "CIBICVAL"],
         "ADQSCIBC.PARAMCD is not CIBICVAL; records are excluded")

adqs <- adqs[adqs$USUBJID %in% adsl$USUBJID & adqs$PARAMCD %in% "CIBICVAL", ]

idx <- match(adqs$USUBJID, adsl$USUBJID)
warn_ids(adqs$USUBJID[differs(adqs$EFFFL, adsl$EFFFL[idx])],
         "EFFFL differs between ADQSCIBC and ADSL; ADSL is used")
warn_ids(adqs$USUBJID[differs(adqs$TRTP, adsl$TRT01P[idx])],
         "ADQSCIBC.TRTP differs from ADSL.TRT01P; ADSL is used")
warn_ids(adqs$USUBJID[differs(as.numeric(adqs$TRTPN), as.numeric(adsl$TRT01PN[idx]))],
         "ADQSCIBC.TRTPN differs from ADSL.TRT01PN; ADSL.TRT01P is used")
warn_ids(adqs$USUBJID[differs(adqs$SITEGR1, adsl$SITEGR1[idx])],
         "SITEGR1 differs between ADQSCIBC and ADSL; ADSL is used")

warn_ids(adqs$USUBJID[!adqs$AVISITN %in% c(seq(0, 26, by = 2), 98, 99)],
         "ADQSCIBC.AVISITN is missing or not a documented value")
visit_from_n <- names(weeks)[match(adqs$AVISITN, weeks)]
visit_from_c <- ifelse(adqs$AVISIT %in% names(weeks), adqs$AVISIT, NA_character_)
warn_ids(adqs$USUBJID[differs(visit_from_n, visit_from_c)],
         "AVISIT and AVISITN do not agree for Week 8, 16 or 24; AVISITN is used")

warn_ids(adqs$USUBJID[!is.na(adqs$ANL01FL) & adqs$ANL01FL != "Y"],
         "ADQSCIBC.ANL01FL has a value other than Y or blank; treated as not flagged")
warn_ids(adqs$USUBJID[!is.na(adqs$DTYPE) & !adqs$DTYPE %in% c("LOCF", "AVERAGE")],
         "ADQSCIBC.DTYPE has a value that is not documented")

# ---- Analysis records: one per subject and week, LOCF ------------------------
cand <- adqs |>
  filter(USUBJID %in% eff$USUBJID,
         AVISITN %in% weeks,
         ANL01FL %in% "Y" | DTYPE %in% "LOCF") |>
  mutate(flag_rank = if_else(ANL01FL %in% "Y", 0L, 1L))

warn_ids(cand$USUBJID[is.na(cand$AVAL)],
         "AVAL is missing on an analysis record; the record is not counted")
warn_ids(cand$USUBJID[!is.na(cand$AVAL) & !cand$AVAL %in% 1:7],
         "AVAL is outside the CIBIC+ scale 1 to 7; the record is not counted")

cand <- cand |>
  filter(AVAL %in% 1:7) |>
  group_by(USUBJID, AVISITN) |>
  filter(flag_rank == min(flag_rank)) |>
  mutate(n_rec = n()) |>
  ungroup()

warn_ids(cand$USUBJID[cand$n_rec > 1],
         paste("More than one analysis record for a subject and week; the record",
               "closest to the target day is used, then the earliest"))

anl <- cand |>
  arrange(AVISITN, USUBJID, AWTDIFF, ADT) |>
  distinct(USUBJID, AVISITN, .keep_all = TRUE) |>
  select(USUBJID, AVISITN, AVAL, flag_rank) |>
  left_join(eff |> select(USUBJID, TRT, SITEGR1), by = "USUBJID") |>
  mutate(CAT = factor(cats[AVAL], levels = cats))

warn_ids(anl$USUBJID[anl$flag_rank == 1L],
         "A DTYPE=LOCF record without ANL01FL=Y is used because no flagged record exists")

# Completeness of the LOCF records
warn_ids(setdiff(eff$USUBJID, anl$USUBJID),
         "Efficacy subject has no usable CIBIC+ record at Week 8, 16 or 24")
for (i in seq_along(weeks)[-1]) {
  earlier <- anl$USUBJID[anl$AVISITN %in% weeks[seq_len(i - 1)]]
  current <- anl$USUBJID[anl$AVISITN == weeks[[i]]]
  warn_ids(setdiff(earlier, current),
           paste0("Subject has an earlier CIBIC+ value but no record at ",
                  names(weeks)[i], "; no value is imputed by this script"))
}

# ---- Output builder ----------------------------------------------------------
make_row <- function(row_id, section, label, arm, stat, value) {
  data.frame(table_id = table_id, row_id = row_id, section = section,
             label = label, arm = arm, stat = stat, value = value,
             stringsAsFactors = FALSE)
}
rows <- list()
add  <- function(...) rows[[length(rows) + 1]] <<- make_row(...)

add("population", "Title", "", "", "text", txt_population)
add("title",      "Title", "", "", "text", txt_title)

# ---- Column header N ---------------------------------------------------------
ard_pop <- ard_tab(data = eff, variables = "TRT", statistic = ~ "n")
for (a in names(arms)) {
  add("pop_n", "Population", "N", a, "denom", fmt_int(get_stat(ard_pop, "n", a)))
}

# ---- CMH test for one week ---------------------------------------------------
cmh_pvalue <- function(d, wk) {
  d <- d[!is.na(d$SITEGR1), ]

  # A stratum with one subject carries no information and stops mantelhaen.test()
  size  <- table(d$SITEGR1)
  small <- names(size)[size < 2]
  if (length(small) > 0) {
    warning(wk, ": site group(s) with a single subject are left out of the CMH test: ",
            paste(small, collapse = ", "), call. = FALSE)
    d <- d[!d$SITEGR1 %in% small, ]
  }
  d <- droplevels(d)

  problem <- NULL
  ard <- tryCatch(
    cardx::ard_stats_mantelhaen_test(data = d, by = "TRT", variables = "CAT",
                                     strata = "SITEGR1"),
    error = function(e) {
      problem <<- conditionMessage(e)
      NULL
    }
  )

  p <- NULL
  if (!is.null(ard)) {
    p <- unlist(ard$stat[ard$stat_name == "p.value"])
    if ("error" %in% names(ard)) {
      problem <- c(problem, unique(unlist(ard$error)))
    }
    if ("warning" %in% names(ard)) {
      w <- unique(unlist(ard$warning))
      if (length(w) > 0) {
        warning(wk, ": CMH test reported: ", paste(w, collapse = "; "), call. = FALSE)
      }
    }
  }
  p <- suppressWarnings(as.numeric(p))

  if (length(p) != 1 || !is.finite(p)) {
    warning(wk, ": cardx gave no CMH p-value (",
            if (length(problem) > 0) paste(problem, collapse = "; ") else "no reason given",
            "); the same general association test is computed with a generalized inverse.",
            call. = FALSE)
    p <- cmh_general(d$TRT, d$CAT, d$SITEGR1)
  }
  p
}

# ---- Weekly blocks -----------------------------------------------------------
for (wk in names(weeks)) {
  d <- as.data.frame(anl[anl$AVISITN == weeks[[wk]], ])
  if (nrow(d) == 0) stop("No analysis records for ", wk, ".", call. = FALSE)

  ard_wk <- ard_tab(data = d, by = "TRT", variables = "CAT",
                    statistic = ~ c("n", "N", "p"))

  for (a in names(arms)) {
    add(wk, wk, wk, a, "denom", fmt_int(get_stat(ard_wk, "N", cats[1], a)))
  }

  p <- cmh_pvalue(d, wk)
  if (is.finite(p)) {
    add(wk, wk, wk, "Overall", "pvalue", fmt_p4(p))
  } else {
    warning(wk, ": the CMH p-value cannot be calculated; no p-value row is written.",
            call. = FALSE)
  }

  for (ct in cats) {
    for (a in names(arms)) {
      n_ct <- get_stat(ard_wk, "n", ct, a)
      id   <- paste(wk, ct, sep = " | ")
      add(id, wk, ct, a, "n", fmt_int(n_ct))
      if (n_ct > 0) {
        add(id, wk, ct, a, "pct", fmt_pct(get_stat(ard_wk, "p", ct, a)))
      }
    }
  }
}

add("footnote_1", "Footnote", "", "", "text", txt_footnote)

# ---- Write output ------------------------------------------------------------
out <- bind_rows(rows)
out[] <- lapply(out, as.character)
write.csv(out, "draft_output.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
```

## Assumptions

1. **CMH statistic (please confirm):** The documents do not say which CMH statistic to use. I chose general association, which treats the CIBIC+ categories as unordered, because the footnote says "Pearson Chi-Square". A row mean scores test would give different p-values.
2. **CMH fallback:** If cardx returns no p-value, for example because sparse data give a singular matrix, the script warns. It then computes the same test in base R with a generalized inverse, and the degrees of freedom equal the matrix rank.
3. **CMH strata:** Strata are the `SITEGR1` values. Site groups with only one subject at a week are left out of the test with a warning, but those subjects stay in the counts.
4. **Population and treatment:** The population is `ADSL.EFFFL = "Y"` and the columns use planned treatment (`TRT01P`). If ADSL and ADQSCIBC disagree on the flag, treatment, or site group, the script warns and uses ADSL.
5. **LOCF records:** I assume LOCF values are already in ADQSCIBC, so the script imputes nothing.
   - It uses records with `ANL01FL = "Y"` at `AVISITN` 8, 16, and 24.
   - An unflagged `DTYPE = "LOCF"` record is used only if the subject has no usable flagged record for that week, and this gives a warning.
6. **Duplicate records:** If a subject has several analysis records for one week, the script warns. It keeps the one closest to the target day, then the earliest, following SAP section 8.2.
7. **Invalid scores:** Missing `AVAL` values and values outside 1 to 7 are not counted as assessments, so they are excluded from n with a warning.
8. **Category labels:** `AVAL` 1 to 7 maps to the shell categories in order. The shell's "No Change" is used instead of the SAP's "No change".
9. **Title row:** The `title` value is "CIBIC+ - Categorical Analysis - LOCF", without the table number, which is already in `table_id`.
10. **Small percentages:** A nonzero count whose percentage rounds to 0 is shown with a percentage of 0. Only a count of 0 has no `pct` row.

I have not run the script, because the data are not available to me.
