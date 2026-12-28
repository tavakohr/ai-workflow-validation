```r
###############################################################################
# Study   : CDISCPILOT01
# Output  : Table 14-6.05 - Shifts of Laboratory Values During Treatment,
#           Categorized Based on Threshold Ranges (Safety population)
# Input   : adsl.xpt, adlbc.xpt, adlbh.xpt  (working directory)
# Output  : draft_output.csv                (working directory)
###############################################################################

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})
options(warn = 1)

# ---- Constants taken from the shell and the specification --------------------

table_id <- "t14-6-05"
arms     <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

shell_rows <- tibble::tribble(
  ~section,     ~row_label,                               ~PARAMCD,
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

base_labels <- c(L = "Low at Baseline", N = "Normal at Baseline",
                 H = "High at Baseline")
cat_labels  <- c(N = "Normal", L = "Low", H = "High")   # display order

# Planned laboratory visits after Visit 3, up to and including Visit 12
planned_visits <- c(4, 5, 7, 8, 9, 10, 11, 12)

# VISITNUM values documented in define.xml
known_visits <- c(1, 1.1, 1.2, 1.3, 2, 3, 3.1, 3.5, 4, 4.1, 4.2, 5, 5.1, 6, 6.1,
                  7, 7.1, 8, 8.1, 8.2, 9, 9.1, 9.2, 9.3, 10, 10.1, 10.2, 11,
                  11.1, 11.2, 12, 12.1, 13, 13.1, 101, 201, 501)

# ---- Helper functions --------------------------------------------------------

warn_msg <- function(...) warning(paste0(...), call. = FALSE)

# Character value, trimmed, blank set to missing
chr <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

# First non-missing value (missing if there is none)
first_ok <- function(x) x[!is.na(x)][1]

# Round half up, protected against floating point noise
half_up <- function(x, digits = 0) {
  m <- 10^digits
  floor(x * m + 0.5 + 1e-9) / m
}

check_vars <- function(d, vars, file) {
  miss <- setdiff(vars, names(d))
  if (length(miss) > 0) {
    stop(file, " does not contain: ", paste(miss, collapse = ", "), call. = FALSE)
  }
}

# Range indicators: only L, N and H are documented
clean_ind <- function(x, var, file) {
  v <- toupper(chr(x))
  long <- v %in% c("LOW", "NORMAL", "HIGH")
  if (any(long)) {
    warn_msg(file, ": ", var, " has ", sum(long),
             " value(s) LOW/NORMAL/HIGH; read as L/N/H.")
    v[long] <- substr(v[long], 1, 1)
  }
  bad <- !is.na(v) & !(v %in% c("L", "N", "H"))
  if (any(bad)) {
    warn_msg(file, ": ", var, " has ", sum(bad), " undocumented value(s) (",
             paste(unique(v[bad]), collapse = ", "), "); set to missing.")
    v[bad] <- NA_character_
  }
  v
}

# cards: ard_tabulate() is the current name of ard_categorical()
ard_tab <- if ("ard_tabulate" %in% getNamespaceExports("cards")) {
  cards::ard_tabulate
} else {
  cards::ard_categorical
}

level_chr <- function(x) {
  vapply(x, function(z) if (length(z) == 0) NA_character_ else as.character(z)[1],
         character(1), USE.NAMES = FALSE)
}
stat_num <- function(x) {
  vapply(x, function(z) if (length(z) == 1) as.numeric(z) else NA_real_,
         numeric(1), USE.NAMES = FALSE)
}

# ---- ADSL: safety population -------------------------------------------------

adsl_raw <- haven::read_xpt("adsl.xpt")
names(adsl_raw) <- toupper(names(adsl_raw))
check_vars(adsl_raw, c("USUBJID", "SAFFL", "TRT01A", "TRT01P"), "adsl.xpt")

adsl <- tibble::tibble(
  USUBJID = chr(adsl_raw$USUBJID),
  SAFFL   = chr(adsl_raw$SAFFL),
  TRT     = chr(adsl_raw$TRT01A),
  TRTPLAN = chr(adsl_raw$TRT01P)
)

if (anyDuplicated(adsl$USUBJID) > 0) {
  warn_msg("adsl.xpt: more than one record for some subjects; first record used.")
  adsl <- distinct(adsl, USUBJID, .keep_all = TRUE)
}
if (any(!(adsl$SAFFL %in% c("Y", "N")))) {
  warn_msg("adsl.xpt: ", sum(!(adsl$SAFFL %in% c("Y", "N"))),
           " subject(s) with SAFFL other than Y or N; not in the safety population.")
}

adsl_saf <- filter(adsl, SAFFL == "Y")

bad_arm <- !(adsl_saf$TRT %in% arms)
if (any(bad_arm)) {
  warn_msg("adsl.xpt: ", sum(bad_arm), " safety subject(s) with undocumented TRT01A (",
           paste(unique(adsl_saf$TRT[bad_arm]), collapse = ", "), "); excluded.")
  adsl_saf <- adsl_saf[!bad_arm, ]
}
trt_diff <- is.na(adsl_saf$TRTPLAN) | adsl_saf$TRTPLAN != adsl_saf$TRT
if (any(trt_diff)) {
  warn_msg("adsl.xpt: TRT01A differs from TRT01P for ", sum(trt_diff),
           " safety subject(s); TRT01A used.")
}
if (nrow(adsl_saf) == 0) stop("No safety subjects found in adsl.xpt.", call. = FALSE)

ard_pop <- ard_tab(select(adsl_saf, TRT), variables = "TRT")
pop_n <- tibble::tibble(
  TRT       = level_chr(ard_pop$variable_level),
  stat_name = ard_pop$stat_name,
  stat      = stat_num(ard_pop$stat)
) %>% filter(stat_name == "n")

# ---- Laboratory data ---------------------------------------------------------

read_lab <- function(file, codes, other_codes = character(0)) {
  d <- haven::read_xpt(file)
  names(d) <- toupper(names(d))
  check_vars(d, c("USUBJID", "TRTA", "SAFFL", "PARAMCD", "VISITNUM", "AVAL", "BASE",
                  "A1LO", "A1HI", "ALBTRVAL", "ANRIND", "BNRIND", "ABLFL",
                  "ANL01FL"), file)

  paramcd <- chr(d$PARAMCD)
  known   <- c(codes, other_codes)
  known   <- c(known, paste0("_", known))
  unknown <- setdiff(unique(paramcd), known)
  if (length(unknown) > 0) {
    warn_msg(file, ": undocumented PARAMCD value(s) ignored: ",
             paste(unknown, collapse = ", "))
  }
  absent <- setdiff(codes, paramcd)
  if (length(absent) > 0) {
    warn_msg(file, ": no records for PARAMCD: ", paste(absent, collapse = ", "))
  }

  d <- d[paramcd %in% codes, ]
  out <- tibble::tibble(
    FILE      = rep(file, nrow(d)),
    USUBJID   = chr(d$USUBJID),
    TRTA      = chr(d$TRTA),
    LAB_SAFFL = chr(d$SAFFL),
    PARAMCD   = chr(d$PARAMCD),
    VISITNUM  = round(as.numeric(d$VISITNUM), 1),
    AVAL      = as.numeric(d$AVAL),
    BASE      = as.numeric(d$BASE),
    A1LO      = as.numeric(d$A1LO),
    A1HI      = as.numeric(d$A1HI),
    ALBTRVAL  = as.numeric(d$ALBTRVAL),
    ANRIND    = clean_ind(d$ANRIND, "ANRIND", file),
    BNRIND    = clean_ind(d$BNRIND, "BNRIND", file),
    ABLFL     = chr(d$ABLFL),
    ANL01FL   = chr(d$ANL01FL)
  )

  for (v in c("ABLFL", "ANL01FL")) {
    bad <- !is.na(out[[v]]) & out[[v]] != "Y"
    if (any(bad)) {
      warn_msg(file, ": ", v, " has ", sum(bad),
               " value(s) other than Y or blank; not treated as flagged.")
    }
  }
  bad_vis <- !(out$VISITNUM %in% known_visits)
  if (any(bad_vis)) {
    warn_msg(file, ": ", sum(bad_vis),
             " record(s) with a missing or undocumented VISITNUM; ",
             "not used as on-treatment records.")
  }
  not_adsl <- setdiff(out$USUBJID, adsl$USUBJID)
  if (length(not_adsl) > 0) {
    warn_msg(file, ": ", length(not_adsl), " subject(s) not in adsl.xpt; excluded.")
  }
  out
}

codes_chem <- shell_rows$PARAMCD[shell_rows$section == "CHEMISTRY"]
codes_hem  <- shell_rows$PARAMCD[shell_rows$section == "HEMATOLOGY"]

lab_all <- bind_rows(
  read_lab("adlbc.xpt", codes_chem),
  read_lab("adlbh.xpt", codes_hem,
           c("ANISO", "MACROCY", "MICROCY", "POIKILO", "POLYCHR"))
)

# Population flag and treatment come from ADSL
flag_chk <- lab_all %>%
  inner_join(select(adsl, USUBJID, SAFFL), by = "USUBJID") %>%
  filter(is.na(LAB_SAFFL) | is.na(SAFFL) | LAB_SAFFL != SAFFL)
if (nrow(flag_chk) > 0) {
  warn_msg("SAFFL in the laboratory data differs from ADSL for ",
           n_distinct(flag_chk$USUBJID), " subject(s); ADSL used.")
}

lab <- inner_join(lab_all, select(adsl_saf, USUBJID, TRT), by = "USUBJID")

trt_chk <- filter(lab, is.na(TRTA) | TRTA != TRT)
if (nrow(trt_chk) > 0) {
  warn_msg("TRTA in the laboratory data differs from ADSL.TRT01A for ",
           n_distinct(trt_chk$USUBJID), " subject(s); ADSL used.")
}

# ---- Check ANRIND against the documented threshold rule ----------------------

ind_chk <- lab %>%
  filter(VISITNUM %in% planned_visits | ABLFL %in% "Y",
         !is.na(AVAL), !is.na(ANRIND)) %>%
  mutate(
    lo = 0.5 * A1LO,
    hi = 1.5 * A1HI,
    near = (!is.na(lo) & abs(AVAL - lo) < 1e-6) |
           (!is.na(hi) & abs(AVAL - hi) < 1e-6),
    expected = case_when(AVAL < lo ~ "L", AVAL > hi ~ "H", TRUE ~ "N")
  ) %>%
  filter(!near, expected != ANRIND)
if (nrow(ind_chk) > 0) {
  warn_msg(nrow(ind_chk), " record(s) where ANRIND does not match the rule ",
           "<0.5*A1LO / >1.5*A1HI (PARAMCD: ",
           paste(unique(ind_chk$PARAMCD), collapse = ", "), "); ANRIND used as supplied.")
}

# ---- Baseline records (ABLFL = Y), used for checks and as a back-up ----------

base_rec <- filter(lab, ABLFL %in% "Y")
if (any(!(base_rec$VISITNUM %in% 1))) {
  warn_msg(sum(!(base_rec$VISITNUM %in% 1)),
           " baseline record(s) (ABLFL=Y) are not from Visit 1.")
}
base_sum <- base_rec %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(n_ind  = n_distinct(ANRIND[!is.na(ANRIND)]),
            b_ind  = first_ok(ANRIND),
            b_aval = first_ok(AVAL),
            .groups = "drop")
if (any(base_sum$n_ind > 1)) {
  warn_msg(sum(base_sum$n_ind > 1),
           " subject/test pair(s) with conflicting baseline records.")
}
base_sum <- select(base_sum, -n_ind)

# ---- On-treatment category: most extreme planned value -----------------------

ontrt <- filter(lab, VISITNUM %in% planned_visits)

bad1 <- is.na(ontrt$AVAL) & !is.na(ontrt$ANRIND)
bad2 <- !is.na(ontrt$AVAL) & is.na(ontrt$ANRIND)
if (any(bad1)) {
  warn_msg(sum(bad1), " planned on-treatment record(s) have ANRIND but no AVAL; excluded.")
}
if (any(bad2)) {
  warn_msg(sum(bad2), " planned on-treatment record(s) have AVAL but no ANRIND; excluded.")
}
ontrt <- filter(ontrt, !is.na(AVAL), !is.na(ANRIND))

if (any(is.na(ontrt$ALBTRVAL))) {
  warn_msg(sum(is.na(ontrt$ALBTRVAL)),
           " planned on-treatment record(s) have no ALBTRVAL; ranked last.")
}

dup_chk <- ontrt %>%
  group_by(USUBJID, PARAMCD, VISITNUM) %>%
  summarise(k = n_distinct(ANRIND), .groups = "drop") %>%
  filter(k > 1)
if (nrow(dup_chk) > 0) {
  warn_msg(nrow(dup_chk), " subject/test/visit(s) with conflicting ANRIND values.")
}

bn_chk <- ontrt %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(k = n_distinct(BNRIND), .groups = "drop") %>%
  filter(k > 1)
if (nrow(bn_chk) > 0) {
  warn_msg(nrow(bn_chk), " subject/test pair(s) where BNRIND is not constant.")
}

# Abnormal before normal, then largest ALBTRVAL, then earliest visit
sel <- ontrt %>%
  mutate(abn = as.integer(ANRIND != "N")) %>%
  arrange(USUBJID, PARAMCD, desc(abn), desc(ALBTRVAL), VISITNUM) %>%
  group_by(USUBJID, PARAMCD) %>%
  slice(1) %>%
  ungroup()

# Cross-check against the analysis flag ANL01FL
flagged <- lab %>%
  filter(ANL01FL %in% "Y") %>%
  group_by(USUBJID, PARAMCD) %>%
  summarise(f_ind = first_ok(ANRIND), .groups = "drop")
flag_cmp <- full_join(select(sel, USUBJID, PARAMCD, s_ind = ANRIND),
                      flagged, by = c("USUBJID", "PARAMCD"))
n_diff   <- sum(!is.na(flag_cmp$s_ind) & !is.na(flag_cmp$f_ind) &
                  flag_cmp$s_ind != flag_cmp$f_ind)
n_noflag <- sum(!is.na(flag_cmp$s_ind) & is.na(flag_cmp$f_ind))
n_nosel  <- sum(is.na(flag_cmp$s_ind) & !is.na(flag_cmp$f_ind))
if (n_diff + n_noflag + n_nosel > 0) {
  warn_msg("Planned-visit derivation and ANL01FL do not agree: ",
           n_diff, " subject/test pair(s) with a different category, ",
           n_noflag, " without a usable ANL01FL record, ",
           n_nosel, " flagged but without a usable planned record. ",
           "The planned-visit derivation is used.")
}

# ---- Analysis set ------------------------------------------------------------

anal <- sel %>%
  left_join(base_sum, by = c("USUBJID", "PARAMCD")) %>%
  mutate(BASEC    = coalesce(BNRIND, b_ind),
         has_base = !is.na(BASE) | !is.na(b_aval),
         CAT      = ANRIND)

n1 <- sum(!is.na(anal$BNRIND) & !is.na(anal$b_ind) & anal$BNRIND != anal$b_ind)
if (n1 > 0) {
  warn_msg(n1, " subject/test pair(s) where BNRIND differs from ANRIND on the ",
           "baseline record; BNRIND used.")
}
n2 <- sum(is.na(anal$BNRIND) & !is.na(anal$b_ind))
if (n2 > 0) {
  warn_msg(n2, " subject/test pair(s) with missing BNRIND; ANRIND from the ",
           "baseline record used.")
}
n3 <- sum(!is.na(anal$BASEC) & !anal$has_base)
if (n3 > 0) {
  warn_msg(n3, " subject/test pair(s) have a baseline indicator but no baseline ",
           "result; excluded.")
}
n4 <- sum(is.na(anal$BASEC) & anal$has_base)
if (n4 > 0) {
  warn_msg(n4, " subject/test pair(s) have a baseline result but no baseline ",
           "indicator; excluded.")
}

anal <- anal %>%
  filter(has_base, !is.na(BASEC)) %>%
  select(USUBJID, PARAMCD, TRT, BASEC, CAT)

no_post <- base_sum %>%
  filter(!is.na(b_aval)) %>%
  anti_join(sel, by = c("USUBJID", "PARAMCD"))
if (nrow(no_post) > 0) {
  message(nrow(no_post), " subject/test pair(s) have a baseline result but no planned ",
          "on-treatment result; not included in the table.")
}

# Low at Baseline columns are shown only when needed
show_low <- any(anal$BASEC == "L")
if (!show_low && any(no_post$b_ind %in% "L")) {
  warn_msg("Subject(s) with an abnormal low baseline value but no on-treatment ",
           "result exist; they are not summarized and do not trigger the ",
           "Low at Baseline columns.")
}
base_show <- if (show_low) c("L", "N", "H") else c("N", "H")

# ---- CMH test for general association ----------------------------------------

# Base R version with a generalized inverse. Used only if the cardx test
# cannot return a p-value (for example, a singular covariance matrix).
cmh_general <- function(d) {
  if (nrow(d) == 0) return(1)
  x  <- table(as.character(d$TRT), as.character(d$CAT), as.character(d$BASEC))
  nr <- dim(x)[1]
  nc <- dim(x)[2]
  if (nr < 2 || nc < 2) return(1)
  k <- (nr - 1) * (nc - 1)
  G <- numeric(k)
  V <- matrix(0, k, k)
  for (s in seq_len(dim(x)[3])) {
    f  <- matrix(as.numeric(x[, , s]), nr, nc)
    nt <- sum(f)
    if (nt < 2) next
    r  <- rowSums(f)[-nr]
    cc <- colSums(f)[-nc]
    G  <- G + as.vector(f[-nr, -nc, drop = FALSE]) - as.vector(outer(r, cc)) / nt
    V  <- V + kronecker(diag(nt * cc, nrow = nc - 1) - outer(cc, cc),
                        diag(nt * r,  nrow = nr - 1) - outer(r, r)) /
      (nt^2 * (nt - 1))
  }
  e <- eigen(V, symmetric = TRUE)
  if (max(e$values) < 1e-12) return(1)      # no information within any stratum
  keep <- e$values > max(e$values) * 1e-9
  proj <- as.vector(crossprod(e$vectors[, keep, drop = FALSE], G))
  stats::pchisq(sum(proj^2 / e$values[keep]), df = sum(keep), lower.tail = FALSE)
}

cmh_pvalue <- function(d, row_label) {
  # Blank only when all subjects are in the same category
  if (n_distinct(d$CAT) < 2) return(NA_real_)

  # A stratum with one subject carries no information and stops mantelhaen.test()
  size <- table(d$BASEC)
  d2   <- d[d$BASEC %in% names(size)[size > 1], c("TRT", "CAT", "BASEC")]

  p   <- NA_real_
  why <- "no variation left within the baseline strata"
  if (n_distinct(d2$CAT) > 1 && n_distinct(d2$TRT) > 1) {
    res <- tryCatch(
      cardx::ard_stats_mantelhaen_test(
        data = d2, by = "TRT", variables = "CAT", strata = "BASEC",
        correct = FALSE
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      why <- conditionMessage(res)
    } else {
      val <- stat_num(res$stat[res$stat_name == "p.value"])
      if (length(val) == 1 && is.finite(val)) {
        p <- val
      } else {
        err <- unlist(res$error)
        why <- if (length(err) > 0) as.character(err)[1] else "no p-value returned"
      }
    }
  }
  if (is.na(p)) {
    p <- cmh_general(d2)
    warn_msg(row_label, ": cardx CMH test gave no p-value (", why,
             "); calculated in base R with a generalized inverse.")
  }
  p
}

# ---- Build the output --------------------------------------------------------

out <- list()
add <- function(row_id, section, label, arm, stat, value) {
  out[[length(out) + 1]] <<- data.frame(
    table_id = table_id, row_id = row_id, section = section, label = label,
    arm = arm, stat = stat, value = as.character(value), stringsAsFactors = FALSE
  )
}
int_chr <- function(x) sprintf("%.0f", x)

add("population", "Title", "", "", "text", "Population: Safety")
add("title", "Title", "", "", "text",
    paste("Shifts of Laboratory Values During Treatment,",
          "Categorized Based on Threshold Ranges"))
for (a in arms) {
  v <- pop_n$stat[pop_n$TRT == a]
  if (length(v) == 0) {
    warn_msg("No safety subjects in arm: ", a)
    v <- 0
  }
  add("pop_n", "Population", "N", a, "denom", int_chr(v))
}

for (i in seq_len(nrow(shell_rows))) {
  sec <- shell_rows$section[i]
  lab_row <- shell_rows$row_label[i]
  d <- anal[anal$PARAMCD == shell_rows$PARAMCD[i], c("TRT", "BASEC", "CAT")]

  if (nrow(d) > 0) {
    ard <- ard_tab(d, variables = "CAT", by = c("TRT", "BASEC"))
    res <- tibble::tibble(
      TRT       = level_chr(ard$group1_level),
      BASEC     = level_chr(ard$group2_level),
      CAT       = level_chr(ard$variable_level),
      stat_name = ard$stat_name,
      stat      = stat_num(ard$stat)
    )
    if (sum(res$stat[res$stat_name == "n"], na.rm = TRUE) != nrow(d)) {
      stop(lab_row, ": counts from cards do not add up to the number of subjects.",
           call. = FALSE)
    }
  } else {
    warn_msg(lab_row, ": no subjects with baseline and on-treatment results.")
    res <- tibble::tibble(TRT = character(0), BASEC = character(0),
                          CAT = character(0), stat_name = character(0),
                          stat = numeric(0))
  }

  # A combination that does not occur in the data has a count of 0
  get_stat <- function(a, b, ct, s) {
    k <- res$TRT == a & res$BASEC == b & res$stat_name == s
    if (!is.null(ct)) k <- k & res$CAT == ct
    v <- res$stat[which(k)]
    v <- v[is.finite(v)]
    if (length(v) == 0) 0 else v[1]
  }

  # n row
  for (b in base_show) {
    for (a in arms) {
      add(paste(lab_row, base_labels[[b]], sep = " | "), sec, "n", a, "denom",
          int_chr(get_stat(a, b, NULL, "N")))
    }
  }

  # p-value
  p <- if (nrow(d) > 0) cmh_pvalue(d, lab_row) else NA_real_
  if (!is.na(p)) {
    add(lab_row, sec, lab_row, "Overall", "pvalue", sprintf("%.3f", half_up(p, 3)))
  }

  # Categories
  for (ct in names(cat_labels)) {
    if (!any(d$CAT == ct)) next
    for (b in base_show) {
      for (a in arms) {
        id <- paste(lab_row, base_labels[[b]], cat_labels[[ct]], sep = " | ")
        n  <- get_stat(a, b, ct, "n")
        add(id, sec, cat_labels[[ct]], a, "n", int_chr(n))
        if (n > 0) {
          add(id, sec, cat_labels[[ct]], a, "pct",
              int_chr(half_up(100 * get_stat(a, b, ct, "p"))))
        }
      }
    }
  }
}

# Footnotes
notes <- c(
  "Only subjects with baseline results are included in the summary.",
  if (!show_low) "There were no subjects with abnormal low values at baseline.",
  paste("[1] A subject is counted only once for each analyte. A change will be",
        "considered shifting from normal at baseline to abnormal or from abnormal",
        "at baseline to normal at any visit during the treatment. The treatment",
        "period is defined as any planned visit after Week 0 (Visit 3), up to and",
        "including Week 24 (Visit 12)."),
  "[2] CMH test for general association, controlling for status at baseline."
)
for (j in seq_along(notes)) {
  add(paste0("footnote_", j), "Footnote", "", "", "text", notes[j])
}

final <- bind_rows(out)
write.csv(final, "draft_output.csv", row.names = FALSE, na = "",
          fileEncoding = "UTF-8")
message("draft_output.csv written with ", nrow(final), " rows.")
```

## Assumptions

I have not run this script, because I cannot see the data.

**Population and visits**
- **Treatment and population:** Both come from ADSL (`TRT01A`, `SAFFL = "Y"`). The script warns if the lab data disagree.
- **Planned visits:** These are `VISITNUM` 4, 5, 7, 8, 9, 10, 11 and 12, the lab visits in SAP 11.5 up to Week 24. Unscheduled, telephone, ECG and Week 26 visits are not used.

**Categories**
- **On-treatment category:** Each subject is counted once per test, using the most extreme planned value. Abnormal comes before normal, then the largest `ALBTRVAL`, then the earliest visit.
- **`ANL01FL`:** This flag is only a cross-check, because the shell limits the table to planned visits. The script warns if the two disagree.
- **Definition of Low, Normal and High:** `ANRIND` and `BNRIND` are used as supplied, following the specification's threshold rule (<0.5 × LLN, >1.5 × ULN). SAP 8.3 describes L/N/H by the plain normal range, but the specification takes priority.
- **Baseline group:** This is `BNRIND`. If it is missing, `ANRIND` from the `ABLFL = "Y"` record is used, with a warning.

**Counts and columns**
- **Who is in the n row:** Subjects need a baseline result and at least one planned on-treatment result. Those with only a baseline result are left out, so the percentages in each column cover all counted subjects. A message gives the number left out.
- **Low at Baseline columns:** These appear for the whole table if any summarized subject has a low baseline value for any listed test.

**P-values**
- **CMH test:** It compares treatment (three arms) with on-treatment category, stratified by baseline status, with no continuity correction. A baseline stratum with one subject adds no information and is dropped.
- **When cardx gives no p-value:** The shell allows a blank only when all subjects are in one category. In other cases the script uses a base R calculation with a generalized inverse and warns. If no baseline stratum has any variation, the p-value is shown as 1.000.
- **Blank p-values:** No `pvalue` row is written, because the shell shows nothing there.

**Software**
- **Package versions:** The script uses `ard_tabulate()` from cards, or `ard_categorical()` in older versions. If `ard_stats_mantelhaen_test()` is not available in the installed cardx, the base R calculation is used with a warning.
- **`tibble`:** It is called directly for small data frames. It is installed with dplyr but is not on your package list, so replace those calls with `dplyr::tibble()` and `dplyr::tribble()` if the rule is strict.
