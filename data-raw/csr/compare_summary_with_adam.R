# List where the CSR displays of sections 14-1, 14-2, 14-4, and 14-7 and the study data
# differ.
# Run from the project root: Rscript data-raw/csr/compare_summary_with_adam.R
#
# Input:  the reference tables, and adsl.xpt, advs.xpt, and cm.xpt in data-raw/, kept local
# Output: data/discrepancies.csv, a list for human judgment
#
# The reference tables stay as they are. This script never changes them.
# The judgment column is filled in by a person. A new run keeps it.
#
# This script was written after the shells, the QC rules, and the input packs were
# finished. What it shows is not in the packs, and the rules were not changed.

for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

read_data <- function(name) {
  as.data.frame(haven::read_xpt(file.path("data-raw", paste0(name, ".xpt"))))
}
adsl <- read_data("adsl")
stopifnot(!anyDuplicated(adsl$USUBJID), adsl$SAFFL == "Y", adsl$ITTFL == "Y")
arm <- factor(adsl$TRT01P, all_arms)
shell_of <- function(table_id) file.path("drafts", table_id, "2_shell.md")

rows_for <- function(row_id, section, label, arm, stat, value) {
  data.frame(row_id = row_id, section = section, label = label, arm = arm, stat = stat,
             value = as.character(value))
}
# Round half away from zero. A small negative value keeps its sign.
round_away <- function(x, digits) paste0(ifelse(x < 0, "-", ""), half_up(abs(x), digits))

# keep: one value for each subject, TRUE if the subject is in the row.
counts <- function(id, section, label, keep, total = TRUE, zero_pct = TRUE, small = FALSE) {
  n <- setNames(as.vector(table(arm[keep])), all_arms)
  big_n <- setNames(as.vector(table(arm)), all_arms)
  if (total) {
    n <- n_with_total(n)
    big_n <- n_with_total(big_n)
  }
  pct <- half_up(100 * n / big_n, 0)
  if (small) pct[n > 0 & 100 * n < big_n] <- "<1"
  some <- zero_pct | n > 0
  rbind(rows_for(id, section, label, names(n), "n", n),
        if (any(some)) rows_for(id, section, label, names(n)[some], "pct", pct[some]))
}
statistics <- function(id, section, label, x, by, total = FALSE) {
  groups <- split(x, by)
  if (total) groups$Total <- x
  do.call(rbind, lapply(names(groups), function(a) {
    y <- groups[[a]][!is.na(groups[[a]])]
    value <- c(n = length(y), mean = round_away(mean(y), 1), sd = half_up(sd(y), 2),
               median = round_away(median(y), 1), min = round_away(min(y), 1),
               max = round_away(max(y), 1))
    rows_for(id, section, label, a, names(value), value)
  }))
}
p_row <- function(id, section, label, p) {
  rows_for(id, section, label, "Overall", "pvalue", four_decimals(p))
}

population_table <- function() {
  keep <- list("Intent-To-Treat (ITT)" = adsl$ITTFL == "Y", "Safety" = adsl$SAFFL == "Y",
               "Efficacy" = adsl$EFFFL == "Y", "Complete Week 24" = adsl$COMP24FL == "Y",
               "Complete Study" = adsl$DCREASCD == "Completed")
  do.call(rbind, Map(function(id, x) counts(id, "Population", id, x), names(keep), keep))
}

# The reasons are only for subjects who did not complete Week 24.
disposition_table <- function() {
  early <- adsl$COMP24FL != "Y"
  status <- list("Completed Week 24" = !early, "Early Termination (prior to Week 24)" = early,
                 "Missing" = FALSE & early)
  source_name <- c("Adverse Event" = "Adverse Event", "Death" = "Death",
                   "Lack of Efficacy[2]" = "Lack of Efficacy",
                   "Lost to Follow-up" = "Lost to Follow-up",
                   "Subject decided to withdraw" = "Withdrew Consent",
                   "Physician decided to withdraw subject" = "Physician Decision",
                   "Protocol criteria not met" = "I/E Not Met",
                   "Protocol violation" = "Protocol Violation",
                   "Sponsor decision" = "Sponsor Decision", "Missing" = "")
  reasons <- lapply(source_name, function(x) early & adsl$DCREASCD == x)
  tested <- shell_list(shell_of("t14-1-02"), "Rows with a p-value")
  one <- function(section, rows) {
    do.call(rbind, Map(function(label, x) {
      id <- joined(section, label)
      rbind(counts(id, section, label, x),
            if (label %in% tested) p_row(id, section, label, fisher_p(table(x, arm))))
    }, names(rows), rows))
  }
  rbind(one("Completion Status", status),
        one("Reason for Early Termination (prior to Week 24)", reasons))
}

sites_table <- function() {
  place <- joined(adsl$SITEGR1, adsl$SITEID)
  keep <- list(ITT = adsl$ITTFL == "Y", Eff = adsl$EFFFL == "Y", Com = adsl$COMP24FL == "Y")
  one <- function(name, at) {
    do.call(rbind, lapply(names(keep), function(column) {
      x <- counts(joined(name, column), name, column, at & keep[[column]])
      x[x$stat == "n", ]
    }))
  }
  rbind(do.call(rbind, lapply(sort(unique(place)), function(p) one(p, place == p))),
        one("TOTAL", rep(TRUE, nrow(adsl))))
}

demographics_table <- function() {
  values <- list("Age (y)" = adsl$AGE, "MMSE" = adsl$MMSETOT, "Duration of disease" = adsl$DURDIS,
                 "Years of education" = adsl$EDUCLVL, "Baseline weight(kg)" = adsl$WEIGHTBL,
                 "Baseline height(cm)" = adsl$HEIGHTBL, "Baseline BMI" = adsl$BMIBL)
  # Hispanic subjects are counted only as Hispanic.
  race <- c("WHITE" = "Caucasian", "BLACK OR AFRICAN AMERICAN" = "African Descent",
            "AMERICAN INDIAN OR ALASKA NATIVE" = "Other")[adsl$RACE]
  race[adsl$ETHNIC == "HISPANIC OR LATINO"] <- "Hispanic"
  groups <- list("Age (y)" = paste(adsl$AGEGR1, "yrs"),
                 "Sex" = ifelse(adsl$SEX == "M", "Male", "Female"), "Race (Origin)" = race,
                 "Duration of disease" = paste(adsl$DURDSGR1, "months"),
                 "Baseline BMI" = adsl$BMIBLGR1)
  layout <- demographics_layout(shell_of("t14-2-01"))
  do.call(rbind, lapply(layout$sections, function(s) {
    x <- values[[s]]
    g <- groups[[s]]
    levels <- layout$categories[[s]]
    if (!is.null(g) && !all(g %in% levels)) {
      stop(s, ": the data has ", toString(unique(g)), "; the shell has ", toString(levels))
    }
    chi_p <- if (!is.null(g)) chi_square_p(table(g, arm))
    rbind(
      if (is.null(x)) {
        every <- counts(s, s, s, !is.na(g))
        rbind(every[every$stat == "n", ], p_row(s, s, s, chi_p))
      } else {
        rbind(statistics(s, s, s, x, arm, TRUE), p_row(s, s, s, anova(lm(x ~ arm))[1, 5]))
      },
      do.call(rbind, lapply(levels, function(level) {
        id <- joined(s, level)
        rbind(counts(id, s, level, g == level, zero_pct = FALSE, small = TRUE),
              if (!is.null(x) && level == levels[1]) p_row(id, s, level, chi_p))
      })))
  }))
}

exposure_table <- function() {
  shell <- shell_of("t14-4-01")
  groups <- shell_list(shell, "Column groups")
  measures <- shell_list(shell, "Dose measures")
  keep <- list(adsl$COMP24FL == "Y", adsl$SAFFL == "Y")
  values <- list(adsl$AVGDD, adsl$CUMDOSE)
  header <- do.call(rbind, Map(function(group, k) {
    rows_for(joined("pop_n", group), "Population", "N", all_arms, "denom", table(arm[k]))
  }, groups, keep))
  rbind(header, do.call(rbind, Map(function(group, k) {
    do.call(rbind, Map(function(measure, x) {
      statistics(joined(group, measure), group, measure, x[k], arm[k])
    }, measures, values))
  }, groups, keep)))
}

# Baseline and Week 24 are the ADVS records with that analysis visit. End of Trt. is the
# last planned week visit on or before Week 24.
#
# This script rebuilds what the CSR did, so the choice was tested on all 360 End of Trt.
# numbers of the three tables:
# - last planned visit on or before Week 24, no treatment date: 359 match, every n matches
# - the same, only up to the last dose date (TRTEDT):            80 match, no n matches
# - the ADVS records named "End of Treatment":                   69 match, no n matches
# The shell says "last on-treatment assessment". The CSR did not use the last dose date.
# This is an open point for the reviewers, not a correction of the CSR.
advs <- read_data("advs")
advs <- advs[advs$SAFFL == "Y" & !is.na(advs$AVAL), ]
week <- suppressWarnings(as.numeric(sub("^WEEK ", "", advs$VISIT)))
last_visit <- advs[!is.na(week) & week <= 24, ]
last_visit <- last_visit[order(last_visit$VISITNUM, last_visit$ADT, last_visit$VSSEQ), ]
last_visit <- last_visit[!duplicated(last_visit[c("USUBJID", "PARAMCD", "ATPT")],
                                     fromLast = TRUE), ]
last_visit$AVISIT <- "End of Trt."
visits <- rbind(advs[advs$AVISIT %in% c("Baseline", "Week 24") & advs$ANL01FL == "Y", ],
                last_visit)
stopifnot(!anyDuplicated(visits[c("USUBJID", "PARAMCD", "ATPT", "AVISIT")]))
visit_rows <- function(block, code, position, times, change) {
  stopifnot(times %in% visits$AVISIT)
  do.call(rbind, lapply(times, function(time) {
    x <- visits[visits$PARAMCD == code & visits$ATPT == position & visits$AVISIT == time, ]
    statistics(joined(block, time), block, time, if (change) x$CHG else x$AVAL,
               factor(x$TRTA, all_arms))
  }))
}
vital_table <- function(table_id, change) {
  shell <- shell_of(table_id)
  codes <- c("SYSBP", "DIABP", "PULSE")
  measures <- shell_list(shell, "Measures")
  do.call(rbind, lapply(seq_along(codes), function(m) {
    do.call(rbind, lapply(shell_list(shell, "Positions for each measure"), function(p) {
      visit_rows(joined(measures[m], p), codes[m], p, shell_times(shell), change)
    }))
  }))
}
weight_table <- function() {
  times <- shell_times(shell_of("t14-7-03"))
  measures <- shell_list(shell_of("t14-7-03"), "Measures")
  rbind(visit_rows(measures[1], "WEIGHT", "", times, FALSE),
        visit_rows(measures[2], "WEIGHT", "", times[-1], TRUE))
}

# Every medication record of a subject in ADSL is used.
# The order is that of the CSR: classes by name, then medications by the Placebo count.
medications_table <- function() {
  cm <- read_data("cm")
  cm <- cm[cm$USUBJID %in% adsl$USUBJID, ]
  top <- "Patients receiving at least one concomitant medication"
  row <- function(id, section, label, used) {
    counts(id, section, label, adsl$USUBJID %in% cm$USUBJID[used], total = FALSE,
           zero_pct = FALSE)
  }
  drugs <- unique(cm[c("CMCLAS", "CMDECOD")])
  placebo <- vapply(seq_len(nrow(drugs)), function(i) {
    used <- cm$CMCLAS == drugs$CMCLAS[i] & cm$CMDECOD == drugs$CMDECOD[i]
    sum(arm == "Placebo" & adsl$USUBJID %in% cm$USUBJID[used])
  }, numeric(1))
  drugs <- drugs[order(drugs$CMCLAS, -placebo, drugs$CMDECOD), ]
  rbind(row("any", top, top, rep(TRUE, nrow(cm))),
        do.call(rbind, lapply(unique(drugs$CMCLAS), function(class) {
          rbind(row(class, class, class, cm$CMCLAS == class),
                do.call(rbind, lapply(drugs$CMDECOD[drugs$CMCLAS == class], function(drug) {
                  row(joined(class, drug), class, drug,
                      cm$CMCLAS == class & cm$CMDECOD == drug)
                })))
        })))
}

# The text rows come from the reference, because only the numbers are compared.
# N in the header is counted in ADSL.
with_top <- function(numbers, reference) {
  text <- reference[reference$stat == "text", names(numbers)]
  top <- text$section != "Footnote"
  n <- n_with_total(setNames(as.vector(table(arm)), all_arms))
  n <- n[names(n) %in% reference$arm[reference$row_id == "pop_n"]]
  out <- rbind(text[top, ],
               if (length(n) > 0) rows_for("pop_n", "Population", "N", names(n), "denom", n),
               numbers, text[!top, ])
  rownames(out) <- NULL
  out
}

# Always returns the same columns, also when there is no difference.
compare <- function(table_id, numbers) {
  settings <- read_settings(file.path("data", "scoring_settings.csv"), table_id)
  reference <- read_table_csv(settings$reference_file)
  made <- cbind(table_id = table_id, with_top(numbers, reference))
  results <- compare_tables(reference, made, settings)
  flags <- results[results$result == "fail", ]
  message(table_id, ": ", sum(reference$stat != "text"), " numbers, ", nrow(results),
          " results, ", nrow(flags), " differences")
  data.frame(table_id = rep(table_id, nrow(flags)), row_id = flags$row_id,
             arm = flags$arm, stat = flags$stat, error_type = flags$error_type,
             risk_class = flags$risk_class, csr_value = flags$expected,
             adam_value = flags$found, judgment = rep("", nrow(flags)))
}

made <- list(
  "t14-1-01" = population_table(), "t14-1-02" = disposition_table(),
  "t14-1-03" = sites_table(), "t14-2-01" = demographics_table(),
  "t14-4-01" = exposure_table(), "t14-7-01" = vital_table("t14-7-01", FALSE),
  "t14-7-02" = vital_table("t14-7-02", TRUE), "t14-7-03" = weight_table(),
  "t14-7-04" = medications_table()
)
found <- do.call(rbind, Map(compare, names(made), made))
rownames(found) <- NULL

path <- file.path("data", "discrepancies.csv")
key <- function(x) {
  paste(x$table_id, x$row_id, x$arm, x$stat, x$error_type, x$csr_value, x$adam_value)
}
old <- read.csv(path, colClasses = "character", na.strings = character())
stopifnot(identical(names(old), names(found)))
kept <- match(key(found), key(old))
found$judgment <- ifelse(is.na(kept), "", old$judgment[kept])
# Keep the rows of tables that this script does not cover.
found <- rbind(old[!old$table_id %in% names(made), ], found)
write.csv(found, path, row.names = FALSE)
message("Saved ", nrow(found), " rows in ", path)
