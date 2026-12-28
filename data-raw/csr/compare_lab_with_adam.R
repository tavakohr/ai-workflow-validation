# List where the CSR laboratory displays and the ADaM data differ.
# Run from the project root: Rscript data-raw/csr/compare_lab_with_adam.R
#
# Input:  the reference tables, and the lab data files in data-raw/, kept local
# Output: data/discrepancies.csv, a list for human judgment
#
# The reference tables stay as they are. This script never changes them.
# The judgment column is filled in by a person. A new run keeps it.
#
# How each table is made from the data. These rules come from define.xml and the
# SAP. They were tested against the CSR before the shells and the QC rules were
# written. The result of that test is not in the input packs.
# - 14-6.01: AVAL and CHG by analysis visit.
# - 14-6.02: the flagged record (ANL01FL) of each subject, with LBNRIND.
# - 14-6.03: the flagged record of the change parameters, with ANRIND.
# - 14-6.04: ANRIND by BNRIND at each week.
# - 14-6.05: the flagged record, with ANRIND by BNRIND.
# - 14-6.06: the highest AVAL from Week 2 to Week 24, by BASE.
# The "End of Treatment" records repeat the flag of the visit they come from. They
# are left out where the flag is used.

source(file.path("data-raw", "download_sources.R"))
for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

read_data <- function(name) {
  as.data.frame(haven::read_xpt(file.path("data-raw", paste0(name, ".xpt"))))
}
level_of <- c(L = "Low", N = "Normal", H = "High",
              LOW = "Low", NORMAL = "Normal", HIGH = "High")
end_of_treatment <- 99

# The table rows and test codes of a shell.
shell_codes <- function(table_id) {
  lines <- readLines(file.path("drafts", table_id, "2_shell.md"))
  cells <- strsplit(grep("^[|] (CHEMISTRY|HEMATOLOGY) ", lines, value = TRUE), " *[|] *")
  data.frame(section = vapply(cells, `[`, "", 2), name = vapply(cells, `[`, "", 3),
             code = vapply(cells, `[`, "", 4))
}

rows_for <- function(row_id, section, label, arm, stat, value) {
  out <- data.frame(row_id = row_id, section = section, label = label, arm = arm,
                    stat = stat, value = as.character(value))
  out[out$value != "", ]
}
# Round half away from zero. A small negative value keeps its sign, as in the CSR.
round_away <- function(x, digits) paste0(ifelse(x < 0, "-", ""), half_up(abs(x), digits))
percent <- function(n, total) ifelse(n == 0, "", half_up(100 * n / pmax(total, 1), 0))

means_table <- function(lab, codes, visits) {
  weeks <- as_number(sub("^Wk ", "", visits))
  weeks[c(1, length(weeks))] <- c(0, end_of_treatment)
  one <- function(k, v) {
    x <- lab[lab$PARAMCD == codes$code[k] & lab$AVISITN %in% weeks[v], ]
    by_arm <- function(values, f) {
      vapply(all_arms, function(arm) {
        x <- values[x$TRTA == arm]
        f(x[!is.na(x)])
      }, "")
    }
    add <- function(stat, value) {
      rows_for(joined(codes$name[k], visits[v]), codes$section[k], visits[v], all_arms,
               stat, value)
    }
    mean_text <- function(x) round_away(mean(x), 1)
    sd_text <- function(x) half_up(sd(x), 2)
    out <- rbind(add("n", by_arm(x$AVAL, function(x) as.character(length(x)))),
                 add("mean", by_arm(x$AVAL, mean_text)), add("sd", by_arm(x$AVAL, sd_text)))
    if (v == 1) return(out)
    rbind(out, add("chg_mean", by_arm(x$CHG, mean_text)), add("chg_sd", by_arm(x$CHG, sd_text)))
  }
  grid <- expand.grid(v = seq_along(visits), k = seq_len(nrow(codes)))
  do.call(rbind, Map(one, grid$k, grid$v))
}

range_table <- function(data, codes, variable) {
  do.call(rbind, lapply(seq_len(nrow(codes)), function(k) {
    x <- data[data$PARAMCD == codes$code[k], ]
    counts <- unclass(table(factor(level_of[x[[variable]]], levels_shown),
                            factor(x$TRTA, all_arms)))
    out <- do.call(rbind, lapply(levels_shown, function(level) {
      add <- function(stat, value) {
        rows_for(joined(codes$name[k], level), codes$section[k], level, all_arms, stat, value)
      }
      rbind(add("n", counts[level, ]), add("pct", percent(counts[level, ], colSums(counts))))
    }))
    p <- fisher_p_value(counts)
    if (is.na(p)) return(out)
    rbind(out, rows_for(codes$name[k], codes$section[k], codes$name[k], "Overall", "pvalue",
                        half_up(p, 3)))
  }))
}

# One block: the shift from baseline for one group of records.
shift_block <- function(x, block, section, name, with_p) {
  x <- x[x$category %in% levels_shown & x$baseline %in% levels_shown, ]
  counts <- table(factor(x$category, levels_shown), factor(x$TRTA, all_arms),
                  factor(x$baseline, c("Normal", "High")))
  stopifnot("A subject is low at baseline" = sum(counts) == nrow(x))
  id <- function(group) joined(block, at_baseline(group))
  groups <- dimnames(counts)[[3]]
  out <- do.call(rbind, lapply(groups, function(group) {
    rows_for(id(group), section, "n", all_arms, "denom", colSums(counts[, , group]))
  }))
  p <- if (with_p) cmh_p_value(counts) else NA
  if (!is.na(p)) {
    out <- rbind(out, rows_for(block, section, name, "Overall", "pvalue", half_up(p, 3)))
  }
  used <- shift_order[apply(counts[shift_order, , ], 1, sum) > 0]
  for (level in used) for (group in groups) {
    n <- counts[level, , group]
    out <- rbind(out, rows_for(joined(id(group), level), section, level, all_arms, "n", n),
                 rows_for(joined(id(group), level), section, level, all_arms, "pct",
                          percent(n, colSums(counts[, , group]))))
  }
  out
}

# Every table from the data. The text comes from the shell, because only the
# numbers are compared.
lab_tables_from_data <- function() {
  lab <- rbind(read_data("adlbc"), read_data("adlbh"))
  hys <- read_data("adlbhy")
  adsl <- read_data("adsl")
  big_n <- table(factor(adsl$TRT01A[adsl$SAFFL == "Y"], all_arms))
  stopifnot(lab$SAFFL == "Y", hys$SAFFL == "Y")
  lab$category <- unname(level_of[lab$ANRIND])
  lab$baseline <- unname(level_of[lab$BNRIND])
  flagged <- lab[lab$ANL01FL == "Y" & !lab$AVISITN %in% end_of_treatment, ]
  stopifnot(!duplicated(flagged[c("USUBJID", "PARAMCD")]))
  shell_of <- function(id) shell_rows(file.path("drafts", id, "2_shell.md"))

  codes <- shell_codes("t14-6-03")
  codes$code <- paste0("_", codes$code)
  weeks <- shell_of("t14-6-04")$visits
  by_visit <- shell_codes("t14-6-04")
  grid <- expand.grid(week = weeks, k = seq_len(nrow(by_visit)), stringsAsFactors = FALSE)
  shift <- shell_codes("t14-6-05")

  during <- hys[hys$AVISITN %in% 2:24 & !is.na(hys$AVAL), ]
  during <- during[order(-during$AVAL), ]
  during <- during[!duplicated(during[c("USUBJID", "PARAMCD")]), ]
  high_low <- function(x) ifelse(x == 1, "High", "Normal")
  during$category <- high_low(during$AVAL)
  during$baseline <- high_low(during$BASE)

  numbers <- list(
    "t14-6-01" = means_table(lab, shell_codes("t14-6-01"), shell_of("t14-6-01")$visits),
    "t14-6-02" = range_table(flagged, shell_codes("t14-6-02"), "LBNRIND"),
    "t14-6-03" = range_table(flagged, codes, "ANRIND"),
    "t14-6-04" = do.call(rbind, Map(function(k, week) {
      x <- lab[lab$PARAMCD == by_visit$code[k] &
                 lab$AVISITN %in% as_number(sub("^Week ", "", week)), ]
      shift_block(x, joined(by_visit$name[k], week), by_visit$section[k], by_visit$name[k], FALSE)
    }, grid$k, grid$week)),
    "t14-6-05" = do.call(rbind, lapply(seq_len(nrow(shift)), function(k) {
      shift_block(flagged[flagged$PARAMCD == shift$code[k], ], shift$name[k], shift$section[k],
                  shift$name[k], TRUE)
    })),
    "t14-6-06" = do.call(rbind, lapply(shell_of("t14-6-06")$name, function(name) {
      shift_block(during[during$PARAM == name, ], name, name, name, TRUE)
    }))
  )
  Map(function(id, made) {
    text <- shell_text(file.path("drafts", id, "2_shell.md"))
    top <- text$row_id %in% c("population", "title")
    as_rows <- function(x, section) rows_for(x$row_id, section, "", "", "text", x$value)
    out <- rbind(as_rows(text[top, ], "Title"),
                 if (id != "t14-6-01") {
                   rows_for("pop_n", "Population", "N", all_arms, "denom", big_n)
                 },
                 made, as_rows(text[!top, ], "Footnote"))
    rownames(out) <- NULL
    cbind(table_id = id, out)
  }, names(numbers), numbers)
}

# Always returns the same columns, also when there is no difference.
compare <- function(table_id, made) {
  settings <- read_settings(file.path("data", "scoring_settings.csv"), table_id)
  results <- compare_tables(read_table_csv(settings$reference_file), made, settings)
  flags <- results[results$result == "fail", ]
  message(table_id, ": ", nrow(results), " results, ", nrow(flags), " differences")
  data.frame(table_id = rep(table_id, nrow(flags)), row_id = flags$row_id,
             arm = flags$arm, stat = flags$stat, error_type = flags$error_type,
             risk_class = flags$risk_class, csr_value = flags$expected,
             adam_value = flags$found, judgment = rep("", nrow(flags)))
}

made <- lab_tables_from_data()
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
