# List where the CSR efficacy displays and the ADaM data differ.
# Run from the project root: Rscript data-raw/csr/compare_eff_with_adam.R
#
# Input:  the reference tables, and the efficacy data files in data-raw/, kept local
# Output: data/discrepancies.csv, a list for human judgment
#
# The reference tables stay as they are. This script never changes them.
# The judgment column is filled in by a person. A new run keeps it.
#
# This script was written after the shells, the QC rules, and the input packs were
# finished. What it shows is not in the packs, and the rules were not changed.
#
# How each table is made from the data. All use the efficacy subjects, the planned
# treatment, and the pooled site group (SITEGR1).
# - 14-3.01 to 14-3.09: the flagged record of each subject (ANL01FL). The p-value for
#   dose response has the dose as a number. The comparisons have treatment as groups.
# - 14-3.07: completers (COMP24FL), without LOCF records. The baseline row has only
#   the completers with a windowed Week 24 value. So n is below N in two columns.
# - 14-3.10: windowed rows are the flagged records without LOCF records.
# - 14-3.11: windowed records, unstructured covariance, the Kenward-Roger method, and
#   LS means over the three weeks with equal weight. The documents do not state the
#   last two points. This choice agrees with the CSR.
# - 14-3.12: the mean of the flagged total scores from Week 4 to Week 24. The data also
#   have this mean as a parameter, NPTOTMN. Its values do not agree with the CSR.
# - 14-3.13: the CMH test for a difference in mean scores. The CSR note says Pearson
#   chi-square. The test for general association does not agree with the CSR.

source(file.path("data-raw", "download_sources.R"))
for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(file)

# The efficacy records that can be used, with short names for the models.
read_eff <- function(name, paramcd) {
  data <- as.data.frame(haven::read_xpt(file.path("data-raw", paste0(name, ".xpt"))))
  data <- data[data$EFFFL == "Y" & data$PARAMCD == paramcd & data$ANL01FL == "Y", ]
  stopifnot(!duplicated(data[c("USUBJID", "AVISITN")]), !is.na(data$AVAL),
            data$TRTP %in% all_arms)
  data.frame(id = data$USUBJID, arm = factor(data$TRTP, all_arms), dose = data$TRTPN,
             site = factor(data$SITEGR1), sex = data$SEX, completer = data$COMP24FL == "Y",
             week = data$AVISITN, locf = data$DTYPE == "LOCF", value = data$AVAL,
             base = if (is.null(data$BASE)) NA else data$BASE)
}

rows_for <- function(row_id, section, label, arm, stat, value) {
  data.frame(row_id = row_id, section = section, label = label, arm = arm, stat = stat,
             value = as.character(value))
}
# Round half away from zero. A small negative value keeps its sign, as in the CSR.
round_away <- function(x, digits) paste0(ifelse(x < 0, "-", ""), half_up(abs(x), digits))

summary_rows <- function(id, section, label, arm, x, prefix = "", stats = NULL) {
  value <- c(n = as.character(length(x)), mean = round_away(mean(x), 1),
             sd = half_up(sd(x), 2), median = round_away(median(x), 1),
             min = round_away(min(x), 0), max = round_away(max(x), 0))
  if (!is.null(stats)) value <- value[stats]
  rows_for(id, section, label, arm, paste0(prefix, names(value)), value)
}
section_rows <- function(name, x, arm) {
  do.call(rbind, lapply(all_arms, function(a) summary_rows(name, name, name, a, x[arm == a])))
}

# The p-value, difference, SE, and confidence limits of the three comparisons.
comparison_rows <- function(d, se, df, section = "") {
  width <- qt(0.975, df) * se
  value <- list(pvalue = half_up(2 * pt(-abs(d / se), df), 3), diff = round_away(d, 1),
                diff_se = half_up(se, 2), ci_low = round_away(d - width, 1),
                ci_high = round_away(d + width, 1))
  name <- c(versus_placebo, versus_placebo, high_versus_low)
  id <- if (section == "") name else joined(section, name)
  do.call(rbind, lapply(names(value), function(stat) {
    rows_for(id, if (section == "") name else section, name, all_arms[c(2, 3, 3)], stat,
             value[[stat]])
  }))
}

# x has y, the score that the model explains. base: also adjust for the baseline.
model_rows <- function(x, section, base = TRUE) {
  adjust <- c("site", if (base) "base")
  dose <- summary(lm(reformulate(c("dose", adjust), "y"), x))$coefficients
  fit <- lm(reformulate(c("arm", adjust), "y"), x)
  terms <- paste0("arm", all_arms[2:3])
  contrast <- rbind(c(1, 0), c(0, 1), c(-1, 1))
  rbind(rows_for(joined(section, dose_test), section, dose_test, all_arms[3], "pvalue",
                 half_up(dose["dose", "Pr(>|t|)"], 3)),
        comparison_rows(as.vector(contrast %*% coef(fit)[terms]),
                        sqrt(diag(contrast %*% vcov(fit)[terms, terms] %*% t(contrast))),
                        fit$df.residual, section))
}

adas_table <- function(adas, week) {
  x <- adas[adas$week == week, ]
  x$y <- x$value - x$base
  start <- adas[adas$week == 0 & adas$id %in% x$id, ]
  later <- paste("Week", week)
  rbind(section_rows("Baseline", start$value, start$arm), section_rows(later, x$value, x$arm),
        section_rows(change_section, x$y, x$arm), model_rows(x, change_section))
}

cibic_table <- function(cibic, week) {
  x <- cibic[cibic$week == week, ]
  x$y <- x$value
  name <- paste("Week", week)
  rbind(section_rows(name, x$y, x$arm), model_rows(x, name, base = FALSE))
}

npix_table <- function(npix) {
  start <- npix[npix$week == 0, ]
  used <- npix[npix$week >= 4 & npix$week <= 24, ]
  x <- used[!duplicated(used$id), ]
  x$y <- as.vector(tapply(used$value, used$id, mean)[x$id])
  name <- "Mean of Weeks 4-24"
  rbind(section_rows("Baseline", start$value, start$arm), section_rows(name, x$y, x$arm),
        model_rows(x, name))
}

time_table <- function(adas) {
  one <- function(arm, week, kind) {
    x <- adas[adas$arm == arm & adas$week == week & (kind != "windowed" | !adas$locf), ]
    label <- switch(kind, base = "Baseline", windowed = paste0("Week ", week, " (Windowed)"),
                    locf = paste("Week", week, "LOCF"))
    id <- joined(arm, label)
    out <- summary_rows(id, arm, label, arm, x$value)
    if (kind == "base") return(out)
    rbind(out, summary_rows(id, arm, label, arm, x$base, "base_", c("mean", "sd")),
          summary_rows(id, arm, label, arm, x$value - x$base, "chg_",
                       c("mean", "sd", "median", "min", "max")))
  }
  do.call(rbind, lapply(all_arms, function(arm) {
    rbind(one(arm, 0, "base"),
          do.call(rbind, lapply(c(8, 16, 24), function(week) one(arm, week, "windowed"))),
          do.call(rbind, lapply(c(8, 16, 24), function(week) one(arm, week, "locf"))))
  }))
}

mmrm_table <- function(adas) {
  x <- adas[adas$week > 0 & !adas$locf, ]
  x$y <- x$value - x$base
  x$visit <- factor(x$week)
  x$id <- factor(x$id)
  fit <- mmrm::mmrm(y ~ arm * visit + site + base * visit + us(visit | id), data = x,
                    method = "Kenward-Roger", vcov = "Kenward-Roger-Linear")
  means <- suppressMessages(emmeans::emmeans(fit, ~arm))
  shown <- summary(means)
  tests <- summary(emmeans::contrast(means, list(c(-1, 1, 0), c(-1, 0, 1), c(0, -1, 1))))
  rbind(rows_for("LS Means", "LS Means", "LS Means", all_arms, "ls_mean",
                 round_away(shown$emmean, 1)),
        rows_for("LS Means", "LS Means", "LS Means", all_arms, "ls_se", half_up(shown$SE, 2)),
        comparison_rows(tests$estimate, tests$SE, tests$df))
}

# CMH test for a difference in mean scores between the treatments.
mean_score_p_value <- function(x) {
  groups <- split(x, x$site)
  groups <- groups[vapply(groups, nrow, 1L) > 1]
  parts <- lapply(groups, function(g) {
    n <- as.vector(table(g$arm))
    total <- as.vector(tapply(g$value, g$arm, sum, default = 0))
    list(difference = (total - n * mean(g$value))[-1],
         variance = (var(g$value) * (diag(n) - outer(n, n) / sum(n)))[-1, -1])
  })
  difference <- Reduce(`+`, lapply(parts, `[[`, "difference"))
  variance <- Reduce(`+`, lapply(parts, `[[`, "variance"))
  pchisq(sum(difference * solve(variance, difference)), length(difference), lower.tail = FALSE)
}

category_table <- function(cibic, levels) {
  do.call(rbind, lapply(c(8, 16, 24), function(week) {
    x <- cibic[cibic$week == week, ]
    name <- paste("Week", week)
    counts <- unclass(table(factor(x$value, seq_along(levels), levels), x$arm))
    total <- colSums(counts)
    rbind(rows_for(name, name, name, all_arms, "denom", total),
          rows_for(name, name, name, "Overall", "pvalue", half_up(mean_score_p_value(x), 4)),
          do.call(rbind, lapply(levels, function(level) {
            n <- counts[level, ]
            some <- n > 0
            rbind(rows_for(joined(name, level), name, level, all_arms, "n", n),
                  if (any(some)) {
                    rows_for(joined(name, level), name, level, all_arms[some], "pct",
                             half_up(100 * n[some] / total[some], 0))
                  })
          })))
  }))
}

# Every table from the data. The text comes from the shell, because only the
# numbers are compared.
eff_tables_from_data <- function() {
  adas <- read_eff("adqsadas", "ACTOT")
  cibic <- read_eff("adqscibc", "CIBICVAL")
  npix <- read_eff("adqsnpix", "NPTOT")
  shell_file <- function(id) file.path("drafts", id, "2_shell.md")
  levels <- shell_list(shell_file("t14-3-13"), "Categories")
  completers <- adas[adas$completer & !adas$locf, ]

  numbers <- list(
    "t14-3-01" = adas_table(adas, 24), "t14-3-02" = cibic_table(cibic, 24),
    "t14-3-03" = adas_table(adas, 8), "t14-3-04" = cibic_table(cibic, 8),
    "t14-3-05" = adas_table(adas, 16), "t14-3-06" = cibic_table(cibic, 16),
    "t14-3-07" = adas_table(completers, 24), "t14-3-08" = adas_table(adas[adas$sex == "M", ], 24),
    "t14-3-09" = adas_table(adas[adas$sex == "F", ], 24), "t14-3-10" = time_table(adas),
    "t14-3-11" = mmrm_table(adas), "t14-3-12" = npix_table(npix),
    "t14-3-13" = category_table(cibic, levels)
  )
  settings <- read.csv(file.path("data", "table_settings.csv"))
  population <- read.csv(file.path("data", "population_n.csv"))
  Map(function(id, made) {
    text <- shell_text(shell_file(id))
    top <- text$row_id %in% c("population", "title")
    as_rows <- function(x, section) {
      if (nrow(x) > 0) rows_for(x$row_id, section, "", "", "text", x$value)
    }
    n <- population[population$population == settings$population[settings$table_id == id], ]
    out <- rbind(as_rows(text[top, ], "Title"),
                 if (id != "t14-3-10") rows_for("pop_n", "Population", "N", n$arm, "denom", n$n),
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

made <- eff_tables_from_data()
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
