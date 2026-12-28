# Small made-up tables for sections 14-1, 14-2, 14-4, and 14-7. The data are random
# numbers with a fixed seed. No number here comes from a study. The shells are the
# approved ones, for the layout only. This file runs before helper-tables.R loads the
# rules, so it only defines functions. eff_line() and away() are in helper-efficacy.R.

sum_tables <- c(sum_population = "t14-1-01", sum_disposition = "t14-1-02",
                sum_sites = "t14-1-03", sum_demographics = "t14-2-01",
                sum_demographics_short = "demog", sum_exposure = "t14-4-01",
                sum_vital_signs = "t14-7-01", sum_vital_change = "t14-7-02",
                sum_weight = "t14-7-03", sum_medications = "t14-7-04")
sum_n <- c("Placebo" = 40, "Xanomeline Low Dose" = 38, "Xanomeline High Dose" = 36)
sum_shell <- function(kind) file.path("..", "..", "drafts", sum_tables[[kind]], "2_shell.md")

# Made-up subjects. Every one is in the ITT and the safety population.
sum_subjects <- function() {
  set.seed(7)
  size <- sum(sum_n)
  d <- data.frame(arm = factor(rep(names(sum_n), sum_n), names(sum_n)))
  within <- ave(seq_len(size), d$arm, FUN = seq_along)
  # Three large sites, and two small ones that are pooled.
  d$site <- c("701", "701", "701", "702", "702", "703", "703", "703", "704", "705")[
    within %% 10 + 1]
  d$site[d$site == "704" & within > 20] <- "701"
  d$site[d$site == "705" & within > 20] <- "702"
  d$pool <- ifelse(d$site %in% c("704", "705"), "900", d$site)
  d$eff <- within > 3
  d$com24 <- d$eff & runif(size) < 0.5
  d$com26 <- d$com24 & runif(size) < 0.9
  d$reason <- ifelse(d$com24, "", sample(c("Adverse Event", "Lack of Efficacy[2]",
                                           "Sponsor decision"), size, TRUE))
  d$age <- round(runif(size, 52, 89))
  d$sex <- sample(c("Male", "Female"), size, TRUE)
  d$race <- sample(c("Caucasian", "African Descent", "Hispanic"), size, TRUE, c(8, 1, 1))
  d$race[size] <- "Other"
  d$mmse <- round(runif(size, 10, 24))
  d$months <- round(runif(size, 3, 150), 1)
  d$school <- round(runif(size, 4, 22))
  d$weight <- round(rnorm(size, 68, 12), 1)
  d$height <- round(rnorm(size, 164, 9), 1)
  d$bmi <- round(d$weight / (d$height / 100)^2, 1)
  d
}
sum_all_n <- function() {
  d <- sum_subjects()
  one <- function(name, keep) {
    data.frame(population = name, arm = names(sum_n), n = as.vector(table(d$arm[keep])))
  }
  rbind(one("ITT", TRUE), one("All subjects", TRUE), one("Safety", TRUE),
        one("Efficacy", d$eff), one("Completers", d$com24))
}

sum_wrap <- function(kind, numbers, total = FALSE, header = TRUE) {
  text <- summary_shell_text(sum_shell(kind))
  top <- text$row_id %in% c("population", "title")
  as_rows <- function(x, section) {
    if (nrow(x) > 0) eff_line(x$row_id, section, "", "", "text", x$value)
  }
  n <- if (total) n_with_total(sum_n) else sum_n
  out <- rbind(as_rows(text[top, ], "Title"),
               if (header) eff_line("pop_n", "Population", "N", names(n), "denom", n),
               numbers, as_rows(text[!top, ], "Footnote"))
  rownames(out) <- NULL
  out
}

# Counts of TRUE values by treatment, and in total.
sum_counts <- function(x, arm, total = TRUE) {
  n <- setNames(as.vector(table(arm[x])), names(sum_n))
  if (total) n_with_total(n) else n
}
sum_count_rows <- function(id, section, label, n, zero_pct, small = "rounded") {
  big_n <- if (length(n) == 4) n_with_total(sum_n) else sum_n
  pct <- half_up(100 * n / big_n, 0)
  if (small == "<1") pct[n > 0 & 100 * n < big_n] <- "<1"
  some <- zero_pct | n > 0
  rbind(eff_line(id, section, label, names(n), "n", n),
        if (any(some)) eff_line(id, section, label, names(n)[some], "pct", pct[some]))
}
sum_stat_rows <- function(id, section, label, x, arm, total = FALSE) {
  groups <- split(x, arm)
  if (total) groups$Total <- x
  do.call(rbind, lapply(names(groups), function(a) {
    y <- groups[[a]]
    value <- c(n = length(y), mean = away(mean(y), 1), sd = away(sd(y), 2),
               median = away(median(y), 1), min = away(min(y), 1), max = away(max(y), 1))
    eff_line(id, section, label, a, names(value), value)
  }))
}
sum_p <- function(id, section, label, p) {
  eff_line(id, section, label, "Overall", "pvalue", four_decimals(p))
}

fake_population <- function() {
  d <- sum_subjects()
  rows <- shell_list(sum_shell("sum_population"), "Populations")
  keep <- list(rep(TRUE, nrow(d)), rep(TRUE, nrow(d)), d$eff, d$com24, d$com26)
  sum_wrap("sum_population", do.call(rbind, Map(function(row, x) {
    sum_count_rows(row, "Population", row, sum_counts(x, d$arm), TRUE)
  }, rows, keep)), total = TRUE)
}

fake_disposition <- function() {
  d <- sum_subjects()
  shell <- sum_shell("sum_disposition")
  sections <- c("Completion Status", "Reason for Early Termination (prior to Week 24)")
  tested <- shell_list(shell, "Rows with a p-value")
  one <- function(section, label) {
    x <- if (section == sections[1]) {
      if (label == "Missing") rep(FALSE, nrow(d)) else d$com24 == startsWith(label, "Completed")
    } else {
      d$reason == label
    }
    id <- paste(section, label, sep = " | ")
    rbind(sum_count_rows(id, section, label, sum_counts(x, d$arm), TRUE),
          if (label %in% tested) sum_p(id, section, label, fisher.test(table(x, d$arm))$p.value))
  }
  sum_wrap("sum_disposition", do.call(rbind, lapply(sections, function(section) {
    labels <- shell_list(shell, paste("Rows of", section))
    do.call(rbind, lapply(labels, function(label) one(section, label)))
  })), total = TRUE)
}

fake_sites <- function() {
  d <- sum_subjects()
  keep <- list(ITT = rep(TRUE, nrow(d)), Eff = d$eff, Com = d$com24)
  place <- paste(d$pool, d$site, sep = " | ")
  one <- function(name, at) {
    do.call(rbind, lapply(names(keep), function(column) {
      n <- sum_counts(at & keep[[column]], d$arm)
      eff_line(paste(name, column, sep = " | "), name, column, names(n), "n", n)
    }))
  }
  sum_wrap("sum_sites", rbind(
    do.call(rbind, lapply(sort(unique(place)), function(p) one(p, place == p))),
    one("TOTAL", rep(TRUE, nrow(d)))), total = TRUE)
}

sum_groups <- function(d) {
  cut_at <- function(x, breaks, labels) labels[findInterval(x, breaks) + 1]
  list("Age (y)" = cut_at(d$age, c(65, 80.5), c("<65 yrs", "65-80 yrs", ">80 yrs")),
       "Sex" = d$sex, "Race (Origin)" = d$race,
       "Duration of disease" = cut_at(d$months, 12, c("<12 months", ">=12 months")),
       "Baseline BMI" = cut_at(d$bmi, c(25, 30), c("<25", "25-<30", ">=30")))
}

fake_demographics <- function() {
  d <- sum_subjects()
  layout <- demographics_layout(sum_shell("sum_demographics"))
  values <- list("Age (y)" = d$age, "MMSE" = d$mmse, "Duration of disease" = d$months,
                 "Years of education" = d$school, "Baseline weight(kg)" = d$weight,
                 "Baseline height(cm)" = d$height, "Baseline BMI" = d$bmi)
  groups <- sum_groups(d)
  one <- function(section) {
    x <- values[[section]]
    g <- groups[[section]]
    chi_p <- if (!is.null(g)) chi_square_p(table(g, d$arm))
    levels <- layout$categories[[section]]
    n <- n_with_total(sum_n)
    rbind(
      if (is.null(x)) {
        rbind(eff_line(section, section, section, names(n), "n", n),
              sum_p(section, section, section, chi_p))
      } else {
        rbind(sum_stat_rows(section, section, section, x, d$arm, TRUE),
              sum_p(section, section, section, anova(lm(x ~ d$arm))[1, 5]))
      },
      do.call(rbind, lapply(levels, function(level) {
        id <- paste(section, level, sep = " | ")
        rbind(sum_count_rows(id, section, level, sum_counts(g == level, d$arm), FALSE, "<1"),
              if (!is.null(x) && level == levels[1]) sum_p(id, section, level, chi_p))
      }))
    )
  }
  sum_wrap("sum_demographics", do.call(rbind, lapply(layout$sections, one)), total = TRUE)
}

fake_demographics_short <- function() {
  d <- sum_subjects()
  groups <- sum_groups(d)
  n <- n_with_total(sum_n)
  rows <- short_demographics
  stats <- sum_stat_rows("age", "Age (y)", "", d$age, d$arm, TRUE)
  one <- function(i) {
    row <- rows[i, ]
    stat <- sub("^age_", "", row$row_id)
    if (stat %in% c("mean", "sd", "median", "min", "max")) {
      x <- stats[stats$stat == stat, ]
      return(eff_line(row$row_id, row$section, row$label, x$arm, stat, x$value))
    }
    if (row$label == "n") {
      return(eff_line(row$row_id, row$section, "n", names(n), "n", n))
    }
    count <- sum_counts(groups[[row$section]] == row$label, d$arm)
    sum_count_rows(row$row_id, row$section, row$label, count, FALSE, "<1")
  }
  sum_wrap("sum_demographics_short", do.call(rbind, lapply(seq_len(nrow(rows)), one)),
           total = TRUE)
}

fake_exposure <- function() {
  d <- sum_subjects()
  set.seed(8)
  shell <- sum_shell("sum_exposure")
  groups <- shell_list(shell, "Column groups")
  measures <- shell_list(shell, "Dose measures")
  days <- ifelse(d$com24, round(runif(nrow(d), 160, 200)), round(runif(nrow(d), 2, 160)))
  first <- pmin(days, 14)
  total <- ifelse(d$arm == "Placebo", 0,
                  ifelse(d$arm == active_arms[1], 54 * days, 54 * first + 81 * (days - first)))
  values <- list(round(total / days, 1), total)
  keep <- list(d$com24, rep(TRUE, nrow(d)))
  heads <- do.call(rbind, Map(function(group, k) {
    eff_line(paste("pop_n", group, sep = " | "), "Population", "N", names(sum_n), "denom",
             as.vector(table(d$arm[k])))
  }, groups, keep))
  numbers <- do.call(rbind, Map(function(group, k) {
    do.call(rbind, Map(function(measure, x) {
      sum_stat_rows(paste(group, measure, sep = " | "), group, measure, x[k], d$arm[k])
    }, measures, values))
  }, groups, keep))
  sum_wrap("sum_exposure", rbind(heads, numbers), header = FALSE)
}

# One measure at baseline, Week 24, and the end of treatment. Some subjects have no
# Week 24 value. Their last value is earlier.
sum_visits <- function(center, spread, seed) {
  d <- sum_subjects()
  set.seed(seed)
  size <- nrow(d)
  base <- round(rnorm(size, center, spread), 1)
  last <- round(base + rnorm(size, 0, spread / 3), 1)
  list(arm = d$arm, base = base, last = last, there = d$com24)
}
sum_visit_rows <- function(block, v, times, change) {
  value <- function(time) {
    x <- if (time == "Baseline") v$base else v$last
    if (change) round(x - v$base, 1) else x
  }
  do.call(rbind, lapply(times, function(time) {
    keep <- if (time == "Week 24") v$there else rep(TRUE, length(v$base))
    sum_stat_rows(paste(block, time, sep = " | "), block, time, value(time)[keep], v$arm[keep])
  }))
}
fake_vital_signs <- function(kind) {
  shell <- sum_shell(kind)
  measures <- shell_list(shell, "Measures")
  positions <- shell_list(shell, "Positions for each measure")
  center <- c(140, 75, 72)
  sum_wrap(kind, do.call(rbind, lapply(seq_along(measures), function(m) {
    do.call(rbind, lapply(seq_along(positions), function(p) {
      sum_visit_rows(paste(measures[m], positions[p], sep = " | "),
                     sum_visits(center[m], 7, 10 * m + p), shell_times(shell),
                     kind == "sum_vital_change")
    }))
  })))
}
fake_weight <- function() {
  shell <- sum_shell("sum_weight")
  measures <- shell_list(shell, "Measures")
  v <- sum_visits(68, 12, 3)
  sum_wrap("sum_weight", rbind(
    sum_visit_rows(measures[1], v, shell_times(shell), FALSE),
    sum_visit_rows(measures[2], v, shell_times(shell)[-1], TRUE)))
}

fake_medications <- function() {
  d <- sum_subjects()
  set.seed(9)
  size <- nrow(d)
  drugs <- c("A CLASS | DRUG B" = 0.3, "A CLASS | DRUG A" = 0.1, "A CLASS | DRUG C" = 0.05,
             "B CLASS | DRUG D" = 0.2, "UNCODED | UNCODED" = 0.6)
  taken <- lapply(drugs, function(share) runif(size) < share)
  class <- sub(" [|] .*$", "", names(drugs))
  any_of <- function(x) Reduce(`|`, x)
  top <- "Patients receiving at least one concomitant medication"
  row <- function(id, section, label, x) {
    sum_count_rows(id, section, label, sum_counts(x, d$arm, FALSE), FALSE)
  }
  rows <- lapply(unique(class), function(group) {
    mine <- which(class == group)
    placebo <- vapply(taken[mine], function(x) sum(x & d$arm == "Placebo"), numeric(1))
    mine <- mine[order(-placebo, names(drugs)[mine])]
    rbind(row(group, group, group, any_of(taken[mine])),
          do.call(rbind, lapply(mine, function(i) {
            row(names(drugs)[i], group, sub("^.*? [|] ", "", names(drugs)[i], perl = TRUE),
                taken[[i]])
          })))
  })
  sum_wrap("sum_medications", rbind(row("any", top, top, any_of(taken)), do.call(rbind, rows)))
}

fake_sum <- list(
  sum_population = fake_population, sum_disposition = fake_disposition, sum_sites = fake_sites,
  sum_demographics = fake_demographics, sum_demographics_short = fake_demographics_short,
  sum_exposure = fake_exposure,
  sum_vital_signs = function() fake_vital_signs("sum_vital_signs"),
  sum_vital_change = function() fake_vital_signs("sum_vital_change"),
  sum_weight = fake_weight, sum_medications = fake_medications
)
sum_flags <- function(table, kind) {
  results <- find_rule_set(kind)(table, sum_shell(kind), sum_n, list(all_n = sum_all_n()))
  stopifnot(!anyNA(results$result))
  results[results$result == "fail", ]
}
