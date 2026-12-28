# Small made-up efficacy tables. The data are random numbers with a fixed seed. No
# number here comes from a study. The shells are the approved ones, for the layout only.
# This file runs before helper-tables.R loads the rules, so it only defines functions.

eff_shell <- function(id) file.path("..", "..", "drafts", id, "2_shell.md")
eff_tables <- c(eff_adas = "t14-3-01", eff_cibic = "t14-3-02", eff_npix = "t14-3-12",
                eff_time = "t14-3-10", eff_mmrm = "t14-3-11", eff_category = "t14-3-13")
eff_n <- c("Placebo" = 40, "Xanomeline Low Dose" = 38, "Xanomeline High Dose" = 36)

# A score at baseline and at three weeks for each subject.
eff_data <- function(lowest, highest, spread) {
  set.seed(14)
  arm <- rep(names(eff_n), eff_n)
  limit <- function(x) pmin(pmax(round(x), lowest), highest)
  base <- limit(rnorm(length(arm), (lowest + highest) / 2, spread))
  later <- sapply(1:3, function(k) limit(base + rnorm(length(arm), k / 4, spread / 2)))
  data.frame(arm = factor(arm, names(eff_n)), site = factor(rep_len(1:4, length(arm))),
             base = base, w1 = later[, 1], w2 = later[, 2], w3 = later[, 3])
}

away <- function(x, digits) paste0(ifelse(x < 0, "-", ""), half_up(abs(x), digits))
eff_line <- function(id, section, label, arm, stat, value) {
  data.frame(row_id = id, section = section, label = label, arm = arm, stat = stat,
             value = as.character(value))
}

eff_summary <- function(id, section, label, arm, x, prefix = "", with_n = TRUE) {
  value <- c(n = as.character(length(x)), mean = away(mean(x), 1), sd = away(sd(x), 2),
             median = away(median(x), 1), min = as.character(min(x)),
             max = as.character(max(x)))
  if (!with_n) value <- value[-1]
  eff_line(id, section, label, arm, paste0(prefix, names(value)), value)
}
eff_section <- function(name, x, arm) {
  do.call(rbind, lapply(names(eff_n), function(a) eff_summary(name, name, name, a, x[arm == a])))
}

# The three comparisons of a linear model with a treatment factor.
eff_comparisons <- function(fit, section) {
  terms <- paste0("arm", active_arms)
  contrast <- rbind(c(1, 0), c(0, 1), c(-1, 1))
  d <- as.vector(contrast %*% coef(fit)[terms])
  se <- sqrt(diag(contrast %*% vcov(fit)[terms, terms] %*% t(contrast)))
  width <- qt(0.975, fit$df.residual) * se
  name <- c(versus_placebo, versus_placebo, high_versus_low)
  id <- if (section == "") name else paste(section, name, sep = " | ")
  value <- list(pvalue = half_up(2 * pt(-abs(d / se), fit$df.residual), 3), diff = away(d, 1),
                diff_se = away(se, 2), ci_low = away(d - width, 1), ci_high = away(d + width, 1))
  do.call(rbind, lapply(names(value), function(stat) {
    eff_line(id, if (section == "") name else section, name, active_arms[c(1, 2, 2)], stat,
             value[[stat]])
  }))
}

eff_wrap <- function(kind, numbers, with_n = TRUE) {
  text <- shell_text(eff_shell(eff_tables[[kind]]))
  top <- text$row_id %in% c("population", "title")
  as_rows <- function(x, section) {
    if (nrow(x) > 0) eff_line(x$row_id, section, "", "", "text", x$value)
  }
  out <- rbind(as_rows(text[top, ], "Title"),
               if (with_n) eff_line("pop_n", "Population", "N", names(eff_n), "denom", eff_n),
               numbers, as_rows(text[!top, ], "Footnote"))
  rownames(out) <- NULL
  out
}

fake_ancova <- function(kind) {
  limits <- score_limits[[sub("eff_", "", kind)]]
  d <- eff_data(limits[1], limits[2], if (kind == "eff_cibic") 1.2 else 9)
  sections <- shell_list(eff_shell(eff_tables[[kind]]), "Sections")
  last <- sections[length(sections)]
  change <- d$w3 - d$base
  values <- if (kind == "eff_cibic") list(d$w3) else list(d$base, d$w3, change)
  y <- if (last == change_section) change else d$w3
  dose <- c(0, 54, 81)[d$arm]
  p <- summary(lm(y ~ dose + site + base, d))$coefficients["dose", 4]
  eff_wrap(kind, rbind(
    do.call(rbind, Map(function(name, x) eff_section(name, x, d$arm), sections,
                       values[seq_along(sections)])),
    eff_line(paste(last, dose_test, sep = " | "), last, dose_test, active_arms[2], "pvalue",
             half_up(p, 3)),
    eff_comparisons(lm(y ~ arm + site + base, d), last)
  ))
}

fake_mmrm <- function() {
  d <- eff_data(0, 70, 9)
  fit <- lm(w3 - base ~ arm + site + base, d)
  # LS means: each treatment, with the site groups in equal parts and the mean baseline.
  at <- cbind(1, rbind(0, c(1, 0), c(0, 1)), matrix(1 / 4, 3, 3), mean(d$base))
  ls_se <- sqrt(diag(at %*% vcov(fit) %*% t(at)))
  eff_wrap("eff_mmrm", rbind(
    eff_line("LS Means", "LS Means", "LS Means", names(eff_n), "ls_mean",
             away(as.vector(at %*% coef(fit)), 1)),
    eff_line("LS Means", "LS Means", "LS Means", names(eff_n), "ls_se", away(ls_se, 2)),
    eff_comparisons(fit, "")
  ))
}

# LOCF: 8 subjects of each treatment have no windowed value after the first week.
fake_time <- function() {
  d <- eff_data(0, 70, 9)
  gone <- ave(seq_len(nrow(d)), d$arm, FUN = seq_along) <= 8
  d$l2 <- ifelse(gone, d$w1, d$w2)
  d$l3 <- ifelse(gone, d$w1, d$w3)
  visits <- shell_list(eff_shell("t14-3-10"), "Rows for each treatment")
  columns <- c("base", "w1", "w2", "w3", "w1", "l2", "l3")
  one_row <- function(arm, i) {
    x <- d[d$arm == arm & !(gone & columns[i] %in% c("w2", "w3")), ]
    id <- paste(arm, visits[i], sep = " | ")
    score <- eff_summary(id, arm, visits[i], arm, x[[columns[i]]])
    if (i == 1) return(score)
    base <- eff_summary(id, arm, visits[i], arm, x$base, "base_", FALSE)
    rbind(score, base[base$stat %in% c("base_mean", "base_sd"), ],
          eff_summary(id, arm, visits[i], arm, x[[columns[i]]] - x$base, "chg_", FALSE))
  }
  each <- expand.grid(i = seq_along(visits), arm = names(eff_n), stringsAsFactors = FALSE)
  eff_wrap("eff_time", do.call(rbind, Map(one_row, each$arm, each$i)), with_n = FALSE)
}

fake_category <- function() {
  d <- eff_data(1, 7, 1.2)
  shell <- eff_shell("t14-3-13")
  weeks <- shell_list(shell, "Weeks")
  levels <- shell_list(shell, "Categories")
  one_week <- function(k) {
    score <- d[[paste0("w", k)]]
    counts <- unclass(table(factor(score, 1:7), d$arm))
    total <- colSums(counts)
    p <- mantelhaen.test(table(d$arm, score, d$site))$p.value
    one_level <- function(i) {
      id <- paste(weeks[k], levels[i], sep = " | ")
      some <- counts[i, ] > 0
      rbind(eff_line(id, weeks[k], levels[i], names(eff_n), "n", counts[i, ]),
            if (any(some)) eff_line(id, weeks[k], levels[i], names(eff_n)[some], "pct",
                                    half_up(100 * counts[i, some] / total[some], 0)))
    }
    rbind(eff_line(weeks[k], weeks[k], weeks[k], names(eff_n), "denom", total),
          eff_line(weeks[k], weeks[k], weeks[k], "Overall", "pvalue", half_up(p, 4)),
          do.call(rbind, lapply(1:7, one_level)))
  }
  eff_wrap("eff_category", do.call(rbind, lapply(1:3, one_week)))
}

fake_eff <- list(
  eff_adas = function() fake_ancova("eff_adas"), eff_cibic = function() fake_ancova("eff_cibic"),
  eff_npix = function() fake_ancova("eff_npix"), eff_time = fake_time,
  eff_mmrm = fake_mmrm, eff_category = fake_category
)
eff_flags <- function(table, kind, n = eff_n) {
  results <- find_rule_set(kind)(table, eff_shell(eff_tables[[kind]]), n, list())
  stopifnot(!anyNA(results$result))
  results[results$result == "fail", ]
}
