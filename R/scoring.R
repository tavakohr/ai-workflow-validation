# Score what QC did, with the CSR as the gold standard. This runs only after
# production and QC are finished.
#
# An error is a cell where production differs from the CSR. It is caught if a QC
# flag covers that cell. A QC flag that covers no error is a false flag.

# Cut the row ids inside cell names to the CSR width, so names can be compared.
fit_cells <- function(cells, settings) {
  vapply(split_cells(cells), function(names) {
    parts <- strsplit(names, " @ ", fixed = TRUE)
    names <- vapply(parts, function(x) {
      if (length(x) != 3) return(paste(x, collapse = " @ "))
      row <- data.frame(row_id = x[1], section = "", label = "", stat = "n")
      paste(fit_terms(row, settings)$row_id, x[2], x[3], sep = " @ ")
    }, character(1))
    paste(names, collapse = " ;; ")
  }, character(1), USE.NAMES = FALSE)
}

# One row per error, and one row per false flag.
# production and qc_draft are output tables, or NULL if the code failed.
score_table <- function(reference, production, qc_draft, qc_flags, settings) {
  flags <- qc_flags[qc_flags$result == "fail", ]
  if (is.null(production)) {
    errors <- code_failed("no table")
    errors$cells <- "code run"
  } else {
    results <- compare_tables(reference, production, settings)
    errors <- results[results$result == "fail", ]
  }
  flag_cells <- split_cells(fit_cells(flags$cells, settings))
  covering <- lapply(errors$cells, function(cell) {
    which(vapply(flag_cells, function(x) cell %in% x, logical(1)))
  })
  sources <- vapply(covering, function(i) {
    paste(sort(unique(flags$source[i])), collapse = " and ")
  }, character(1))

  # The QC draft value for the same cell, to show shared errors.
  qc_value <- rep(if (is.null(qc_draft)) "no table" else "a table", nrow(errors))
  if (!is.null(qc_draft) && !is.null(production)) {
    qc_results <- compare_tables(reference, qc_draft, settings)
    at <- match(paste(errors$check, errors$cells), paste(qc_results$check, qc_results$cells))
    qc_value <- ifelse(is.na(at), "no value", qc_results$found[at])
  }
  error_rows <- data.frame(
    outcome = ifelse(sources == "", "not flagged", "caught"),
    error_type = errors$error_type, risk_class = errors$risk_class,
    cell = errors$cells, csr_value = errors$expected, production_value = errors$found,
    qc_draft_value = qc_value, flagged_by = sources
  )
  is_false <- !vapply(flag_cells, function(x) any(x %in% errors$cells), logical(1))
  false_flags <- flags[is_false, ]
  false_rows <- data.frame(
    outcome = rep("false flag", nrow(false_flags)),
    error_type = false_flags$error_type, risk_class = false_flags$risk_class,
    cell = fit_cells(false_flags$cells, settings),
    csr_value = rep("", nrow(false_flags)), production_value = false_flags$found,
    qc_draft_value = ifelse(false_flags$source == "QC draft", false_flags$expected, ""),
    flagged_by = false_flags$source
  )
  out <- rbind(error_rows, false_rows)
  # A person fills in the last two columns.
  out$judgment <- rep("", nrow(out))
  out$distinct_error <- rep("", nrow(out))
  rownames(out) <- NULL
  out
}

# Judgments that count as caught or missed. The last three name the cause of a
# difference from the CSR that is not a plain mistake in the code:
# - document conflict: two input documents disagree, and the draft followed one.
# - undocumented CSR rule: the CSR follows a rule that no input document gives.
# - rounding difference: the CSR and the draft round the same number differently.
counted_judgments <- c("production error", "document conflict", "undocumented CSR rule",
                       "rounding difference")
judgments <- c(counted_judgments, "CSR and ADaM discrepancy", "reference error")

# Counts by error type and risk, for cells and for distinct errors.
# An error that QC did not flag stays "waiting for judgment" until a person decides.
# A "CSR and ADaM discrepancy" is not counted as a production error.
summarize_scores <- function(scores) {
  bad <- setdiff(scores$judgment, c("", judgments))
  if (length(bad) > 0) stop("Unknown judgment: ", bad[1], call. = FALSE)
  group <- rep("false_flags", nrow(scores))
  is_error <- scores$outcome != "false flag"
  group[is_error & scores$judgment == ""] <- "waiting"
  counted <- scores$judgment %in% counted_judgments
  group[is_error & counted] <- "missed"
  group[scores$outcome == "caught" & counted] <- "caught"
  group[is_error & scores$judgment == "CSR and ADaM discrepancy"] <- "discrepancy"
  group[is_error & scores$judgment == "reference error"] <- "reference_error"
  groups <- c("caught", "missed", "false_flags", "waiting", "discrepancy", "reference_error")
  types <- unique(scores[c("error_type", "risk_class")])
  types <- types[order(match(types$risk_class, c("Blocking", "Medium", "Low")),
                       types$error_type), ]
  count <- function(type, risk, name) {
    sum(scores$error_type == type & scores$risk_class == risk & group == name)
  }
  cells <- types
  for (name in groups) {
    cells[[name]] <- mapply(count, types$error_type, types$risk_class,
                            MoreArgs = list(name = name), USE.NAMES = FALSE)
  }
  rownames(cells) <- NULL

  # A distinct error is caught if QC flagged at least one of its cells. Its risk
  # is the highest risk among its cells.
  real <- scores[group %in% c("caught", "missed"), ]
  if (any(real$distinct_error == "")) {
    stop("Give each counted error a distinct_error name.", call. = FALSE)
  }
  distinct <- do.call(rbind, lapply(split(real, real$distinct_error), function(x) {
    risk <- c("Blocking", "Medium", "Low")
    if (length(unique(x$judgment)) > 1) {
      stop("One distinct error has two judgments: ", x$distinct_error[1], call. = FALSE)
    }
    data.frame(distinct_error = x$distinct_error[1], judgment = x$judgment[1],
               risk_class = risk[min(match(x$risk_class, risk))],
               cells = nrow(x), caught = any(x$outcome == "caught"))
  }))
  if (is.null(distinct)) {
    distinct <- data.frame(distinct_error = character(), judgment = character(),
                           risk_class = character(),
                           cells = integer(), caught = logical())
  }
  rownames(distinct) <- NULL
  list(cells = cells, distinct = distinct)
}
