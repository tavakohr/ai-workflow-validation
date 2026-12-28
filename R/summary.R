# Sum the judged scores over many tables. The counts use summarize_scores().

# The section of a table, such as 14-3 for t14-3-12.
section_of <- function(table_id) sub("^t(\\d+-\\d+)-.*$", "\\1", table_id)

# Add the cause of each false flag to the scores. Each false flag needs a cause.
add_false_causes <- function(scores, causes) {
  is_false <- scores$outcome == "false flag"
  found <- vapply(split(scores$table_id[is_false], scores$table_id[is_false]), length, 0L)
  causes <- causes[causes$table_id %in% scores$table_id, ]
  expected <- setNames(as.integer(causes$false_flags), causes$table_id)
  if (!setequal(names(found), names(expected)) || any(found[names(expected)] != expected)) {
    stop("The false flags and their causes do not match.", call. = FALSE)
  }
  scores$false_cause <- rep("", nrow(scores))
  at <- match(scores$table_id[is_false], causes$table_id)
  scores$false_cause[is_false] <- causes$cause[at]
  scores
}

# Counts by error type and risk. A cause can have cells of many types, so the
# cause columns must not be added up over the types.
count_types <- function(scores) {
  out <- summarize_scores(scores)$cells
  if (nrow(out) == 0) return(NULL)
  if (sum(out$waiting) > 0) stop("Some errors wait for a judgment.", call. = FALSE)
  counted <- scores$judgment %in% counted_judgments & scores$outcome != "false flag"
  causes <- function(type, risk, outcome) {
    i <- scores$error_type == type & scores$risk_class == risk & scores$outcome == outcome
    length(unique(if (outcome == "false flag") scores$false_cause[i] else
      scores$distinct_error[i & counted]))
  }
  add <- function(outcome) {
    mapply(causes, out$error_type, out$risk_class, outcome, USE.NAMES = FALSE)
  }
  data.frame(out[c("error_type", "risk_class")], errors = out$caught + out$missed,
             caught = out$caught, missed = out$missed, false_flags = out$false_flags,
             discrepancy = out$discrepancy, causes_caught = add("caught"),
             causes_missed = add("not flagged"), causes_false = add("false flag"))
}

# One row of totals. flags is the number of QC flags raised.
count_totals <- function(scores, flags) {
  found <- summarize_scores(scores)
  total <- function(name) sum(unlist(found$cells[[name]]))
  if (total("waiting") > 0) stop("Some errors wait for a judgment.", call. = FALSE)
  data.frame(
    errors = total("caught") + total("missed"), caught = total("caught"),
    missed = total("missed"), flags = flags, true_flags = flags - total("false_flags"),
    false_flags = total("false_flags"), discrepancy = total("discrepancy"),
    causes = nrow(found$distinct), causes_caught = sum(found$distinct$caught),
    causes_missed = sum(!found$distinct$caught),
    causes_false = length(setdiff(unique(scores$false_cause), ""))
  )
}
