# A small made-up adverse event table. No number here comes from a study.

fake_n <- c("Placebo" = 50, "Xanomeline Low Dose" = 40, "Xanomeline High Dose" = 45)

fake_shell <- data.frame(
  row_id = c("population", "title", "footnote_1", "footnote_2"),
  value = c("Population: Safety", "Made Up Table", "First note.", "Second note.")
)

# Values for one row, made directly from the numbers of subjects and events.
fake_row <- function(id, section, label, n, events) {
  p <- vapply(2:3, function(k) {
    fisher.test(cbind(n[c(1, k)], fake_n[c(1, k)] - n[c(1, k)]))$p.value
  }, numeric(1))
  p_text <- ifelse(p > 0.99, ">0.99", paste0(sprintf("%.3f", p), ifelse(p < 0.15, "*", "")))
  p_text[n[1] == 0 & n[2:3] == 0] <- ""
  pct <- sprintf("%.1f", floor(1000 * n / fake_n + 0.5) / 10)
  values <- list(n = as.character(n), pct = ifelse(n == 0, "", pct),
                 events = ifelse(n == 0, "", as.character(events)), pvalue = c("", p_text))
  out <- do.call(rbind, lapply(names(values), function(stat) {
    data.frame(row_id = id, section = section, label = label, arm = names(fake_n),
               stat = stat, value = unname(values[[stat]]))
  }))
  out[out$value != "", ]
}

fake_text <- function(id, section) {
  data.frame(row_id = id, section = section, label = "", arm = "", stat = "text",
             value = fake_shell$value[match(id, fake_shell$row_id)])
}

fake_table <- function() {
  long <- "SKIN AND SUBCUTANEOUS TISSUE DISORDERS OF MANY KINDS"
  term <- function(group, name) paste(group, name, sep = " | ")
  out <- rbind(
    fake_text(c("population", "title"), "Title"),
    data.frame(row_id = "pop_n", section = "Population", label = "N",
               arm = names(fake_n), stat = "denom", value = as.character(fake_n)),
    fake_row("any", "ANY BODY SYSTEM", "ANY BODY SYSTEM", c(12, 20, 25), c(20, 35, 41)),
    fake_row("EYE DISORDERS", "EYE DISORDERS", "EYE DISORDERS", c(5, 9, 11), c(8, 15, 16)),
    fake_row(term("EYE DISORDERS", "RED EYE"), "EYE DISORDERS", "RED EYE",
             c(4, 6, 8), c(6, 9, 10)),
    fake_row(term("EYE DISORDERS", "DRY EYE"), "EYE DISORDERS", "DRY EYE",
             c(2, 5, 4), c(2, 6, 6)),
    fake_row(long, long, long, c(8, 14, 16), c(12, 20, 25)),
    fake_row(term(long, "RASH"), long, "RASH", c(8, 14, 15), c(12, 20, 24)),
    fake_row(term(long, "ITCH"), long, "ITCH", c(0, 0, 1), c(0, 0, 1)),
    fake_text(c("footnote_1", "footnote_2"), "Footnote")
  )
  rownames(out) <- NULL
  out
}

fake_rules <- function(table, n = fake_n, tie_order = "alphabetical") {
  results <- run_ae_rules(table, fake_shell, n, tie_order)
  results[results$result == "fail", ]
}
