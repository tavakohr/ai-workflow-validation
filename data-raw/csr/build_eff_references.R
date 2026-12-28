# Build the reference tables for CSR Tables 14-3.01 to 14-3.13.
# Run from the project root: Rscript data-raw/csr/build_eff_references.R
#
# Input:  data-raw/csr.pdf, kept local
# Output: data/reference/t14-3-01.csv to t14-3-13.csv
#
# All values come from the CSR displays. No study data is read here. The tables are
# saved only if every check passes for all 13.

source(file.path("data-raw", "download_sources.R"))
source(file.path("data-raw", "csr", "eff_functions.R"))

pdf <- file.path("data-raw", "csr.pdf")
text <- pdftools::pdf_text(pdf)
words <- pdftools::pdf_data(pdf)

# The form of each statistic: a whole number, or a number of decimals.
whole <- "^[0-9]+$"
signed_whole <- "^-?[0-9]+$"
one <- "^-?[0-9]+\\.[0-9]$"
two <- "^[0-9]+\\.[0-9]{2}$"
forms <- c(n = whole, denom = whole, pct = whole, min = signed_whole, max = signed_whole,
           chg_min = signed_whole, chg_max = signed_whole,
           mean = one, median = one, base_mean = one, chg_mean = one, chg_median = one,
           diff = one, ci_low = one, ci_high = one, ls_mean = one,
           sd = two, base_sd = two, chg_sd = two, diff_se = two, ls_se = two)

build <- function(number, page, layout) {
  table_id <- sprintf("t14-3-%02d", number)
  page_text <- gsub(" +", " ", text[[page]])
  stopifnot(grepl(sprintf("Table 14-3.%02d", number), page_text, fixed = TRUE),
            grepl("Page 1 of 1", page_text, fixed = TRUE))
  parts <- eff_text_parts(text[[page]])
  stopifnot(length(parts$denominators) == if (layout == "time") 0 else 3)

  by_position <- eff_by_position(words[[page]], layout)
  by_pattern <- eff_by_pattern(text[[page]], layout)
  stopifnot("The two methods differ" = identical(by_position, by_pattern))

  numbers <- eff_long[[layout]](by_position)
  p_form <- if (layout == "category") "^[01]\\.[0-9]{4}$" else "^[01]\\.[0-9]{3}$"
  form <- ifelse(numbers$stat == "pvalue", p_form, forms[numbers$stat])
  stopifnot(!is.na(form), mapply(grepl, form, numbers$value))

  text_rows <- function(id, section, value) {
    data.frame(row_id = id, section = section, label = "", arm = "", stat = "text",
               value = value)
  }
  notes <- parts$footnotes
  table <- rbind(
    text_rows("population", "Title", parts$population),
    text_rows("title", "Title", parts$title),
    if (length(parts$denominators) > 0) {
      data.frame(row_id = "pop_n", section = "Population", label = "N", arm = arms,
                 stat = "denom", value = parts$denominators)
    },
    numbers,
    if (length(notes) > 0) text_rows(paste0("footnote_", seq_along(notes)), "Footnote", notes)
  )
  rownames(table) <- NULL
  stopifnot(!anyDuplicated(table[c("row_id", "arm", "stat")]))
  message(table_id, ": ", nrow(by_position), " lines, ", sum(table$stat != "text"),
          " numbers, ", length(notes), " notes. Both methods agree.")
  cbind(table_id = table_id, table)
}

layouts <- c(rep("model", 9), "time", "model", "model", "category")
tables <- Map(build, 1:13, 49:61, layouts)
for (table in tables) {
  write.csv(table, file.path("data", "reference", paste0(table$table_id[1], ".csv")),
            row.names = FALSE)
}
message("Saved ", length(tables), " reference tables.")
