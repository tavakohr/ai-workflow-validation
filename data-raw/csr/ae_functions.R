# Read adverse event tables from the CSR PDF in two different ways.
#
# read_by_position() uses the place of each word on the page.
# read_by_pattern() uses the text layout and the pattern of the numbers.
# The two results must be identical before a reference table is saved.
#
# Columns on the page, from left to right:
#   label, Placebo, Low Dose, High Dose, p-value for Low, p-value for High

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
value_columns <- c("n_1", "n_2", "n_3", "p_2", "p_3")

# Join a wrapped label to the row above it. Keep the current organ class.
finish_rows <- function(rows) {
  out <- rows[0, ]
  for (i in seq_len(nrow(rows))) {
    if (all(rows[i, value_columns] == "")) {
      if (nrow(out) == 0) stop("The first row has no values.", call. = FALSE)
      last <- nrow(out)
      out$label[last] <- paste(out$label[last], rows$label[i])
    } else {
      out <- rbind(out, rows[i, ])
    }
  }
  is_group <- !out$indented
  out$group <- out$label[is_group][cumsum(is_group)]
  rownames(out) <- NULL
  out[c("page", "indented", "group", "label", value_columns)]
}

# Method 1: the place of each word on the page.
read_by_position <- function(words_by_page, pages) {
  read_page <- function(page) {
    words <- as.data.frame(words_by_page[[page]])
    header <- words$y[words$text == "Preferred"][1]
    note <- min(words$y[words$text == "Note:"])
    top <- words[words$y == header, ]
    n_x <- sort(top$x[top$text == "n(%)"])
    low_x <- top$x[top$text == "Low"]
    high_x <- top$x[top$text == "High"]
    stopifnot(length(n_x) == 3, length(low_x) == 1, length(high_x) == 1)
    body <- words[words$y > header & words$y < note, ]
    # The left edge of each column, from left to right.
    starts <- c(-Inf, n_x - 20, low_x - 12, high_x - 12)
    stopifnot(length(starts) == 6, !is.unsorted(starts, strictly = TRUE))
    body$column <- findInterval(body$x, starts)
    left <- min(words$x)
    lines <- lapply(split(body, body$y), function(line) {
      line <- line[order(line$x), ]
      cell <- function(k) paste(line$text[line$column == k], collapse = " ")
      data.frame(page = page, indented = line$x[1] > left + 3, label = cell(1),
                 n_1 = cell(2), n_2 = cell(3), n_3 = cell(4),
                 p_2 = cell(5), p_3 = cell(6))
    })
    do.call(rbind, lines[order(as.numeric(names(lines)))])
  }
  finish_rows(do.call(rbind, lapply(pages, read_page)))
}

# Method 2: the text layout and the pattern of the numbers.
read_by_pattern <- function(text_by_page, pages) {
  count <- "(0|[0-9]+ \\( ?[0-9.]+%\\) \\[[0-9]+\\])"
  p <- "([<>]?[0-9]\\.[0-9]+\\*?)"
  read_page <- function(page) {
    lines <- strsplit(text_by_page[[page]], "\n")[[1]]
    header <- grep("Preferred Term", lines)[1]
    note <- grep("^ *Note:", lines)[1]
    high_at <- regexpr("High Dose", lines[header])
    body <- lines[(header + 1):(note - 1)]
    body <- body[trimws(body) != ""]
    rows <- lapply(body, function(line) {
      pattern <- paste0("^( *)(.*?) +", count, " +", count, " +", count,
                        "(?: +", p, ")?(?: +", p, ")? *$")
      m <- regmatches(line, regexec(pattern, line, perl = TRUE))[[1]]
      if (length(m) == 0) {
        return(data.frame(page = page, spaces = NA, label = trimws(line), n_1 = "",
                          n_2 = "", n_3 = "", p_2 = "", p_3 = ""))
      }
      # With one p-value, its place in the line shows the column.
      if (m[7] != "" && m[8] == "") {
        at <- regexpr("[^ ]+ *$", line)
        if (at >= high_at - 4) m[7:8] <- c("", m[7])
      }
      data.frame(page = page, spaces = nchar(m[2]), label = m[3], n_1 = m[4],
                 n_2 = m[5], n_3 = m[6], p_2 = m[7], p_3 = m[8])
    })
    do.call(rbind, rows)
  }
  rows <- do.call(rbind, lapply(pages, read_page))
  rows$indented <- !is.na(rows$spaces) & rows$spaces > 0
  finish_rows(rows)
}

# Turn the rows into the long layout of the reference tables.
to_reference <- function(rows, table_id, denominators, title, population, footnotes) {
  text_rows <- function(id, section, value) {
    data.frame(row_id = id, section = section, label = "", arm = "",
               stat = "text", value = value)
  }
  cells <- lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    id <- if (row$label == "ANY BODY SYSTEM") {
      "any"
    } else if (row$indented) {
      paste(row$group, row$label, sep = " | ")
    } else {
      row$group
    }
    counts <- unlist(row[c("n_1", "n_2", "n_3")])
    part <- function(pattern) ifelse(counts == "0", "", sub(pattern, "\\1", counts))
    values <- list(
      n = sub(" .*$", "", counts),
      pct = part("^.*\\( ?([0-9.]+)%\\).*$"),
      events = part("^.*\\[([0-9]+)\\]$"),
      pvalue = c("", row$p_2, row$p_3)
    )
    out <- do.call(rbind, lapply(names(values), function(stat) {
      data.frame(row_id = id, section = row$group, label = row$label, arm = arms,
                 stat = stat, value = unname(values[[stat]]))
    }))
    out[out$value != "", ]
  })
  table <- rbind(
    text_rows("population", "Title", population),
    text_rows("title", "Title", title),
    data.frame(row_id = "pop_n", section = "Population", label = "N", arm = arms,
               stat = "denom", value = denominators),
    do.call(rbind, cells),
    text_rows(paste0("footnote_", seq_along(footnotes)), "Footnote", footnotes)
  )
  rownames(table) <- NULL
  cbind(table_id = table_id, table)
}

# Title, population, N, and notes, read from the text of one page.
read_text_parts <- function(text) {
  lines <- trimws(strsplit(text, "\n")[[1]])
  number_line <- grep("\\(N=[0-9]+\\).*\\(N=[0-9]+\\)", lines, value = TRUE)[1]
  numbers <- regmatches(number_line, gregexpr("[0-9]+", number_line))[[1]]
  notes <- lines[grep("^Note:", lines)[1]:(grep("^Source:", lines)[1] - 1)]
  notes <- paste(notes[notes != ""], collapse = " ")
  notes <- trimws(strsplit(notes, "Note: ", fixed = TRUE)[[1]])
  list(
    title = lines[grep("^Table 14-", lines)[1] + 1],
    population = grep("^Population:", lines, value = TRUE)[1],
    denominators = numbers,
    footnotes = notes[notes != ""]
  )
}
