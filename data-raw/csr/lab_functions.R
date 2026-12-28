# Read laboratory tables from the CSR PDF in two different ways.
#
# lab_by_position() uses the place of each word on the page.
# lab_by_pattern() uses the text layout and the pattern of the numbers.
# Both give the same kind of rows: page, left (the text at the left), and one text
# column per table column. The two results must be identical.
#
# There are three layouts:
#   means   Table 14-6.01          N, mean (SD), change (SD) for each group
#   range   Tables 14-6.02, .03    low, normal, high for each group, one p-value
#   shift   Tables 14-6.04 to .06  normal and high at baseline for each group

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
layout_columns <- list(
  means = paste0(rep(c("n", "value", "change"), 3), "_", rep(1:3, each = 3)),
  range = c(paste0(rep(c("low", "normal", "high"), 3), "_", rep(1:3, each = 3)), "p"),
  shift = c(paste0(rep(c("normal", "high"), 3), "_", rep(1:3, each = 2)), "p")
)

# Method 1: the place of each word on the page.
lab_by_position <- function(words_by_page, pages, layout) {
  read_page <- function(page) {
    words <- as.data.frame(words_by_page[[page]])
    # The last header line, and the left edge of each column.
    if (layout == "means") {
      header <- words$y[words$text == "Visit"][1]
      top <- words[words$y == header, ]
      n_x <- sort(top$x[top$text == "N"])
      mean_x <- sort(top$x[top$text == "Mean"])
      stopifnot(length(n_x) == 3, length(mean_x) == 6)
      starts <- c(-Inf, sort(c(n_x - 8, mean_x[c(1, 3, 5)] - 22, mean_x[c(2, 4, 6)] - 20)))
    } else if (layout == "range") {
      header <- words$y[words$text == "Normal" & words$y > 140][1]
      top <- words[words$y == header, ]
      cell_x <- sort(top$x[top$text %in% c("Low", "Normal", "High")])
      p_x <- top$x[top$text == "[1]"]
      stopifnot(length(cell_x) == 9, length(p_x) == 1)
      starts <- c(-Inf, cell_x - 13, p_x - 9)
    } else {
      top <- words[words$y == words$y[words$text == "Shift"][1], ]
      cell_x <- sort(top$x[top$text %in% c("Normal", "High")])
      header <- max(words$y[words$text == "Baseline" & words$y < top$y[1] + 15])
      stopifnot(length(cell_x) == 6)
      starts <- c(-Inf, cell_x - 5, max(cell_x) + 50)
    }
    stopifnot(!is.unsorted(starts, strictly = TRUE))
    is_end <- words$text %in% c("Note:", "NOTES:", "Source:") |
      (words$text == "[1]" & words$x < 90)
    end <- min(words$y[words$y > header & is_end])
    body <- words[words$y > header & words$y < end, ]
    body$column <- findInterval(body$x, starts)
    lines <- lapply(split(body, body$y), function(line) {
      line <- line[order(line$x), ]
      # In the means layout, a line that does not start with a visit is a name.
      if (layout == "means" && !line$text[1] %in% c("Bsln", "Wk", "End[1]")) line$column <- 1
      cells <- vapply(seq_along(layout_columns[[layout]]) + 1, function(k) {
        paste(line$text[line$column == k], collapse = "")
      }, character(1))
      data.frame(page = page, left = paste(line$text[line$column == 1], collapse = " "),
                 t(setNames(cells, layout_columns[[layout]])))
    })
    do.call(rbind, lines[order(as.numeric(names(lines)))])
  }
  rows <- do.call(rbind, lapply(pages, read_page))
  rownames(rows) <- NULL
  rows
}

# Method 2: the text layout and the pattern of the numbers.
lab_by_pattern <- function(text_by_page, pages, layout) {
  number <- "-?[0-9]+\\.[0-9]+ ?\\( *[0-9]+\\.[0-9]+\\)"
  count <- "(?:[0-9]+ ?\\( *[0-9]+%\\)|[0-9]+)"
  p <- "(?: +([0-9]\\.[0-9]+))?"
  group <- paste0(" +([0-9]+) +(", number, ")(?: +(", number, "))?")
  cell <- paste0(" +(", count, ")")
  pattern <- paste0("^ *(.*?)", switch(layout, means = strrep(group, 3),
                                       range = paste0(strrep(cell, 9), p),
                                       shift = paste0(strrep(cell, 6), p)), " *$")
  last_header <- c(means = "^ *Visit +N", range = "Low +Normal +High.*\\[1\\]",
                   shift = "Baseline +Baseline")
  read_page <- function(page) {
    lines <- strsplit(text_by_page[[page]], "\n")[[1]]
    after <- lines[-seq_len(grep(last_header[[layout]], lines)[1])]
    end <- grep("^ *(NOTES?:|\\[1\\]|Source:)", after, ignore.case = TRUE)[1]
    body <- after[seq_len(end - 1)]
    body <- body[trimws(body) != ""]
    do.call(rbind, lapply(body, function(line) {
      m <- regmatches(line, regexec(pattern, line, perl = TRUE))[[1]]
      if (length(m) == 0) {
        m <- c("", trimws(line), rep("", length(layout_columns[[layout]])))
      }
      data.frame(page = page, left = gsub(" +", " ", trimws(m[2])),
                 t(setNames(gsub(" ", "", m[-(1:2)]), layout_columns[[layout]])))
    }))
  }
  rows <- do.call(rbind, lapply(pages, read_page))
  rownames(rows) <- NULL
  rows
}

# Give each row its section, its analyte, its week, and its own label.
# A line with no numbers is a section, a dashed line, or a part of an analyte name.
# A wrapped name continues below the first row. With name_first it starts above.
name_rows <- function(rows, layout, name_first = FALSE) {
  value_names <- layout_columns[[layout]]
  is_text <- rowSums(rows[value_names] != "") == 0
  section <- analyte <- week <- waiting <- ""
  block <- 0
  names_by_block <- character()
  out <- list()
  for (i in seq_len(nrow(rows))) {
    left <- rows$left[i]
    if (is_text[i]) {
      if (grepl("^-+$", left)) next
      if (left %in% c("CHEMISTRY", "HEMATOLOGY")) {
        section <- left
      } else if (layout == "means") {
        block <- block + 1
        names_by_block[block] <- left
      } else if (name_first) {
        waiting <- trimws(paste(waiting, left))
      } else {
        names_by_block[block] <- paste(names_by_block[block], left)
      }
      next
    }
    name <- ""
    label <- left
    if (layout == "range") {
      name <- left
    } else if (layout == "shift") {
      m <- regmatches(left, regexec("^(.*?) ?(?:(?<= |^)([0-9]+) )?(n|Low|Normal|High)$",
                                    left, perl = TRUE))[[1]]
      if (length(m) == 0) stop("Unknown row: ", left, call. = FALSE)
      name <- m[2]
      if (m[3] != "") week <- m[3]
      label <- m[4]
    }
    if (name != "") {
      block <- block + 1
      names_by_block[block] <- trimws(paste(waiting, name))
      waiting <- ""
    }
    out[[length(out) + 1]] <- data.frame(block = block, section = section, week = week,
                                         label = label, rows[i, value_names])
  }
  if (waiting != "") stop("A name has no row: ", waiting, call. = FALSE)
  out <- do.call(rbind, out)
  out$analyte <- names_by_block[out$block]
  rownames(out) <- NULL
  out
}

long_rows <- function(id, section, label, arm, stat, value) {
  out <- data.frame(row_id = id, section = section, label = label, arm = arm,
                    stat = stat, value = unname(value))
  out[out$value != "", ]
}
count_part <- function(x) sub("\\(.*$", "", x)
percent_part <- function(x) {
  ifelse(grepl("(", x, fixed = TRUE), sub("^.*\\(([0-9]+)%\\)$", "\\1", x), "")
}

# The long layout of the reference tables, for each kind of table.
long_means <- function(row) {
  id <- paste(row$analyte, row$label, sep = " | ")
  get <- function(name) unlist(row[paste0(name, "_", 1:3)])
  first <- function(x) sub("\\(.*$", "", x)
  second <- function(x) sub("^.*\\(([0-9.]+)\\)$", "\\1", x)
  parts <- list(n = get("n"), mean = first(get("value")), sd = second(get("value")),
                chg_mean = first(get("change")), chg_sd = second(get("change")))
  do.call(rbind, lapply(names(parts), function(stat) {
    long_rows(id, row$section, row$label, arms, stat, parts[[stat]])
  }))
}
long_range <- function(row) {
  out <- lapply(c("Low", "Normal", "High"), function(level) {
    x <- unlist(row[paste0(tolower(level), "_", 1:3)])
    id <- paste(row$analyte, level, sep = " | ")
    rbind(long_rows(id, row$section, level, arms, "n", count_part(x)),
          long_rows(id, row$section, level, arms, "pct", percent_part(x)))
  })
  rbind(do.call(rbind, out),
        long_rows(row$analyte, row$section, row$analyte, "Overall", "pvalue", row$p))
}
long_shift <- function(row) {
  first <- if (row$week == "") row$analyte else paste0(row$analyte, " | Week ", row$week)
  out <- lapply(c("Normal", "High"), function(baseline) {
    x <- unlist(row[paste0(tolower(baseline), "_", 1:3)])
    id <- paste0(first, " | ", baseline, " at Baseline")
    if (row$label == "n") {
      return(long_rows(id, row$section, row$label, arms, "denom", x))
    }
    id <- paste(id, row$label, sep = " | ")
    rbind(long_rows(id, row$section, row$label, arms, "n", count_part(x)),
          long_rows(id, row$section, row$label, arms, "pct", percent_part(x)))
  })
  rbind(do.call(rbind, out),
        long_rows(first, row$section, row$analyte, "Overall", "pvalue", row$p))
}
to_long <- list(means = long_means, range = long_range, shift = long_shift)

# Title, population, N, and notes of one page. A title can have two lines.
lab_text_parts <- function(text) {
  lines <- gsub(" +", " ", trimws(strsplit(text, "\n")[[1]]))
  at <- grep("^Table 14-", lines)[1]
  after <- lines[-seq_len(at)]
  title <- after[seq_len(which(after == "" | grepl("^Placebo", after))[1] - 1)]
  number_line <- grep("\\(N=[0-9]+\\).*\\(N=[0-9]+\\)", lines, value = TRUE)
  from <- grep("^(NOTES?:|\\[1\\] Last)", lines, ignore.case = TRUE)[1]
  notes <- lines[from:(grep("^Source:", lines)[1] - 1)]
  notes <- sub("^NOTES?: ", "", notes[notes != ""], ignore.case = TRUE)
  # A new note starts after a full stop at the end of a line, or with a number mark.
  is_new <- c(TRUE, grepl("\\.$", notes)[-length(notes)] | grepl("^\\[", notes)[-1])
  list(
    title = paste(title, collapse = " "),
    population = grep("^Population:", lines, value = TRUE)[1],
    denominators = if (length(number_line) == 0) character() else {
      regmatches(number_line[1],
                 gregexpr("(?<=N=)[0-9]+", number_line[1], perl = TRUE))[[1]]
    },
    footnotes = as.vector(tapply(notes, cumsum(is_new)[seq_along(notes)], paste,
                                 collapse = " "))
  )
}
