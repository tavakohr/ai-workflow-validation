# Read the summary tables of sections 14-1, 14-2, 14-4, and 14-7 from the CSR PDF in
# two different ways.
#
# sum_by_position() uses the place of each word on the page.
# sum_by_pattern() uses the order of the numbers in each text line. It does not use
# their place on the page.
# Both give the same rows: left (the text at the left), inner (TRUE for an indented
# name), and one text column per table column. The two results must be identical.

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
with_total <- c(arms, "Total")

# The layout of each table. pages: CSR pages. edges: the left edge of each column on
# the page. header: the last header line. p: the last column holds p-values, and it is
# empty in most rows.
layouts <- list(
  "t14-1-01" = list(pages = 43, edges = c(335, 408, 480, 546), header = "(N=254)"),
  "t14-1-02" = list(pages = 44, edges = c(355, 425, 492, 553, 615), header = "(N=254)",
                    p = TRUE),
  "t14-1-03" = list(pages = 45, header = "Com", header_line = "Eff Com",
                    edges = c(270, 312, 342, 371, 400, 430, 459, 488, 517, 547, 576, 605)),
  "t14-2-01" = list(pages = 46:48, edges = c(340, 407, 480, 550, 615), header = "(N=254)",
                    p = TRUE),
  "t14-4-01" = list(pages = 62, edges = c(330, 380, 445, 515, 575, 640), header = "(N=84)"),
  "t14-7-01" = list(pages = 139:143, edges = c(468, 490, 530, 566, 608, 645),
                    header = "Median"),
  "t14-7-02" = list(pages = 144:147, edges = c(468, 490, 530, 566, 608, 645),
                    header = "Median"),
  "t14-7-03" = list(pages = 148, edges = c(412, 440, 474, 515, 558, 591), header = "Median"),
  "t14-7-04" = list(pages = 149:150, edges = c(445, 518, 590), header = "(N=84)",
                    inner = c(x = 130, spaces = 10))
)

# The words that start the notes under a table.
note_words <- c("[1]", "NOTE:", "Note:", "End", "Source:")
note_line <- "^ ?(\\[1\\] |NOTE: |Note: |End of treatment is |Source: )"
as_rows <- function(left, inner, cells) {
  colnames(cells) <- paste0("c", seq_len(ncol(cells)))
  data.frame(left = left, inner = inner, cells)
}

# Method 1: the place of each word on the page.
sum_by_position <- function(words, layout) {
  words <- as.data.frame(words)
  header <- max(words$y[words$text == layout$header])
  ends <- words$y[words$text %in% note_words & words$x < 90 & words$y > header]
  body <- words[words$y > header & words$y < min(ends), ]
  body$column <- findInterval(body$x, layout$edges)
  size <- length(layout$edges)
  lines <- split(body, body$y)
  rows <- lapply(lines[order(as.numeric(names(lines)))], function(line) {
    line <- line[order(line$x), ]
    # A long heading can reach into the first number column.
    if (any(grepl("[A-Za-z:]", line$text[line$column > 0]))) line$column <- 0
    cells <- vapply(seq_len(size), function(k) {
      paste(line$text[line$column == k], collapse = "")
    }, character(1))
    as_rows(paste(line$text[line$column == 0], collapse = " "),
            !is.null(layout$inner) && line$x[1] >= layout$inner[["x"]], t(cells))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Method 2: the last numbers of each line. A line needs a value for every column. Only
# the p-value can be missing.
sum_by_pattern <- function(text, layout) {
  lines <- strsplit(text, "\n")[[1]]
  header <- if (is.null(layout$header_line)) layout$header else layout$header_line
  after <- lines[-seq_len(max(grep(header, lines, fixed = TRUE)))]
  body <- after[seq_len(grep(note_line, after)[1] - 1)]
  body <- body[trimws(body) != ""]
  size <- length(layout$edges)
  has_p <- isTRUE(layout$p)
  value <- "(?<![^ ])(?:[0-9]+ ?\\( *<?[0-9]+%\\)|<?-?[0-9]*[.]?[0-9]+)(?![^ ])"
  p_form <- "^(<[.]0001|[01][.][0-9]{4})$"
  rows <- lapply(body, function(line) {
    at <- gregexpr(value, line, perl = TRUE)[[1]]
    found <- gsub(" ", "", regmatches(line, list(at))[[1]])
    if (has_p && !grepl(p_form, c(found, "")[max(1, length(found))])) {
      found <- c(found, "")
      at <- c(at, nchar(line) + 1)
    }
    cells <- rep("", size)
    left <- line
    if (length(found) >= size) {
      first <- length(found) - size + 1
      cells <- found[first:length(found)]
      left <- substr(line, 1, at[first] - 1)
    }
    spaces <- nchar(sub("^( *).*$", "\\1", line))
    as_rows(gsub(" +", " ", trimws(left)),
            !is.null(layout$inner) && spaces >= layout$inner[["spaces"]], t(cells))
  })
  do.call(rbind, rows)
}

long_rows <- function(id, section, label, arm, stat, value) {
  out <- data.frame(row_id = id, section = section, label = label, arm = arm, stat = stat,
                    value = unname(unlist(value)))
  out[out$value != "", ]
}

# "14(16%)" gives a count and a percentage. "0" gives only a count.
count_rows <- function(id, section, label, arm, x) {
  percent <- ifelse(grepl("(", x, fixed = TRUE), gsub("^.*\\(|%\\)$", "", x), "")
  rbind(long_rows(id, section, label, arm, "n", sub("\\(.*$", "", x)),
        long_rows(id, section, label, arm, "pct", percent))
}
values_of <- function(row, k) unlist(row[paste0("c", k)])
joined_id <- function(...) paste(..., sep = " | ")

long_population <- function(rows) {
  do.call(rbind, lapply(seq_len(nrow(rows)), function(i) {
    count_rows(rows$left[i], "Population", rows$left[i], with_total, values_of(rows[i, ], 1:4))
  }))
}

long_disposition <- function(rows) {
  section <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    if (all(values_of(rows[i, ], 1:5) == "")) {
      section <- sub(":$", "", rows$left[i])
      next
    }
    id <- joined_id(section, rows$left[i])
    out[[i]] <- rbind(
      count_rows(id, section, rows$left[i], with_total, values_of(rows[i, ], 1:4)),
      long_rows(id, section, rows$left[i], "Overall", "pvalue", rows$c5[i]))
  }
  do.call(rbind, out)
}

long_sites <- function(rows) {
  sets <- c("ITT", "Eff", "Com")
  do.call(rbind, lapply(seq_len(nrow(rows)), function(i) {
    site <- sub(" ", " | ", rows$left[i], fixed = TRUE)
    do.call(rbind, lapply(1:4, function(a) {
      long_rows(joined_id(site, sets), site, sets, with_total[a], "n",
                values_of(rows[i, ], 3 * (a - 1) + 1:3))
    }))
  }))
}

demog_stats <- c(n = "n", Mean = "mean", SD = "sd", Median = "median", Min = "min",
                 Max = "max")
long_demographics <- function(rows) {
  section <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    left <- rows$left[i]
    # The n row starts a section.
    if (grepl(" n$", left)) {
      section <- sub(" n$", "", left)
      left <- "n"
    }
    x <- values_of(rows[i, ], 1:4)
    is_stat <- left %in% names(demog_stats)
    id <- if (is_stat) section else joined_id(section, left)
    label <- if (is_stat) section else left
    out[[i]] <- rbind(
      if (is_stat) long_rows(id, section, label, with_total, demog_stats[[left]], x) else
        count_rows(id, section, label, with_total, x),
      long_rows(id, section, label, "Overall", "pvalue", rows$c5[i]))
  }
  do.call(rbind, out)
}

exposure_groups <- c("Completers at Week 24", "Safety Population [1]")
long_exposure <- function(rows) {
  stats <- c(n = "n", mean = "mean", std = "sd", median = "median", min = "min", max = "max")
  section <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    left <- rows$left[i]
    if (grepl(" n$", left)) {
      section <- sub(" n$", "", left)
      left <- "n"
    }
    out[[i]] <- do.call(rbind, lapply(1:2, function(g) {
      long_rows(joined_id(exposure_groups[g], section), exposure_groups[g], section, arms,
                stats[[left]], values_of(rows[i, ], 3 * (g - 1) + 1:3))
    }))
  }
  out <- do.call(rbind, out)
  out[order(match(out$section, exposure_groups)), ]
}

# The texts at the left of these tables run over two lines and over pages. All text of
# one block is joined first. Then it is split into its parts.
long_vital_signs <- function(rows) {
  stats <- c("n", "mean", "sd", "median", "min", "max")
  short <- c("Placebo" = 1, "Xan.Low" = 2, "Xan.High" = 3)
  starts <- cumsum(grepl("(AFTER (LYING|STANDING)|^Weight)", rows$left))
  measure <- ""
  out <- lapply(split(rows, starts), function(block) {
    time <- sub("^.*?(Baseline|Week 24|End of Trt[.])$", "\\1", block$left, perl = TRUE)
    has_values <- block$c1 != ""
    stopifnot(time[has_values] %in% c("Baseline", "Week 24", "End of Trt."))
    rest <- block$left
    rest[has_values] <- sub("(Baseline|Week 24|End of Trt[.])$", "", rest[has_values])
    arm_at <- regmatches(rest, regexec("(Placebo|Xan[.]Low|Xan[.]High) +([0-9]+) *$", rest))
    arm <- vapply(arm_at, function(m) if (length(m) == 3) m[2] else "", "")
    big_n <- vapply(arm_at, function(m) if (length(m) == 3) m[3] else "", "")
    stopifnot(arm[arm != ""] == names(short))
    text <- trimws(sub("(Placebo|Xan[.]Low|Xan[.]High) +[0-9]+ *$", "", rest))
    text <- paste(text[text != ""], collapse = " ")
    m <- regmatches(text, regexec("^(.*?) ?(AFTER .*?DOWN|AFTER STANDING) (.*?) ?(FOR .*)$",
                                  text, perl = TRUE))[[1]]
    # Only the first position of a measure has the name of the measure.
    if (length(m) == 5 && m[2] != "") measure <<- trimws(paste(m[2], m[4]))
    block_id <- if (length(m) == 5) {
      joined_id(measure, paste(m[3], m[5]))
    } else {
      text
    }
    arm_names <- arms[cumsum(arm != "")]
    numbers <- do.call(rbind, lapply(which(has_values), function(i) {
      long_rows(joined_id(block_id, time[i]), block_id, time[i], arm_names[i], stats,
                values_of(block[i, ], 1:6))
    }))
    list(numbers = numbers, big_n = big_n[big_n != ""])
  })
  big_n <- unique(do.call(rbind, lapply(out, `[[`, "big_n")))
  stopifnot("N is not the same everywhere" = nrow(big_n) == 1)
  structure(do.call(rbind, lapply(out, `[[`, "numbers")), big_n = as.vector(big_n))
}

long_medications <- function(rows) {
  class <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    left <- rows$left[i]
    is_top <- i == 1
    if (!rows$inner[i] && !is_top) class <- left
    id <- if (is_top) "any" else if (rows$inner[i]) joined_id(class, left) else left
    out[[i]] <- count_rows(id, if (is_top) left else class, left, arms, values_of(rows[i, ], 1:3))
  }
  do.call(rbind, out)
}

sum_long <- list(
  "t14-1-01" = long_population, "t14-1-02" = long_disposition, "t14-1-03" = long_sites,
  "t14-2-01" = long_demographics, "t14-4-01" = long_exposure,
  "t14-7-01" = long_vital_signs, "t14-7-02" = long_vital_signs,
  "t14-7-03" = long_vital_signs, "t14-7-04" = long_medications
)

# Title, population, N, and notes of the first page.
sum_text_parts <- function(text) {
  lines <- gsub(" +", " ", trimws(strsplit(text, "\n")[[1]]))
  lines <- lines[lines != ""]
  number_line <- grep("(N=", lines, value = TRUE, fixed = TRUE)
  to <- grep("^Source:", lines)[1]
  from <- min(grep(note_line, lines))
  notes <- if (from < to) lines[from:(to - 1)] else character()
  joined <- tapply(notes, cumsum(grepl("^(\\[[0-9]\\] |NOTE: |Note: |End of treatment)", notes)),
                   paste, collapse = " ")
  # A word that is split over two lines has a hyphen at the end of the first one.
  joined <- sub("chi- square", "chi-square", as.vector(joined), fixed = TRUE)
  list(
    title = lines[grep("^Table 14-", lines)[1] + 1],
    population = grep("^Population:", lines, value = TRUE)[1],
    denominators = if (length(number_line) == 0) character() else {
      regmatches(number_line[1], gregexpr("(?<=N=)[0-9]+", number_line[1], perl = TRUE))[[1]]
    },
    footnotes = sub("^(NOTE|Note): ", "", joined)
  )
}
