# Read efficacy tables from the CSR PDF in two different ways.
#
# eff_by_position() uses the place of each word on the page.
# eff_by_pattern() uses the text layout and the pattern of the numbers.
# Both give the same rows: left (the text at the left), and one text column per
# table column. The two results must be identical.
#
# There are three layouts:
#   model     Tables 14-3.01 to .09, .11, .12   summary statistics and model results
#   time      Table 14-3.10                     one line for each treatment and visit
#   category  Table 14-3.13                     counts for each category, one p-value

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
time_stats <- c("n", "mean", "sd", "median", "min", "max", "base_mean", "base_sd",
                "chg_mean", "chg_sd", "chg_median", "chg_min", "chg_max")
eff_columns <- list(model = c("placebo", "low", "high"), time = time_stats,
                    category = c("placebo", "low", "high", "p"))
# The left edge of each column on the page, and the last header line.
eff_edges <- list(
  model = c(310, 435, 562),
  time = c(262, 286, 322, 358, 390, 420, 450, 490, 527, 566, 600, 628, 660),
  category = c(370, 443, 515, 584)
)
number_header <- "\\(N=[0-9]+\\).*\\(N="
last_header <- c(model = number_header, time = "nc +Mean", category = number_header)
note_start <- "^ *(\\[1\\] |Note|Source:)"

# Method 1: the place of each word on the page.
eff_by_position <- function(words, layout) {
  words <- as.data.frame(words)
  header <- max(words$y[startsWith(words$text, if (layout == "time") "nc" else "(N=")])
  is_end <- words$text %in% c("[1]", "Note", "Note:", "Source:") & words$x < 90
  end <- min(words$y[words$y > header & is_end])
  body <- words[words$y > header & words$y < end, ]
  body$column <- findInterval(body$x, eff_edges[[layout]])
  lines <- lapply(split(body, body$y), function(line) {
    line <- line[order(line$x), ]
    cells <- vapply(seq_along(eff_columns[[layout]]), function(k) {
      paste(line$text[line$column == k], collapse = "")
    }, character(1))
    data.frame(left = paste(line$text[line$column == 0], collapse = " "),
               t(setNames(cells, eff_columns[[layout]])))
  })
  rows <- do.call(rbind, lines[order(as.numeric(names(lines)))])
  rownames(rows) <- NULL
  rows
}

# Method 2: the text layout and the pattern of the numbers. The place on the page is
# not used. A line with one value belongs to high dose, and a line with two values
# to low and high dose, because each compares a treatment with an earlier column.
eff_by_pattern <- function(text, layout) {
  lines <- strsplit(text, "\n")[[1]]
  after <- lines[-seq_len(max(grep(last_header[[layout]], lines)))]
  body <- after[seq_len(grep(note_start, after)[1] - 1)]
  body <- body[trimws(body) != ""]
  number <- "-?[0-9]+(?:\\.[0-9]+)?"
  range <- "\\(-?[0-9.]+;-?[0-9.]+\\)"
  value <- paste0(number, "(?: ?\\( *[0-9.]+%?\\)| ?", range, ")?|", range)
  if (layout == "time") {
    value <- number
    visit <- "(?:Baseline|Week [0-9]+ (?:\\(Windowed\\)|LOCF))"
    pattern <- paste0("^ *((?:Placebo|Xan\\.Low|Xan\\.High)? *", visit, ")((?: +", number,
                      ")+) *$")
  } else {
    pattern <- paste0("^ *(.*?)((?: {2,}(?:", value, "))+) *$")
  }
  size <- length(eff_columns[[layout]])
  do.call(rbind, lapply(body, function(line) {
    m <- regmatches(line, regexec(pattern, line, perl = TRUE))[[1]]
    if (length(m) == 0) m <- c("", trimws(line), "")
    found <- gsub(" ", "", regmatches(m[3], gregexpr(value, m[3], perl = TRUE))[[1]])
    cells <- rep("", size)
    if (length(found) > 0) {
      cells[seq_along(found) + if (layout == "model") size - length(found) else 0] <- found
    }
    data.frame(left = gsub(" +", " ", trimws(m[2])),
               t(setNames(cells, eff_columns[[layout]])))
  }))
}

long_rows <- function(id, section, label, arm, stat, value) {
  out <- data.frame(row_id = id, section = section, label = label, arm = arm,
                    stat = stat, value = unname(value))
  out[out$value != "", ]
}

# Split "24.1(12.19)", "21.0(5;61)", or "(-2.1;1.1)" into its numbers.
split_numbers <- function(x, size) {
  parts <- regmatches(x, gregexpr("-?[0-9]+(\\.[0-9]+)?", x))
  stopifnot(lengths(parts) %in% c(0, size))
  lapply(seq_len(size), function(k) {
    vapply(parts, function(p) if (length(p) == 0) "" else p[k], character(1))
  })
}

# The statistics in each line of a model table.
line_stats <- list("n" = "n", "Mean (SD)" = c("mean", "sd"),
                   "Median (Range)" = c("median", "min", "max"),
                   "LS Means (SE)" = c("ls_mean", "ls_se"),
                   "Diff of LS Means (SE)" = c("diff", "diff_se"),
                   "95% CI" = c("ci_low", "ci_high"))

long_model <- function(rows) {
  section <- comparison <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    x <- unlist(rows[i, eff_columns$model])
    # The number marks, such as [1], are not part of the row name.
    left <- trimws(gsub("\\[[0-9]\\]", "", rows$left[i]))
    if (all(x == "")) {
      section <- left
      next
    }
    is_p <- startsWith(left, "p-value(")
    if (is_p) comparison <- left
    stats <- if (is_p) "pvalue" else line_stats[[left]]
    if (is.null(stats)) stop("Unknown row: ", left, call. = FALSE)
    # The name of the result: a comparison, the LS means, or the section itself.
    name <- if (stats[1] %in% c("pvalue", "diff", "ci_low")) {
      comparison
    } else if (stats[1] == "ls_mean") {
      "LS Means"
    } else {
      section
    }
    id <- if (section %in% c("", name)) name else paste(section, name, sep = " | ")
    numbers <- split_numbers(x, length(stats))
    for (k in seq_along(stats)) {
      out[[length(out) + 1]] <- long_rows(id, if (section == "") name else section, name,
                                          arms, stats[k], numbers[[k]])
    }
  }
  do.call(rbind, out)
}

long_time <- function(rows) {
  short <- c("Placebo", "Xan.Low", "Xan.High")
  arm <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    m <- regmatches(rows$left[i], regexec("^((Placebo|Xan\\.Low|Xan\\.High) )?(.*)$",
                                          rows$left[i]))[[1]]
    if (m[3] != "") arm <- arms[match(m[3], short)]
    out[[i]] <- long_rows(paste(arm, m[4], sep = " | "), arm, m[4], arm, time_stats,
                          unlist(rows[i, time_stats]))
  }
  do.call(rbind, out)
}

long_category <- function(rows) {
  week <- ""
  out <- list()
  for (i in seq_len(nrow(rows))) {
    x <- unlist(rows[i, eff_columns$category[1:3]])
    left <- rows$left[i]
    if (grepl("^Week [0-9]+ n$", left)) {
      week <- sub(" n$", "", left)
      out[[i]] <- rbind(long_rows(week, week, week, arms, "denom", x),
                        long_rows(week, week, week, "Overall", "pvalue", rows$p[i]))
      next
    }
    stopifnot(rows$p[i] == "")
    id <- paste(week, left, sep = " | ")
    percent <- ifelse(grepl("(", x, fixed = TRUE),
                      sub("^.*\\(([0-9]+(\\.[0-9]+)?)%\\)$", "\\1", x), "")
    out[[i]] <- rbind(long_rows(id, week, left, arms, "n", sub("\\(.*$", "", x)),
                      long_rows(id, week, left, arms, "pct", percent))
  }
  do.call(rbind, out)
}
eff_long <- list(model = long_model, time = long_time, category = long_category)

# Title, population, N, and notes of one page.
eff_text_parts <- function(text) {
  lines <- gsub(" +", " ", trimws(strsplit(text, "\n")[[1]]))
  lines <- lines[lines != ""]
  number_line <- grep(number_header, lines, value = TRUE)
  from <- grep(note_start, lines)[1]
  to <- grep("^Source:", lines)[1]
  notes <- if (from < to) lines[from:(to - 1)] else character()
  # A new note starts with a number mark, or with the word Note.
  joined <- tapply(notes, cumsum(grepl("^(\\[[0-9]\\] |Note)", notes)), paste, collapse = " ")
  list(
    title = lines[grep("^Table 14-", lines)[1] + 1],
    population = grep("^Population:", lines, value = TRUE)[1],
    denominators = if (length(number_line) == 0) character() else {
      regmatches(number_line[1],
                 gregexpr("(?<=N=)[0-9]+", number_line[1], perl = TRUE))[[1]]
    },
    footnotes = sub("^Note: ", "", as.vector(joined))
  )
}
