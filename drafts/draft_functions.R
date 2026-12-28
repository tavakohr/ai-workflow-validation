# Helpers to build input packs, to run AI draft code, and to lock QC results.

# tools::sha256sum() came with R 4.5. The project uses R 4.6.1, from renv.lock.
if (getRversion() < "4.5.0") stop("This project needs R 4.5 or later.", call. = FALSE)
file_checksum <- function(paths) unname(tools::sha256sum(paths))

# Fill {name} places in a text. A place with no value stops the build.
fill_text <- function(text, values) {
  for (name in names(values)) {
    text <- gsub(paste0("{", name, "}"), values[[name]], text, fixed = TRUE)
  }
  if (any(grepl("\\{[a-z_]+\\}", text))) stop("A place was not filled.", call. = FALSE)
  text
}

# Add the rule for small p-values to the shell notes. "no" is only for section 14-5,
# which ran before the rule. A shell that already has the rule is not changed.
shell_with_rule <- function(shell, rule, use_rule) {
  if (!use_rule %in% c("yes", "no")) stop("small_p_rule must be yes or no.", call. = FALSE)
  if (use_rule == "no" || all(rule %in% shell)) shell else c(shell, rule)
}

# The packages of one role, from drafts/packages.csv. "main" is the main method.
# "helpers" must be installed for the others to work, but a draft may not use them.
role_packages <- function(path, role) {
  rows <- read.csv(path, colClasses = "character", na.strings = character())
  row <- rows[rows$role == role, ]
  if (nrow(row) != 1) stop("No package list for ", role, call. = FALSE)
  lapply(as.list(row)[c("main", "allowed", "helpers")], function(x) {
    names <- strsplit(x, " ", fixed = TRUE)[[1]]
    names[names != ""]
  })
}

# The package rule in the instructions.
package_rule <- function(packages) {
  name_list <- function(x) {
    if (length(x) < 3) return(paste(x, collapse = " and "))
    paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
  }
  others <- name_list(c("base R", setdiff(packages$allowed, packages$main)))
  if (length(packages$main) == 0) {
    return(paste0("Use only these packages: ", others,
                  ". You do not need to use all of them. Choose your own approach."))
  }
  paste0("Use ", name_list(packages$main), " as the main method to calculate the ",
         "numbers. You may also use ", others, ". Do not use any other package.")
}

# Add the setup limit, one line, after the package rule of a production pack. The
# function in that line needs a package that is not installed. Sections 14-5 and 14-6
# ran before this line, so their packs stay the same. All other sections get it.
with_setup_limit <- function(instructions, limit, role, table_id) {
  if (role != "production" || grepl("^t14-[56]-", table_id)) return(instructions)
  rule <- grep("^2[.] ", instructions)
  stopifnot(length(rule) == 1, length(limit) == 1)
  append(instructions, limit, after = rule)
}

# The QC pack of the first demographics table, from its production pack. Only the name of
# the output file and the package rule change.
demog_qc_pack <- function(pack, rule) {
  old_rule <- "2. Use base R, haven, and dplyr only."
  stopifnot(sum(pack == old_rule) == 1, sum(grepl("`demog.csv`", pack, fixed = TRUE)) == 2)
  pack[pack == old_rule] <- paste("2.", rule)
  gsub("`demog.csv`", "`draft_output.csv`", pack, fixed = TRUE)
}

# Packages in draft code. "loaded" are named in the code. "used" have at least one
# function that the code calls. Packages that come with R are left out.
packages_in_code <- function(code) {
  parsed <- tryCatch(parse(text = code, keep.source = TRUE), error = function(e) NULL)
  tokens <- if (!is.null(parsed)) utils::getParseData(parsed)
  if (is.null(tokens)) return(list(loaded = character(), used = character()))
  tokens <- tokens[tokens$terminal & tokens$token != "COMMENT", ]
  base <- rownames(utils::installed.packages(priority = "base"))
  with_name <- setdiff(tokens$text[tokens$token == "SYMBOL_PACKAGE"], base)
  is_call <- tokens$token == "SYMBOL_FUNCTION_CALL"
  loaders <- c("library", "require", "requireNamespace", "loadNamespace")
  loader <- which(is_call & tokens$text %in% loaders)
  attached <- setdiff(gsub("[\"']", "", tokens$text[loader + 2]), base)
  # A function belongs to the last loaded package that has it, as in R.
  after_colons <- c(FALSE, tokens$text[-nrow(tokens)] %in% c("::", ":::"))
  owner <- vapply(unique(tokens$text[is_call & !after_colons]), function(name) {
    for (package in rev(attached)) {
      if (requireNamespace(package, quietly = TRUE) &&
            name %in% getNamespaceExports(package)) return(package)
    }
    ""
  }, character(1))
  list(loaded = sort(union(attached, with_name)),
       used = sort(setdiff(union(with_name, owner), "")))
}

# Small helpers to read define.xml: plain text, matching pieces, and one attribute.
plain <- function(x) {
  codes <- c("&gt;" = ">", "&lt;" = "<", "&apos;" = "'", "&quot;" = "\"",
             "&#xA0;" = " ", "&amp;" = "&")
  for (code in names(codes)) x <- gsub(code, codes[[code]], x, fixed = TRUE)
  trimws(gsub("[[:space:]\u00a0]+", " ", x))
}
pieces <- function(pattern, text) {
  regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
}
attribute <- function(tag, name) {
  m <- regmatches(tag, regexec(paste0("[[:space:]]", name, "=\"([^\"]*)\""), tag))[[1]]
  if (length(m) == 2) plain(m[2]) else ""
}
# The whole element of one variable or value. It can be one closed tag, or have content.
item_of <- function(define_text, id) {
  item <- pieces(paste0("(?s)<ItemDef OID=\"", gsub(".", "\\.", id, fixed = TRUE),
                        "\"(?:[^>]*/>|.*?</ItemDef>)"), define_text)
  stopifnot(length(item) == 1)
  item
}

# Variable list of one dataset from define.xml, as a Markdown table. It uses only
# the variable definitions. The analysis results part of the file is not used.
variable_table <- function(define_text, dataset) {
  group <- pieces(paste0("(?s)<ItemGroupDef OID=\"", dataset, "\".*?</ItemGroupDef>"),
                  define_text)
  stopifnot(length(group) == 1)
  ids <- vapply(pieces("(?s)<ItemRef [^>]*>", group), attribute, "", name = "ItemOID",
                USE.NAMES = FALSE)
  value_list <- function(code_id) {
    list_text <- pieces(paste0("(?s)<CodeList OID=\"", code_id, "\".*?</CodeList>"),
                        define_text)
    items <- pieces("(?s)<CodeListItem .*?</CodeListItem>", paste(list_text, collapse = " "))
    values <- vapply(items, function(x) {
      value <- attribute(x, "CodedValue")
      decode <- plain(gsub("<[^>]*>", " ", x))
      if (value == decode) value else paste(value, "=", decode)
    }, "")
    if (length(values) == 0) "" else paste0("Values: ", paste(values, collapse = "; "), ".")
  }
  rows <- vapply(ids, function(id) {
    item <- item_of(define_text, id)
    code_id <- attribute(item, "CodeListOID")
    text <- c(attribute(item, "Comment"), if (code_id != "") value_list(code_id))
    cells <- c(attribute(item, "Name"), attribute(item, "def:Label"),
               attribute(item, "DataType"), paste(text[text != ""], collapse = " "))
    paste("|", paste(gsub("|", "\\|", cells, fixed = TRUE), collapse = " | "), "|")
  }, "", USE.NAMES = FALSE)
  c(paste0("### `", tolower(dataset), ".xpt`, ", attribute(group, "def:Label")), "",
    paste0("Structure: ", attribute(group, "def:Structure"), "."), "",
    "| Variable | Label | Type | Source, derivation, and values |",
    "| --- | --- | --- | --- |", rows, "")
}

# Value level definitions of one dataset from define.xml: variables whose derivation
# depends on the parameter. Parameters with the same derivation are in one row. The
# words are not changed. Datasets without such definitions give NULL.
value_level_table <- function(define_text, dataset) {
  lists <- pieces(paste0("(?s)<def:ValueListDef OID=\"ValueList\\.", dataset,
                         "\\..*?</def:ValueListDef>"), define_text)
  if (length(lists) == 0) return(NULL)
  rows <- unlist(lapply(lists, function(list_text) {
    variable <- sub("^.*\\.", "", attribute(list_text, "OID"))
    ids <- vapply(pieces("(?s)<ItemRef [^>]*>", list_text), attribute, "", name = "ItemOID",
                  USE.NAMES = FALSE)
    items <- vapply(ids, function(id) item_of(define_text, id), "")
    codes <- vapply(items, attribute, "", name = "Name", USE.NAMES = FALSE)
    text <- vapply(items, attribute, "", name = "Comment", USE.NAMES = FALSE)
    text <- factor(text, unique(text))
    paste("|", variable, "|", tapply(codes, text, paste, collapse = ", "), "|",
          gsub("|", "\\|", levels(text), fixed = TRUE), "|")
  }))
  c(paste0("### `", tolower(dataset), ".xpt`, derivations by parameter"), "",
    "| Variable | PARAMCD | Derivation |", "| --- | --- | --- |", rows, "")
}

# Letters and digits only, to compare texts with different line breaks.
letters_only <- function(x) gsub("[^A-Za-z0-9]", "", paste(x, collapse = ""))

# Lines of a document that are not word for word in the source text.
not_verbatim <- function(lines, source_text) {
  lines <- gsub("**", "", trimws(sub("^(#+|-) ", "", lines)), fixed = TRUE)
  lines <- lines[lines != ""]
  known <- letters_only(source_text)
  found <- vapply(lines, function(x) grepl(letters_only(x), known, fixed = TRUE), logical(1))
  unname(lines[!found])
}

# CSR numbers that must not be in an input pack: N in the column header, and all
# values with decimals. Other counts are too small to tell from normal text.
# decimals: the fewest decimals to look for.
leaked_values <- function(pack, reference, decimals = 1) {
  numbers <- reference[reference$stat != "text", ]
  is_n <- numbers$stat == "denom" & numbers$row_id == "pop_n"
  keep <- is_n | grepl(sprintf("[.][0-9]{%d,}", decimals), numbers$value)
  values <- gsub("[*>-]", "", unique(numbers$value[keep]))
  tokens <- unlist(regmatches(pack, gregexpr("[0-9]+(\\.[0-9]+)?", pack)))
  # The >0.99 rule is part of the shell. It is not a result.
  setdiff(intersect(values, tokens), "0.99")
}

# The one R code block of a reply. No block, or more than one, is a failed draft.
extract_code <- function(reply) {
  lines <- strsplit(paste(reply, collapse = "\n"), "\n")[[1]]
  fence <- grep("^```", lines)
  opening <- fence[seq_along(fence) %% 2 == 1]
  opening <- opening[grepl("^```[rR] *$", lines[opening])]
  if (length(opening) != 1) return(NULL)
  closing <- fence[fence > opening][1]
  if (is.na(closing) || closing == opening + 1) return(NULL)
  lines[(opening + 1):(closing - 1)]
}

# Run a script once, unchanged, in a new folder that holds only the script and its
# data. Returns the log, the output lines, a reason if there is no output, and all
# packages in memory at the end. A small profile file outside the folder saves that
# list when R closes. It does not change the script.
run_code <- function(code_file, data_files, seconds = 300) {
  folder <- tempfile("draft_run_")
  dir.create(folder)
  profile <- tempfile("profile_")
  in_memory <- tempfile("packages_")
  writeLines(sprintf(
    "reg.finalizer(globalenv(), function(e) writeLines(loadedNamespaces(), %s), onexit = TRUE)",
    deparse(in_memory)), profile)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(c(folder, profile, in_memory), recursive = TRUE)
  })
  stopifnot(file.copy(c(code_file, data_files), folder))
  libraries <- paste(normalizePath(.libPaths()), collapse = .Platform$path.sep)
  setwd(folder)
  status <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"), basename(code_file),
    stdout = "run_log.txt", stderr = "run_log.txt", timeout = seconds,
    env = c(paste0("R_LIBS=", shQuote(libraries)),
            paste0("R_PROFILE_USER=", shQuote(profile)))
  ))
  has_output <- file.exists("draft_output.csv")
  reason <- ""
  if (status != 0) {
    reason <- paste("the code stopped with status", status)
  } else if (!has_output) {
    reason <- "the code wrote no draft_output.csv"
  }
  base <- rownames(utils::installed.packages(priority = "base"))
  packages <- if (file.exists(in_memory)) setdiff(readLines(in_memory), base)
  list(reason = reason, packages = sort(packages), log = readLines("run_log.txt", warn = FALSE),
       output = if (has_output) readLines("draft_output.csv", warn = FALSE))
}

# Save the log of a run. Subject ids are masked in the public copy. If there are any,
# the original stays local as draft_run_log_original.txt.
save_log <- function(log, folder) {
  masked <- gsub("[0-9]{2}-[0-9]{3}-[0-9]{4}", "[subject id]", log)
  # R cuts long warnings, sometimes in the middle of an id.
  masked <- gsub("[0-9]{2}-[0-9-]{0,8}( *\\[[.]{3} truncated\\])",
                 "[part of a subject id]\\1", masked)
  if (!identical(masked, log)) {
    writeLines(log, file.path(folder, "draft_run_log_original.txt"))
    masked <- c("Note: subject ids are masked in this copy. Nothing else is changed.",
                "", masked)
  }
  writeLines(masked, file.path(folder, "draft_run_log.txt"))
}

# Read a draft output, or return NULL with the reason in a message.
read_output <- function(folder) {
  path <- file.path(folder, "draft_output.csv")
  failed <- file.path(folder, "code_failed.txt")
  if (file.exists(failed) || !file.exists(path)) return(NULL)
  tryCatch(read_table_csv(path), error = function(e) {
    message("Not a valid table: ", conditionMessage(e))
    NULL
  })
}

# The lock holds a checksum for each file of production and QC. Scoring checks it,
# so nothing can change after the CSR is opened.
write_lock <- function(folder, files) {
  lock <- data.frame(file = files, sha256 = file_checksum(file.path(folder, files)))
  stopifnot(!anyNA(lock$sha256))
  write.csv(lock, file.path(folder, "qc", "lock.csv"), row.names = FALSE)
}

check_lock <- function(folder) {
  path <- file.path(folder, "qc", "lock.csv")
  if (!file.exists(path)) stop("QC is not finished: no lock file.", call. = FALSE)
  lock <- read.csv(path)
  now <- file_checksum(file.path(folder, lock$file))
  changed <- lock$file[is.na(now) | now != lock$sha256]
  if (length(changed) > 0) {
    stop("Changed after QC was locked: ", paste(changed, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}
