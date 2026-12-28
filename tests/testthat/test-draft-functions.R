# The pack builder, the code runner, and the QC lock.

source(file.path("..", "..", "drafts", "draft_functions.R"))

test_that("a place that is not filled stops the build", {
  expect_equal(fill_text("Table {csr_table}", list(csr_table = "1")), "Table 1")
  expect_error(fill_text("Table {csr_table}", list(other = "1")), "not filled")
})

test_that("a CSR value in a pack is found", {
  reference <- data.frame(row_id = c("pop_n", "a", "a", "a", "a", "b"),
                          stat = c("denom", "n", "pct", "pvalue", "chg_mean", "denom"),
                          value = c("123", "7", "45.6", "0.321*", "-8.7", "19"))
  expect_equal(leaked_values("Round to 1 decimal. N=xx. 7 rules.", reference), character())
  expect_equal(leaked_values("about 45.6 percent", reference), "45.6")
  expect_equal(leaked_values("p was 0.321", reference), "0.321")
  expect_equal(leaked_values("N=123", reference), "123")
  expect_equal(leaked_values("a change of -8.7", reference), "8.7")
  expect_equal(leaked_values("Section 8.7", reference, decimals = 2), character())
  expect_equal(leaked_values("N=123, 0.321", reference, decimals = 2), c("123", "0.321"))
  # The size of a baseline group is a small count, so it is not looked for.
  expect_equal(leaked_values("Week 19", reference), character())
})

test_that("text that is not word for word is found", {
  source_text <- c("Adverse events will be", "summarized by group.")
  expect_equal(not_verbatim("- Adverse events will be summarized by group.", source_text),
               character())
  expect_length(not_verbatim("Adverse events are summarized by group.", source_text), 1)
})

test_that("only a reply with one R code block gives code", {
  expect_equal(extract_code("Text\n```r\nx <- 1\ny <- 2\n```\nAssumptions"),
               c("x <- 1", "y <- 2"))
  expect_null(extract_code("No code here"))
  expect_null(extract_code("```r\n1\n```\n```r\n2\n```"))
  expect_null(extract_code("```r\nx <- 1"))
})

run_lines <- function(lines, seconds = 60) {
  code <- file.path(tempdir(), "draft_code.R")
  writeLines(lines, code)
  run_code(code, character(), seconds)
}

test_that("code runs in its own folder and its output comes back", {
  here <- getwd()
  out <- run_lines(c("stopifnot(identical(list.files(), c('draft_code.R', 'run_log.txt')))",
                     "writeLines('a', 'draft_output.csv')"))
  expect_equal(out$reason, "")
  expect_equal(out$output, "a")
  expect_equal(getwd(), here)
})

test_that("packages brought in by another package are recorded, also after an error", {
  lines <- c("library(dplyr)", "writeLines('a', 'draft_output.csv')")
  expect_true(all(c("dplyr", "rlang") %in% run_lines(lines)$packages))
  expect_false("stats" %in% run_lines(lines)$packages)
  expect_true("rlang" %in% run_lines(c(lines, "stop('no')"))$packages)
  expect_equal(packages_in_code(lines)$loaded, "dplyr")
})

test_that("code that stops, or gives no file, has a reason", {
  expect_match(run_lines("stop('no')")$reason, "stopped")
  expect_match(run_lines("x <- 1")$reason, "no draft_output.csv")
  expect_match(run_lines("Sys.sleep(30)", seconds = 1)$reason, "stopped")
})

test_that("subject ids are masked in the public log, and the original is kept", {
  folder <- tempfile()
  dir.create(folder)
  path <- function(name) file.path(folder, name)
  save_log(c("a", "subject 99-999-0001, 99-999-0002."), folder)
  public <- readLines(path("draft_run_log.txt"))
  expect_equal(public[3:4], c("a", "subject [subject id], [subject id]."))
  expect_match(public[1], "masked")
  expect_match(readLines(path("draft_run_log_original.txt"))[2], "99-999-0001")
  unlink(path("draft_run_log_original.txt"))
  save_log("no ids", folder)
  expect_equal(readLines(path("draft_run_log.txt")), "no ids")
  expect_false(file.exists(path("draft_run_log_original.txt")))
})

test_that("a subject id that R cuts off is masked too", {
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  # Made-up ids.
  for (cut in c("99-9 [... truncated]", "99-999-99 [... truncated]", "99- [... truncated]")) {
    save_log(paste("Subjects: 99-999-9999,", cut), folder)
    expect_equal(readLines(file.path(folder, "draft_run_log.txt"))[3],
                 "Subjects: [subject id], [part of a subject id] [... truncated]")
  }
})

test_that("scoring stops without a lock, or after a change", {
  folder <- tempfile()
  dir.create(file.path(folder, "qc"), recursive = TRUE)
  expect_error(check_lock(folder), "no lock")
  writeLines("1", file.path(folder, "a.csv"))
  write_lock(folder, "a.csv")
  expect_true(check_lock(folder))
  writeLines("2", file.path(folder, "a.csv"))
  expect_error(check_lock(folder), "Changed after QC")
})

package_file <- file.path("..", "..", "drafts", "packages.csv")

test_that("only production may use cards and cardx", {
  production <- role_packages(package_file, "production")
  qc_draft <- role_packages(package_file, "qc_draft")
  expect_equal(production$main, c("cards", "cardx"))
  expect_equal(qc_draft$main, character())
  expect_equal(qc_draft$helpers, character())
  # Helpers are installed for cardx. A draft may not call them.
  expect_equal(production$helpers, c("broom", "broom.helpers", "parameters"))
  expect_length(intersect(production$helpers, production$allowed), 0)
  expect_setequal(setdiff(production$allowed, production$main), qc_draft$allowed)
  expect_error(role_packages(package_file, "other"), "No package list")
})

test_that("the package rule of each role is exact", {
  expect_equal(package_rule(role_packages(package_file, "production")), paste(
    "Use cards and cardx as the main method to calculate the numbers. You may also use",
    "base R, haven, dplyr, tidyr, mmrm, and emmeans. Do not use any other package."))
  expect_equal(package_rule(role_packages(package_file, "qc_draft")), paste(
    "Use only these packages: base R, haven, dplyr, tidyr, mmrm, and emmeans.",
    "You do not need to use all of them. Choose your own approach."))
})

test_that("the setup limit is one line after the package rule, for production only", {
  text <- c("1. Read.", "2. Use cards.", "3. Write.")
  with_line <- c("1. Read.", "2. Use cards.", "   A limit.", "3. Write.")
  # Every section that runs after 14-5 and 14-6 gets the line.
  for (table_id in c("t14-3-01", "t14-1-01", "t14-2-01", "t14-4-01", "t14-7-01")) {
    expect_equal(with_setup_limit(text, "   A limit.", "production", table_id), with_line)
  }
  expect_equal(with_setup_limit(text, "   A limit.", "qc_draft", "t14-3-01"), text)
  # Sections 14-5 and 14-6 ran before this line. Their packs must not change.
  expect_equal(with_setup_limit(text, "   A limit.", "production", "t14-5-01"), text)
  expect_equal(with_setup_limit(text, "   A limit.", "production", "t14-6-05"), text)
  expect_error(with_setup_limit(text[-2], "   A limit.", "production", "t14-3-01"))
  expect_error(with_setup_limit(text, c("a", "b"), "production", "t14-3-01"))
})

test_that("the two packs of a table differ only in the package rule and setup limit", {
  drafts <- file.path("..", "..", "drafts")
  limit <- readLines(file.path(drafts, "shared", "setup_limit.md"))
  expect_match(limit, "ard_car_anova() from cardx is not available", fixed = TRUE)
  # The first demographics table has its own test below.
  for (table_id in setdiff(read.csv(file.path(drafts, "packs.csv"))$table_id, "demog")) {
    pack <- function(role) {
      readLines(file.path(drafts, table_id, paste0("full_input_", role, ".md")))
    }
    production <- pack("production")
    expect_equal(sum(production == limit), if (grepl("^t14-[56]-", table_id)) 0 else 1)
    without_limit <- list(production = production[production != limit],
                          qc_draft = pack("qc_draft"))
    different <- which(without_limit$production != without_limit$qc_draft)
    expect_length(different, 1)
    for (role in c("production", "qc_draft")) {
      expect_equal(without_limit[[role]][different],
                   paste("2.", package_rule(role_packages(package_file, role))))
    }
    expect_false(any(grepl("cards|cardx", pack("qc_draft"))))
  }
})

test_that("the first demographics table keeps its old production pack and draft", {
  drafts <- file.path("..", "..", "drafts", "demog")
  level3 <- file.path("..", "..", "simulation", "ai_draft_level3")
  same <- function(new, old) {
    expect_equal(file_checksum(file.path(drafts, new)), file_checksum(file.path(level3, old)))
  }
  same("2_shell.md", "2_shell.md")
  same("full_input_production.md", "full_input.md")
  for (name in c("reply.md", "draft_code.R", "draft_output.csv", "draft_run_log.txt")) {
    same(file.path("production", name), name)
  }
  # The QC pack has another file name in two lines, and another package rule.
  production <- readLines(file.path(drafts, "full_input_production.md"))
  qc_draft <- readLines(file.path(drafts, "full_input_qc_draft.md"))
  different <- which(production != qc_draft)
  expect_length(different, 3)
  expect_equal(qc_draft[different[2]],
               paste("2.", package_rule(role_packages(package_file, "qc_draft"))))
  expect_equal(gsub("draft_output.csv", "demog.csv", qc_draft[different[c(1, 3)]], fixed = TRUE),
               production[different[c(1, 3)]])
  expect_error(demog_qc_pack(production[-7], "a rule"))
})

test_that("packages in code are found, and loaded is not the same as used", {
  found <- packages_in_code(c("library(haven)", "library('dplyr')", "library(tidyr)",
                              "library(stats)", "# mmrm::mmrm()",
                              "x <- read_xpt('adsl.xpt') |> filter(SAFFL == 'Y')",
                              "y <- emmeans::emmeans(x)"))
  expect_equal(found$loaded, c("dplyr", "emmeans", "haven", "tidyr"))
  expect_equal(found$used, c("dplyr", "emmeans", "haven"))
  for (code in c("x <- 1", "x <- (", "")) {
    expect_equal(packages_in_code(code), list(loaded = character(), used = character()))
  }
})

test_that("every table after section 14-5 has the rule for small p-values", {
  settings <- read.csv(file.path("..", "..", "data", "table_settings.csv"))
  # The first demographics table is older than the rule, and has no p-values.
  before <- grepl("^14-5", settings$csr_table) | settings$table_id == "demog"
  expect_equal(settings$small_p_rule, ifelse(before, "no", "yes"))
  rule <- readLines(file.path("..", "..", "drafts", "shared", "small_p_values.md"))
  expect_equal(shell_with_rule("shell", rule, "yes"), c("shell", rule))
  expect_equal(shell_with_rule(c("shell", rule), rule, "yes"), c("shell", rule))
  expect_equal(shell_with_rule("shell", rule, "no"), "shell")
  expect_error(shell_with_rule("shell", rule, ""), "yes or no")
})

test_that("each pack has its checksum", {
  drafts <- file.path("..", "..", "drafts")
  packs <- read.csv(file.path(drafts, "packs.csv"))
  settings <- read.csv(file.path("..", "..", "data", "table_settings.csv"))
  expect_setequal(paste(packs$table_id, packs$role),
                  outer(settings$table_id, c("production", "qc_draft"), paste))
  now <- file_checksum(file.path(drafts, packs$table_id,
                                 paste0("full_input_", packs$role, ".md")))
  expect_equal(now, packs$sha256)
})

test_that("the QC script does not name the reference tables or scoring", {
  code <- readLines(file.path("..", "..", "drafts", "run_qc.R"))
  code <- code[!grepl("^ *#", code)]
  expect_false(any(grepl("reference|scoring|discrepanc|csr", code, ignore.case = TRUE)))
})

test_that("derivations by parameter come from define.xml word for word", {
  item <- function(id, name, comment) {
    paste0("<ItemDef OID=\"", id, "\"\n Name=\"", name, "\" Comment=\"", comment, "\"/>")
  }
  text <- paste(
    "<def:ValueListDef OID=\"ValueList.LABX.AVAL\">",
    "<ItemRef ItemOID=\"LABX.AVAL.A\"/><ItemRef ItemOID=\"LABX.AVAL.B\"/>",
    "<ItemRef ItemOID=\"LABX.AVAL._A\"/></def:ValueListDef>",
    item("LABX.AVAL.A", "A", "same rule"), item("LABX.AVAL.B", "B", "same rule"),
    item("LABX.AVAL._A", "_A", "1 if x &gt; 2"))
  rows <- value_level_table(text, "LABX")
  expect_equal(rows[5:6], c("| AVAL | A, B | same rule |", "| AVAL | _A | 1 if x > 2 |"))
  expect_null(value_level_table(text, "LAB"))
})
