# papers/pending-work.csv is the register of work waiting on a paper (AGENTS.md,
# "Work that is waiting on a paper is written down BEFORE the pull request
# closes").  Two scripts read it -- _build/arrivals.py with Python's csv, and
# papers/handoff-unowned-arrivals.R with read.csv -- and NEITHER complains about
# a row with the wrong number of fields.  Python hides the overflow under a None
# key; read.csv silently spreads the row across the next one.
#
# On 2026-11-29 PR #1062 wrote the status "done (NCD-RisC heights PR,
# 2026-11-29)" into four rows unquoted.  The comma split each line into eight
# fields where the header has seven, read.csv then returned 172 rows of 7
# columns for a 168-row file with prose in the status column, and the session
# working from the register read it mis-columned for an evening.  Nobody
# noticed: it surfaced only because a WRITER refused the overflow field.
#
# So the register is checked here, where CI runs it on every pull request.
#
# The file is not part of the installed package, so this runs only from a source
# checkout and skips under R CMD check, as test-agent-docs.R does.

registerPath <- function() {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  path <- file.path(root, "papers", "pending-work.csv")
  if (!file.exists(path) || !dir.exists(file.path(root, "R")))
    testthat::skip("not a source checkout")
  path
}

# count.fields() defaults to comment.char = "#", where read.csv() defaults to
# none, so the two disagree about any row whose raised_in is a bare issue number
# ("#898"): count.fields truncates the record at the hash and reports 5 fields
# for a sound row.  Both must be told the same thing or the check invents a
# defect, which this one did on its first run.
registerFieldCounts <- function(path)
  utils::count.fields(path, sep = ",", quote = "\"", comment.char = "")


test_that("every row of the pending-work register has the header's fields", {
  path <- registerPath()
  counts <- registerFieldCounts(path)
  expect_true(length(counts) > 0)
  wanted <- counts[1]                      # the header says how many there are
  expect_identical(as.integer(wanted), 7L)
  wrong <- which(counts != wanted)
  # Name the offending records, because "a row is malformed" is not actionable.
  expect_identical(
    wrong, integer(0),
    info = paste("records with", wanted, "fields expected; these differ:",
                 paste(sprintf("record %d has %d", wrong, counts[wrong]), collapse = "; ")))
})

test_that("the register reads back as one data frame of seven columns", {
  path <- registerPath()
  rows <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  expect_identical(ncol(rows), 7L)
  expect_identical(names(rows)[1:2], c("pmid", "drug"))
  # read.csv's row count must agree with the record count, or a row has split.
  expect_identical(nrow(rows), length(registerFieldCounts(path)) - 1L)
})

test_that("every status is one the readers recognise", {
  path <- registerPath()
  rows <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  status <- trimws(rows$status)
  # arrivals.py matches a FORMAT and not a prefix, on purpose (CodeRabbit, #965),
  # so that a live row worded "done after the paper arrives" cannot hide.  A
  # status outside these forms is therefore read as work still waiting, however
  # it was meant: "done (NCD-RisC heights PR, 2026-11-29)" was.
  ok <- grepl("^pending$|^done$|^done https?://[^[:space:]]+$|^dropped", status)
  expect_identical(
    which(!ok), integer(0),
    info = paste("statuses outside pending / done / done <url> / dropped:",
                 paste(sprintf("row %d: %s", which(!ok), status[!ok]), collapse = "; ")))
})
