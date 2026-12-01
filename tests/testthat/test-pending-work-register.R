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
#
# 2026-11-30: and because it skips there, the line above was not true -- the
# file was not in the "Source-checkout tests" step either, so none of this had
# ever run in CI.  It is in that list now (.github/workflows/check-standard.yaml),
# which is the same defect test-agent-docs.R had (Carbon's repository audit,
# 2026-11-18).  A skip is how a check that cannot run looks when nobody checks
# that it ran.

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


# -----------------------------------------------------------------------------
# No row may silently leave the register
# -----------------------------------------------------------------------------
# The shape checks above would not notice a row that vanished, and on 2026-11-30
# five open pull requests appended to the register within about two hours
# (#1094, #1100, #1102, #1103, #1104), one of them resolving that single file
# three times.  Every resolution can drop another session's row, and the register
# is the only thing that tells a later session a paper is still wanted -- a
# `pending` row whose PDF is in the archive without a card also moves that paper
# to the FRONT of the digest queue, so a lost row reorders the work.
#
# data-raw/pendingWork.R does the comparison, against HEAD's parents; CI runs it
# (.github/workflows/fda-labels.yaml).  What is tested here is the comparison
# itself, on data frames, because R CMD check has no second commit to compare
# with -- `refs = character(0)` keeps git out of it entirely.

pendingWorkEnv <- function() {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  path <- file.path(root, "data-raw", "pendingWork.R")
  if (!file.exists(path) || !dir.exists(file.path(root, "R")))
    testthat::skip("not a source checkout")
  e <- new.env(parent = globalenv())
  sys.source(path, envir = e)
  e
}

# A register of the given (pmid, drug) pairs, each row otherwise distinct.
pendingWorkRows <- function(...) {
  keys <- list(...)
  data.frame(
    pmid = vapply(keys, `[`, character(1), 1),
    drug = vapply(keys, `[`, character(1), 2),
    what_the_paper_would_let_us_do = sprintf("want %d", seq_along(keys)),
    where = "R/x.R", raised_in = sprintf("pr/%d", seq_along(keys)),
    raised_on = "2026-11-30", status = "pending",
    stringsAsFactors = FALSE)
}

pendingWorkCheck <- function(base, head, strict = FALSE) {
  e <- pendingWorkEnv()
  suppressMessages(e$checkPendingWorkKeys(
    refs = character(0), headRows = head, baseRowsList = list(base), strict = strict))
}


test_that("a row that leaves the register is caught", {
  base <- pendingWorkRows(c("1", "a"), c("2", "b"), c("3", "c"))
  expect_true(pendingWorkCheck(base, base))
  expect_false(pendingWorkCheck(base, base[-2, , drop = FALSE]))
  expect_false(pendingWorkCheck(base, base[0, , drop = FALSE]))
})

test_that("losing one row of a repeated key is caught", {
  # (pmid, drug) is NOT unique -- ('-','-') carries four rows and 27458798 four
  # under different drugs -- so the comparison is of COUNTS per key.  A key that
  # goes from four rows to three has lost a row as surely as one that vanishes.
  base <- pendingWorkRows(c("-", "-"), c("-", "-"), c("-", "-"), c("-", "-"))
  expect_true(pendingWorkCheck(base, base))
  expect_false(pendingWorkCheck(base, base[-3, , drop = FALSE]))
})

test_that("the key is the pair, so one pmid under several drugs is several keys", {
  base <- pendingWorkRows(c("11719729", "esketamine"), c("11719729", "ketamine"))
  expect_true(pendingWorkCheck(base, base))
  expect_false(pendingWorkCheck(base, base[1, , drop = FALSE]))

  # Both cases below are the ones that TELL the pair apart from the pmid: the
  # count per pmid is unchanged, so keying by the pmid alone calls them sound.
  # Found by mutation: an earlier version of this test passed with the drug
  # dropped from the key, because the count check caught its example anyway.

  # The drug alone changed, which is a key that went (a correction in place).
  renamed <- pendingWorkRows(c("11719729", "esketamine"), c("11719729", "ketaminex"))
  expect_false(pendingWorkCheck(base, renamed))

  # One drug's row replaced by a second copy of the other's.
  doubled <- base[c(1, 1), , drop = FALSE]
  expect_identical(nrow(doubled), nrow(base))
  expect_false(pendingWorkCheck(base, doubled))
})

test_that("the key is the pair, so one drug across several papers is several keys", {
  # The mirror of the test above, and just as real: "a piece of work needing two
  # papers gets two rows, because they arrive separately" (papers/PENDING-WORK.md),
  # and 34 drugs in the register are waiting on more than one -- anakinra on five.
  # Both cases keep the count per DRUG unchanged, so keying by the drug alone
  # calls them sound; mutation found that too.
  base <- pendingWorkRows(c("12844139", "anakinra"), c("17875190", "anakinra"))
  expect_true(pendingWorkCheck(base, base))

  corrected <- pendingWorkRows(c("12844139", "anakinra"), c("17875191", "anakinra"))
  expect_false(pendingWorkCheck(base, corrected))

  doubled <- base[c(1, 1), , drop = FALSE]
  expect_identical(nrow(doubled), nrow(base))
  expect_false(pendingWorkCheck(base, doubled))
})

test_that("a row lost while another is added is caught", {
  # The totals are useless as a check: a careless resolution that keeps its own
  # append and drops another session's leaves the row count unchanged.
  base <- pendingWorkRows(c("1", "a"), c("2", "b"))
  head <- rbind(base[1, , drop = FALSE], pendingWorkRows(c("9", "new")))
  expect_identical(nrow(head), nrow(base))
  expect_false(pendingWorkCheck(base, head))
})

test_that("the legitimate changes to a row are not disappearances", {
  base <- pendingWorkRows(c("1", "a"), c("2", "b"), c("3", "c"))

  # Work that is finished or no longer wanted LEAVES BY STAYING: the status
  # changes in place (papers/PENDING-WORK.md), which keeps the key.
  done <- base
  done$status[2] <- "done https://github.com/StevenLShafer/stanpumpR/pull/9999"
  done$status[3] <- "dropped: the paper does not answer it"
  expect_true(pendingWorkCheck(base, done))

  # A row rewritten -- #1094 settled 17 of them -- is an edit, not a loss.
  rewritten <- base
  rewritten$what_the_paper_would_let_us_do[1] <- "rewritten entirely"
  rewritten$where[1] <- "R/y.R"
  expect_true(pendingWorkCheck(base, rewritten))

  expect_true(pendingWorkCheck(base, base[c(3, 1, 2), , drop = FALSE]))   # reordered
  expect_true(pendingWorkCheck(base, rbind(base, pendingWorkRows(c("9", "new")))))
})

test_that("a key is matched trimmed and case-folded", {
  base <- pendingWorkRows(c("1", "Nortriptyline"))
  tidied <- pendingWorkRows(c(" 1 ", "nortriptyline"))
  expect_true(pendingWorkCheck(base, tidied))
})

test_that("a blank pmid is a key of its own, not a missing one", {
  # Six rows have no pmid: a paper with no PubMed record (de Groot 1994).
  base <- pendingWorkRows(c("", "methylergonovine"), c("", "nevirapine"))
  expect_true(pendingWorkCheck(base, base))
  expect_false(pendingWorkCheck(base, base[1, , drop = FALSE]))
})

test_that("nothing to compare with fails under strict, as CI runs it", {
  e <- pendingWorkEnv()
  head <- pendingWorkRows(c("1", "a"))
  nothing <- function(strict) suppressMessages(e$checkPendingWorkKeys(
    refs = character(0), headRows = head, baseRowsList = list(NULL), strict = strict))
  # A shallow clone holds a commit's parent SHAs but not the parent objects, so
  # the comparison finds nothing to do.  In CI that must fail, not pass.
  expect_false(nothing(strict = TRUE))
  expect_true(nothing(strict = FALSE))
})

test_that("the register on disk carries every key of its own earlier self", {
  # A tautology against itself, which is the point: it exercises the real file
  # through the real reader, so a register that read.csv cannot key fails here.
  e <- pendingWorkEnv()
  rows <- e$readPendingWork(registerPath())
  expect_true(nrow(rows) > 100)
  keys <- e$pendingWorkKeys(rows)
  expect_identical(length(keys), nrow(rows))
  expect_false(any(is.na(keys)))
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    refs = character(0), headRows = rows, baseRowsList = list(rows))))
})


# A real merge commit, built in a temporary repository.  This is the one thing
# the data-frame tests above cannot reach, and it is where the first version of
# the check was WRONG: it read only HEAD's first parent, which is the base branch
# in GitHub's refs/pull/N/merge but the FEATURE branch when a session merges
# master into its own branch -- the ordinary way these conflicts get resolved.
# A resolution that deleted master's row then passed, in the one case the check
# exists for.  So both orders are built here and both must fail.
pendingWorkMergeRepo <- function(dir, mergeInto, resolution) {
  # system2() does NOT quote its arguments, so every argument here is one word:
  # a commit message with a space in it made git read it as several arguments,
  # the commit silently did not happen, and the helper quietly built a
  # one-commit repository (which is how this test first "failed" six times).
  # Hence the hyphenated messages, and `must` rather than ignoring the status.
  git <- function(...) invisible(system2("git", c(...), stdout = FALSE, stderr = FALSE))
  must <- function(...) {
    status <- git(...)
    if (!identical(as.integer(status), 0L))
      stop("git ", paste(c(...), collapse = " "), " failed with status ", status)
  }
  write <- function(rows)
    utils::write.csv(rows, file.path("papers", "pending-work.csv"), row.names = FALSE)

  dir.create(file.path(dir, "papers"), recursive = TRUE, showWarnings = FALSE)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  must("init", "-q", ".")
  must("config", "user.email", "test@example.invalid")
  must("config", "user.name", "Test")
  must("config", "commit.gpgsign", "false")

  a <- c("1", "aaa"); b <- c("2", "bbb"); x <- c("3", "xxx"); y <- c("4", "yyy")
  write(pendingWorkRows(a, b)); must("add", "-A"); must("commit", "-qm", "M0")
  must("checkout", "-q", "-b", "master-line")
  write(pendingWorkRows(a, b, x)); must("commit", "-qam", "another-PR-adds-x")
  must("checkout", "-q", "-b", "feature", "master-line~1")
  write(pendingWorkRows(a, b, y)); must("commit", "-qam", "this-PR-adds-y")

  # The merge commit, with the parents in the order asked for.  The merge itself
  # conflicts (both sides appended), which is not an error here: the resolution
  # is written over the top, which is exactly what a session does.
  must("checkout", "-q", if (identical(mergeInto, "feature")) "feature" else "master-line")
  git("merge", "--no-commit", "--no-ff",
      if (identical(mergeInto, "feature")) "master-line" else "feature")
  write(if (identical(resolution, "keeps both"))
          pendingWorkRows(a, b, x, y) else pendingWorkRows(a, b, y))
  must("add", "-A"); must("commit", "-qm", paste0("merge-", gsub(" ", "-", resolution)))
  invisible(NULL)
}

test_that("a merge that drops a row is caught whichever side was merged in", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  for (into in c("feature", "master-line")) {
    for (resolution in c("keeps both", "drops the other side's row")) {
      dir <- file.path(tempfile("pendingWorkMerge"), "repo")
      pendingWorkMergeRepo(dir, into, resolution)
      old <- setwd(dir)
      result <- tryCatch({
        refs <- e$pendingWorkBaseRefs()
        list(refs = refs,
             ok = suppressMessages(e$checkPendingWorkKeys(refs = refs, strict = TRUE)))
      }, finally = setwd(old))
      # Both parents AND their merge base, never just the first parent.
      expect_identical(length(result$refs), 3L)
      expect_identical(result$ok, identical(resolution, "keeps both"))
    }
  }
})
