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


# CI sets GITHUB_BASE_REF on a pull request, and the tests from here on build
# repositories of their own: left alone that variable would reach into them and
# bound their history by whichever of their branches happened to share its name,
# so a test would mean one thing locally and another in CI.  Both variables the
# workflow passes are therefore controlled for anything here that reads git.
pendingWorkWithEnv <- function(vars, expr) {
  old <- Sys.getenv(names(vars), names = TRUE, unset = NA)
  do.call(Sys.setenv, as.list(vars))
  on.exit({
    for (v in names(vars))
      if (is.na(old[[v]])) Sys.unsetenv(v)
      else do.call(Sys.setenv, stats::setNames(list(old[[v]]), v))
  }, add = TRUE)
  force(expr)
}

pendingWorkNoCiEnv <- function(expr)
  pendingWorkWithEnv(c(GITHUB_BASE_REF = "", PENDING_WORK_BASE = ""), expr)

pendingWorkInDir <- function(dir, expr) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  force(expr)
}

# Every git argument in this file, checked before git sees it.  On Unix system2()
# pastes its arguments into one string for /bin/sh, so a space splits an
# argument in two and an apostrophe opens a quote that never closes, which sh
# refuses outright -- neither of which happens on Windows, where there is no sh.
# Both have now bitten: a commit message with spaces quietly built a one-commit
# repository, and one with an apostrophe ("drops the other side's row") would
# have failed the Linux source-checkout step this file was added to in the same
# pull request (CodeRabbit on #1140).  So the next argument that cannot survive
# the trip stops the test where it is written, on any platform, instead of on
# one of them in CI.
pendingWorkShellSafe <- function(args) {
  bad <- !grepl("^[A-Za-z0-9._/@:=~-]+$", args)
  if (any(bad))
    stop("git argument would not survive /bin/sh unquoted: ",
         paste(sQuote(args[bad]), collapse = ", "),
         ". Keep git arguments to one plain word; labels belong in R.")
  args
}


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
  #
  # One word is not enough either: on Unix system2() pastes the arguments into
  # one string for /bin/sh, so an APOSTROPHE opens a quote that never closes and
  # sh refuses the whole command ("unexpected EOF while looking for matching").
  # The message used to be built from `resolution`, one value of which is
  # "drops the other side's row" -- harmless on Windows, where there is no sh,
  # and a certain failure of the Linux source-checkout step this file was added
  # to in the same pull request (CodeRabbit on #1140, reproduced 2026-12-01).
  # So no argument below carries text that describes anything: labels stay in R.
  git <- function(...) invisible(system2("git", pendingWorkShellSafe(c(...)),
                                         stdout = FALSE, stderr = FALSE))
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
  must("add", "-A"); must("commit", "-qm", "merge-resolution")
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
        # The environment is cleared for the same reason as in the Devin block
        # below: CI sets GITHUB_BASE_REF, which would otherwise bound this
        # temporary repository's history by a branch of its own.
        list(refs = pendingWorkNoCiEnv(e$pendingWorkBaseRefs()),
             ok = pendingWorkNoCiEnv(suppressMessages(
               e$checkPendingWorkKeys(strict = TRUE))))
      }, finally = setwd(old))
      # Both parents AND their merge base, never just the first parent.
      expect_identical(length(result$refs), 3L)
      expect_identical(result$ok, identical(resolution, "keeps both"))
    }
  }
})


# ---------------------------------------------------------------------------
# Devin's review of PR #1140: four findings, each reproduced on a10f9e04
# before it was fixed.  Two were silent losses (a row dropped by a merge
# INSIDE the branch; two independent additions under one shared key), and
# two were comparisons that did not happen and did not say so (an
# unreadable merge base; the earlier commits of a several-commit push).
# ---------------------------------------------------------------------------

# git in a temporary repository.  Every argument is one word: system2() does not
# quote, so a commit message with a space in it is read as several arguments and
# the commit silently does not happen.
pendingWorkGitIn <- function(dir) {
  git <- function(...) invisible(system2("git", pendingWorkShellSafe(c(...)),
                                         stdout = FALSE, stderr = FALSE))
  must <- function(...) {
    status <- git(...)
    if (!identical(as.integer(status), 0L))
      stop("git ", paste(c(...), collapse = " "), " failed with status ", status)
  }
  dir.create(file.path(dir, "papers"), recursive = TRUE, showWarnings = FALSE)
  list(git = git, must = must,
       write = function(rows)
         utils::write.csv(rows, file.path("papers", "pending-work.csv"),
                          row.names = FALSE),
       # Called with the working directory already inside dir, so that the
       # repository's own path -- which may well contain a space -- is never one
       # of git's arguments.
       start = function() {
         must("init", "-q", ".")
         must("config", "user.email", "test@example.invalid")
         must("config", "user.name", "Test")
         must("config", "commit.gpgsign", "false")
       })
}

test_that("a git argument that would not survive the shell stops the test", {
  expect_error(pendingWorkShellSafe(c("commit", "-qm", "two words")),
               "would not survive")
  expect_error(pendingWorkShellSafe(c("commit", "-qm", "the-other-side's-row")),
               "would not survive")
  # and the spellings the helpers really use are all accepted
  expect_identical(
    pendingWorkShellSafe(c("init", "-q", ".", "checkout", "-b", "master-line~1",
                           "--", "papers/pending-work.csv", "--no-ff",
                           "test@example.invalid", "commit.gpgsign", "M0")),
    c("init", "-q", ".", "checkout", "-b", "master-line~1", "--",
      "papers/pending-work.csv", "--no-ff", "test@example.invalid",
      "commit.gpgsign", "M0"))
})

# What CI does, with the history discovered from git rather than handed over.
pendingWorkCheckRepo <- function(dir, e, from = "", baseSide = "", strict = TRUE) {
  pendingWorkInDir(dir, suppressMessages(e$checkPendingWorkKeys(
    groups = e$pendingWorkMergeGroups(from = from, baseSide = baseSide),
    strict = strict)))
}


# FINDING 1.  A row the BRANCH added and the branch's own merge dropped: master
# never had it, the branch tip no longer does, and their common ancestor
# predates it, so NONE of the synthetic merge's own snapshots holds it.  The
# loss passed until the check began judging the merges inside the branch too.
pendingWorkBranchDropRepo <- function(dir, resolution) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); b <- c("2", "bbb"); x <- c("3", "xxx"); y <- c("4", "yyy")
  h$write(pendingWorkRows(a, b)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, b, x)); h$must("commit", "-qam", "another-PR-adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, b, y)); h$must("commit", "-qam", "this-PR-adds-y")
  # the session merges master in and resolves the register's conflict
  h$git("merge", "--no-commit", "--no-ff", "master-line")
  h$write(if (identical(resolution, "keeps both")) pendingWorkRows(a, b, x, y)
          else pendingWorkRows(a, b, x))      # drops the row it added itself
  h$must("add", "-A"); h$must("commit", "-qm", "branch-merge")
  # and GitHub builds the merge CI checks out, whose content is the branch's
  h$must("checkout", "-q", "master-line")
  h$git("merge", "--no-commit", "--no-ff", "feature")
  h$must("checkout", "-q", "feature", "--", "papers/pending-work.csv")
  h$must("add", "-A"); h$must("commit", "-qm", "synthetic-pull-request-merge")
  invisible(NULL)
}

test_that("a merge inside the branch that drops the branch's own row is caught", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  for (resolution in c("keeps both", "drops its own row")) {
    dir <- file.path(tempfile("pendingWorkBranch"), "repo")
    pendingWorkNoCiEnv(pendingWorkBranchDropRepo(dir, resolution))
    expect_identical(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)),
                     identical(resolution, "keeps both"))
  }
})

# The deliberate asymmetry, which is what keeps the rule above from reddening
# ordinary work: a MERGE never loses a key, but an ordinary commit may rewrite
# its own branch's rows, so correcting a pmid a commit after adding it is
# editing and not losing.
pendingWorkCorrectionRepo <- function(dir) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); b <- c("2", "bbb"); x <- c("3", "xxx")
  h$write(pendingWorkRows(a, b)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, b, x)); h$must("commit", "-qam", "another-PR-adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, b, c("5", "zzz-typo")))
  h$must("commit", "-qam", "this-PR-adds-a-row")
  h$write(pendingWorkRows(a, b, c("5", "zzz")))
  h$must("commit", "-qam", "and-corrects-its-drug")
  h$must("checkout", "-q", "master-line")
  h$git("merge", "--no-commit", "--no-ff", "feature")
  h$write(pendingWorkRows(a, b, x, c("5", "zzz")))
  h$must("add", "-A"); h$must("commit", "-qm", "synthetic-pull-request-merge")
  invisible(NULL)
}

test_that("an ordinary commit may still correct a key it added itself", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkTypo"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionRepo(dir))
  expect_true(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)))
})


# FINDING 2.  Both sides append a DIFFERENT row under one key -- two papers with
# no PubMed ID, say, which the register keys as ('-','-') or with a blank pmid.
# Each parent then holds one addition, so a merge that keeps only one of them
# satisfies the largest-parent rule and the other request disappears.
pendingWorkSharedKeyRows <- function(n) {
  rows <- pendingWorkRows(c("-", "-"))[rep(1L, n), , drop = FALSE]
  rows$what_the_paper_would_let_us_do <- sprintf("want %d", seq_len(n))
  rownames(rows) <- NULL
  rows
}

pendingWorkMergeGroup <- function(head, parents, base, ambiguous = FALSE)
  list(list(sha = "m", label = "the merge", rows = head, parents = parents,
            parentCount = length(parents), base = base, ambiguous = ambiguous))

test_that("both sides' additions under one shared key must both survive", {
  e <- pendingWorkEnv()
  base <- pendingWorkSharedKeyRows(4)   # four ('-','-') rows, as the register has
  p1 <- pendingWorkSharedKeyRows(5)     # one side appends a reference book
  p2 <- pendingWorkSharedKeyRows(6)[-5, , drop = FALSE]  # the other appends a
  # paper with no pmid, a DIFFERENT row ("want 6"): rows identical in both parents
  # are one row reached two ways (the squash test below)
  check <- function(head) suppressMessages(e$checkPendingWorkKeys(
    headRows = head, groups = pendingWorkMergeGroup(head, list(p1, p2), base)))
  expect_true(check(pendingWorkSharedKeyRows(6)))    # kept both, as the rule asks
  expect_false(check(pendingWorkSharedKeyRows(5)))   # kept one: a request is gone
  expect_false(check(pendingWorkSharedKeyRows(4)))   # kept neither
})

test_that("the three-way count does not demand a row the other side already had", {
  # The arithmetic is only sound against the parents' TRUE merge base.  A branch
  # that merged master already carries master's row, so the base, both parents
  # and the result all hold it once: demanding two would redden an honest merge.
  e <- pendingWorkEnv()
  rows <- pendingWorkSharedKeyRows(5)
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = pendingWorkMergeGroup(rows, list(rows, rows), rows))))
})

# PR #1153, 2026-12-01: branch B built on branch A, A squash-merged into
# master, master merged into B.  Both parents hold A's row identical in every
# field (one through A's commits, one through the squash commit), and the merge
# base predates both.  The three-way count asked for the row twice.
test_that("a row both parents added identically is one row, not two (squash)", {
  e <- pendingWorkEnv()
  base <- pendingWorkSharedKeyRows(4)
  aRow <- pendingWorkSharedKeyRows(5)        # A's row "want 5", in both parents
  check <- function(head, p1 = aRow, p2 = aRow) suppressMessages(
    e$checkPendingWorkKeys(headRows = head,
                           groups = pendingWorkMergeGroup(head, list(p1, p2), base)))
  expect_true(check(aRow))                    # kept once: nothing was lost
  expect_false(check(base))                   # dropped A's row: still caught
  # the same under a real (pmid, drug) key, as the failing merge had it
  b1 <- pendingWorkRows(c("1", "x"))
  r <- pendingWorkRows(c("1", "x"), c("37106370", "polymyxinb"))
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = r, groups = pendingWorkMergeGroup(r, list(r, r), b1))))
  # B also added a row of its own on top: both still demanded
  pB <- rbind(r, pendingWorkRows(c("2", "y")))
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = pB, groups = pendingWorkMergeGroup(pB, list(pB, r), b1))))
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = r, groups = pendingWorkMergeGroup(r, list(pB, r), b1))))
  # a genuine loss: the parents' rows under the key differ, keeping one fails
  other <- aRow
  other$what_the_paper_would_let_us_do[5] <- "want something else"
  expect_false(check(aRow, aRow, other))
  expect_false(check(other, aRow, other))
  expect_true(check(rbind(aRow, other[5, , drop = FALSE]), aRow, other))
})

# `min` and not `max` in pendingWorkSharedAdditions(): the discount is only what
# BOTH parents provably hold.  With one distinct shared row the two agree, since
# c1 + c2 - min(c1, c2) is max(c1, c2), which the largest-parent rule already
# demands -- which is why no test caught `max`.  The difference shows only where
# one parent carries a second identical copy AND each parent has its own row
# under the key, so the three-way sum binds above the largest parent.
test_that("the shared discount is the smaller of the two parents' counts", {
  e <- pendingWorkEnv()
  rows <- pendingWorkSharedKeyRows(3)       # three ('-','-') rows, distinct text
  shared <- rows[1, , drop = FALSE]         # the row a squash put on both sides
  own1 <- rows[2, , drop = FALSE]           # parent 1's own addition
  own2 <- rows[3, , drop = FALSE]           # parent 2's own
  base <- rows[0, , drop = FALSE]           # the base has no row under the key
  p1 <- rbind(shared, own1)                 # 2 rows
  p2 <- rbind(shared, shared, own2)         # 3 rows, the shared one twice over
  check <- function(head) suppressMessages(e$checkPendingWorkKeys(
    headRows = head, groups = pendingWorkMergeGroup(head, list(p1, p2), base)))
  # 2 + 3 - 0 - min(1, 2) = 4: both copies of the shared row and both own rows
  expect_true(check(rbind(shared, shared, own1, own2)))
  # Keeping one copy drops parent 2's second row.  max(1, 2) would discount 2,
  # demand 3, and let this head pass, so this assertion is what pins min.
  expect_false(check(rbind(shared, own1, own2)))
})


test_that("more than one merge base leaves the three-way count unapplied", {
  # A criss-cross merge has no single base, so the count can overshoot.  It is
  # skipped and said so, rather than guessed at; the largest-parent rule stands.
  e <- pendingWorkEnv()
  base <- pendingWorkSharedKeyRows(4)
  p1 <- pendingWorkSharedKeyRows(5)
  p2 <- pendingWorkSharedKeyRows(5)
  kept <- pendingWorkSharedKeyRows(5)
  groups <- pendingWorkMergeGroup(kept, list(p1, p2), base, ambiguous = TRUE)
  expect_true(suppressMessages(e$checkPendingWorkKeys(headRows = kept, groups = groups)))
  said <- testthat::capture_messages(
    e$checkPendingWorkKeys(headRows = kept, groups = groups))
  expect_true(any(grepl("more than one merge base", said, fixed = TRUE)))
  # the largest-parent rule is still in force underneath it
  fewer <- pendingWorkSharedKeyRows(4)
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = fewer,
    groups = pendingWorkMergeGroup(fewer, list(p1, p2), base, ambiguous = TRUE))))
})


# FINDING 3.  A merge base that cannot be read: the three-way count silently did
# not happen, and with both parents present `strict` passed anyway.
test_that("a merge base that cannot be read is said, and fails under strict", {
  e <- pendingWorkEnv()
  rows <- pendingWorkRows(c("1", "a"), c("2", "b"))
  groups <- pendingWorkMergeGroup(rows, list(rows, rows), strrep("0", 40))
  said <- testthat::capture_messages(
    e$checkPendingWorkKeys(headRows = rows, groups = groups))
  expect_true(any(grepl("merge base", said, fixed = TRUE)))
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = TRUE)))
  # without strict it is a word about the comparison, not a failure of the register
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = FALSE)))
})

test_that("a parent that cannot be read fails under strict", {
  # What a clone too shallow to hold a parent's object looks like.
  e <- pendingWorkEnv()
  rows <- pendingWorkRows(c("1", "a"))
  groups <- list(list(sha = "m", label = "HEAD", rows = rows,
                      parents = list(rows, strrep("0", 40)), parentCount = 2L,
                      base = rows, ambiguous = FALSE))
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = TRUE)))
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = FALSE)))
})


# FINDING 4.  A push of several commits runs the workflow once, at the tip,
# whose only parent is the commit before it, so a row deleted two commits back
# is invisible unless the commit the push moved the branch FROM is compared with.
pendingWorkPushRepo <- function(dir) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  h$write(pendingWorkRows(c("1", "a"), c("2", "b")))
  h$must("add", "-A"); h$must("commit", "-qm", "two-rows")
  before <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)[1]
  h$write(pendingWorkRows(c("1", "a")))          # the first commit of the push
  h$must("commit", "-qam", "deletes-b")
  writeLines("x", "other.txt")                   # and a second, unrelated one
  h$must("add", "-A"); h$must("commit", "-qm", "unrelated")
  before
}

test_that("the commit a push moved the branch from is compared with", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkPush"), "repo")
  before <- pendingWorkNoCiEnv(pendingWorkPushRepo(dir))
  # The tip against its only parent finds nothing -- neither of them holds b --
  # and with no base branch and no push base there is nothing to bound the merge
  # walk by either, so under strict that counts as a comparison that could not
  # be made rather than as a pass.  Non-strict still says only what it found.
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)))
  expect_true(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, strict = FALSE)))
  # against the commit the push moved the branch from, the deletion is plain
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, from = before)))
  # and that is where the workflow's own variable lands, through the default path
  expect_false(pendingWorkWithEnv(
    c(GITHUB_BASE_REF = "", PENDING_WORK_BASE = before),
    pendingWorkInDir(dir, suppressMessages(e$checkPendingWorkKeys(strict = TRUE)))))
})

# A merge that dropped a row, then an unrelated ordinary commit on top, so that
# HEAD has one parent and no merge base of its own.  With no base branch and no
# push base there is nothing to enumerate the merges by, and the merge went
# unexamined while HEAD-against-its-parent passed.
pendingWorkUnboundedRepo <- function(dir) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); x <- c("3", "xxx"); y <- c("4", "yyy")
  h$write(pendingWorkRows(a)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, x)); h$must("commit", "-qam", "adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, y)); h$must("commit", "-qam", "adds-y")
  h$git("merge", "--no-commit", "--no-ff", "master-line")
  h$write(pendingWorkRows(a, x))                 # the merge drops y
  h$must("add", "-A"); h$must("commit", "-qm", "merge-drops-y")
  writeLines("unrelated", "other.txt")
  h$must("add", "-A"); h$must("commit", "-qm", "an-ordinary-commit-on-top")
  invisible(NULL)
}

test_that("merges that cannot be enumerated are not passed over", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkUnbounded"), "repo")
  pendingWorkNoCiEnv(pendingWorkUnboundedRepo(dir))
  # nothing bounds the walk, so strict refuses to call it a pass ...
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)))
  groups <- pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$pendingWorkMergeGroups(from = "", baseSide = ""))))
  expect_identical(attr(groups, "problems", exact = TRUE),
                   "the merges on this side of history")
  expect_length(groups, 1L)   # HEAD only: no merge could be reached
  # ... and given EITHER bound the merge is examined and the loss of y found.
  # Both are asserted because they are different lines: the base branch is the
  # first fallback and the push base the second, and the second was missing
  # until this round (CodeRabbit noticed this topology tested only the first).
  start <- pendingWorkNoCiEnv(pendingWorkInDir(
    dir, system2("git", c("rev-parse", "master-line~1"), stdout = TRUE)[1]))
  for (bound in list(list(from = "", baseSide = start),
                     list(from = start, baseSide = ""))) {
    bounded <- pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
      e$pendingWorkMergeGroups(from = bound$from, baseSide = bound$baseSide))))
    expect_length(attr(bounded, "problems", exact = TRUE), 0L)
    expect_true(length(bounded) > 1L)
    expect_false(pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
      e$checkPendingWorkKeys(groups = bounded, strict = TRUE)))))
  }
})

test_that("the workflow's environment variables are read as the workflow sets them", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  # github.event.before is all zeroes for a branch's first push, and empty on a
  # pull request; neither names a commit.
  expect_identical(pendingWorkWithEnv(c(PENDING_WORK_BASE = strrep("0", 40)),
                                      e$pendingWorkPushBase()), "")
  expect_identical(pendingWorkWithEnv(c(PENDING_WORK_BASE = ""),
                                      e$pendingWorkPushBase()), "")
  # a sha this repository does not hold is not taken on trust -- and is marked,
  # because the comparison with the previous tip then cannot be made at all
  unheld <- pendingWorkWithEnv(c(PENDING_WORK_BASE = strrep("b", 40)),
                               e$pendingWorkPushBase())
  expect_identical(as.character(unheld), "")
  expect_identical(attr(unheld, "unresolvedPushBase", exact = TRUE),
                   strrep("b", 40))
  # empty and all zeroes mean there is no previous tip, which is not the same
  # thing as being unable to reach one, so neither is marked
  expect_null(attr(pendingWorkWithEnv(c(PENDING_WORK_BASE = strrep("0", 40)),
                                      e$pendingWorkPushBase()),
                   "unresolvedPushBase", exact = TRUE))
  # a real commit is
  head <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)[1]
  expect_identical(pendingWorkWithEnv(c(PENDING_WORK_BASE = head),
                                      e$pendingWorkPushBase()), head)
  # GITHUB_BASE_REF names the base branch, whose own merges are not this
  # change's business; a name no ref matches falls through to the push base
  # rather than bounding history by nothing, and says which name it was.
  side <- pendingWorkWithEnv(c(GITHUB_BASE_REF = "no-such-branch-here",
                               PENDING_WORK_BASE = head),
                             suppressMessages(e$pendingWorkBaseSide()))
  expect_identical(as.character(side), head)
  expect_identical(attr(side, "unresolvedBaseRef", exact = TRUE),
                   "no-such-branch-here")
})

test_that("a base branch that does resolve carries no mark", {
  # Inside a repository of its own with a branch of a known name.  Asserting
  # this against the surrounding checkout would have reddened the required job:
  # check-standard.yaml takes the default checkout depth, which on a pull
  # request fetches only the merge ref, so neither master nor origin/master is
  # there and the success case would have read as the failure case (CodeRabbit
  # on #1140, reproduced 2026-12-01 in a repository with no master).
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkBaseName"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionRepo(dir))   # has a master-line branch
  side <- pendingWorkWithEnv(
    c(GITHUB_BASE_REF = "master-line", PENDING_WORK_BASE = ""),
    pendingWorkInDir(dir, suppressMessages(e$pendingWorkBaseSide())))
  expect_identical(as.character(side), "master-line")
  expect_null(attr(side, "unresolvedBaseRef", exact = TRUE))
})

test_that("a previous tip this clone does not hold fails under strict", {
  # What a force push leaves behind: github.event.before names a commit that is
  # unreachable, so no fetch brings it back and the comparison with the previous
  # tip cannot be made.  Nothing is lost -- it is the comparison that is short.
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkGoneTip"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionRepo(dir))
  run <- function(strict)
    pendingWorkWithEnv(
      c(GITHUB_BASE_REF = "", PENDING_WORK_BASE = strrep("b", 40)),
      pendingWorkInDir(dir, suppressMessages(
        e$checkPendingWorkKeys(groups = e$pendingWorkMergeGroups(),
                               strict = strict))))
  expect_false(run(TRUE))
  expect_true(run(FALSE))
  # and the groups say which commit it was
  groups <- pendingWorkWithEnv(
    c(GITHUB_BASE_REF = "", PENDING_WORK_BASE = strrep("b", 40)),
    pendingWorkInDir(dir, suppressMessages(e$pendingWorkMergeGroups())))
  said <- attr(groups, "problems", exact = TRUE)
  expect_true(any(grepl(paste0("the previous tip ", strrep("b", 40)), said,
                        fixed = TRUE)))
  # and ONLY that one.  attr() matches partially, so while the base branch's
  # mark was called "unresolved" it also matched unresolvedPushBase: the groups
  # then claimed the base branch was unresolvable as well, which is untrue
  # here (GITHUB_BASE_REF is empty), and the deletion of the line above went
  # unnoticed because the base-branch recording fired in its place.
  expect_false(any(grepl("the base branch", said, fixed = TRUE)))
})

test_that("a base branch nothing resolves to fails under strict", {
  # The fallback bound is the fork point, which examines MORE merges, so on its
  # own it hides nothing -- but it can put more of them in range than
  # PENDING_WORK_MAX_MERGES allows, and the ones trimmed are the OLDEST, which
  # is where the branch's own merge sits.  So it counts as a comparison that
  # could not be made rather than as a wider one that could (CodeRabbit, #1140).
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkBaseRef"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionRepo(dir))
  run <- function(strict)
    pendingWorkWithEnv(
      c(GITHUB_BASE_REF = "no-such-branch-here", PENDING_WORK_BASE = ""),
      pendingWorkInDir(dir, suppressMessages(
        e$checkPendingWorkKeys(groups = e$pendingWorkMergeGroups(), strict = strict))))
  expect_false(run(TRUE))
  expect_true(run(FALSE))   # nothing was lost; it is the comparison that is short
})

test_that("the checker fails under strict on a problem the discovery reported", {
  e <- pendingWorkEnv()
  # The discovery hands the checker its own problems as an attribute on the
  # groups; this is the checker's half of that.
  rows <- pendingWorkRows(c("1", "a"))
  groups <- pendingWorkMergeGroup(rows, list(rows, rows), rows)
  attr(groups, "problems") <- "7 merges beyond the 40 examined"
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = TRUE)))
  expect_true(suppressMessages(e$checkPendingWorkKeys(
    headRows = rows, groups = groups, strict = FALSE)))
})

# Several merges in range, so that the trimming can be reached.  The cap is
# passed as an argument here rather than built up to: reaching
# PENDING_WORK_MAX_MERGES for real would mean 41 merges and 80-odd commits in a
# temporary repository on every test run, and what needs testing is that the
# trimming is RECORDED, not the constant's value.
pendingWorkManyMergesRepo <- function(dir, n) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  h$write(pendingWorkRows(c("1", "a"))); h$must("add", "-A")
  h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$must("checkout", "-q", "-b", "feature")
  for (i in seq_len(n)) {
    side <- paste0("side-", i)
    h$must("checkout", "-q", "-b", side)
    writeLines(side, paste0(side, ".txt"))
    h$must("add", "-A"); h$must("commit", "-qm", side)
    h$must("checkout", "-q", "feature")
    h$must("merge", "-q", "--no-ff", "-m", paste0("merge-", side), side)
  }
  # the register changes once on the branch, and the merge CI would check out
  h$write(pendingWorkRows(c("1", "a"), c("2", "b")))
  h$must("commit", "-qam", "branch-adds-a-row")
  h$must("checkout", "-q", "master-line")
  h$git("merge", "--no-commit", "--no-ff", "feature")
  h$must("checkout", "-q", "feature", "--", "papers/pending-work.csv")
  h$must("add", "-A"); h$must("commit", "-qm", "synthetic-pull-request-merge")
  invisible(NULL)
}

test_that("trimming the merges examined is recorded, not passed over", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkManyMerges"), "repo")
  pendingWorkNoCiEnv(pendingWorkManyMergesRepo(dir, 3))

  # with room for all of them, nothing is reported and strict passes
  within <- pendingWorkNoCiEnv(pendingWorkInDir(
    dir, suppressMessages(e$pendingWorkMergeGroups(from = "", baseSide = "",
                                                   maxMerges = 40L))))
  expect_length(attr(within, "problems"), 0)
  expect_true(pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$checkPendingWorkKeys(groups = within, strict = TRUE)))))

  # with less, the trimming is on the groups and strict fails on it
  trimmed <- pendingWorkNoCiEnv(pendingWorkInDir(
    dir, suppressMessages(e$pendingWorkMergeGroups(from = "", baseSide = "",
                                                   maxMerges = 2L))))
  expect_true(any(grepl("beyond the 2 examined", attr(trimmed, "problems"))))
  expect_false(pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$checkPendingWorkKeys(groups = trimmed, strict = TRUE)))))
  # and it is only the comparison that is short: nothing was actually lost
  expect_true(pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$checkPendingWorkKeys(groups = trimmed, strict = FALSE)))))
})


# CodeRabbit's second round: the push base was being put among the merge
# PARENTS, so on a push of several commits ending in a merge it made
# length(parents) exceed parentCount and switched the three-way count off --
# four rows under a key at the push base, five at each parent, and a merge
# keeping five owed six and passed.  It is an extra version now.
pendingWorkPushMergeRepo <- function(dir, resolution) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  shared <- function(n) {
    rows <- pendingWorkRows(c("-", "-"))[rep(1L, n), , drop = FALSE]
    rows$what_the_paper_would_let_us_do <- sprintf("want %d", seq_len(n))
    rownames(rows) <- NULL
    rows
  }
  h$write(shared(4)); h$must("add", "-A"); h$must("commit", "-qm", "four-rows")
  before <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)[1]
  # Named branches, never "master": git init's default branch is whatever the
  # machine's init.defaultBranch says, and on a runner it may be main.
  h$must("checkout", "-q", "-b", "master-line")
  h$must("checkout", "-q", "-b", "branch1")
  h$write(shared(5)); h$must("commit", "-qam", "branch-appends-one")
  h$must("checkout", "-q", "master-line")
  # a DIFFERENT row ("want 6"): one identical in both parents and not in the
  # base is a single row reached two ways, counted once
  h$write(shared(6)[-5, , drop = FALSE]); h$must("commit", "-qam", "master-appends-another")
  h$git("merge", "--no-commit", "--no-ff", "branch1")
  h$write(shared(if (identical(resolution, "keeps both")) 6L else 5L))
  h$must("add", "-A"); h$must("commit", "-qm", "merge-resolution")
  before
}

test_that("the push base is an extra version, not a third parent", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  for (resolution in c("keeps both", "keeps one")) {
    dir <- file.path(tempfile("pendingWorkPushMerge"), "repo")
    before <- pendingWorkNoCiEnv(pendingWorkPushMergeRepo(dir, resolution))
    # the push base is neither parent of the merge the push ends with
    parents <- pendingWorkInDir(dir, e$pendingWorkParents("HEAD"))
    expect_false(before %in% parents)
    expect_identical(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, from = before)),
                     identical(resolution, "keeps both"))
  }
})


# ---------------------------------------------------------------------------
# CodeRabbit's fourth round: two inline findings and one of its three advisory
# notes, each reproduced on 906f34a2 before being fixed.  All three were FALSE
# FAILURES -- the gate refusing correct work -- which is the kind that gets a
# check switched off rather than obeyed.
# ---------------------------------------------------------------------------

# A push of several commits whose tip is an ORDINARY commit that corrected a key
# it had added earlier in the same push.  Holding the tip to its parent's rows
# contradicted the rule the check is built on, and failed it.
pendingWorkPushCorrectionRepo <- function(dir, deleteInstead = FALSE) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa")
  h$write(pendingWorkRows(a)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  before <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)[1]
  h$write(pendingWorkRows(a, c("2", "bbb-typo")))
  h$must("commit", "-qam", "adds-a-row-with-a-typo")
  h$write(if (deleteInstead) pendingWorkRows(a)[0, , drop = FALSE]
          else pendingWorkRows(a, c("2", "bbb")))
  h$must("commit", "-qam", "the-tip-commit")
  before
}

test_that("an ordinary push tip may correct a key it added in the same push", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkPushFix"), "repo")
  before <- pendingWorkNoCiEnv(pendingWorkPushCorrectionRepo(dir))
  expect_true(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, from = before)))
  # ... while a tip that DELETES a row the push started with is still caught,
  # which is what the comparison with the previous tip is for
  dir2 <- file.path(tempfile("pendingWorkPushDrop"), "repo")
  before2 <- pendingWorkNoCiEnv(pendingWorkPushCorrectionRepo(dir2, deleteInstead = TRUE))
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir2, e, from = before2)))
  # and with no push base to compare with, the parent is used rather than
  # nothing at all, so the correction then does read as a loss -- said here so
  # that the trade is on the record rather than discovered
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, from = "")))
})

# A merge inside the branch that dropped a row, and a later commit that put it
# back.  The merge's snapshot is immutable, so failing this is a gate no commit
# can clear: the only answer would be to rewrite the branch.
pendingWorkRepairedMergeRepo <- function(dir, repair) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); x <- c("3", "xxx"); y <- c("4", "yyy")
  h$write(pendingWorkRows(a)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, x)); h$must("commit", "-qam", "another-PR-adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, y)); h$must("commit", "-qam", "this-PR-adds-y")
  h$git("merge", "--no-commit", "--no-ff", "master-line")
  h$write(pendingWorkRows(a, x))                 # the resolution drops its own y
  h$must("add", "-A"); h$must("commit", "-qm", "branch-merge")
  if (repair) {
    h$write(pendingWorkRows(a, x, y))            # noticed, and fixed forward
    h$must("commit", "-qam", "puts-y-back")
  }
  h$must("checkout", "-q", "master-line")
  h$git("merge", "--no-commit", "--no-ff", "feature")
  h$must("checkout", "-q", "feature", "--", "papers/pending-work.csv")
  h$must("add", "-A"); h$must("commit", "-qm", "synthetic-pull-request-merge")
  invisible(NULL)
}

# The other half of the same rule, and the reason a loss has to be visible at
# the commit as well as at HEAD: a key added on the branch, carried THROUGH a
# merge, and then corrected by an ordinary commit.  Judging only by HEAD would
# read the merge's parents as having carried a key HEAD lacks and fail it, which
# is the ordinary-edit allowance undone -- and the correction test above does
# not catch that, because it has no merge between the add and the fix.
pendingWorkCorrectionAcrossMergeRepo <- function(dir) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); x <- c("3", "xxx")
  h$write(pendingWorkRows(a)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, x)); h$must("commit", "-qam", "another-PR-adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, c("5", "zzz-typo")))
  h$must("commit", "-qam", "this-PR-adds-a-row")
  h$git("merge", "--no-commit", "--no-ff", "master-line")
  h$write(pendingWorkRows(a, x, c("5", "zzz-typo")))   # the merge keeps both sides
  h$must("add", "-A"); h$must("commit", "-qm", "branch-merge")
  h$write(pendingWorkRows(a, x, c("5", "zzz")))        # then an ordinary correction
  h$must("commit", "-qam", "and-corrects-its-drug")
  h$must("checkout", "-q", "master-line")
  h$git("merge", "--no-commit", "--no-ff", "feature")
  h$must("checkout", "-q", "feature", "--", "papers/pending-work.csv")
  h$must("add", "-A"); h$must("commit", "-qm", "synthetic-pull-request-merge")
  invisible(NULL)
}

test_that("a key carried through a merge may still be corrected afterwards", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkAcross"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionAcrossMergeRepo(dir))
  expect_true(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)))
})

test_that("a merge loss a later commit repairs can be fixed forward", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  for (repair in c(TRUE, FALSE)) {
    dir <- file.path(tempfile("pendingWorkRepair"), "repo")
    pendingWorkNoCiEnv(pendingWorkRepairedMergeRepo(dir, repair))
    expect_identical(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e)), repair)
  }
})

test_that("the three-way count is not applied to an octopus merge", {
  # With three or more parents a row two of them inherited from a commit that is
  # not the octopus base is counted once per parent.  The largest-count rule
  # stays in force; only the same-key-additions check is given up, and only
  # where a false failure would otherwise be unanswerable.
  e <- pendingWorkEnv()
  shared <- function(labels) {
    rows <- pendingWorkRows(c("-", "-"))[rep(1L, length(labels)), , drop = FALSE]
    rows$pmid <- "-"; rows$drug <- "-"
    rows$what_the_paper_would_let_us_do <- labels
    rows$raised_in <- labels
    rownames(rows) <- NULL
    rows
  }
  base <- shared(c("A", "B", "C", "D"))
  p1 <- shared(c("A", "B", "C", "D", "X"))   # p1 and p2 share their fifth row
  p2 <- shared(c("A", "B", "C", "D", "X"))
  p3 <- shared(c("A", "B", "C", "D", "Y"))   # p3 adds one of its own
  kept <- shared(c("A", "B", "C", "D", "X", "Y"))
  octopus <- list(list(sha = "o", label = "an octopus merge", rows = kept,
                       parents = list(p1, p2, p3), parentCount = 3L,
                       base = base, ambiguous = FALSE))
  expect_true(suppressMessages(e$checkPendingWorkKeys(headRows = kept,
                                                      groups = octopus)))
  # the largest-count rule still holds there
  fewer <- shared(c("A", "B", "C", "D"))
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = fewer,
    groups = list(list(sha = "o", label = "an octopus merge", rows = fewer,
                       parents = list(p1, p2, p3), parentCount = 3L,
                       base = base, ambiguous = FALSE)))))
  # and two parents keep the three-way count, which is where it is sound
  expect_false(suppressMessages(e$checkPendingWorkKeys(
    headRows = p1,
    groups = list(list(sha = "m", label = "a merge", rows = p1,
                       parents = list(p1, p3), parentCount = 2L,
                       base = base, ambiguous = FALSE)))))
})

test_that("a merge walk that failed is not read as a walk that found nothing", {
  # pendingWorkGit() answers an error and an empty result identically, and for a
  # listing those mean opposite things.
  e <- pendingWorkEnv()
  expect_true(e$pendingWorkGitLines("rev-parse", "HEAD")$ok)
  expect_length(e$pendingWorkGitLines("rev-parse", "HEAD")$lines, 1L)
  failed <- e$pendingWorkGitLines("rev-list", "--merges", "no-such-ref-at-all")
  expect_false(failed$ok)
  expect_length(failed$lines, 0L)
  # a walk bounded by a ref git cannot read leaves the merges unexamined, which
  # strict counts as a comparison that could not be made
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  dir <- file.path(tempfile("pendingWorkWalk"), "repo")
  pendingWorkNoCiEnv(pendingWorkCorrectionRepo(dir))
  groups <- pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$pendingWorkMergeGroups(from = "", baseSide = "no-such-ref-at-all"))))
  expect_true(any(grepl("the merges since", attr(groups, "problems"), fixed = TRUE)))
  expect_false(pendingWorkNoCiEnv(pendingWorkInDir(dir, suppressMessages(
    e$checkPendingWorkKeys(groups = groups, strict = TRUE)))))
})


# -----------------------------------------------------------------------------
# Conflict markers (Steven L. Shafer, 2026-12-13)
# -----------------------------------------------------------------------------
# read.csv reads git's conflict markers as rows, keeping both sides, so a
# register committed with its conflict unresolved passed the check with every
# key present; and the commit that resolved it then failed, compared with the
# marked commit, whose marker "rows" and doubled rows it had lost (PR 1271,
# dd59789).  The register as it lands must hold no marker; an earlier commit
# that holds them is read as the resolution keeping both sides.

pendingWorkMarkedLines <- function(ours, theirs, outside) {
  csv <- function(rows) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp))
    utils::write.csv(rows, tmp, row.names = FALSE)
    readLines(tmp)
  }
  o <- csv(ours); t <- csv(theirs); x <- csv(outside)
  c(x, "<<<<<<< HEAD", o[-1], "=======", t[-1], ">>>>>>> origin/master")
}

test_that("the register on disk holds no conflict marker", {
  path <- registerPath()
  e <- pendingWorkEnv()
  expect_identical(e$pendingWorkConflictLines(readLines(path, warn = FALSE)), integer(0))
})

test_that("a marked register is refused as it lands, and read through as an earlier version", {
  e <- pendingWorkEnv()
  a <- c("1", "aaa"); b <- c("2", "bbb"); x <- c("3", "xxx"); y <- c("4", "yyy")
  lines <- pendingWorkMarkedLines(ours = pendingWorkRows(b, x), theirs = pendingWorkRows(b, y),
                                  outside = pendingWorkRows(a))
  path <- tempfile(fileext = ".csv")
  writeLines(lines, path)
  expect_identical(e$pendingWorkConflictLines(lines), c(3L, 6L, 9L))
  cnd <- tryCatch(e$readPendingWork(path), pendingWorkConflict = function(c) c)
  expect_s3_class(cnd, "pendingWorkConflict")
  expect_identical(cnd$lines, c(3L, 6L, 9L))
  expect_match(conditionMessage(cnd), "lines 3, 6, 9")
  # read through: every row outside, and each key at the larger side's count,
  # so b is one row, not two, and no marker is a key
  rows <- e$readPendingWork(path, conflicts = "resolve")
  keys <- e$pendingWorkKeys(rows)
  sep <- e$PENDING_WORK_KEY_SEP
  expect_setequal(keys, paste(c("1", "2", "3", "4"), c("aaa", "bbb", "xxx", "yyy"), sep = sep))
  expect_identical(sum(keys == paste("2", "bbb", sep = sep)), 1L)
  expect_identical(attr(rows, "conflictMarkerLines", exact = TRUE), c(3L, 6L, 9L))
  # a key repeated on one side keeps that side's count
  lines2 <- pendingWorkMarkedLines(ours = pendingWorkRows(b), theirs = pendingWorkRows(b, b),
                                   outside = pendingWorkRows(a))
  writeLines(lines2, path)
  keys2 <- e$pendingWorkKeys(e$readPendingWork(path, conflicts = "resolve"))
  expect_identical(sum(keys2 == paste("2", "bbb", sep = sep)), 2L)
})

test_that("the check fails on a marked register as it lands, strict or not", {
  e <- pendingWorkEnv()
  dir <- tempfile("pendingWorkMarked")
  dir.create(file.path(dir, "papers"), recursive = TRUE)
  writeLines(pendingWorkMarkedLines(ours = pendingWorkRows(c("2", "bbb")),
                                    theirs = pendingWorkRows(c("3", "xxx")),
                                    outside = pendingWorkRows(c("1", "aaa"))),
             file.path(dir, "papers", "pending-work.csv"))
  for (strict in c(FALSE, TRUE))
    expect_false(pendingWorkInDir(dir, suppressMessages(
      e$checkPendingWorkKeys(refs = character(0), strict = strict))))
  expect_message(pendingWorkInDir(dir, e$checkPendingWorkKeys(refs = character(0))),
                 "conflict markers")
})

# A merge committed with its conflict unresolved, then a commit that resolves it
# keeping both sides: compared with the marked commit, the fix passes, and a fix
# that drops a row in resolving still fails.
pendingWorkMarkedRepo <- function(dir, dropX = FALSE) {
  h <- pendingWorkGitIn(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  h$start()
  a <- c("1", "aaa"); x <- c("3", "xxx"); y <- c("4", "yyy")
  h$write(pendingWorkRows(a)); h$must("add", "-A"); h$must("commit", "-qm", "M0")
  h$must("checkout", "-q", "-b", "master-line")
  h$write(pendingWorkRows(a, x)); h$must("commit", "-qam", "adds-x")
  h$must("checkout", "-q", "-b", "feature", "master-line~1")
  h$write(pendingWorkRows(a, y)); h$must("commit", "-qam", "adds-y")
  h$git("merge", "--no-commit", "--no-ff", "master-line")
  h$must("add", "-A"); h$must("commit", "-qm", "merge-commits-the-markers")
  marked <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)[1]
  h$write(if (dropX) pendingWorkRows(a, y) else pendingWorkRows(a, y, x))
  h$must("commit", "-qam", "resolves-the-conflict")
  marked
}

test_that("a conflict committed by mistake can be fixed forward, and not by dropping a row", {
  if (!nzchar(Sys.which("git"))) testthat::skip("git not available")
  e <- pendingWorkEnv()
  dir <- file.path(tempfile("pendingWorkMarkedRepo"), "repo")
  marked <- pendingWorkNoCiEnv(pendingWorkMarkedRepo(dir))
  # the marked merge really holds markers, else this tests nothing
  expect_gt(length(e$pendingWorkConflictLines(pendingWorkInDir(dir,
    system2("git", c("show", paste0(marked, ":papers/pending-work.csv")), stdout = TRUE)))), 0)
  expect_true(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir, e, from = marked)))
  dir2 <- file.path(tempfile("pendingWorkMarkedDrop"), "repo")
  marked2 <- pendingWorkNoCiEnv(pendingWorkMarkedRepo(dir2, dropX = TRUE))
  expect_false(pendingWorkNoCiEnv(pendingWorkCheckRepo(dir2, e, from = marked2)))
})
