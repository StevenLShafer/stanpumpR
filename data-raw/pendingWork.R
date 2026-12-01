# -----------------------------------------------------------------------------
# No row may silently leave papers/pending-work.csv
# -----------------------------------------------------------------------------
# The register is the only mechanism that tells a later session a paper is still
# wanted (AGENTS.md, "Work that is waiting on a paper is written down BEFORE the
# pull request closes"), and a `pending` row whose PDF is in the archive with no
# card also moves that paper to the FRONT of the digest queue
# (papers/_build/digest_run.py, step 3).  So a lost row does not merely mislead a
# reader: it silently reorders the work.
#
# Every session appends to the end of the file, so concurrent pull requests
# conflict there constantly -- on 2026-11-30 five open pull requests appended
# within about two hours (#1094, #1100, #1102, #1103, #1104) and a single
# one-line pull request had to resolve that one file three times.  Every
# resolution is an opportunity to drop another session's row, and nothing in CI
# noticed.
#
# This checks that it did not happen: every (pmid, drug) key the base carried is
# still carried, as many times as before.
#
# Rows are NOT DELETED (papers/PENDING-WORK.md: "a dropped row is the record
# that the question was asked and answered"), so a row that is finished or no
# longer wanted LEAVES BY STAYING -- its status becomes `done`/`dropped` in
# place, which keeps its key.  That is what makes the invariant exact rather than
# a heuristic, and why there is no exemption list.  (If a deliberate deletion is
# ever wanted, that is a decision for Steven L. Shafer, not a flag to add here.)
#
# WHAT WILL TRIP IT, from running it over master's own history (114 commits have
# touched the register; 6 would have failed, none of which had actually lost a
# paper -- each had kept the information in some other form):
#
#   * a finished row DELETED instead of marked `done` (10606836 / tolcapone, in
#     the commit that did the work).  This is the case the check is for.
#   * a pmid CORRECTED in place, so the old key goes (de55d646 corrected three).
#   * two rows for one paper CONSOLIDATED into one (37332615's vonicogAlfa and
#     vonWillebrandFactor became one row, #1019 and #1023).
#   * the repair of the malformed rows #1062 wrote, whose split fields made four
#     pseudo-keys that #1071 rightly removed -- a one-off, and the shape test in
#     tests/testthat/test-pending-work-register.R now stops the cause.
#
# The last three are legitimate work, and the check still fails them, on purpose:
# each has a compliant form, which is to keep the row and mark it
# `dropped: <reason>` beside the replacement.  That is what the register's own
# rule asks for, and it is what the failure message tells the author to do -- so
# the right response to a failure is never to delete the row again more quietly.
#
# Run from the repository root:
#
#   source("data-raw/pendingWork.R")
#   checkPendingWorkKeys("origin/master")   # locally, against master
#   checkPendingWorkKeys()                  # in CI: the bases come from git
#
# CI runs it on every push and pull request (.github/workflows/fda-labels.yaml),
# because R CMD check cannot: it tests the built package, which leaves papers/
# out (.Rbuildignore), and it has no second commit to compare with either.  The
# register's SHAPE is checked in tests/testthat/test-pending-work-register.R,
# which also unit-tests the comparison below on data frames.
# -----------------------------------------------------------------------------

PENDING_WORK_REGISTER <- "papers/pending-work.csv"

readPendingWork <- function(path = PENDING_WORK_REGISTER) {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character",
                       na.strings = character(0), encoding = "UTF-8")
  x[is.na(x)] <- ""
  x
}

# The key is the PAIR, never the pmid: one pmid under several `drug` keys is the
# deliberate convention (27458798 appears four times), and keying a new row by
# the pair is how a session keeps its append from contending with another's
# in-place edit.  Compared trimmed and case-folded, so that tidying a drug's
# spelling is an edit and not a disappearance.
PENDING_WORK_KEY_SEP <- "\u0001"

pendingWorkKeys <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(character(0))
  if (!all(c("pmid", "drug") %in% names(rows)))
    stop("pending-work register has no pmid/drug columns")
  paste(tolower(trimws(rows$pmid)), tolower(trimws(rows$drug)),
        sep = PENDING_WORK_KEY_SEP)
}

pendingWorkKeyLabel <- function(key) {
  part <- function(k, i) {
    f <- strsplit(k, PENDING_WORK_KEY_SEP, fixed = TRUE)[[1]]
    if (length(f) >= i && nzchar(f[i])) f[i] else "(blank)"
  }
  vapply(key, function(k) sprintf("pmid %s / drug %s", part(k, 1), part(k, 2)),
         character(1), USE.NAMES = FALSE)
}

# One line identifying a row, for the failure message.  A key carrying several
# rows cannot say WHICH row went, so it shows them all and lets the reader see.
pendingWorkRowLabel <- function(rows, i) {
  field <- function(name) if (name %in% names(rows)) trimws(rows[[name]][i]) else ""
  shown <- function(name) if (nzchar(field(name))) field(name) else "(blank)"
  what <- gsub("[[:space:]]+", " ", field("what_the_paper_would_let_us_do"))
  if (nchar(what) > 90) what <- paste0(substr(what, 1, 90), "...")
  sprintf("raised_in %s, raised_on %s, status %s: %s",
          shown("raised_in"), shown("raised_on"), shown("status"), what)
}

#' The register as a given commit held it, or NULL where that commit has none
#' (nothing to compare with) or the ref cannot be read
pendingWorkAtRef <- function(ref, path = PENDING_WORK_REGISTER) {
  if (length(ref) != 1 || is.na(ref) || !nzchar(ref)) return(NULL)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  # No "ref^1" spelling reaches git from here: on Windows system2() goes through
  # cmd.exe, where an unquoted ^ is the escape character, so HEAD^1 would arrive
  # as HEAD1.  pendingWorkBaseRefs() resolves parents with rev-list for the same
  # reason, and every ref passed here is already a plain SHA or a branch name.
  status <- suppressWarnings(system2("git", c("show", paste0(ref, ":", path)),
                                     stdout = tmp, stderr = FALSE))
  if (!identical(as.integer(status), 0L)) return(NULL)
  if (!file.exists(tmp) || !file.size(tmp)) return(NULL)
  tryCatch(readPendingWork(tmp), error = function(e) NULL)
}

#' The commits this one has to carry the rows of
#'
#' EVERY parent of HEAD, and their merge base.  On a pull request the checkout is
#' the merge commit GitHub makes, so the working tree is the content that would
#' LAND, and its parents are the base branch's tip and the pull request's head:
#'
#'   * each PARENT, so a row either side carries must survive the merge.  A row
#'     another pull request merged after this branch was cut is on the base tip
#'     and, after a clean merge, in the working tree too, so it raises no false
#'     alarm -- while a row the resolution dropped is caught.
#'   * the MERGE BASE, so a row the branch's own history lost is caught even
#'     where neither parent still carries it.
#'
#' Do not narrow this to the first parent.  GitHub's refs/pull/N/merge has the
#' base branch as parent 1, but a branch that merged master into ITSELF -- the
#' ordinary way these conflicts get resolved -- has the opposite order, and
#' reading only parent 1 then compares the result against the branch that did the
#' dropping.  Measured on a synthetic merge (2026-11-30): a resolution that
#' deleted master's row passed, in the one case this check exists for.  Taking
#' every parent is order-independent and strictly stronger.
#'
#' On a push, the only parent is the previous tip of the branch.  A commit with
#' no parent, or a shallow clone with none fetched, leaves nothing to compare
#' with, which the caller reports rather than passing in silence.
pendingWorkBaseRefs <- function() {
  git <- function(...) {
    out <- suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
    st <- attr(out, "status")
    if (!is.null(st) && !identical(as.integer(st), 0L)) return(character(0))
    out <- trimws(out)
    out[nzchar(out)]
  }
  line <- git("rev-list", "--parents", "-n", "1", "HEAD")
  if (!length(line)) return(character(0))
  parents <- strsplit(line[1], " +")[[1]][-1]   # the line is HEAD then its parents
  if (!length(parents)) return(character(0))
  refs <- parents
  if (length(parents) >= 2)
    refs <- c(refs, git(c("merge-base", "--octopus", parents)))
  unique(refs[nzchar(refs)])
}

#' Every (pmid, drug) key the base carried is still carried, as many times
#'
#' `refs` are the commits to compare with, by default the ones
#' pendingWorkBaseRefs() finds.  `baseRowsList` takes already-read registers
#' instead, which is how the testthat unit tests exercise this without git; pass
#' `refs = character(0)` with it so that no git call is made at all.
#'
#' `strict = TRUE` (what CI passes) fails when there was nothing to compare
#' with, instead of passing.  A shallow clone holds a commit's parent SHAs but
#' not the parent objects, so the comparison would quietly find nothing to do --
#' and a check that passes silently when it could not run is worse than no check
#' (AGENTS.md, on the preflight search).
checkPendingWorkKeys <- function(refs = pendingWorkBaseRefs(),
                                 headRows = readPendingWork(),
                                 baseRowsList = lapply(refs, pendingWorkAtRef),
                                 strict = FALSE) {
  got <- !vapply(baseRowsList, function(x) is.null(x) || !nrow(x), logical(1))
  if (length(refs) == length(got))
    for (r in refs[!got])
      message("Could not read ", PENDING_WORK_REGISTER, " at ", r,
              " (a shallow clone may not hold it); not compared with.")
  baseRowsList <- baseRowsList[got]
  if (!length(baseRowsList)) {
    message("No earlier ", PENDING_WORK_REGISTER, " to compare with; ",
            if (strict) "nothing could be checked, which is a failure here."
            else "nothing checked.")
    return(invisible(!strict))
  }
  message("Comparing with ", length(baseRowsList), " earlier version",
          if (length(baseRowsList) == 1) "" else "s", " of the register.")

  # Per key, the most rows any base version carried, and those rows, to report.
  best <- list()
  for (rows in baseRowsList) {
    keys <- pendingWorkKeys(rows)
    for (k in unique(keys)) {
      these <- rows[keys == k, , drop = FALSE]
      if (is.null(best[[k]]) || nrow(these) > nrow(best[[k]])) best[[k]] <- these
    }
  }

  headKeys <- pendingWorkKeys(headRows)
  lost <- character(0)
  for (k in names(best)) {
    wanted <- nrow(best[[k]])
    have <- sum(headKeys == k)
    if (have >= wanted) next
    lost <- c(lost, sprintf("  %s: %d row%s at the base, %d now",
                            pendingWorkKeyLabel(k), wanted,
                            if (wanted == 1) "" else "s", have))
    these <- best[[k]]
    for (i in seq_len(nrow(these)))
      lost <- c(lost, paste0("      - ", pendingWorkRowLabel(these, i)))
  }

  ok <- !length(lost)
  if (!ok) {
    message("Rows have left ", PENDING_WORK_REGISTER, ":")
    message(paste(lost, collapse = "\n"))
    message(
      "\nA row is not deleted (papers/PENDING-WORK.md): work that is finished or\n",
      "no longer wanted keeps its row and changes its status to `done <url>` or\n",
      "`dropped: <reason>`.  A key that has lost a row is almost always a merge\n",
      "resolution that dropped another session's append -- put the row back.  If a\n",
      "pmid or drug was wrong, restore the row, mark it `dropped: <reason>` and\n",
      "add the corrected row beside it, so the key is not lost either way.")
  } else {
    message(sprintf("%d rows, %d keys: every key the base carried is still here.",
                    nrow(headRows), length(unique(headKeys))))
  }
  invisible(ok)
}
