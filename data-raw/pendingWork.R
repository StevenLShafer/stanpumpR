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
# Rows are NOT DELETED (papers/PENDING-WORK.md: "a dropped row is the record
# that the question was asked and answered"), so a row that is finished or no
# longer wanted LEAVES BY STAYING -- its status becomes `done`/`dropped` in
# place, which keeps its key.  That is what makes the invariant exact rather than
# a heuristic, and why there is no exemption list.  (If a deliberate deletion is
# ever wanted, that is a decision for Steven L. Shafer, not a flag to add here.)
#
# THE RULE CHECKED: a MERGE never loses a key.  Every (pmid, drug) key that a
# merge's parents carried is still carried after it, as many times over.  An
# ordinary commit may rewrite its own branch's rows freely -- correcting a pmid
# it added a commit ago is editing, not losing, whether or not a merge sits in
# between -- so only merges are judged, and a merge is where the danger is:
# resolving a conflict in this file is the one moment a session reads another
# session's row and decides its fate.  The same reasoning covers the tip of a
# push: a tip that is not a merge is compared with the commit the push moved the
# branch FROM, which is what the push has to carry forward, and not with its
# parent, which may hold a key the tip itself corrected.
#
# AND A LOSS CAN BE FIXED FORWARD.  A key missing at a merge is reported only
# while it is also missing from the register as it LANDS: a merge's snapshot is
# immutable, so failing it after a later commit has put the row back would be a
# gate no commit can clear, answerable only by rewriting the branch.  Both
# readings have to fall short, which still catches every loss that lands.  The
# three ways this went wrong were all FALSE FAILURES, which is the kind that
# gets a check switched off rather than obeyed (CodeRabbit on #1140, fourth
# round, each reproduced 2026-12-01).
#
# WHICH MERGES.  Not just the one CI checks out.  On a pull request GitHub builds
# a merge of the base branch and the branch head, and a loss can equally happen
# in a merge INSIDE the branch -- a session resolving the register's conflict and
# dropping the row IT had appended.  None of the synthetic merge's own snapshots
# holds that row (master never had it, the branch tip no longer does, their
# common ancestor predates it), so that loss used to pass (Devin's review of
# PR #1140, finding 1, reproduced 2026-12-01).  So every merge on the pull
# request's own side is judged too, bounded by the base branch, whose own merges
# were judged by the pull requests that made them.
#
# COUNTS, THREE WAYS.  A key may carry several rows -- `('-','-')` carries four,
# 27458798 appears four times under different drugs -- so the comparison is of
# counts, not of a set.  Taking the most any parent carried is not enough either:
# when both sides append a DIFFERENT row under one key (two papers with no
# PubMed ID, say), each parent holds one addition and a merge that keeps only one
# of them satisfies both parents (Devin, finding 2).  So a merge with EXACTLY
# TWO parents and a single unambiguous base also owes the three-way count,
# sum(parents) - (parents - 1) * base, which demands both additions; the demand
# is the larger of the two rules.  Three conditions, each because the count
# otherwise overshoots and fails a merge that lost nothing: more than one merge
# base (a criss-cross) is skipped and said; more than two parents is skipped,
# because a row two of them inherited from a commit that is not the octopus base
# is counted once per parent; and a base that cannot be read is skipped and
# recorded.
#
# A ROW BOTH PARENTS HOLD IDENTICALLY, and the base does not, is counted once
# in the three-way sum (pendingWorkSharedAdditions()).  That is a stacked
# branch: B built on A, A squash-merged into master, master merged into B, and
# A's rows reach the merge through both parents, identical in every field.
# Counting them twice failed every such merge though nothing was lost (PR
# #1153, 2026-12-01), and a merge snapshot cannot be changed, so the branch had
# to be rewritten.  Only the three-way sum changes: identity is still the key
# everywhere else, because keying identity on the whole row would make an
# ordinary in-place status change (pending to `done <url>`) look like one row
# removed and another added.  Rows that differ in any field are still demanded
# from both sides.  What this gives up is two sessions appending the SAME row
# word for word, which keeping one copy of loses nothing.
#
# WHAT WILL TRIP IT, from running it over master's own history (122 commits have
# touched the register; 6 would have failed -- the same 6 before and after the
# merge walk and the three-way count were added, so neither of those found a
# class of its own there -- and none of the 6 had actually lost a paper, each
# having kept the information in some other form):
#
#   * a finished row DELETED instead of marked `done` (10606836 / tolcapone, in
#     the commit that did the work, c7844c58).  This is the case the check is
#     for, and it is also the one place the new merge walk bites in real
#     history: the row is gone again at a merge inside a later branch
#     (f768552e, inside ead0427f).
#   * a pmid CORRECTED in place, so the old key goes (de55d646 corrected three).
#   * two rows for one paper CONSOLIDATED into one (37332615's vonicogAlfa and
#     vonWillebrandFactor became one row, #1019 and #1023).
#   * the repair of the malformed rows #1062 wrote, whose split fields made four
#     pseudo-keys and two duplicated rows that #1071 rightly removed -- a
#     one-off, and the shape test in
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
#   checkPendingWorkKeys()                  # what CI runs: the merges come from git
#
# That is also the local command, and the moment to run it is just after merging
# master into a branch, which is when the register's conflict gets resolved: the
# merge's parents are then both sides, and it says whether the resolution kept
# them.
#
# DO NOT pass strict = TRUE locally on a branch whose tip is an ordinary commit.
# There is then no base branch (GITHUB_BASE_REF is a runner's variable), no push
# base, and no merge base of HEAD's parents, so nothing bounds the merge walk,
# which strict rightly calls a comparison it could not make -- a red herring on
# a clean register.  CI always has one of those bounds: a pull request has the
# base branch, a push to master has github.event.before, and master's tips are
# merge commits.  Locally, run it without strict, or set GITHUB_BASE_REF=master
# to see exactly what CI sees.  A named ref -- checkPendingWorkKeys("origin/master") -- asserts that
# that ref's rows are ALL here as well, which is true only once master has been
# merged in; on a branch that is merely behind master it reports every row that
# landed meanwhile, which are not losses.
#
# CI runs it on every push and pull request (.github/workflows/fda-labels.yaml),
# because R CMD check cannot: it tests the built package, which leaves papers/
# out (.Rbuildignore), and it has no second commit to compare with either.  The
# register's SHAPE is checked in tests/testthat/test-pending-work-register.R,
# which also unit-tests the comparison below on data frames.
#
# Two environment variables, both set by that workflow and both optional:
# PENDING_WORK_BASE, the commit a push moved the branch FROM (github.event.before),
# so that a deletion in an earlier commit of a several-commit push is seen
# (Devin, finding 4); and GITHUB_BASE_REF, which GitHub sets on a pull request,
# naming the branch whose merges are not this pull request's business.
# -----------------------------------------------------------------------------

PENDING_WORK_REGISTER <- "papers/pending-work.csv"

# At most this many merges on the pull request's own side are examined, newest
# first.  A branch with more than this has something stranger wrong with it, and
# the count that was skipped is said rather than passed over.
PENDING_WORK_MAX_MERGES <- 40L

# CONFLICT MARKERS (Steven L. Shafer, 2026-12-13).  read.csv reads a line of
# git's conflict markers as a row: "<<<<<<< HEAD" becomes a key of its own, and
# both sides of the conflict are kept, so a register committed with its conflict
# unresolved passed this check, every key "present".  It happened on PR 1271:
# a merge committed the markers (dd59789), the check passed, and the commit that
# then resolved the conflict failed it, being compared with the broken commit,
# whose marker lines and doubled rows it had "lost".  So, two rules:
#   - the register AS IT LANDS must hold no marker: the check fails, strict or
#     not, naming the lines;
#   - an EARLIER commit that holds markers is read as the resolution that keeps
#     both sides -- every row outside the conflicts, and in each conflict every
#     key at the larger of its two sides' counts -- which is what a correct
#     resolution carries forward, so fixing the conflict forward passes and
#     dropping a row while fixing it does not.
PENDING_WORK_CONFLICT_MARKER <- "^(<{7}|[|]{7}|={7}|>{7})( |$)"

pendingWorkConflictLines <- function(lines)
  which(grepl(PENDING_WORK_CONFLICT_MARKER, lines))

pendingWorkParse <- function(lines) {
  x <- utils::read.csv(text = lines, stringsAsFactors = FALSE,
                       colClasses = "character", na.strings = character(0))
  x[is.na(x)] <- ""
  x
}

#' The register read as the resolution that keeps both sides of each conflict
pendingWorkResolveConflicts <- function(lines) {
  header <- lines[1]
  parse <- function(ls) if (length(ls)) pendingWorkParse(c(header, ls)) else NULL
  outside <- character(0)
  kept <- list()
  state <- "outside"
  ours <- theirs <- character(0)
  for (ln in lines[-1]) {
    if (grepl("^<{7}( |$)", ln)) { state <- "ours"; ours <- theirs <- character(0); next }
    if (grepl("^[|]{7}( |$)", ln)) { state <- "base"; next }
    if (grepl("^={7}( |$)", ln)) { state <- "theirs"; next }
    if (grepl("^>{7}( |$)", ln)) {
      o <- parse(ours); t <- parse(theirs)
      kept[[length(kept) + 1]] <- o
      if (!is.null(t)) {
        # each key of the other side at the larger of the two sides' counts
        have <- table(factor(pendingWorkKeys(o), levels = unique(pendingWorkKeys(t))))
        tk <- pendingWorkKeys(t)
        take <- logical(nrow(t))
        for (k in unique(tk)) {
          extra <- sum(tk == k) - as.integer(have[[k]])
          if (extra > 0) take[utils::tail(which(tk == k), extra)] <- TRUE
        }
        kept[[length(kept) + 1]] <- t[take, , drop = FALSE]
      }
      state <- "outside"
      next
    }
    if (state == "outside") outside <- c(outside, ln)
    else if (state == "ours") ours <- c(ours, ln)
    else if (state == "theirs") theirs <- c(theirs, ln)
  }
  rows <- do.call(rbind, c(list(parse(outside)), kept))
  if (is.null(rows)) rows <- pendingWorkParse(header)
  rownames(rows) <- NULL
  rows
}

#' The register, refusing conflict markers or reading through them
#'
#' `conflicts = "refuse"` stops with a condition of class
#' `pendingWorkConflict` naming the marked lines; `"resolve"` reads them as the
#' resolution that keeps both sides, with the lines in attribute
#' `conflictMarkerLines`.
readPendingWork <- function(path = PENDING_WORK_REGISTER,
                            conflicts = c("refuse", "resolve")) {
  conflicts <- match.arg(conflicts)
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  marked <- pendingWorkConflictLines(lines)
  if (!length(marked)) return(pendingWorkParse(lines))
  if (conflicts == "refuse")
    stop(structure(class = c("pendingWorkConflict", "error", "condition"),
                   list(message = paste0(path, " holds conflict markers at line",
                                         if (length(marked) > 1) "s", " ",
                                         paste(marked, collapse = ", "), "."),
                        call = NULL, lines = marked)))
  rows <- pendingWorkResolveConflicts(lines)
  attr(rows, "conflictMarkerLines") <- marked
  rows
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

#' git, or character(0) where it failed
#'
#' No "ref^1" or "ref^{commit}" spelling reaches git from anywhere in this file:
#' on Windows an unquoted ^ can be eaten as an escape character before git sees
#' it, so HEAD^1 would arrive as HEAD1.  Parents come from rev-list --parents and
#' a ref is confirmed with cat-file -t, neither of which needs one.
pendingWorkGit <- function(...) pendingWorkGitLines(...)$lines

#' git, with whether it SUCCEEDED kept apart from what it said
#'
#' A command that failed and a command that found nothing both come back empty,
#' and for a listing those two mean opposite things: no merges to examine, or no
#' idea whether there were any.  Callers that must tell them apart read $ok.
pendingWorkGitLines <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE))
  st <- attr(out, "status", exact = TRUE)
  if (!is.null(st) && !identical(as.integer(st), 0L))
    return(list(ok = FALSE, lines = character(0)))
  out <- trimws(out)
  list(ok = TRUE, lines = out[nzchar(out)])
}

pendingWorkIsCommit <- function(ref) {
  if (length(ref) != 1 || is.na(ref) || !nzchar(ref)) return(FALSE)
  identical(pendingWorkGit("cat-file", "-t", ref), "commit")
}

#' The register as a given commit held it, or NULL where that commit has none
#' (nothing to compare with) or the ref cannot be read
pendingWorkAtRef <- function(ref, path = PENDING_WORK_REGISTER) {
  if (length(ref) != 1 || is.na(ref) || !nzchar(ref)) return(NULL)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  status <- suppressWarnings(system2("git", c("show", paste0(ref, ":", path)),
                                     stdout = tmp, stderr = FALSE))
  if (!identical(as.integer(status), 0L)) return(NULL)
  if (!file.exists(tmp) || !file.size(tmp)) return(NULL)
  rows <- tryCatch(readPendingWork(tmp, conflicts = "resolve"), error = function(e) NULL)
  marked <- attr(rows, "conflictMarkerLines", exact = TRUE)
  if (length(marked))
    message(path, " at ", ref, " holds conflict markers (lines ",
            paste(marked, collapse = ", "), "); read as the resolution that ",
            "keeps both sides.")
  rows
}

#' A version of the register, from a data frame as it is or from a ref
pendingWorkVersion <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) return(x)
  pendingWorkAtRef(x)
}

pendingWorkParents <- function(ref = "HEAD") {
  line <- pendingWorkGit("rev-list", "--parents", "-n", "1", ref)
  if (!length(line)) return(character(0))
  fields <- strsplit(line[1], " +")[[1]]   # the line is the commit, then its parents
  if (length(fields) < 2) return(character(0))
  fields[-1]
}

#' The parents' common ancestor, and whether there is more than one of them
#'
#' More than one (a criss-cross merge) means no single three-way base, so the
#' three-way count is not applied; the largest-parent rule still is.
pendingWorkMergeBase <- function(parents) {
  if (length(parents) < 2) return(list(base = "", ambiguous = FALSE))
  if (length(parents) == 2) {
    bases <- pendingWorkGit(c("merge-base", "--all", parents))
    if (!length(bases)) return(list(base = "", ambiguous = FALSE))
    return(list(base = bases[1], ambiguous = length(bases) > 1))
  }
  out <- pendingWorkGit(c("merge-base", "--octopus", parents))
  list(base = if (length(out)) out[1] else "", ambiguous = FALSE)
}

#' The commit a push moved the branch from, where the workflow passed it
#'
#' A push of several commits runs the workflow once, at the tip, whose only
#' parent is the commit before it: a deletion two commits back is then invisible
#' (Devin, finding 4).  github.event.before is that branch's previous tip, and is
#' all zeroes for a branch's first push.
#' The two marks are `unresolvedPushBase` here and `unresolvedBaseRef` in
#' pendingWorkBaseSide(), and every read of either passes `exact = TRUE`.
#' attr() MATCHES PARTIALLY by default, so while the base branch's mark was
#' called `unresolved`, reading it returned this one's value: with only the push
#' base unresolvable the groups carried "the base branch <sha>" as well, which
#' says the wrong thing, and the test for the push base went on passing when the
#' line recording it was deleted, because the other recording still fired.
#' Found by mutation, 2026-12-01; the same trap as `PK$physiologyEvents`.
#'
#' A value this clone does not hold is marked rather than quietly dropped: the
#' comparison with the previous tip is then not made, and a force push is how it
#' happens (the removed tip is unreachable, so no fetch brings it back).  Empty
#' and all zeroes are not marked -- they mean there is no previous tip to compare
#' with, which is different from being unable to reach one.  The mark is its own,
#' not the base branch's, because pendingWorkBaseSide() returns this value and
#' one marker for both would say the wrong thing (CodeRabbit on #1140).
pendingWorkPushBase <- function() {
  before <- trimws(Sys.getenv("PENDING_WORK_BASE", ""))
  if (!nzchar(before) || grepl("^0+$", before)) return("")
  if (!pendingWorkIsCommit(before)) {
    out <- ""
    attr(out, "unresolvedPushBase") <- before
    return(out)
  }
  before
}

#' A ref bounding the side of history this change is responsible for
#'
#' On a pull request that is the base branch: its own merges were judged by the
#' pull requests that made them, and failing this one for a loss that landed
#' before it was cut would be someone else's defect reported here.  On a push it
#' is the branch's previous tip.  Where neither is known the caller falls back to
#' the merge base of HEAD's own parents.
pendingWorkBaseSide <- function() {
  ref <- trimws(Sys.getenv("GITHUB_BASE_REF", ""))
  if (nzchar(ref)) {
    for (cand in c(paste0("origin/", ref), ref))
      if (pendingWorkIsCommit(cand)) return(cand)
    # Not merely said.  The fallback bound is the fork point, which examines
    # MORE merges (the base branch's own as well), so on its own it hides
    # nothing -- but it can put more of them in range than
    # PENDING_WORK_MAX_MERGES allows, and the merges then trimmed are the OLDEST,
    # which is where the branch's own merge sits.  So this is marked, and
    # pendingWorkMergeGroups() records it and says it: we cannot tell which side
    # of history is ours (CodeRabbit on #1140).
    out <- pendingWorkPushBase()
    attr(out, "unresolvedBaseRef") <- ref
    return(out)
  }
  pendingWorkPushBase()
}

#' Every ref HEAD itself has to carry the rows of
#'
#' HEAD's parents, their merge base, and the commit a push moved the branch from.
#' On a pull request the checkout is the merge commit GitHub makes, so the
#' working tree is the content that would LAND and the parents are the base
#' branch's tip and the pull request's head.
#'
#' Do not narrow this to the first parent.  GitHub's refs/pull/N/merge has the
#' base branch as parent 1, but a branch that merged master into ITSELF -- the
#' ordinary way these conflicts get resolved -- has the opposite order, and
#' reading only parent 1 then compares the result against the branch that did the
#' dropping.  Measured on a synthetic merge (2026-11-30): a resolution that
#' deleted master's row passed, in the one case this check exists for.  Taking
#' every parent is order-independent and strictly stronger.
pendingWorkBaseRefs <- function(from = pendingWorkPushBase()) {
  parents <- pendingWorkParents("HEAD")
  if (!length(parents)) return(character(0))
  refs <- c(parents, pendingWorkMergeBase(parents)$base, from)
  unique(refs[!is.na(refs) & nzchar(refs)])
}

#' The merges to judge: HEAD, then every merge on this change's own side
#'
#' Each is a list of the commit, the rows after it, its parents and their merge
#' base.  HEAD's rows are the working tree's, so they are left NULL for
#' checkPendingWorkKeys() to fill in with what it was given.
#' `maxMerges` is PENDING_WORK_MAX_MERGES in use, and an argument only so that
#' the testthat tests can reach the trimming with three merges instead of
#' forty-one; nothing passes it otherwise.
pendingWorkMergeGroups <- function(from = pendingWorkPushBase(),
                                   baseSide = pendingWorkBaseSide(),
                                   maxMerges = PENDING_WORK_MAX_MERGES) {
  parents <- pendingWorkParents("HEAD")
  if (!length(parents)) return(list())
  headSha <- pendingWorkGit("rev-parse", "HEAD")
  headSha <- if (length(headSha)) headSha[1] else "HEAD"
  base <- pendingWorkMergeBase(parents)
  # `from` is an EXTRA version, never a parent.  A push of several commits
  # ending in a merge has a push base that is neither parent, and counting it as
  # one made length(parents) exceed parentCount, which switched the three-way
  # count off: with four rows under a key at the push base and five at each
  # parent, a merge keeping five owed six and passed (CodeRabbit on #1140,
  # reproduced 2026-12-01).  pendingWorkGroupDemand() says the same thing from
  # the other end, and this is the line that used to contradict it.
  # An ordinary commit may rewrite its own branch's rows, and that has to hold
  # for the tip as much as for a commit inside the branch: a push of {a} then
  # {a, typo} then {a, corrected} has a tip whose parent carries `typo`, and
  # holding the tip to its parent reported a lost key where no merge had lost
  # anything (CodeRabbit on #1140, reproduced 2026-12-01).  So a tip that is NOT
  # a merge is compared with the commit the push moved the branch FROM, which is
  # what the push has to carry forward -- and with its parent only when there is
  # no push base, since otherwise a push that deleted a row in its tip commit
  # would be compared with nothing at all.
  pushBase <- from[nzchar(from)]
  isMerge <- length(parents) >= 2
  compareWith <- if (isMerge || !length(pushBase)) as.list(parents) else list()
  groups <- list(list(
    sha = headSha, label = "HEAD", rows = NULL,
    parents = compareWith, extra = as.list(pushBase),
    parentCount = length(compareWith), base = base$base,
    ambiguous = base$ambiguous))

  # The marks pendingWorkBaseSide() and pendingWorkPushBase() leave, said here
  # rather than where they are set, because both are evaluated twice over (the
  # one calls the other) and a message in them would be printed twice.
  problems <- character(0)
  unresolvedBase <- attr(baseSide, "unresolvedBaseRef", exact = TRUE)
  if (!is.null(unresolvedBase)) {
    message("GITHUB_BASE_REF names ", unresolvedBase, ", which no ref here ",
            "resolves to (the clone may not carry the base branch); the bound ",
            "falls back to the merge base of HEAD's parents, so which merges ",
            "are this change's own cannot be told apart.")
    problems <- c(problems, paste0("the base branch ", unresolvedBase))
  }
  unresolvedPush <- unique(c(attr(from, "unresolvedPushBase", exact = TRUE),
                             attr(baseSide, "unresolvedPushBase", exact = TRUE)))
  if (length(unresolvedPush)) {
    message("PENDING_WORK_BASE names ", unresolvedPush[1], ", which this clone ",
            "does not hold (a force push removes the commit it names); the ",
            "comparison with the tip the push moved the branch from cannot be ",
            "made.")
    problems <- c(problems, paste0("the previous tip ", unresolvedPush[1]))
  }
  attr(groups, "problems") <- problems

  # The base branch bounds this change's own side best; failing that the commit
  # the push moved the branch from; failing that the parents' merge base, which
  # a tip that is not a merge does not have.  The push base used to be left out
  # of this, which only showed up through the tests, because in CI
  # pendingWorkBaseSide() already falls back to it when GITHUB_BASE_REF is unset
  # -- but a caller that passes `from` and no base branch deserves to have it
  # used rather than silently walking nothing.
  bound <- if (nzchar(baseSide)) as.character(baseSide)
           else if (length(pushBase)) pushBase[1]
           else base$base
  if (!nzchar(bound)) {
    # Nothing to bound the walk by: no base branch, no push base, and a tip that
    # is not a merge, so it has no parents to take a merge base of.  The merges
    # on this side of history then cannot be enumerated at all, and a merge
    # earlier in the pushed history that dropped a row goes unexamined while
    # HEAD-against-its-parent passes (CodeRabbit on #1140, reproduced
    # 2026-12-01).  Walking every merge reachable from HEAD instead was the
    # other way out and is worse here: in this repository that is master's own
    # 400-odd merges, which trips the cap anyway and would fail this change for
    # losses that landed years ago.  So it is recorded as a comparison that
    # could not be made, and strict says so.  In CI it does not arise: this
    # workflow runs on a push to main or master, where github.event.before names
    # the previous tip, and on a pull request, where GITHUB_BASE_REF names the
    # base branch.
    message("There is nothing to bound the merges by -- no base branch, no ",
            "commit the push moved the branch from, and a tip that is not a ",
            "merge -- so no merge on this side of history was examined.")
    problems <- c(problems, "the merges on this side of history")
    attr(groups, "problems") <- problems
    return(groups)
  }
  # A walk that FAILED and a walk that found no merges are both an empty answer
  # from pendingWorkGit(), and taking the first for the second would examine no
  # merge and say nothing (CodeRabbit on #1140).  So the status is read here.
  walk <- pendingWorkGitLines("rev-list", "--merges", "HEAD", "--not", bound)
  if (!walk$ok) {
    message("git rev-list could not list the merges on this side of history ",
            "(bounded by ", bound, "); none was examined.")
    problems <- c(problems, paste0("the merges since ", bound))
    attr(groups, "problems") <- problems
    return(groups)
  }
  merges <- setdiff(walk$lines, headSha)
  if (length(merges) > maxMerges) {
    over <- length(merges) - maxMerges
    # Trimmed, and counted as a comparison that did not happen: the ones
    # dropped are the OLDEST, and a branch's own merge is older than the base
    # branch's recent ones, so this is exactly where a loss could hide.
    message(over, " further merge", if (over == 1) "" else "s",
            " on this side of history not examined (the newest ", maxMerges,
            " were); strict counts that as a comparison that could not be made.")
    problems <- c(problems, paste0(over, " merges beyond the ", maxMerges,
                                   " examined"))
    merges <- merges[seq_len(maxMerges)]
  }
  for (sha in merges) {
    mergeParents <- pendingWorkParents(sha)
    if (length(mergeParents) < 2) next
    mergeBase <- pendingWorkMergeBase(mergeParents)
    groups[[length(groups) + 1L]] <- list(
      sha = sha, label = paste0("merge ", substr(sha, 1, 9)), rows = sha,
      parents = as.list(mergeParents), parentCount = length(mergeParents),
      base = mergeBase$base, ambiguous = mergeBase$ambiguous)
  }
  attr(groups, "problems") <- problems
  groups
}

#' How many rows each key has to have, and the rows to name if it does not
#'
#' The largest count any parent, the base, or an extra version named by the
#' caller carried, and -- for a merge with one unambiguous base -- the three-way
#' count, which is what demands BOTH sides' independent additions under one key.
#' The larger of the two.  An extra version joins the largest-count rule only: it
#' is not a parent, and counting it as one would make the three-way arithmetic
#' describe a merge that never happened.
pendingWorkGroupDemand <- function(parents, base, extra = list(),
                                   parentCount = length(parents),
                                   ambiguous = FALSE) {
  demand <- list()
  for (rows in c(parents, extra, if (!is.null(base)) list(base))) {
    keys <- pendingWorkKeys(rows)
    for (k in unique(keys)) {
      n <- sum(keys == k)
      if (is.null(demand[[k]]) || n > demand[[k]]$count)
        demand[[k]] <- list(count = n, rows = rows[keys == k, , drop = FALSE])
    }
  }
  # EXACTLY two parents.  With three or more, a row that two parents inherited
  # from a commit that is not the octopus base is counted once per parent: base
  # 4, two parents at 5 carrying the same fifth row, a third at 5 with its own,
  # and the merge keeping all six distinct rows owed 5+5+5-2*4 = 7 and failed
  # though nothing was lost (CodeRabbit on #1140, reproduced 2026-12-01).  Two
  # parents cannot INHERIT their way into it, because a row they both took from
  # an ancestor is in their merge base -- but a squash commit puts a textually
  # identical row on both sides with no ancestry at all, which is what
  # pendingWorkSharedAdditions() is for (#1153), so do not read this as saying
  # two parents never share a row the base lacks.  An octopus merge keeps the
  # largest-count rule and loses only the
  # same-key-additions check, which is the right way round: this repository has
  # no octopus merges, and a false failure on one would be unanswerable.
  threeWay <- !is.null(base) && !isTRUE(ambiguous) && parentCount == 2L &&
    length(parents) == parentCount
  if (!threeWay) return(demand)
  baseKeys <- pendingWorkKeys(base)
  for (k in names(demand)) {
    n <- sum(vapply(parents, function(r) sum(pendingWorkKeys(r) == k), integer(1))) -
      (parentCount - 1L) * sum(baseKeys == k) -
      pendingWorkSharedAdditions(parents, base, k)
    if (n <= demand[[k]]$count) next
    these <- do.call(rbind, lapply(parents,
                                   function(r) r[pendingWorkKeys(r) == k, , drop = FALSE]))
    demand[[k]] <- list(count = n, rows = unique(these))
  }
  demand
}

#' Rows under one key that both parents added identically
#'
#' A row identical in every field in BOTH parents and absent from their merge
#' base is one row reached two ways, not two additions.  The case is a stacked
#' branch: B built on A, A squash-merged into master, then master merged into B.
#' One parent holds A's row through A's own commits, the other through the
#' squash commit, and the base predates both, so the three-way count asked for
#' it twice and a merge that kept the one row failed (PR #1153, 2026-12-01:
#' "37106370 / polymyxinb ... 2 rows before it, 1 after").  Counted per distinct
#' row as the smaller of the two parents' counts, only where the base has none
#' of it.  Rows that differ in any field are untouched, so two different
#' additions under one key are still both demanded.
pendingWorkSharedAdditions <- function(parents, base, key) {
  if (length(parents) != 2L) return(0L)
  sig <- function(rows) {
    rows <- rows[pendingWorkKeys(rows) == key, , drop = FALSE]
    if (!nrow(rows)) return(character(0))
    cols <- sort(names(rows))
    do.call(paste, c(lapply(rows[cols], as.character), sep = PENDING_WORK_KEY_SEP))
  }
  s1 <- sig(parents[[1]])
  s2 <- sig(parents[[2]])
  sb <- if (is.null(base)) character(0) else sig(base)
  shared <- setdiff(intersect(s1, s2), sb)
  as.integer(sum(vapply(shared, function(r) min(sum(s1 == r), sum(s2 == r)),
                        integer(1))))
}

#' No merge has lost a (pmid, drug) key
#'
#' `refs` are extra versions HEAD must still carry, read from git by ref:
#' `checkPendingWorkKeys("origin/master")` compares with master as well.
#' `baseRowsList` takes already-read registers instead, and `groups` whole merge
#' structures (parents and base as refs or as data frames); the testthat unit
#' tests use both to exercise this without git.  Given neither, the merges come
#' from git, which is what CI does.
#'
#' `strict = TRUE` (what CI passes) fails when a comparison could not be MADE,
#' instead of passing: nothing to compare with, a parent or a merge base that
#' cannot be read, a base branch GITHUB_BASE_REF names that nothing here
#' resolves, a previous tip PENDING_WORK_BASE names that this clone does not
#' hold, or merges past PENDING_WORK_MAX_MERGES.  A shallow clone holds a commit's parent SHAs but not the
#' parent objects, so the comparison would quietly find nothing to do -- and a
#' check that passes silently when it could not run is worse than no check
#' (AGENTS.md, on the preflight search).  The merge base used to be able to go
#' missing without a word (Devin, finding 3).
checkPendingWorkKeys <- function(refs = character(0),
                                 headRows = NULL,
                                 baseRowsList = NULL,
                                 groups = NULL,
                                 strict = FALSE) {
  # The register as it lands holds no conflict marker, strict or not: a marked
  # register reads every key as present, both sides kept, so nothing else here
  # could notice it.
  if (is.null(headRows)) {
    headRows <- tryCatch(readPendingWork(), pendingWorkConflict = function(cnd) cnd)
    if (inherits(headRows, "pendingWorkConflict")) {
      message(conditionMessage(headRows), "\nA merge committed the register with ",
              "its conflict unresolved. Resolve it keeping BOTH sides' rows ",
              "(papers/PENDING-WORK.md) and commit again.")
      return(invisible(FALSE))
    }
  }
  if (is.null(groups)) {
    if (is.null(baseRowsList)) {
      # From git, which is what CI does.  A ref the caller named is an extra
      # version HEAD must still carry, not a parent.
      groups <- pendingWorkMergeGroups()
      if (!length(groups))
        groups <- list(list(sha = "HEAD", label = "HEAD", rows = NULL,
                            parents = list(), parentCount = 0L,
                            base = NULL, ambiguous = FALSE))
      groups[[1]]$extra <- c(groups[[1]]$extra, as.list(refs))
    } else {
      # Versions handed over directly: no git at all.
      groups <- list(list(sha = "HEAD", label = "HEAD", rows = headRows,
                          parents = list(), parentCount = 0L, base = NULL,
                          ambiguous = FALSE, extra = baseRowsList))
    }
  }

  # Comparisons the discovery itself could not make, each already said: a base
  # branch GITHUB_BASE_REF names and nothing resolves, and merges past
  # PENDING_WORK_MAX_MERGES.  Both leave merges of this change's own unexamined,
  # so strict fails on them as it does on a ref it cannot read.
  problems <- as.character(attr(groups, "problems", exact = TRUE))
  lost <- character(0)
  compared <- 0L
  versions <- 0L

  for (g in groups) {
    read <- function(these, what) {
      rows <- lapply(these, pendingWorkVersion)
      gone <- vapply(rows, function(x) is.null(x) || !nrow(x), logical(1))
      for (i in which(gone)) {
        ref <- if (is.character(these[[i]]) && length(these[[i]]) == 1)
          these[[i]] else ""
        if (!nzchar(ref)) next
        problems <<- c(problems, ref)
        message("Could not read ", PENDING_WORK_REGISTER, " at ", ref,
                " (", what, " of ", g$label,
                "; a shallow clone may not hold it).")
      }
      rows[!gone]
    }
    parentRows <- read(g$parents, "parent")
    extraRows <- read(if (is.null(g$extra)) list() else g$extra, "a version named")

    baseRows <- pendingWorkVersion(g$base)
    if (isTRUE(g$parentCount >= 2) && is.null(baseRows)) {
      problems <- c(problems, paste0("merge base of ", g$label))
      message("Could not read ", PENDING_WORK_REGISTER,
              " at the merge base of ", g$label, "'s parents",
              if (is.character(g$base) && length(g$base) == 1 && nzchar(g$base))
                paste0(" (", g$base, ")") else " (git gave none)",
              "; the three-way count was not applied.")
    }
    if (isTRUE(g$ambiguous))
      message(g$label, "'s parents have more than one merge base (a criss-cross ",
              "merge); the three-way count was not applied.")

    if (!length(parentRows) && !length(extraRows)) next
    headSide <- if (is.null(g$rows)) headRows else pendingWorkVersion(g$rows)
    if (is.null(headSide)) {
      problems <- c(problems, paste0("the register at ", g$label))
      message("Could not read ", PENDING_WORK_REGISTER, " at ", g$label, " itself.")
      next
    }
    compared <- compared + 1L
    versions <- versions + length(parentRows) + length(extraRows) +
      as.integer(!is.null(baseRows))
    demand <- pendingWorkGroupDemand(parentRows, baseRows, extraRows,
                                     g$parentCount, g$ambiguous)
    keys <- pendingWorkKeys(headSide)
    # Two readings of every key: at the commit being judged, and in the register
    # as it now stands.  A merge inside the branch that dropped a row which a
    # LATER commit put back has left nothing missing, and failing it would be a
    # gate no commit can clear -- the merge's snapshot is immutable, so the only
    # answer would be to rewrite the branch (CodeRabbit on #1140, reproduced
    # 2026-12-01: a register holding all three rows failed on the repaired
    # merge).  So a loss has to be visible in BOTH to be reported, which still
    # catches every loss that lands and lets any of them be fixed forward.  For
    # the HEAD group the two readings are the same.
    headKeys <- if (identical(headSide, headRows)) keys else pendingWorkKeys(headRows)
    for (k in names(demand)) {
      wanted <- demand[[k]]$count
      have <- sum(keys == k)
      if (have >= wanted) next
      nowHave <- sum(headKeys == k)
      if (nowHave >= wanted) next
      lost <- c(lost, sprintf("  %s, lost at %s: %d row%s before it, %d after",
                              pendingWorkKeyLabel(k), g$label, wanted,
                              if (wanted == 1) "" else "s", nowHave))
      these <- demand[[k]]$rows
      for (i in seq_len(nrow(these)))
        lost <- c(lost, paste0("      - ", pendingWorkRowLabel(these, i)))
    }
  }

  if (!compared) {
    message("No earlier ", PENDING_WORK_REGISTER, " to compare with; ",
            if (strict) "nothing could be checked, which is a failure here."
            else "nothing checked.")
    return(invisible(!strict))
  }
  message("Compared ", versions, " earlier version",
          if (versions == 1) "" else "s", " of the register, over ",
          compared, " commit", if (compared == 1) "" else "s", ".")

  ok <- !length(lost) && (!strict || !length(problems))
  if (length(lost)) {
    message("Rows have left ", PENDING_WORK_REGISTER, ":")
    message(paste(unique(lost), collapse = "\n"))
    message(
      "\nA row is not deleted (papers/PENDING-WORK.md): work that is finished or\n",
      "no longer wanted keeps its row and changes its status to `done <url>` or\n",
      "`dropped: <reason>`.  A key that has lost a row is almost always a merge\n",
      "resolution that dropped another session's append -- put the row back.  If a\n",
      "pmid or drug was wrong, restore the row, mark it `dropped: <reason>` and\n",
      "add the corrected row beside it, so the key is not lost either way.")
  } else if (!ok) {
    message("Every key survived every comparison that could be made, but ",
            length(unique(problems)), " could not be made at all (named above).\n",
            "That is a failure here: a check that passes when it could not run is\n",
            "worse than no check.  In CI it means the clone does not hold what the\n",
            "comparison needs -- deepen it in the workflow.")
  } else {
    message(sprintf("%d rows, %d keys: every key survived.",
                    nrow(headRows), length(unique(pendingWorkKeys(headRows)))))
  }
  invisible(ok)
}
