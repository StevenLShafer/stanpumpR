# =============================================================================
# HANDOFF BRIEF -- "Pending-work arrivals: the unowned papers"
#
# Written 2026-11-28 by the Paper management session for the session that takes
# this on.  Run it: it prints your work list from papers/pending-work.csv rather
# than repeating it, so it cannot go stale the way a copied list would.
#
# Run it from the repository root.  In PowerShell, which is what the desktop
# app's Run button types into:
#
#   & "C:/Program Files (x86)/R/R-4.6.1/bin/Rscript.exe" papers/handoff-unowned-arrivals.R
#
# and in Git Bash, where the ampersand is not wanted:
#
#   "C:/Program Files (x86)/R/R-4.6.1/bin/Rscript.exe" papers/handoff-unowned-arrivals.R
#
# Two things went wrong with this one line, both caught in review (PR #1065).
# It said plain "Rscript", which is not on PATH on Grey -- item 2 under WHAT
# WILL WASTE YOUR TIME says so, so the file contradicted itself (Devin).  Then
# the full path alone is a parse error in PowerShell, which reads a quoted
# string as a string and not as a command: it needs the call operator
# (CodeRabbit).  Both were checked by running them.
#
# -----------------------------------------------------------------------------
# WHAT THIS IS
#
# papers/pending-work.csv is the register of work parked for want of a paper
# (AGENTS.md, "Work that is waiting on a paper is written down BEFORE the pull
# request closes").  The archive pipeline closes the loop on them as papers
# arrive: the paper is here, so the work can be done.  Areas a live session
# already owns are left to it -- on 2026-11-28, when this was written, that was
# 29 gas engine rows, 8 surgical biologics and 1 antimicrobial.  What is left
# was owned by nobody THAT DAY, and is yours subject to the one check below,
# because those three areas are a list of names and not a live reading.
#
# HOW MANY is not written here on purpose.  It was 14 that day and 20 two days
# later, because the pipeline kept filing papers: four of those were waiting on
# one paper, the NCD-RisC adult heights (PMID 27458798), which several models
# need to anchor a cohort.  The list below is computed when you run this, so a
# number written into this prose would be wrong and the list will not be -- in
# WHICH ROWS ARE OPEN.  Which rows are OWNED is the part it cannot compute, and
# that is the check in the greeting: the register has no field for who owns a
# row, so a stale exclusion hides work nobody does, and an area taken up since
# shows up here as yours when it is not.
#
# Each row names its own paper, what reading it would settle, and the files to
# change.  Most are small: confirm numbers on the PDF, write a digest card,
# anchor a model at its source's cohort.  None is a new drug from scratch.
#
# -----------------------------------------------------------------------------
# RUN THIS ON GREY, NOT IN THE CLOUD
#
# This session belongs on the computer that holds the archive:
#
#   1. C:/dev/stanpumpRPapers is a junction to the Google Drive folder on that
#      machine, and this script stops without it.  A cloud container has no such
#      path, and finding each paper through the connector instead -- search for
#      its title, download it, convert it -- is several calls per paper where
#      Grey has one.
#   2. You have to be able to message Paper management, and it is on Grey.
#   3. A cloud container is a shallow clone whose fetch refspec covers only
#      master, which makes the stop hook's "unpushed commits" warning wrong
#      about twenty times an evening (AGENTS.md has the verification to use).
#
# NOT a reason, though the first draft of this paragraph said it was: that a
# cloud session cannot read the PDFs properly.  It can.  AGENTS.md says how --
# download_file_content, save the bytes, pdftotext -layout, and render the page
# when a table is at stake.  What it must not do is read a paper through the
# connector's own text rendering, which scrambles two-column and older layouts;
# that is a trap for either machine and not a property of the cloud (Devin,
# PR #1065).
#
# So none of this forbids a cloud session from doing stanpumpR work, or even
# this work.  It is friction, and the friction is enough to choose Grey.
#
# -----------------------------------------------------------------------------
# THE FIRST THING TO DO IS SAY HELLO
#
# Message the Paper management session before you start:
#
# Address it by NAME alone, "Paper management", with no [ref].  A session's ref
# changes -- this file said [4778e7] and the session was [f99383] by the time
# the first reader ran it, which that reader reported back (2026-11-30).  The
# bare name resolves, and a ref is only needed when two sessions share a name.
#
# This script PRINTS that message at the end, filled in from the list it just
# computed.  Send what it prints.  It used to be written out here naming
# lumefantrine, which the script drops from the list the moment that row is
# finished -- the greeting would then have announced a row that was not in the
# list below it (CodeRabbit, PR #1065; the suggested order had the same fault
# and was fixed on #1045, and this was the last hard-coded row left).
#
# Ask it two things in that first message.  WAIT FOR THE FIRST ANSWER before
# you start, because the list in front of you is wrong in both directions
# without it:
#
#   * whether the three areas this script excludes are still owned, and whether
#     a fourth has appeared.  The exclusions are names written down on
#     2026-11-28 and nothing can refresh them, so a session that has since
#     ended leaves its rows hidden from you, and an area taken up since is in
#     your list and is not yours.  Reconcile the gas, biologics and
#     antimicrobial vectors -- under "The three areas a live session already
#     owns" below -- with what you are told, before you begin;
#   * whether anything has been filed since the list was computed.  That one
#     only adds rows, so it need not hold you up.
#
# That session owns the paper archive -- every PDF, the _build pipeline and the
# FDA monographs -- and it is the ONLY session that may touch them, because
# Google Drive does not merge concurrent edits.  So:
#
#   * You read the archive (C:/dev/stanpumpRPapers) freely.
#   * You NEVER create, move, edit or delete anything in it.
#   * If a paper you need is missing, or a digest card needs writing or fixing,
#     ask Paper management rather than doing it.  Writing cards is its job.
#   * Tell it when you finish a row, so it can clear the register and stop
#     arrivals.py reporting the row as still waiting.
#
# -----------------------------------------------------------------------------
# FIVE THINGS THAT WILL COST YOU AN HOUR IF NOBODY TELLS YOU
#
# 1. STEP ZERO IS NOT OPTIONAL (AGENTS.md, "Look before you start").  Before
#    editing anything for a drug, search MERGED master commits and EVERY open
#    pull request by DIFF CONTENT, never by path or title:
#
#      git fetch origin master -q || { echo "FETCH FAILED"; exit 1; }
#      git log --oneline -i -G "<drug>" origin/master -15
#      prs=$(gh pr list --state open --limit 200 --json number --jq '.[].number') \
#        || { echo "PREFLIGHT FAILED: could not list open PRs"; exit 1; }
#      for n in $prs; do
#        d=$(gh pr diff "$n") || { echo "PR $n: COULD NOT READ -- treat as unknown"; continue; }
#        printf '%s' "$d" | grep -qi "<drug>" && echo "PR $n touches it"
#      done
#
#    Three details, each of which has cost somebody an afternoon:
#      * Use -G, not the -S pickaxe.  -S reports only commits that change the
#        NUMBER of occurrences, so a commit editing an existing row leaves no
#        trace.  On this repository -G 'ephedrine' finds 12 commits to -S's 7.
#      * --limit 200.  `gh pr list` returns at most 30 by default, silently.
#      * Capture the diff, then search the captured text, and say so when the
#        capture FAILS.  `gh pr diff | grep -q` cannot tell a diff that does not
#        mention the drug from a command that errored and printed nothing
#        (CodeRabbit and Devin Review, PR #1045).  A check that passes silently
#        when it could not run is worse than no check.
#
# 2. Rscript is NOT on PATH and NOT under "C:/Program Files/R":
#      "C:/Program Files (x86)/R/R-4.6.1/bin/Rscript.exe"
#
# 3. DO NOT pass --vanilla when you need packages.  It skips .Rprofile, so renv
#    never activates and devtools/testthat are invisible.  (It is fine for a
#    plain data-raw generator that uses base R only.)
#
# 4. NEVER edit inst/extdata/*Registry.csv.  Edit data-raw/<name>.R and
#    regenerate.  Then verify by PARSING both CSVs and diffing rows, not by
#    reading the raw diff: R writes NA as the literal string "NA", so a cleared
#    field looks empty in one view and "NA" in another, and a merge conflict in
#    a generated CSV is resolved by regenerating, never by hand-merging.
#
# 5. A to_obtain field is a WANT-LIST, not a notes field.  Clearing it says the
#    paper is no longer wanted.  Do not clear one because arrivals.py flagged
#    the row: read the text first.  On 2026-11-28 three rows were reported as
#    stale and two were correct -- amantadine's want is "a population model of
#    immediate-release amantadine; none is known" (the PMID in its text is a
#    paper it says is NOT one), and levodopa's want is a SUPPLEMENTARY APPENDIX
#    that is not in the archive although the main text is.  arrivals.py matches
#    any PMID mentioned anywhere in the field, so it over-reports.
#
# -----------------------------------------------------------------------------
# WHEN A ROW IS DONE
#
# Set its status to EXACTLY "done <pull request URL>", or the bare word "done".
# Nothing else is read as finished: _build/arrivals.py matches the FORMAT
# /^done(\s+https?:\/\/\S+)?$/, deliberately, so that a live row worded "done
# after the paper arrives" cannot hide.  A status such as "done (#1032): built
# as ..." or "done: in the archive with a card" therefore keeps being reported
# as outstanding -- 15 rows were in that state on 2026-11-28, eleven of them
# written that morning by Paper management itself.  Put the explanation in
# what_the_paper_would_let_us_do, never in the status.  Then tell Paper
# management, which clears the register.
#
# And if a row turns out to need a paper that is NOT in the archive, leave the
# row alone, say so, and hand it back: that is the register working.
# =============================================================================

archive <- "C:/dev/stanpumpRPapers"
register <- "papers/pending-work.csv"

stopifnot(file.exists(register))
if (!dir.exists(archive))
  stop("The paper archive is not mounted at ", archive,
       " -- ask Paper management before assuming a paper is missing.")

rows <- utils::read.csv(register, stringsAsFactors = FALSE, colClasses = "character")

# IN THE ARCHIVE?  The article is PMID_<n>.pdf, or PMID_<n>_aam.pdf for an
# accepted manuscript.  Any other suffix is a SUPPLEMENT (_mmc1, _sup1, _ESM1,
# _SDC1, _erratum), and the supplement filer writes one even when the article
# itself has not arrived -- so a prefix match on "PMID_<n>" would call the paper
# present when only its supplement is here and send you to read a PDF that is
# not there (Devin Review, PR #1045).  This is the rule _build/arrivals.py uses,
# which distinguishes the suffixes for the same reason.
pdfs <- grep("^PMID_\\d+(_[A-Za-z0-9]+)?\\.pdf$", list.files(archive),
             value = TRUE, ignore.case = TRUE)
article <- grepl("^PMID_\\d+(_aam)?\\.pdf$", pdfs, ignore.case = TRUE)
held <- unique(sub("^PMID_(\\d+).*$", "\\1", pdfs[article]))

# A FINISHED ROW, matched as a FORMAT and never as a prefix.  Do not "simplify"
# this to startsWith("done"): _build/arrivals.py tried exactly that, and
# CodeRabbit's finding on PR #965 removed it, because it hides a LIVE row worded
# "done after the paper arrives" -- the very fault the matcher exists to prevent.
# This brief's first draft reintroduced the prefix rule and Devin Review caught
# it (PR #1045).  The register's only failure mode is a row nobody sees, so an
# unfamiliar status must be REPORTED, not dropped.  Keep this identical to
# arrivals.py's DONE_STATUS; if you need a new settled wording, change the data
# to the canonical form rather than loosening this.
# This is arrivals.py's DONE_STATUS character for character.  Two rows are
# worded "dropped: <reason>", which it reads as live; both have no PMID, so they
# never reach this list, and over-reporting is the safe direction anyway.
settled <- grepl("^done(\\s+https?://\\S+)?$", trimws(tolower(rows$status)))

# The three areas a live session already owns, AS OF 2026-11-28, and this part
# cannot refresh itself the way the rest of the list does: there is no field in
# the register that says who owns a row, so these are names written down on the
# day (Devin, PR #1065, which is right that a live list with a frozen filter is
# half a list).  Before you start, ask Paper management whether the three areas
# are still owned and whether a fourth has appeared; a row wrongly excluded here
# is work nobody does, which is the failure this register exists to prevent.
gas <- grepl(paste0("gas-engine|advanceClosedFormGas|altitude\\.R|arterialOxygen|",
                    "gasRecovery|GAS_|endobronchial|gasProperties|inhaled-agents|",
                    "gas-differences"),
             paste(rows$where, substr(rows$what_the_paper_would_let_us_do, 1, 300)),
             ignore.case = TRUE)
# Matched by DRUG NAME, which is why this list can be short of a drug the same
# session raised: "recombinant factor VIIa" was not here, and its rows say they
# were raised by "PubMed search for the six biologics (session request)", which
# is that session's own work (reported by the first reader, 2026-11-30).  If a
# row you are given names a drug that smells of somebody else's area, check its
# raised_in before you start it.
biologics <- rows$drug %in% c("factorIX", "vonicogAlfa; humateP", "vilobelimab",
                              "anakinra", "tocilizumab", "emicizumab",
                              "antithrombin", "idarucizumab", "desmopressin",
                              "fibrinogen", "recombinant factor VIIa")
antimicrobial <- rows$drug %in% c("amikacin", "teicoplanin",
                                  "vancomycinKidneyTransplant", "ganciclovir",
                                  "artemether")

mine <- rows$pmid %in% held & !settled & !gas & !biologics & !antimicrobial

# ROWS, not papers: one paper can carry two open rows (mycophenolate's two
# models, recombinant factor VIIa's two) and would otherwise be counted twice
# and called two papers (Devin, PR #1065).  Both numbers are printed, because
# the rows are the work and the papers are the reading.
cat(sprintf("\nYOUR WORK LIST -- %d rows over %d papers, all of them already in the archive\n\n",
            sum(mine), length(unique(rows$pmid[mine]))))
work <- rows[mine, c("pmid", "drug", "where", "raised_in")]
work <- work[order(work$drug), ]
for (i in seq_len(nrow(work))) {
  cat(sprintf("  PMID %-9s %-16s %s\n", work$pmid[i], work$drug[i],
              substr(sub(";.*$", "", work$where[i]), 1, 56)))
}

# The suggested order is FILTERED THROUGH the work list, so a row that has been
# finished stops being suggested.  The first draft printed a fixed list, which
# meant that the moment lumefantrine was marked done the brief told the next
# reader to start with it while omitting it from the list above -- one run, two
# contradictory instructions (Devin Review and CodeRabbit, PR #1045).
suggestions <- list(
  list(pmids = "41152149",
       text = c("confirm two pregnancy factors on the PDF's Table 2 (they were read",
                "from the PubMed Central text) and write its card.  Shafer asked",
                "for this one first.")),
  list(pmids = c("33124006", "29736889"),
       text = c("confirm the models' parameters on the PDF; nothing changes unless",
                "a value moves.")),
  list(pmids = c("22820910", "40413686", "21306419"),
       text = c("one job, three times: anchor each at its source's cohort, per",
                "docs/weight-adjustment.md, 'Anchoring at the source's cohort'.",
                "Read that section ONCE, then apply it.  The tests divide the old",
                "pins by cohortFactorsIndependent() (tests/testthat/helpers.R).")),
  list(pmids = c("19741495", "8329260", "3970799", "19904584", "39710604",
                 "6188571", "37976683", "15025738"),
       text = c("read each row before planning: several are digest-card or",
                "open-question work rather than model changes."))
)

live <- function(p) p[p %in% work$pmid]
shown <- 0L
for (s in suggestions) {
  p <- live(s$pmids)
  if (!length(p)) next
  shown <- shown + 1L
  if (shown == 1L) cat("\nSuggested order: smallest first, to find the rhythm.\n")
  cat(sprintf("  %d. PMID %s -- %s\n", shown, paste(p, collapse = ", "), s$text[1]))
  if (length(s$text) > 1) cat(paste0("     ", s$text[-1], "\n"), sep = "")
}

# A suggested PMID can be absent from the work list for THREE different reasons,
# and saying "already settled" for all of them is a lie in two of the three
# (CodeRabbit, PR #1045): the row may be finished, or the ARTICLE may not be in
# the archive although a supplement is, or a live session may now own it.  Say
# which, because "settled" and "the PDF is missing" call for opposite actions.
absent <- setdiff(unlist(lapply(suggestions, `[[`, "pmids")), work$pmid)
if (length(absent)) {
  cat("\nSuggested above but NOT in your work list:\n")
  for (p in absent) {
    row <- rows[rows$pmid == p, , drop = FALSE]
    why <- if (!nrow(row))
      "no longer a row of the register"
    else if (any(grepl("^done(\\s+https?://\\S+)?$", trimws(tolower(row$status)))))
      "finished -- nothing to do"
    else if (!p %in% held)
      paste("the ARTICLE is not in the archive (a supplement may be);",
            "hand it back to Paper management rather than starting it")
    else
      paste("excluded because that area was owned on 2026-11-28; if that",
            "session has ended the row is yours -- ask before dropping it")
    cat(sprintf("  PMID %-9s %s\n", p, why))
  }
}
# NOT "nothing outstanding": three areas are excluded by a list of names, so an
# empty result may be an empty register or a stale exclusion, and the script
# cannot tell which (CodeRabbit, PR #1065).  It said the list was clear and told
# the reader to report that, while the greeting printed below asked whether the
# exclusions were stale -- one run, two answers.
if (!nrow(work))
  cat(paste("\nNo rows left after the filter.  That is not the same as nothing",
            "outstanding:\nthree areas are excluded by name, so ask before you",
            "conclude the list is clear.\n"))

# The greeting, filled in from the list above rather than written into the
# prose, where it would name a row that may since have been finished
# (CodeRabbit, PR #1065).
cat("\nSend this first:\n\n")
if (nrow(work)) {
  first <- work[1, ]
  for (sug in suggestions) {
    hit <- sug$pmids[sug$pmids %in% work$pmid]
    if (length(hit)) {
      first <- work[work$pmid == hit[1], ][1, ]
      break
    }
  }
  cat(sprintf(paste0('  SendMessage(to = "Paper management",\n',
                     '              message = "<your session name> is up. Taking the unowned\n',
                     '                         arrivals, %d rows over %d papers today. Starting\n',
                     '                         with PMID %s (%s).\n',
                     '                         Are the three excluded areas still owned, has\n',
                     '                         a fourth appeared, and has anything been filed\n',
                     '                         since?")\n'),
              nrow(work), length(unique(work$pmid)), first$pmid, first$drug))
} else {
  # An empty list is the case where a stale exclusion is MOST likely to be the
  # cause -- three areas are excluded by name, and if a session has ended its
  # rows are hidden rather than gone -- so this greeting asks first and reports
  # second (CodeRabbit, PR #1065).
  cat(paste0('  SendMessage(to = "Paper management",\n',
             '              message = "<your session name> is up. The unowned arrivals list is\n',
             '                         EMPTY, which may mean the exclusions are stale: are the\n',
             '                         gas engine, surgical biologics and antimicrobial areas\n',
             '                         still owned, and has a fourth appeared? If they are all\n',
             '                         still owned, is there anything else waiting?")\n'))
}

cat("\nAsk Paper management anything about the archive. Do not write to it.\n\n")
