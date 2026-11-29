# =============================================================================
# HANDOFF BRIEF -- "Pending-work arrivals: the 14 unowned papers"
#
# Written 2026-11-28 by the Paper management session for the session that takes
# this on.  Run it: it prints your work list from papers/pending-work.csv rather
# than repeating it, so it cannot go stale the way a copied list would.
#
#   Rscript papers/handoff-unowned-arrivals.R
#
# -----------------------------------------------------------------------------
# WHAT THIS IS
#
# papers/pending-work.csv is the register of work parked for want of a paper
# (AGENTS.md, "Work that is waiting on a paper is written down BEFORE the pull
# request closes").  The archive pipeline ran on 2026-11-28 and closed the loop
# on a batch of them: the paper arrived, so the work can be done.  Of those, 29
# are the gas engine, 8 the surgical biologics and 1 an antimicrobial -- and
# live sessions already own all three areas.  The 14 below are the remainder,
# owned by nobody.  They are yours.
#
# Each row names its own paper, what reading it would settle, and the files to
# change.  Most are small: confirm numbers on the PDF, write a digest card,
# anchor a model at its source's cohort.  None is a new drug from scratch.
#
# -----------------------------------------------------------------------------
# THE FIRST THING TO DO IS SAY HELLO
#
# Message the Paper management session before you start:
#
#   SendMessage(to = "Paper management [4778e7]",
#               message = "<your session name> is up. Taking the 14 unowned
#                          arrivals. Starting with PMID 41152149 (lumefantrine).")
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
#      git fetch origin master && git log --oneline -i -G "<drug>" origin/master -15
#      prs=$(gh pr list --state open --json number --jq '.[].number') || exit 1
#      for n in $prs; do gh pr diff "$n" | grep -qi "<drug>" && echo "PR $n"; done
#
#    Use -G, not -S: the pickaxe -S reports only commits that change the NUMBER
#    of occurrences, so a commit editing an existing row leaves no trace.  Make
#    every step fail LOUDLY -- a `gh pr diff` that wrote nothing because it
#    errored looks exactly like a pull request that does not mention the drug.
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
# Set its status to "done <pull request URL>" -- that exact shape, because the
# tooling tests startsWith("done").  A status of plain "done" is also read, but
# the URL is what lets the next session find the work.  Then tell Paper
# management.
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

# In the archive?  Filed PDFs are named PMID_<pmid>.pdf.
held <- unique(sub("^PMID_(\\d+).*$", "\\1",
                   grep("^PMID_\\d+", list.files(archive), value = TRUE)))

# A finished row.  Statuses read "done https://...", "done (#1032): ..." and
# "dropped: ...", so testing == "done" misses most of them -- that mistake
# inflated the first count of this work from 50 to 89.
settled <- grepl("^(done|dropped)", trimws(tolower(rows$status)))

# The three areas a live session already owns, as of 2026-11-28.
gas <- grepl(paste0("gas-engine|advanceClosedFormGas|altitude\\.R|arterialOxygen|",
                    "gasRecovery|GAS_|endobronchial|gasProperties|inhaled-agents|",
                    "gas-differences"),
             paste(rows$where, substr(rows$what_the_paper_would_let_us_do, 1, 300)),
             ignore.case = TRUE)
biologics <- rows$drug %in% c("factorIX", "vonicogAlfa; humateP", "vilobelimab",
                              "anakinra", "tocilizumab", "emicizumab",
                              "antithrombin", "idarucizumab", "desmopressin",
                              "fibrinogen")
antimicrobial <- rows$drug %in% c("amikacin", "teicoplanin",
                                  "vancomycinKidneyTransplant", "ganciclovir",
                                  "artemether")

mine <- rows$pmid %in% held & !settled & !gas & !biologics & !antimicrobial

cat("\nYOUR WORK LIST --", sum(mine), "papers, all of them already in the archive\n\n")
work <- rows[mine, c("pmid", "drug", "where", "raised_in")]
work <- work[order(work$drug), ]
for (i in seq_len(nrow(work))) {
  cat(sprintf("  PMID %-9s %-16s %s\n", work$pmid[i], work$drug[i],
              substr(sub(";.*$", "", work$where[i]), 1, 56)))
}

cat("\nSuggested order: smallest first, to find the rhythm.\n")
cat("  1. PMID 41152149  lumefantrine  -- confirm two pregnancy factors on the\n")
cat("     PDF's Table 2 (they were read from the PubMed Central text) and write\n")
cat("     its card.  This is the one Shafer asked for first.\n")
cat("  2. PMID 33124006 rosuvastatin and 29736889 evolocumab -- confirm the\n")
cat("     models' parameters on the PDF; nothing changes unless a value moves.\n")
cat("  3. PMID 22820910 clozapine, 40413686 nortriptyline, 21306419 scopolamine\n")
cat("     -- one job, three times: anchor each at its source's cohort, per\n")
cat("     docs/weight-adjustment.md, 'Anchoring at the source's cohort'.  Read\n")
cat("     that section ONCE, then apply it.  Tests divide the old pins by\n")
cat("     cohortFactorsIndependent() (tests/testthat/helpers.R).\n")
cat("  4. The three esketamine rows, two mycophenolate, bleomycin, ciprofol,\n")
cat("     levosimendan -- read each row; several are card or open-question work\n")
cat("     rather than model changes.\n\n")

cat("Ask Paper management [4778e7] anything about the archive.  Do not write to it.\n\n")
