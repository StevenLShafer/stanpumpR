"""Close the loop: say which papers the models are WAITING FOR have arrived.

The archive's pull side works -- a registry row names the paper it wants by PMID, often with
the question it should answer, and `papers/digests/` puts the card beside the code.  What has
never existed is the PUSH: nothing notices that a paper somebody asked for weeks ago is now
sitting in the archive.  On 2026-11-16 a hand check found 41 of the 60 PMIDs that registries
list under `to_obtain` already filed, 14 of them with no card, and nobody had been told.
Shafer that day: the fear is "pulling papers, having them land in the archive, and not closing
the loop with the model".  This is that check, run by update.bat after every filing.

It reports four things, and only things that need an action:

  ARRIVED, NOT DIGESTED  a registry's `to_obtain` PMID is in the archive with no card.
                         -> it is in the digest queue; nothing to do but let the batch reach it.
  DIGESTED, ROW STALE    EVERY PMID the row asks for has arrived and has a card, and the row
                         still says it is waiting.
                         -> read the cards and update `evidence_read` / `readiness` / `to_obtain`.
  PARTLY SATISFIED       some of the row's PMIDs have arrived and others have not.
                         -> narrow `to_obtain` to what is still missing; do NOT clear it.
                         A row often asks for several papers (nicardipine's names Wagner 1987,
                         Graham 1985 and Modi 1993), and the first version of this script called
                         such a row stale as soon as ONE of them had a card, which would have
                         thrown away two live requests.
  PUBLISHED SUPERSEDES   a card was written from an accepted manuscript (`edition:` says so)
                         and the published PDF has since been filed.
                         -> re-digest, or read what the AAM's card says it could not.
  PENDING WORK           a row of papers/pending-work.csv whose paper is now here: work that was
                         ready except for it, recorded when its pull request was merged and
                         closed (papers/PENDING-WORK.md).
                         -> do it in a NEW pull request against current master.  Nothing is
                         parked and nothing is reopened: the row IS the handover.
  STILL MISSING          counted, and ADDED to stanpumpr-queue.csv as a pending row when the
                         queue did not already carry them, with what wants the paper in
                         `notes` (`--no-enqueue` reports without writing).
                         -> the queue is what drives the downloading, so a wanted paper that
                         never reaches it is a request nobody can see.  On 2026-11-18 nine of
                         the ten PMIDs that registry rows were blocked on had never reached
                         it.  build.py rebuilds the queue from the works the SOURCE cites and
                         keeps these rows by their `notes` prefix.

The registries are read from `origin/master`, not from a working tree: several checkouts of
this repository exist on this machine and any of them may be on a branch.  `--repo` overrides
the path, `--no-fetch` skips the fetch (for a machine that is offline).

RUNNING WHERE THE ARCHIVE IS NOT (`--no-archive`), and why that is sound
-----------------------------------------------------------------------
Everything above needs the archive, which is on the Drive on one computer, so this check runs
only where the papers are -- and so the two categories that are READY WORK (a row whose papers
have all arrived AND been carded; a pending-work row whose paper is here) are seen only by
whoever happens to run update.bat.  On 2026-11-25 that was 27 stale registry rows and 20 ready
pending-work rows, every one of them with the paper already in hand: by then the rate-limiting
step was no longer GETTING the papers but noticing they had come.

`--no-archive` makes the arrival set the CARDS ON MASTER instead of the PDFs on disk.  That is
not an approximation of convenience: a card cannot be written for a paper nobody has, so
`cards` is a subset of `have`.  For a STALE REGISTRY ROW the two tests agree exactly, because
that category already requires every one of the row's PMIDs to be carded -- measured on
2026-11-25, both ways gave the same 27 rows, line for line.

What the mode gives up is only what the cards cannot know, and in one direction only: a paper
that has ARRIVED BUT IS NOT CARDED YET reads as still missing.  So a pending-work row is
reported only once its paper is carded (on 2026-11-25, 20 of 22 -- the two left out were
esketamine papers filed and not yet digested), the ARRIVED-NOT-DIGESTED category is empty by
construction, a row whose papers are all here but only some carded shows as partly satisfied
instead, and a published edition superseding an accepted manuscript is not reported at all,
since the suffixes live in the file names.  The mode therefore UNDER-reports and never
over-reports, which is the safe direction for a watch; it says so in its own output, so that a
short list is not read as good news.

It needs nothing but a clone, so it can run in a scheduled cloud session, which is the point:
the detection was never the gap, the gap was that its output went to a terminal.  It writes
nothing, so `--no-enqueue` is forced on (the queue lives in the archive).

`--tasks` prints one TAB-separated line per item instead of the report -- kind, where, drug,
PMIDs, cards, and what the row asks for -- so that something else can turn each into a message,
an issue or a session.  It WRITES NOTHING, as `--no-archive` does not: a caller polling for
what is ready should not be mutating the download queue as a side effect.  Nothing in this
script decides to start work either: it reports, as it always has.

Usage: python arrivals.py [--repo <path>] [--ref <ref>] [--no-fetch] [--all] [--no-enqueue]
                          [--no-archive] [--tasks]
"""
import os
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ARCHIVE = os.path.dirname(HERE)

# Parsed only when this is the script being run, so that another script can IMPORT this one
# (digest_run.py orders its queue by what the models are blocked on, 2026-11-19) without its own
# flags being read as ours.  An importer gets the defaults below, origin/master among them.
args = sys.argv[1:] if __name__ == "__main__" else []
REPO = args[args.index("--repo") + 1] if "--repo" in args else r"C:\dev\stanpumpR"
FETCH = "--no-fetch" not in args
SHOW_MISSING = "--all" in args
REF = args[args.index("--ref") + 1] if "--ref" in args else "origin/master"
# `--ref` is for testing a change before it is on master (point it at your own branch).
# The DEFAULT must stay origin/master: a row that is only on a branch is invisible to every
# other machine, which is the one way the pending-work register can fail.

NO_ARCHIVE = "--no-archive" in args
# Take the cards on `REF` as the arrival set, so the check runs in a clone with no papers
# beside it (the docstring says why that is exact for the categories it reports).
TASKS = "--tasks" in args
# One TAB-separated line per item instead of the report, for a caller that acts on them.

ENQUEUE = "--no-enqueue" not in args and not NO_ARCHIVE and not TASKS
# --tasks does not write either (2026-11-25).  enqueue() runs BEFORE the task branch returns,
# and that branch prints none of what the prose report says about it, so `arrivals.py --tasks`
# on its own was quietly adding rows to stanpumpr-queue.csv and telling nobody -- a reporting
# mode mutating the archive, which is the last thing a caller polling it would expect
# (CodeRabbit, PR #926).  Nothing operational depends on it: update.bat runs the plain form,
# which still enqueues, and the watch this mode was built for runs `--no-archive --tasks`,
# where ENQUEUE was already off.
#
# IF YOU EVER LET --tasks ENQUEUE AGAIN, read this first.  The task branch returns before the
# report prints `enqueue_problem` -- the queue missing, PubMed failing, the file locked -- so
# with writes enabled in that mode a failure to queue a wanted paper would be swallowed and
# the command would still exit 0.  Today that cannot happen, because enqueue() is not called
# at all when TASKS is set; the safety is this line, not anything in the branch itself.
# A wanted paper that is in NEITHER the archive nor the download queue is invisible to the
# person doing the downloading: on 2026-11-18 nine of the ten PMIDs that registry rows were
# blocked on had never reached stanpumpr-queue.csv, so nobody was looking for them and the
# filer, which identifies a PDF against the reference list, called them "not a stanpumpR
# reference" when they finally arrived by hand.  So the report also WRITES: it adds a pending
# queue row for each one, with what wants it and why in `notes`.

QUEUE = os.path.join(ARCHIVE, "stanpumpr-queue.csv")
REQUEST_NOTE = "wanted by "
# build.py rebuilds this queue from the works the stanpumpR SOURCE cites and keeps any row
# whose notes begin with REQUEST_NOTE; without that these rows would be dropped on the next
# build, because a paper can be wanted by a model long before the code cites it.  The literal
# is duplicated there deliberately: importing this module would run its argument parsing.

sys.stdout.reconfigure(encoding="utf-8")


def git(*a):
    """Run git in REPO and return stdout ('' on failure, so a missing file is simply empty)."""
    r = subprocess.run(["git", "-C", REPO] + list(a), capture_output=True, text=True,
                       encoding="utf-8", errors="replace")
    return r.stdout if r.returncode == 0 else ""


def archived_pmids():
    """{pmid: set(of suffixes)} for every PMID_<n>[_<suffix>].pdf in the archive.

    The suffix matters: PMID_32238008_aam.pdf is the accepted manuscript and
    PMID_32238008.pdf the published version, and a card written from the first is
    superseded by the second."""
    if NO_ARCHIVE:
        # No papers beside us: a card is proof its paper arrived, so the cards ARE the
        # arrival set.  Every suffix reads as "" (published), which is why the superseded
        # check is skipped in this mode rather than answered wrongly.
        return {p: {""} for p in cards_on_master()}
    out = {}
    for f in os.listdir(ARCHIVE):
        m = re.fullmatch(r"PMID_(\d+)(?:_([A-Za-z0-9]+))?\.pdf", f, re.I)
        if m:
            out.setdefault(m.group(1), set()).add((m.group(2) or "").lower())
    return out


def archived_supplements():
    """{pmid: set(of suffixes)} for every PMID_<n>_<suffix>.<any extension> in the archive.

    archived_pmids() sees only PDFs, and a supplement is as often a .docx, .xlsx, .pptx, .csv
    or a control stream.  Errata and accepted manuscripts are other editions of the paper, not
    supplements, so they do not count."""
    if NO_ARCHIVE:
        return {}
    out = {}
    for f in os.listdir(ARCHIVE):
        m = re.fullmatch(r"PMID_(\d+)_([A-Za-z0-9]+)\.[A-Za-z0-9]+", f)
        if m and m.group(2).lower() not in ("erratum", "aam"):
            out.setdefault(m.group(1), set()).add(m.group(2).lower())
    return out


# A pending-work row waiting on a paper's SUPPLEMENT, not the paper (the Bayesian TDM review,
# 2026-12-09: gentamicin's Smit 2020 Tables S1-S3 and phenobarbital's Stoschus 2025 Appendix S1,
# whose main PDFs are archived).  Keyed by PMID alone the row read as ready the moment the main
# PDF arrived.  Its status says so instead: "pending supplement" waits for any supplement of the
# paper, "pending supplement: <suffix>" (e.g. "pending supplement: ESM1") for that file.  The
# queue cannot carry such a want, being keyed by PMID, so the row is listed, never enqueued.
SUPPLEMENT_STATUS = re.compile(r"\s*pending\s+supplements?\b(?:\s*:\s*([A-Za-z0-9]+))?", re.I)
# Keyed by the ROW, not by (pmid, drug): the register allows two rows under one key, and two
# rows each waiting on a different supplement must not overwrite each other's need (CodeRabbit,
# PR #1243).  A row is identified by its (pmid, drug, what) -- the same triple main() iterates.
# Rows identical even in that triple cannot be told apart in the report, so their needs are
# pooled and ALL must be filed before any of them reads as ready: never ready too early.
PENDING_NEEDS = {}          # (pmid, drug, what) -> set of suffixes wanted; "" = any supplement


def supplement_arrived(pmid, drug, what, supplements):
    """True unless the row waits on a supplement the archive does not hold."""
    wants = PENDING_NEEDS.get((pmid, drug, what))
    if not wants:
        return True
    held = supplements.get(pmid, set())
    return all(bool(held) if not w else w.lower() in held for w in wants)


def cards_on_master():
    """{pmid: card path} from origin/master, so a card merged by another machine counts."""
    out = {}
    for line in git("ls-tree", "--name-only", REF, "papers/digests/").splitlines():
        m = re.fullmatch(r"papers/digests/PMID_(\d+)(?:_[A-Za-z0-9]+)?\.md", line.strip(), re.I)
        if m:
            out.setdefault(m.group(1), line.strip())
    return out


def card_edition(path):
    """The card's `edition:` line, '' if it has none (most cards are of a published paper)."""
    for line in git("show", "%s:%s" % (REF, path)).splitlines()[:40]:
        m = re.match(r"\s*edition:\s*(.+?)\s*$", line)
        if m:
            return m.group(1).strip().strip('"')
    return ""


# A PMID that `to_obtain` names as ALREADY IN HAND is not a want, even though it is a PMID
# inside `to_obtain`.  Two rows were reported as stale on 2026-11-28 and both were correct:
#
#   amantadine  "A full-text POPULATION model of immediate-release amantadine; none is known.
#                (Aoki 1985, PMID 3967456, was obtained and digested, ... and is NOT one ...)"
#   levodopa    "The SUPPLEMENTARY APPENDIX of Wach A et al ... PMID 42479139 -- the main text
#                is archived and read (PMID_42479139), but it prints no parameter values; the
#                appendix is what this row needs."
#
# In each the want is unmet -- no population model of immediate-release amantadine exists, and
# the appendix is not in the archive -- while the PMID in the text is a paper the row itself
# says is in hand, or says is NOT the thing wanted.  Reading every PMID as a want then reported
# both as "every PMID has arrived and the row still says it is waiting", and acting on that
# report would have cleared two honest records.
#
# The test is per MENTION and bounded to its own clause, not per row: a row may name one paper
# it has and another it wants ("X was obtained and digested; we now want PMID 12345"), and only
# the first may be dropped.  A clause is delimited by ; . -- or ), so the wording has to sit
# beside the PMID it speaks of.
#
# The wording comes in two kinds, and they take opposite treatment under negation.
#
# IN_HAND_POSITIVE says the paper IS here.  A negation flips it, and "PMID 12345 is not already
# in the archive" is an explicitly UNMET request: the first version of this read `already in the
# archive` inside it and dropped the only PMID the row asked for (CodeRabbit, PR #1057).  So a
# positive statement counts only when nothing negates it immediately before.
IN_HAND_POSITIVE = re.compile(
    r"was obtained and digested"
    r"|(?:is|was|are|were)\s+(?:already\s+)?(?:archived\s+and\s+)?read\b"
    r"|archived\s+and\s+read"
    r"|already\s+(?:in\s+the\s+archive|digested|carded)"
    r"|read\s+and\s+(?:are|is)\s+recorded",
    re.I)

# There is deliberately NO separate pattern for "is NOT one".  One was written -- amantadine's
# row says "(Aoki 1985, PMID 3967456, was obtained and digested, ... and is NOT one ...)", and it
# looked as though the "NOT" had to be exempted from the veto below or it would put that PMID
# back as a want.  It never could: the veto reads only the text BEFORE a positive statement, and
# amantadine's "NOT" comes after, so the row is in hand through its un-negated "was obtained and
# digested" alone.  Keeping the pattern cost a real row instead: "PMID 12345 is not one we have
# obtained" says the paper is NOT here, and matching "is NOT one" dropped the request
# (CodeRabbit, PR #1057).  A phrase that means "here, but not what we want" needs no rule --
# such a row always also says the paper is here, which is what the positive pattern reads.

# A negation standing before a positive statement, with the auxiliaries and adverbs that English
# puts between: "has not been archived and read" and "has not yet been obtained and digested"
# are unmet requests, and anchoring on the negation alone missed both because the prefix ended
# "been " (CodeRabbit, PR #1057).  Still anchored at the end, so the negation has to govern the
# statement: "is not the model we need; PMID 1 is already in the archive" does not reach across
# the `;`, which the clause bounds anyway.
NEGATED = re.compile(
    r"\b(?:not|never|no|neither|nor|without|cannot|can't|isn't|aren't|wasn't|weren't|"
    r"hasn't|haven't|hadn't|don't|doesn't|didn't)\b"
    r"(?:[\s,]+(?:been|be|being|yet|only|also|still|then|ever|once|already|previously|"
    r"actually|really|fully|truly))*[\s,]*$",
    re.I)

# Wording that says THIS PMID is wanted.  It is read only between a mention and the next one, so
# it speaks for its own PMID, and it overrides an in-hand statement elsewhere in the clause:
# "PMID 12345 was obtained and digested, PMID 67890 is needed" is one clause with no `;` and no
# WANT_BOUNDARY word, so 67890 inherited 12345's "was obtained and digested" and the row was
# dropped (CodeRabbit, PR #1057).
#
# This is as far as attribution can go.  Binding each statement to its NEAREST PMID was tried
# and is wrong: sertraline's row says "Freeman 2008 (PMID 19011433) and Sit 2008 (PMID 18426260)
# are read", where the statement is plural and FOLLOWS both mentions, so nearest-binding would
# stand the first PMID back up as a want; levodopa's "PMID 42479139 -- the main text is archived
# and read (PMID_42479139)" has the same shape.  So an in-hand statement is still read from the
# whole clause, and only an explicit want about a PMID can override it -- which can turn in-hand
# into a want and never the other way, the safe direction.
# It has to ABUT the mention, on one side or the other, or it speaks for the wrong paper.  A
# forward search as far as the next mention was tried and is wrong in both directions at once:
# in "PMID 12345 was obtained and digested, we need PMID 67890" the "we need" belongs to 67890,
# and reading it forward from 12345 made 12345 a want AND left 67890 to inherit the in-hand
# phrase -- so the paper in hand was reported as wanted and the wanted one was hidden, which is
# the worst of the four outcomes (CodeRabbit, PR #1057, predicted exactly and reproduced).
#
# WANT_FOLLOWING is anchored at the start of the text after the mention ("PMID 67890 is needed"),
# WANT_PRECEDING at the end of the text before it ("we need PMID 67890").
WANT_CORE = (r"(?:is|are|was|were)\s+(?:still\s+)?(?:needed|wanted|required|missing|outstanding)"
             r"|(?:is|are)\s+not\s+(?:here|archived|in\s+the\s+archive)"
             r"|we\s+(?:need|want|still\s+need|still\s+want)\b"
             r"|would\s+(?:settle|give|supply)\b")

WANT_FOLLOWING = re.compile(r"^[\s,:;()\[\]-]*(?:" + WANT_CORE + r")", re.I)

WANT_PRECEDING = re.compile(
    r"\b(?:we\s+(?:still\s+)?(?:need|want|require)|still\s+(?:need|want)|wanted:?)\s*$", re.I)

# "Read" said of something that is NOT the paper.  "PMID 12345: its abstract is read, but we
# still need the full text" is the commonest `to_obtain` in this repository -- the registries
# distinguish read_abstract from read_full_text, and a row usually exists BECAUSE only the
# abstract was read -- and `is read` in it would otherwise mark the paper in hand and drop the
# row, with no second PMID to restore it (CodeRabbit, PR #1057).  Anchored at the end, so the
# abstract has to be the subject of the very statement being read.
NOT_THE_PAPER = re.compile(
    r"\b(?:abstract|abstracts|summary|title|citation|record)\b"
    r"(?:'s|s')?[\s,]*(?:alone|only)?[\s,]*$",
    re.I)


def inHand(clause, lo=0, hi=None):
    """Does `clause` say this PMID's paper is in hand?

    True for an IN_HAND_POSITIVE statement found between `lo` and `hi` that nothing negates, and
    that is said of the PAPER rather than of its abstract.

    The two bounds do different work, and conflating them was a defect: `lo`/`hi` limit where a
    statement may be FOUND (so wording far from the PMID is not read as being about it), while
    the negation and the subject are judged from the whole clause before the statement.  Slicing
    first let the window's edge fall between a negation and the phrase it negates -- "not already
    in the archive (...94 characters...) PMID 12345" lost its "not " to the slice and read as in
    hand (CodeRabbit, PR #1057)."""
    for m in IN_HAND_POSITIVE.finditer(clause, lo, len(clause) if hi is None else hi):
        before = clause[:m.start()]
        if not NEGATED.search(before) and not NOT_THE_PAPER.search(before):
            return True
    return False

PMID_IN_TEXT = re.compile(r"PMID[:\s_]*(\d{4,9})")

# How far from a PMID the in-hand wording may sit. Every real case is within 50
# characters; 120 leaves room without reaching across a long clause.
IN_HAND_CHARS = 120

# A clause boundary of the second kind: the words a row turns on when it stops saying what it
# HAS and starts saying what it WANTS.  Without these, "PMID 1 was obtained and digested, but we
# still want PMID 2" is one clause -- no `;` and no `. ` between them -- so the in-hand wording
# reached the second PMID and the real want was dropped (Devin Review, PR #1057; the control
# case written for this used `;` and so missed it).  Adding a boundary can only SHORTEN a
# window, so it can only turn in-hand into a want, which is the safe direction.
WANT_BOUNDARY = re.compile(
    r"\bbut\b|\bhowever\b|\bwhereas\b"
    r"|\bstill\s+(?:want|wanted|needed|missing|to\s+(?:read|obtain|get))\b"
    r"|\bwhat\s+(?:this\s+row|we)\s+needs?\b"
    r"|\boutstanding\b",
    re.I)


def pmidsWanted(text):
    """(wants, inHand) for the PMIDs a `to_obtain` names.

    A mention whose own clause says the paper is in hand, or is not what the row wants, is
    returned as inHand and asks for nothing; everything else is a want.  A PMID named BOTH ways
    anywhere in the text is a want: over-reporting is the safe direction, and the register's
    only failure mode is a row nobody sees.

    The test is per MENTION, over the mention's own clause (delimited by `;`, `. ` or a
    WANT_BOUNDARY word) and within IN_HAND_CHARS of it.  Both bounds matter:

      * The clause, because a row may name a paper it HAS and another it WANTS -- "Smith 2001
        (PMID 1) was obtained and digested; we still want PMID 2" -- and only the first may be
        dropped.
      * The distance, because a clause can be long, and wording far from a PMID may be about a
        different paper.  Dropping a want is the one failure this must not have.

    Delimiting on parentheses was tried and is wrong: amantadine's row puts "was obtained and
    digested" INSIDE the parenthesis after its PMID, while "(PMID 1) was obtained and digested"
    puts it outside, so a closing paren is not a boundary either way.

    A row that wants a paper's SUPPLEMENT needs no rule of its own.  levodopa's wants Wach
    2026's supplementary appendix and says twice that the main text is read, so both mentions
    are in hand and the row asks for no PMID -- which is the truth, the appendix having no PMID
    the archive could match.  A `needSupplement` flag was written for it and removed: the only
    way to spot such a row is the word "supplementary", and hydroxychloroquine's row wants
    "Balevic 2022's supplementary table 1" AND "Balevic 2019 in full (PMID 30255310)", so the
    flag tagged a full-text want as a supplement want.  One heuristic that mis-reads a real row
    is worse than none."""
    bounds = [0] + [b.start() for b in WANT_BOUNDARY.finditer(text)] + [len(text)]
    mentions = list(PMID_IN_TEXT.finditer(text))
    nextAt = [mentions[i + 1].start() if i + 1 < len(mentions) else len(text)
              for i in range(len(mentions))]
    wants, in_hand = [], []
    for i, m in enumerate(mentions):
        start = max([text.rfind(";", 0, m.start()), text.rfind(". ", 0, m.start())]
                    + [b for b in bounds if b <= m.start()])
        stop = min([i for i in (text.find(";", m.end()), text.find(". ", m.end()))
                    if i != -1] + [b for b in bounds if b >= m.end()])
        # The window limits where a positive statement may be FOUND; the negation and the
        # subject are read from the whole clause before it, because the window's own edge can
        # fall between a negation and the phrase it negates (CodeRabbit, PR #1057).
        # An explicit want about THIS PMID settles it.  It has to abut the mention: forward only
        # as far as the next one AND anchored to the mention, or backward anchored to it.
        after = text[m.end():min(stop, nextAt[i])]
        if WANT_FOLLOWING.search(after) or WANT_PRECEDING.search(text[start:m.start()]):
            wants.append(m.group(1))
            continue
        clause = text[start:stop]
        lo = max(0, (m.start() - IN_HAND_CHARS) - start)
        hi = min(len(clause), (m.end() + IN_HAND_CHARS) - start)
        (in_hand if inHand(clause, lo, hi) else wants).append(m.group(1))
    wants = list(dict.fromkeys(wants))
    return wants, [p for p in dict.fromkeys(in_hand) if p not in wants]


def wanted():
    """Every (registry, drug, [pmids], reason) a registry row asks for under `to_obtain`.

    The PMIDs are kept together PER ROW, because a row asking for three papers is satisfied
    only when all three have arrived; see PARTLY SATISFIED above.

    Only `to_obtain` is read, deliberately: a PMID in `source` is the paper a row was BUILT
    from and is not a request, and scanning free prose would report every citation.  And only
    the PMIDs the row does not already say it has: see IN_HAND above."""
    import csv
    import io
    out = []
    names = [n for n in git("ls-tree", "--name-only", REF, "inst/extdata/").splitlines()
             if n.lower().endswith("registry.csv")]
    for name in names:
        text = git("show", "%s:%s" % (REF, name))
        if not text:
            continue
        rows = list(csv.DictReader(io.StringIO(text)))
        if not rows or "to_obtain" not in rows[0]:
            continue
        for r in rows:
            t = (r.get("to_obtain") or "").strip()
            if not t or t.upper() == "NA":
                continue
            drug = (r.get("drug") or r.get("stanpumpr_drug") or r.get("model_id") or "").strip()
            pmids, _inHand = pmidsWanted(t)
            if pmids:
                out.append((os.path.basename(name), drug, pmids, t,
                            (r.get("model_id") or "").strip()))
    return out


def wanted_pmids():
    """{pmid: [what wants it]} for every paper a model is BLOCKED on, arrived or not.

    The same two registers main() reports from -- a registry row's `to_obtain` and the pending rows
    of papers/pending-work.csv -- but keyed by PMID and without asking whether the paper is here.
    main() wants the ones that have NOT arrived (to enqueue them); digest_run.py wants the opposite,
    the ones that are here and have no card, so that its queue digests what somebody is waiting on
    first.  Read from origin/master like everything else in this module.
    """
    out = {}

    def add(pmid, label):
        if label not in out.setdefault(pmid, []):
            out[pmid].append(label)

    for reg, drug, pmids, reason, model_id in wanted():
        label = re.sub(r"Registry\.csv$", "", reg) or reg
        for p in pmids:
            add(p, "%s: %s" % (label, drug or "-"))
    for pmid, drug, what, where, raised in pending_work():
        add(pmid, "pending-work: %s" % (drug or "-"))
    return out


# A row is finished when its status is the word "done", alone or followed by the pull request
# that finished it.  Anything else is live, however it is worded.
DONE_STATUS = re.compile(r"done(\s+https?://\S+)?$")
# A row closed without the work: "dropped" with its reason (papers/PENDING-WORK.md, the status
# column).  Read as closed too, or a question Shafer answered went on being reported as waiting
# with the answer out of sight (Devin, PR #1222).  Only the word itself at the start closes a row,
# so a live status that merely mentions dropping something cannot hide.
DROPPED_STATUS = re.compile(r"dropped\b")


def status_closed(status):
    """TRUE for a row whose work is finished ("done <url>") or no longer wanted ("dropped: why")."""
    s = (status or "").strip().lower()
    return bool(DONE_STATUS.match(s) or DROPPED_STATUS.match(s))


def pending_work():
    """The LIVE rows of papers/pending-work.csv, read from origin/master.

    A row records work that was ready except for one paper, kept when its pull request was merged
    and closed so that closing cost nothing.  Read from master deliberately: a row still sitting on
    a closed branch is invisible, which is the one way this register can fail.

    A row is LIVE unless its status records completion ("done <pull request URL>").  It used to
    have to say exactly "pending", which is how three rows written "open" -- among them
    antithrombin's DeJongh 2014, the adult source Shafer chose to wait for -- became invisible to
    this report (found 2026-11-26, when that paper was filed because it was noticed in the inbox
    and not because the register said so).  The register's only failure mode is a row nobody sees,
    so no spelling of a live status may hide one: an unfamiliar status is reported, not dropped.

    Completion is matched as a FORMAT, not as a prefix (CodeRabbit, PR #965): the first draft of
    this skipped any status beginning "done", which would itself have hidden a live row worded
    "done after the paper arrives" -- the same fault it was written to remove."""
    import csv
    import io
    text = git("show", "%s:papers/pending-work.csv" % REF)
    if not text.strip():
        return []
    out = []
    malformed = []
    # reader.line_num, not enumerate(): it is the PHYSICAL line the record ended on, and the two
    # differ as soon as a quoted field contains a newline, which is legal CSV and which this
    # register does not use today but is not stopped from using (CodeRabbit, PR #1071).  A record
    # number would then point at the wrong line, and a wrong line number in a diagnostic is worse
    # than none: it sends the reader to an innocent row.
    reader = csv.DictReader(io.StringIO(text))
    for r in reader:
        # A row with the WRONG NUMBER OF FIELDS is the register's quietest fault, and neither
        # reader complains: csv.DictReader hides the surplus under a None key, and R's read.csv
        # spreads the row across the next one.  PR #1062 wrote an unquoted
        # "done (NCD-RisC heights PR, 2026-11-29)" into four rows on 2026-11-29; read.csv then
        # returned 172 rows of 7 columns for a 168-row file with prose in the status column, and
        # the session reading the register worked from it for an evening.  It surfaced only
        # because a WRITER refused the surplus.  So say so, with the line, and keep going: the
        # row's own fields are still read below, and a report that stops is a report nobody runs.
        if None in r or any(v is None for v in r.values()):
            malformed.append((reader.line_num, (r.get("drug") or "-").strip(),
                              (r.get("status") or "").strip()))
        if status_closed(r.get("status")):
            continue
        pmid = re.sub(r"\D", "", r.get("pmid") or "")
        if pmid:
            m = SUPPLEMENT_STATUS.match(r.get("status") or "")
            if m:
                PENDING_NEEDS.setdefault((pmid, (r.get("drug") or "-").strip(),
                                          (r.get("what_the_paper_would_let_us_do") or "").strip()),
                                         set()).add(m.group(1) or "")
            out.append((pmid, (r.get("drug") or "-").strip(),
                        (r.get("what_the_paper_would_let_us_do") or "").strip(),
                        (r.get("where") or "").strip(), (r.get("raised_in") or "").strip()))
    if malformed:
        # diag(), not print(): in --tasks mode stdout carries nothing but tab-separated task
        # records, and a consumer reading six fields cannot parse a sentence.  That is the fault
        # diag() was added for on PR #926, and this guard reintroduced it (CodeRabbit, PR #1071).
        diag("papers/pending-work.csv: %d row(s) do not have the header's fields -- "
             "R's read.csv mis-columns the file until they are fixed:" % len(malformed))
        for n, drug, status in malformed:
            diag("  ends on line %d  %-20s status %r" % (n, drug, status[:60]))
        diag("")
    return out


def uncited(reason, pmids):
    """A warning when `to_obtain` seems to name more papers than it gives PMIDs for.

    Not every citation in a `to_obtain` carries a PMID: nicardipine's names Wagner 1987 and
    Graham 1985 in prose and only Modi 1993 by number, and digoxin's names Koup 1975 and
    Kramer 1974 the same way.  Counting PMIDs alone calls such a row satisfied as soon as the
    one numbered paper arrives, and clearing it would throw the others away.  Publication
    years are the cheapest proxy for "how many works are cited here": more years than PMIDs
    means READ THE PROSE before touching the row.  A heuristic, and deliberately noisy in the
    safe direction -- it can only ask for a second look, never clear anything itself.

    The PMIDs are counted from the TEXT, not from the row's wants, because the question here is
    how many works the text names: a mention in hand and dropped as a want is still a citation,
    and counting only the wants would fire this warning on every row that says what it already
    has.  The count the comparison uses is the count the MESSAGE prints -- printing `len(pmids)`
    beside a comparison on the text's own count said "names 3 year(s) but only 1 PMID(s)" where
    the text named two (CodeRabbit, PR #1057).  `pmids` is kept for callers and is not used."""
    years = set(re.findall(r"\b(?:19|20)\d\d\b", reason))
    named = set(PMID_IN_TEXT.findall(reason))
    return ("   <-- names %d publication year(s) but only %d PMID(s): READ the `to_obtain` text,"
            " other papers may still be wanted"
            % (len(years), len(named))) if len(years) > len(named) else ""


def enqueue(wanted_by):
    """Add a pending queue row for each wanted PMID that is not in the archive OR the queue.

    `wanted_by` is {pmid: [label, ...]}, the labels saying what wants it ("parkinsons:
    apomorphine", "pending-work: diltiazem").  Returns (added, already, problem): the rows
    written, the PMIDs the queue already carried, and a one-line reason if nothing could be
    written.  Nothing is ever removed or rewritten here -- a row the queue already has is
    left exactly as it stands, since its status may be the record of a download in progress.
    """
    import csv                                   # as wanted() and pending_work() do
    if not wanted_by:
        return [], [], ""
    try:
        with open(QUEUE, encoding="utf-8-sig") as f:
            reader = csv.DictReader(f)
            rows, fields = list(reader), reader.fieldnames
    except FileNotFoundError:
        return [], [], "stanpumpr-queue.csv is not in the archive -- nothing enqueued"
    if not fields:
        return [], [], "stanpumpr-queue.csv has no header -- nothing enqueued"
    held = {(r.get("pmid") or "").strip() for r in rows}
    new = [p for p in sorted(wanted_by, key=int) if p not in held]
    already = sorted((p for p in wanted_by if p in held), key=int)
    if not new:
        return [], already, ""
    try:
        import ncbi
        meta = ncbi.esummary(new)
    except Exception as e:                       # offline, or NCBI refusing: say so, add nothing
        return [], already, "could not reach PubMed (%s); %d row(s) not added" % (e, len(new))
    added = []
    for p in new:
        m = meta.get(p, {})
        doi = m.get("doi", "")
        note = REQUEST_NOTE + "; ".join(dict.fromkeys(wanted_by[p]))
        if m.get("pmcid"):
            note += " (free at PMC %s)" % m["pmcid"]
        added.append({
            "pmid": p, "doi": doi,
            "journal": m.get("journal_full") or m.get("journal", ""),
            "year": m.get("year") or "", "volume": m.get("volume", ""),
            "pages": m.get("pages", ""),
            # The same link build.py writes: the Lane proxy where there is a DOI to proxy.
            "download_link": ("https://doi-org.laneproxy.stanford.edu/%s" % doi) if doi
                             else "https://pubmed.ncbi.nlm.nih.gov/%s/" % p,
            "status": "pending", "downloaded_at": "", "notes": note,
        })
    tmp = QUEUE + ".new"
    try:
        with open(tmp, "w", newline="", encoding="utf-8") as f:
            wr = csv.DictWriter(f, fieldnames=fields, extrasaction="ignore")
            wr.writeheader()
            wr.writerows(rows + added)
        os.replace(tmp, QUEUE)                   # atomic: the queue is on a synced drive
    except PermissionError:
        for leftover in (tmp,):
            if os.path.exists(leftover):
                os.remove(leftover)
        return [], already, "stanpumpr-queue.csv is open in another program -- %d row(s) not added" % len(new)
    return added, already, ""



def diag(msg):
    """A human-readable line.  In --tasks mode it goes to STDERR, so that stdout carries
    nothing but task records: a consumer reading six tab-separated fields was handed the
    early-exit messages ("cannot read origin/master", "no registry lists a `to_obtain` PMID")
    and could not parse them (CodeRabbit, PR #926)."""
    print(msg, file=sys.stderr if TASKS else sys.stdout)


def no_archive_caveat():
    """Printed on EVERY exit in --no-archive mode, the early ones included.

    Without it a short list reads as good news: the arrival set is the cards, so a paper that
    is filed and not yet digested counts as still to obtain.  On 2026-11-25 that was 11 'still
    to obtain' in this mode against 5 beside the archive.  It was missing from the two early
    returns until CodeRabbit pointed it out on PR #926, which made the docstring's "every
    exit" an overclaim.

    In --tasks mode it is one `#`-prefixed line on STDOUT, not stderr: a consumer that pipes
    stdout must still see it, and skipping `#` lines is the ordinary contract for a
    tab-separated stream.  That is the one line of stdout that is not a record."""
    if not NO_ARCHIVE:
        return
    if TASKS:
        print("#\tno-archive mode: arrival = a card on %s, so a paper that arrived with no"
              " card reads as still missing, and no superseded edition is reported" % REF)
    else:
        diag("\nNOTE: --no-archive. Arrival means A CARD ON %s, not a PDF on disk, so"
             " a paper that is\n      filed but not yet digested counts as STILL TO OBTAIN,"
             " nothing is reported as\n      arrived-not-digested, and no superseded edition"
             " is reported. The ready rows above\n      are complete for the registries and may"
             " be short for pending-work. Run it beside\n      the archive for the full picture."
             % REF)


def main():
    if FETCH:
        subprocess.run(["git", "-C", REPO, "fetch", "origin", "master", "-q"],
                       capture_output=True, text=True)
    if not git("rev-parse", REF).strip():
        diag("arrivals: cannot read %s in %s -- skipped" % (REF, REPO))
        no_archive_caveat()
        return 0

    have, cards, rows = archived_pmids(), cards_on_master(), wanted()
    waiting = pending_work()
    # Read the pending rows BEFORE the early return.  papers/pending-work.csv is a second,
    # independent source of wanted papers, and until 2026-11-25 an empty `rows` returned here
    # without ever looking at it, so an arrived pending-work paper was dropped from both the
    # report and --tasks.  The failure gets MORE likely as the registries are cleaned up,
    # which is backwards: clearing the last `to_obtain` would have silenced the other half of
    # the check (CodeRabbit, PR #926).
    if not rows and not waiting:
        diag("arrivals: no registry lists a `to_obtain` PMID and papers/pending-work.csv has no"
             " pending row -- nothing to check")
        no_archive_caveat()
        return 0

    undigested, stale, partly, missing = [], [], [], []
    seen, allpmids, wanted_by = set(), set(), {}
    for reg, drug, pmids, reason, model_id in rows:
        key = (reg, model_id or drug, tuple(pmids))
        if key in seen:                         # the same row read twice
            continue
        seen.add(key)
        allpmids.update(pmids)
        here = [p for p in pmids if p in have]
        gone = [p for p in pmids if p not in have]
        label = re.sub(r"Registry\.csv$", "", reg) or reg
        for p in gone:                          # not here, whatever the rest of the row says
            wanted_by.setdefault(p, []).append("%s: %s" % (label, drug or "-"))
        if not here:                            # none of them has arrived
            missing.extend((reg, drug, p) for p in gone)
            continue
        if gone:                                # some here, some not: narrow, never clear
            partly.append((reg, drug, here, gone, reason))
            missing.extend((reg, drug, p) for p in gone)
            continue
        if all(p in cards for p in here):       # every one arrived AND digested
            stale.append((reg, drug, here, reason))
        else:
            undigested.append((reg, drug, [p for p in here if p not in cards], reason))

    # A card written from an accepted manuscript whose published PDF has since been filed.
    superseded = []
    for pmid, suffixes in (() if NO_ARCHIVE else sorted(have.items())):
        if "" in suffixes and len(suffixes) > 1 and pmid in cards:
            ed = card_edition(cards[pmid])
            if ed and ed != "published":
                superseded.append((pmid, cards[pmid], ed, sorted(s for s in suffixes if s)))

    supplements = archived_supplements()
    pending = [p for p in waiting if p[0] in have and supplement_arrived(p[0], p[1], p[2], supplements)]
    # Here, but still waiting on a supplement the queue cannot ask for: listed, never dropped
    awaiting = [p for p in waiting
                if p[0] in have and not supplement_arrived(p[0], p[1], p[2], supplements)]
    for pmid, drug, what, where, raised in waiting:
        if pmid not in have:                    # pending work whose paper has still not come
            wanted_by.setdefault(pmid, []).append("pending-work: %s" % (drug or "-"))

    added, already_queued, enqueue_problem = ([], [], "") if not ENQUEUE else enqueue(wanted_by)

    if TASKS:
        # kind <TAB> where <TAB> drug <TAB> pmids <TAB> cards <TAB> what-the-row-asks-for
        # Stable field order; a field's text is flattened, never truncated, so a consumer
        # has the whole request.  `ready` is the only kind that is work somebody can start
        # now; the rest are named so that a filter cannot silently drop a category it has
        # not heard of.
        def flat(x):
            """One field, with tabs and line breaks squeezed out.

            EVERY field is flattened, not just `what`: `where` and `drug` come from CSV
            columns, which may hold either character, and a newline in one of them would
            write a single task across several lines while a tab would add a column
            (CodeRabbit, PR #926)."""
            return re.sub(r"\s+", " ", str(x or "")).strip()

        def emit(kind, where, drug, pmids, what):
            print("\t".join(flat(f) for f in (
                kind, where, drug or "-", ",".join(pmids),
                ",".join(cards.get(x, "") for x in pmids), what)))
        for reg, drug, pmids, reason in stale:
            emit("ready-registry-row", reg, drug, pmids, reason)
        for pmid, drug, what, where, raised in pending:
            emit("ready-pending-work", where or "papers/pending-work.csv", drug, [pmid], what)
        for pmid, drug, what, where, raised in awaiting:
            emit("awaiting-supplement", where or "papers/pending-work.csv", drug, [pmid], what)
        for pmid, path, ed, sfx in superseded:
            emit("superseded-edition", path, "-", [pmid],
                 "card written from %s; published PDF now filed" % ed)
        for reg, drug, pmids, reason in undigested:
            emit("arrived-not-digested", reg, drug, pmids, reason)
        for reg, drug, here, gone, reason in partly:
            emit("partly-satisfied", reg, drug, here + gone, reason)
        no_archive_caveat()
        return 0

    if not (undigested or stale or partly or superseded or pending or awaiting or added
            or enqueue_problem):
        print("arrivals: nothing waiting has arrived (%d `to_obtain` PMIDs, %d still to obtain)"
              % (len(allpmids), len(set(p for _, _, p in missing))))
        no_archive_caveat()
        return 0

    def plist(ps):
        return ", ".join("PMID_" + p for p in ps)

    print("\n=== Papers a model is waiting for that are now IN THE ARCHIVE ===")
    if undigested:
        print("\nArrived, not yet digested (the digest batch will reach them):")
        for reg, drug, ps, reason in sorted(undigested):
            print("  %-26s %-22s %s" % (reg, drug[:21], plist(ps)))
            print("      wanted: %s" % reason[:150])
    if stale:
        print("\nEvery PMID the row names has arrived AND been digested, and the row still"
              " says it is waiting -- read the cards and update the row:")
        for reg, drug, ps, reason in sorted(stale):
            print("  %-26s %-22s %s%s" % (reg, drug[:21], plist(ps), uncited(reason, ps)))
            print("      wanted: %s" % reason[:150])
    if partly:
        print("\nPartly satisfied -- NARROW `to_obtain` to what is still missing, do not clear it:")
        for reg, drug, here, gone, reason in sorted(partly):
            print("  %-26s %-22s here: %s | still wanted: %s"
                  % (reg, drug[:21], plist(here), plist(gone)))
            print("      wanted: %s" % reason[:150])
    if superseded:
        print("\nA card was written from a non-published edition and the published PDF is now here:")
        for pmid, path, ed, suffixes in superseded:
            print("  PMID_%s  card edition: %s  (also here: %s)"
                  % (pmid, ed, ", ".join("_" + s for s in suffixes)))
            print("      %s" % path)
    if pending:
        print("\nPending work whose paper is now here -- do it in a NEW pull request against current"
              " master (papers/PENDING-WORK.md):")
        for pmid, drug, what, where, raised in sorted(pending, key=lambda x: (x[1], x[0])):
            print("  PMID_%-9s %-20s %s" % (pmid, drug[:19], "(raised in %s)" % raised if raised else ""))
            print("      would let us: %s" % what[:300])
            if where:
                print("      where: %s" % where[:200])
            if pmid not in cards:
                print("      (not digested yet -- the batch will reach it)")
    if awaiting:
        print("\nPending work whose paper is here but whose SUPPLEMENT is not (status \"pending"
              " supplement\"; the queue is keyed by PMID and cannot ask for it -- fetch it from the"
              " publisher):")
        for pmid, drug, what, where, raised in sorted(awaiting, key=lambda x: (x[1], x[0])):
            need = ", ".join(sorted(w or "any supplement"
                                    for w in PENDING_NEEDS.get((pmid, drug, what), {""})))
            print("  PMID_%-9s %-20s needs %s" % (pmid, drug[:19], need))
            print("      would let us: %s" % what[:300])
    if added:
        print("\nAdded to the download queue (stanpumpr-queue.csv) -- wanted by a model, not"
              " here, and not previously queued:")
        for a in added:
            print("  PMID_%-9s %s" % (a["pmid"], a["notes"]))
            print("      %s %s %s  %s" % (a["journal"][:40], a["year"], a["volume"],
                                          a["download_link"][:90]))
    if enqueue_problem:
        print("\nNothing was added to the download queue: %s" % enqueue_problem)

    still = sorted(set(p for _, _, p in missing))
    tail = ("" if not ENQUEUE else                # with --no-enqueue the queue was never read,
            ", of which %d were already in the download queue and %d were just added"
            % (len(already_queued), len(added)))  # so say nothing about it rather than "0"
    print("\n(%d rows ask for a paper by PMID; %d PMIDs in all; %d still to obtain%s.)"
          % (len(seen), len(allpmids), len(still), tail))
    if SHOW_MISSING and missing:
        print("Still to obtain:")
        for reg, drug, pmid in sorted(set(missing)):
            print("  %-26s %-24s PMID_%s" % (reg, drug[:23], pmid))
    no_archive_caveat()
    return 0


if __name__ == "__main__":
    sys.exit(main())
