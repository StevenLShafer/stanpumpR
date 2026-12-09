"""Which PMIDs a `to_obtain` is asking for: arrivals.pmidsWanted().

Run it:  C:\\Python314\\python.exe -E _build\\test_arrivals_wants.py

WHY THIS FILE EXISTS.  `pmidsWanted()` reads free prose, so every rule in it is a heuristic over
English, and four reviewer findings landed on it in one afternoon (PR #1057).  Each is a case
below.  The function's two failure directions are NOT symmetric:

  * Calling a WANT satisfied hides work.  The register's only failure mode is a row nobody sees:
    a paper somebody ordered never reaches the model that needed it.
  * Calling a satisfied paper a WANT only re-reports something harmless.

So every rule here is written to fail in the second direction, and a case that fixes the first
direction is the one to keep.

The real rows are included verbatim.  They are the cases that cost the most to get wrong: three
of them were reported as stale on 2026-11-28 while being correct, and clearing them would have
destroyed honest records.
"""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import arrivals  # noqa: E402

# (name, to_obtain text, wants, inHand)
CASES = [
    # ---- the real rows -------------------------------------------------------------------
    ("amantadine, real row",
     "A full-text POPULATION model of immediate-release amantadine; none is known.  "
     "(Aoki 1985, PMID 3967456, was obtained and digested, papers/digests/PMID_3967456.md, "
     "and is NOT one: individual one-compartment fits in 10 healthy men.)",
     [], ["3967456"]),
    ("levodopa, real row",
     "The SUPPLEMENTARY APPENDIX of Wach A et al. J Neural Transm 2026, "
     "doi:10.1007/s00702-026-03233-w, PMID 42479139 -- the main text is archived and read "
     "(PMID_42479139), but it prints no parameter values; the appendix is what this row needs.",
     [], ["42479139"]),
    ("valproate, real row",
     "Koerner M, Yerby M, Friel P, McCormick K. Valproic acid disposition and protein binding "
     "in pregnancy. Ther Drug Monit 1989;11:228-230 (PMID 2499082): the monthly total and free "
     "levels, doses and weights behind the abstract's direction-only statements. That is the "
     "only outstanding item; Yerby 1992 (PMID 1574166) is read, is recorded in the finding, "
     "and prints no doses or weights.",
     ["2499082"], ["1574166"]),
    ("sertraline, the row as it stood before it was cleared",
     "Schoretsanitis G et al. Expert Opin Drug Metab Toxicol 2020, Table 1 and its supplement.  "
     "That is the only outstanding item; Freeman 2008 (PMID 19011433) and Sit 2008 "
     "(PMID 18426260) are read and are recorded in the finding.",
     [], ["19011433", "18426260"]),
    ("hydroxychloroquine, real row: a supplement of ANOTHER paper, and a full text wanted",
     "Balevic 2022's supplementary table 1 (the trimester exponent on CL/F and its precision); "
     "Balevic 2019 in full (PMID 30255310, free in PubMed Central as PMC6397666)",
     ["30255310"], []),

    # ---- a want must survive wording about another paper (Devin Review) ------------------
    ("one in hand, one wanted, split by a semicolon",
     "Smith 2001 (PMID 1111111) was obtained and digested; we still want PMID 2222222.",
     ["2222222"], ["1111111"]),
    ("one in hand, one wanted, split by a COMMA and `but` (Devin Review)",
     "PMID 12345 was obtained and digested, but we still want PMID 67890.",
     ["67890"], ["12345"]),
    ("the same, worded `is still needed` (CodeRabbit)",
     "PMID 12345 was obtained and digested, but PMID 67890 is still needed",
     ["67890"], ["12345"]),
    ("split by `however`",
     "PMID 11111 is read; however PMID 22222 is still to obtain.",
     ["22222"], ["11111"]),
    ("split by `whereas`",
     "PMID 55555 is already read whereas PMID 66666 is not here.",
     ["66666"], ["55555"]),

    # ---- polarity: a negated in-hand statement is an UNMET request (CodeRabbit) ----------
    ("negated: `is not already in the archive`",
     "PMID 12345 is not already in the archive",
     ["12345"], []),
    ("the positive form of the same statement still counts",
     "PMID 12345 is already in the archive",
     [], ["12345"]),
    ("negated: `was never obtained and digested`",
     "PMID 23456 was never obtained and digested",
     ["23456"], []),
    ("negated: `has not been read`",
     "PMID 34567 has not been read",
     ["34567"], []),
    ("negated across an auxiliary: `has not been archived and read`",
     "PMID 12345 has not been archived and read",
     ["12345"], []),
    ("negated across two: `has not yet been obtained and digested`",
     "PMID 23456 has not yet been obtained and digested",
     ["23456"], []),
    ("`is not one we have obtained` says the paper is NOT here",
     "PMID 12345 is not one we have obtained",
     ["12345"], []),
    ("negated across an adverb: `has not already been archived and read`",
     "PMID 12345 has not already been archived and read",
     ["12345"], []),
    ("negated across an adverb: `has not previously been obtained and digested`",
     "PMID 23456 has not previously been obtained and digested",
     ["23456"], []),

    # ---- a want is not inherited from another PMID's in-hand phrase ----------------------
    # Separated by a bare comma, with no `;` and no WANT_BOUNDARY word, so the clause holds
    # both; what saves 67890 is the want statement that follows IT (CodeRabbit).
    ("a want keeps its own `is needed` beside another PMID's in-hand phrase",
     "PMID 12345 was obtained and digested, PMID 67890 is needed",
     ["67890"], ["12345"]),
    ("the same with `is required`",
     "PMID 11111 is read, PMID 22222 is required",
     ["22222"], ["11111"]),
    ("the same with `we need`",
     "PMID 33333 was obtained and digested, PMID 44444 we need for the volume",
     ["44444"], ["33333"]),
    # The want statement comes BEFORE its PMID.  A forward-only search read "we need" from
    # 12345 and got both wrong at once -- the paper in hand reported as wanted, the wanted one
    # hidden -- so the want has to abut the mention on whichever side it falls (CodeRabbit).
    ("the want statement PRECEDES its PMID: `we need PMID 67890`",
     "PMID 12345 was obtained and digested, we need PMID 67890",
     ["67890"], ["12345"]),
    ("preceding, worded `we still want`",
     "PMID 55555 is read, we still want PMID 66666",
     ["66666"], ["55555"]),

    # ---- the negation is judged from the clause, not the proximity window ----------------
    # The window's edge falls inside the negation: the phrase has to start 117-120 characters
    # before the PMID for `not ` to be the part that is cut off.
    ("a negation the proximity window would have cut off",
     "not already in the archive (" + "A" * 94 + ") PMID 12345",
     ["12345"], []),
    ("the same distance WITHOUT the negation is still in hand",
     "already in the archive (" + "A" * 94 + ") PMID 12345",
     [], ["12345"]),

    # ---- read of something that is not the paper (CodeRabbit) ----------------------------
    ("the ABSTRACT is read and the full text is wanted",
     "PMID 12345: its abstract is read, but we still need the full text",
     ["12345"], []),
    ("`only the abstract is read`",
     "PMID 23456: only the abstract is read; the full text is wanted",
     ["23456"], []),
    ("`(abstract read)`",
     "PMID 34567 (abstract read) -- the full text would settle the volume",
     ["34567"], []),
    ("the SUMMARY is read",
     "PMID 45678: the summary is read, the paper is not here",
     ["45678"], []),

    # ---- plain wants, the controls --------------------------------------------------------
    ("a plain citation with one PMID",
     "Kanto J, Allonen H, Kleimola T, Mantyla R. Pharmacokinetics of labetalol in healthy "
     "volunteers. Int J Clin Pharmacol Ther Toxicol 1981;19:41-44. PMID 7203731.",
     ["7203731"], []),
    ("three plain wants in one row",
     "PMID 32116, PMID 352975 and PMID 7298246 are all needed.",
     ["32116", "352975", "7298246"], []),
    ("a PMID of fewer than four digits is not a PMID",
     "PMID 999 was obtained and digested",
     [], []),
]


def findRepo():
    """A stanpumpR checkout to run the registry check against, or None.

    In order: $STANPUMPR_REPO; the repository this file sits in, which is the case for the copy
    committed at papers/_build/ and NOT for the copy in the paper archive, which is where this
    file actually runs; then arrivals.py's own default.  A candidate counts only if it holds
    inst/extdata, so a path that exists but is some other project is not silently checked."""
    here = os.path.dirname(os.path.abspath(__file__))
    candidates = [
        os.environ.get("STANPUMPR_REPO"),
        os.path.dirname(here),                  # <repo>/papers/_build -> <repo>/papers
        os.path.dirname(os.path.dirname(here)),  # -> <repo>
        arrivals.REPO,
    ]
    for c in candidates:
        if c and os.path.isdir(os.path.join(c, "inst", "extdata")):
            return c
    return None


def main():
    print(__doc__.strip().splitlines()[0])
    print()

    # The patterns are built by hand and have been written into this file by a script before
    # now, which turned every \\b into a literal backspace and left a regex that matched
    # nothing while the module still imported (PR #1057).  So assert they match first.
    probes = [
        (arrivals.IN_HAND_POSITIVE, "was obtained and digested", True),
        (arrivals.NEGATED, "is not ", True),
        (arrivals.NEGATED, "has not been ", True),
        (arrivals.NEGATED, "has not yet been ", True),
        (arrivals.NEGATED, "has not already been ", True),
        (arrivals.NEGATED, "is already ", False),
        (arrivals.WANT_FOLLOWING, " is needed", True),
        (arrivals.WANT_FOLLOWING, " is read", False),
        (arrivals.WANT_FOLLOWING, " was obtained and digested, we need ", False),
        (arrivals.WANT_PRECEDING, "digested, we need ", True),
        (arrivals.WANT_PRECEDING, "digested, ", False),
        (arrivals.NOT_THE_PAPER, "PMID 1: its abstract ", True),
        (arrivals.NOT_THE_PAPER, "-- the main text ", False),
        (arrivals.WANT_BOUNDARY, ", but we", True),
        (arrivals.PMID_IN_TEXT, "PMID 1234", True),
    ]
    bad = 0
    for pattern, probe, expect in probes:
        got = bool(pattern.search(probe))
        ok = got == expect
        bad += not ok
        print("  %-4s pattern %s on %r" % ("ok" if ok else "FAIL",
                                           "matches" if expect else "does not match", probe))
    print()

    for name, text, wants, in_hand in CASES:
        w, h = arrivals.pmidsWanted(text)
        ok = sorted(w) == sorted(wants) and sorted(h) == sorted(in_hand)
        bad += not ok
        print("  %-4s %s" % ("ok" if ok else "FAIL", name))
        if not ok:
            print("        wanted  %s / in hand %s" % (wants, in_hand))
            print("        got     %s / in hand %s" % (w, h))

    # The registry itself: the count is not the point, the direction is.  A row that asks for a
    # paper by PMID must still do so, so that a drop shows up here rather than in a stale report
    # three weeks later.
    #
    # It needs a stanpumpR checkout, and finding one is not automatic (CodeRabbit, PR #1057).
    # arrivals.REPO defaults to a hard-coded C:\dev\stanpumpR and reads --repo only when
    # arrivals is RUN, not imported; and git() returns '' on failure, so a checkout that is not
    # there yields no rows at all.  Counting that as a failure would have failed this file on
    # every machine but this one, with every parser case passing -- and the parser cases are the
    # point of the file.  So the checkout is looked for, and the check is SKIPPED, not failed,
    # when there is none: this file's own copy in the paper archive is not inside a checkout.
    print()
    repo = findRepo()
    if repo is None:
        rows = None
        print("  registry check SKIPPED: no stanpumpR checkout found (set STANPUMPR_REPO to one)")
    else:
        arrivals.REPO = repo
        rows = arrivals.wanted()
        print("  registry rows asking for a paper by PMID: %d   [%s]" % (len(rows), repo))
        if not rows:
            print("  FAIL no row asks for anything -- pmidsWanted() is dropping every PMID")
            bad += 1

    # A row's status: done and dropped close it; anything else, however worded, stays live
    # (Devin, PR #1222: a dropped row was reported as waiting)
    for status, closed in [("done", True), ("done https://github.com/x/y/pull/1", True),
                           ("dropped: Shafer decided against it", True), ("Dropped", True),
                           ("pending", False), ("done after the paper arrives", False),
                           ("open", False), ("pending: not dropped yet", False), ("", False)]:
        if arrivals.status_closed(status) != closed:
            print("  FAIL status %r read as %s" % (status, "closed" if not closed else "live"))
            bad += 1

    # A row waiting on a SUPPLEMENT: "pending supplement[: <suffix>]" (2026-12-09).  The pattern,
    # and two rows under one (pmid, drug) key each waiting on its own supplement, which must not
    # overwrite each other's need (CodeRabbit, PR #1243).
    for status, want in [("pending", None), ("pending supplement", ""),
                         ("pending supplement: ESM1", "ESM1"), ("Pending Supplements:sup0002", "sup0002"),
                         ("pending supplements for Table S1", ""), ("done https://x/pull/1", None)]:
        m = arrivals.SUPPLEMENT_STATUS.match(status)
        got = None if not m else (m.group(1) or "")
        if got != want:
            print("  FAIL supplement status %r read as %r, not %r" % (status, got, want))
            bad += 1
    saved = dict(arrivals.PENDING_NEEDS)
    try:
        arrivals.PENDING_NEEDS.clear()
        arrivals.PENDING_NEEDS[("1", "d", "row A")] = {"ESM1"}
        arrivals.PENDING_NEEDS[("1", "d", "row B")] = {"ESM2"}
        arrivals.PENDING_NEEDS[("2", "d", "row C")] = {""}
        # two rows identical in (pmid, drug, what) asking for different supplements: pooled
        arrivals.PENDING_NEEDS[("1", "d", "row D")] = {"ESM1", "ESM2"}
        arrivals.PENDING_NEEDS[("4", "d", "row E")] = {"ESM1", "ESM2"}
        held = {"1": {"esm2"}, "4": {"esm1", "esm2"}}
        for key, ready in [(("1", "d", "row A"), False), (("1", "d", "row B"), True),
                           (("2", "d", "row C"), False), (("3", "d", "no need"), True),
                           (("1", "d", "row D"), False), (("4", "d", "row E"), True)]:
            if arrivals.supplement_arrived(*key, held) != ready:
                print("  FAIL supplement_arrived%r should be %s" % (key, ready))
                bad += 1
    finally:
        arrivals.PENDING_NEEDS.clear()
        arrivals.PENDING_NEEDS.update(saved)

    print()
    if bad:
        print("%d FAILURE(S)." % bad)
        return 1
    print("All %d cases and %d pattern probes pass%s."
          % (len(CASES), len(probes),
             ", on %d live registry rows" % len(rows) if rows is not None
             else "; the registry check was skipped"))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
