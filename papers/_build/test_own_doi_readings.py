"""own_doi_readings(): a page-1 DOI, and the article DOI it is an element of.

Run: python test_own_doi_readings.py          (no network, no archive, no works.json)

eLife gives every element of an article the article's DOI plus a numeric suffix and prints one
beside the title block, so page 1 of the NCD-RisC 2016 height paper begins "10.7554/eLife.13410.001"
and the article's own appears lower down.  Reading the first DOI alone found nothing and the paper
could not be filed (2026-11-29).

The first attempt shortened ANY DOI by a trailing run of digits.  That does not hold: a shorter
string is a prefix of the one printed, which does not make it a registered DOI for the same work,
and if another paper holds it the PDF is filed as that paper (CodeRabbit and Devin, PR #1063).
So the rule is one publisher's format, matched exactly, and this file pins the consequences:

  1. an eLife element DOI yields the article's, whatever the case it is printed in;
  2. NOTHING else is shortened -- not another registrant, not a similar-looking eLife string,
     not a DOI with several trailing numeric groups;
  3. the DOI as printed is always the first reading, and every reading is a prefix of it.

identify() confirms a shortened reading on the TITLE and never on a surname alone.  That rule
lives there, not here, so this file asserts it is present in both branches rather than leaving it
to a comment: it is the part a later edit could quietly drop.
"""
import io
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = io.open(os.path.join(HERE, "file_downloads.py"), encoding="utf-8").read()
ns = {"re": re}
exec(SRC[SRC.index("ELIFE_ELEMENT = "):SRC.index("\n", SRC.index("ELIFE_ELEMENT = "))], ns)
exec(SRC[SRC.index("def own_doi_readings"):SRC.index("def doi_named_ref")], ns)
readings = ns["own_doi_readings"]

CASES = [
    # (printed on page 1, what the filer may look for)
    ("10.7554/elife.13410.001", ["10.7554/elife.13410.001", "10.7554/elife.13410"]),  # the case that prompted it
    ("10.7554/eLife.13410.027", ["10.7554/eLife.13410.027", "10.7554/eLife.13410"]),  # as printed, any case
    ("10.7554/elife.13410", ["10.7554/elife.13410"]),                   # the article's own, already
    ("10.1111/bcp.15939", ["10.1111/bcp.15939"]),                       # every other registrant: exact only
    ("10.1007/s40262-024-01370-7", ["10.1007/s40262-024-01370-7"]),
    ("10.1016/s0022-3565(25)38904-4", ["10.1016/s0022-3565(25)38904-4"]),
    ("10.1097/cce.0000000000000577", ["10.1097/cce.0000000000000577"]),
    ("10.1186/cc4977", ["10.1186/cc4977"]),
    ("10.1001/jama.2020.1234.5678", ["10.1001/jama.2020.1234.5678"]),   # not shortened to 10.1001/jama.2020.1234
    ("10.1234/study2.7", ["10.1234/study2.7"]),                         # may be another paper: left alone
    ("10.7554/elifexx.13410.001", ["10.7554/elifexx.13410.001"]),       # the registrant alone is not enough
]

fails = []
for printed, want in CASES:
    got = readings(printed)
    if got != want:
        fails.append("readings(%r)\n   got  %r\n   want %r" % (printed, got, want))

for printed, _ in CASES:                       # property 3, on every case
    got = readings(printed)
    if got[0] != printed:
        fails.append("the printed DOI must be the first reading, for %r" % printed)
    for d in got:
        if not printed.startswith(d):
            fails.append("%r is not a prefix of the printed %r" % (d, printed))

for printed, want in CASES:                    # property 2, stated as a rule rather than per case
    if len(want) > 1 and not printed.lower().startswith("10.7554/elife."):
        fails.append("only eLife element DOIs may be shortened; %r is not one" % printed)

# The confirmation rule lives in identify(); assert both branches carry it.
for guard, where in [('hit == dois[0] and has_author(r)', "the reference-list branch"),
                     ('via == dois[0] and r["surname"] and r["surname"] in top', "the download-queue branch")]:
    if guard not in SRC:
        fails.append("%s no longer requires the DOI as printed before accepting an author: %r" % (where, guard))

if fails:
    print("FAIL (%d)" % len(fails))
    for f in fails:
        print(" -", f)
    sys.exit(1)
print("own_doi_readings: %d cases, the prefix and first-reading properties on each, "
      "eLife-only shortening, and both confirmation guards -- all pass" % len(CASES))
