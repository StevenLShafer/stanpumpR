"""own_doi_readings(): the page-1 DOI, and the article DOIs it could be an element of.

Run: python test_own_doi_readings.py          (no network, no archive, no works.json)

eLife stamps each element of an article with the article's DOI plus a numeric suffix and prints
one beside the title block, so the first DOI on page 1 of the NCD-RisC 2016 height paper is
10.7554/eLife.13410.001 and the article's own appears lower down.  Reading the first DOI alone
found nothing and the paper could not be filed (2026-11-29).

What the readings must and must not do is the whole safety of that change, so it is pinned here:

  1. every reading is a PREFIX of the DOI printed, so truncation cannot invent a sibling;
  2. truncation stops before a reading with no digits left in its suffix, which is a journal
     stem and not an article;
  3. a DOI with no trailing numeric group is returned unchanged -- the common case, untouched.

Prefix is not identity: a shorter string CAN be another work's real DOI, which is why identify()
confirms a truncated reading on the TITLE and never on a surname alone (Devin, PR #1063).  That
rule is in identify(), not here, so this file asserts it is present in both branches rather than
leaving it to a comment.
"""
import io
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = io.open(os.path.join(HERE, "file_downloads.py"), encoding="utf-8").read()
ns = {"re": re}
exec(SRC[SRC.index("def own_doi_readings"):SRC.index("def doi_named_ref")], ns)
readings = ns["own_doi_readings"]

CASES = [
    # (printed on page 1, what the filer may look for)
    ("10.7554/elife.13410.001", ["10.7554/elife.13410.001", "10.7554/elife.13410"]),  # the case that prompted it
    ("10.7554/elife.13410", ["10.7554/elife.13410"]),                  # the article's own, already
    ("10.1111/bcp.15939", ["10.1111/bcp.15939"]),                      # bcp is a stem, not an article: stop
    ("10.1007/s40262-024-01370-7", ["10.1007/s40262-024-01370-7"]),    # hyphenated: no trailing ".<digits>"
    ("10.1016/s0022-3565(25)38904-4", ["10.1016/s0022-3565(25)38904-4"]),
    ("10.1097/cce.0000000000000577", ["10.1097/cce.0000000000000577"]),  # cce is a stem: stop
    ("10.1186/cc4977", ["10.1186/cc4977"]),
    ("10.1001/jama.2020.1234.5678", ["10.1001/jama.2020.1234.5678", "10.1001/jama.2020.1234",
                                     "10.1001/jama.2020"]),            # several groups, one at a time
]

fails = []
for printed, want in CASES:
    got = readings(printed)
    if got != want:
        fails.append("readings(%r)\n   got  %r\n   want %r" % (printed, got, want))

for printed, _ in CASES:                       # property 1, on every case
    for d in readings(printed):
        if not printed.startswith(d):
            fails.append("%r is not a prefix of the printed %r" % (d, printed))
    if readings(printed)[0] != printed:
        fails.append("the printed DOI must be the first reading, for %r" % printed)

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
print("own_doi_readings: %d cases, the prefix property on each, and both confirmation guards -- all pass"
      % len(CASES))
