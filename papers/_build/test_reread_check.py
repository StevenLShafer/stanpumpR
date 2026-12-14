"""Tests for reread_run.check_reread() and focus_parts() with the QT and hERG part (Shafer, 2026-12-14: the cards
record QT/hERG findings, every genetic factor, and supplements, herbal products and foods as perpetrators).

    python test_reread_check.py      (prints PASS/FAIL per case; exits 1 on any failure)
"""
import importlib.util
import os
import sys

argv, sys.argv = sys.argv, ["reread_run.py", "x.csv", "--dry"]
spec = importlib.util.spec_from_file_location(
    "rr", os.path.join(os.path.dirname(os.path.abspath(__file__)), "reread_run.py"))
rr = importlib.util.module_from_spec(spec)
spec.loader.exec_module(rr)
sys.argv = argv

BEFORE = """---
stem: PMID_1
verification: matches
source_read: "full text"
---
# A 2020: x

## Model and parameters
Two compartments.

## Covariates
- weight on CL

### Interactions
```yaml
interactions: []   # none in Table 2
```

## Caveats
None.
"""
FM_NEW = BEFORE.replace('source_read: "full text"',
                        'source_read: "full text; re-read 2026-12-14"\nrevised: "2026-12-14 (re-read)"')
VAR = "\n### Variability\n```yaml\nvariability:\n  iiv: []\n```\n"
QT = "\n### QT and hERG\n```yaml\nqt: []   # nothing in the text or Table 3\n```\n"
INTER = "### Interactions\n```yaml\ninteractions:\n  - {perpetrator: grapefruit juice, parameter: F, retained: false}\n```\n"


def card(var=False, qt=False, inter=False, gene=False, qt_under="covariates"):
    t = FM_NEW
    if var:
        t = t.replace("Two compartments.\n", "Two compartments.\n" + VAR)
    if inter:
        t = t.replace("### Interactions\n```yaml\ninteractions: []   # none in Table 2\n```\n", INTER)
    if gene:
        t = t.replace("- weight on CL\n", "- weight on CL\n- CYP2C19 poor metabolizers: CL x 0.5 (Table 2)\n")
    if qt and qt_under == "covariates":
        t = t.replace("\n## Caveats", QT + "\n## Caveats")
    if qt and qt_under == "caveats":
        t = t.replace("None.\n", "None.\n" + QT)
    return t


cases = [
    ("all: variability, interactions, QT and a gene added", card(True, True, True, True), "all", True),
    ("variability+qt: QT and variability", card(True, True), "variability+qt", True),
    ("qt alone", card(qt=True), "qt", True),
    ("qt alone, gene line added under Covariates", card(qt=True, gene=True), "qt", True),
    ("variability only, but a QT subsection was added", card(True, True), "variability", False),
    ("qt focus, but no QT subsection", card(), "qt", False),
    ("QT subsection under Caveats", card(qt=True, qt_under="caveats"), "qt", False),
    ("interactions changed under a qt-only focus", card(qt=True, inter=True), "qt", False),
    ("both still means variability and interactions", card(True, inter=True), "both", True),
    ("an unknown focus is refused", card(qt=True), "hERG", False),
]
bad = 0
for name, after, focus, ok in cases:
    why = rr.check_reread(BEFORE, after, focus)
    good = (why == "") == ok
    bad += not good
    print("%s  %s%s" % ("PASS" if good else "FAIL", name, "" if why == "" else "  (" + why + ")"))
for f, want in [("all", ("variability", "interactions", "qt")), ("qt+variability", ("variability", "qt")),
                ("both", ("variability", "interactions"))]:
    good = rr.focus_parts(f) == want
    bad += not good
    print("%s  focus_parts(%r) = %r" % ("PASS" if good else "FAIL", f, rr.focus_parts(f)))
for f in ("", "qt+", "herg"):
    try:
        rr.focus_parts(f)
        good = False
    except ValueError:
        good = True
    bad += not good
    print("%s  focus_parts(%r) refused" % ("PASS" if good else "FAIL", f))
# choose(): a published re-read covers only the parts its focus named (Devin, PR #1325)
log = [{"stem": "PMID_1", "focus": "both", "published": "claude/digests-reread-x"},
       {"stem": "PMID_2", "focus": "qt", "result": "rejected: section changed"},
       {"stem": "PMID_3", "focus": "all", "published": "claude/digests-reread-y"}]
rows = [{"stem": "PMID_1", "focus": "qt"}, {"stem": "PMID_1b", "focus": "all"},
        {"stem": "PMID_2", "focus": "all"}, {"stem": "PMID_3", "focus": "qt"}, {"stem": "PMID_4", "focus": "all"}]
rows[1]["stem"] = "PMID_1"
for retry, want_todo, want_done in [
        (False, {("PMID_1", "qt"), ("PMID_2", "variability+interactions")}, {"PMID_3"}),
        (True, {("PMID_1", "qt"), ("PMID_2", "variability+interactions+qt")}, {"PMID_3"})]:
    done, todo = rr.choose(rows, log, {"PMID_4": {}}, retry=retry)
    got = {(r["stem"], r["focus"]) for r in todo}
    good = got == want_todo and done == want_done
    bad += not good
    print("%s  choose(retry=%s): todo %s, done %s" % ("PASS" if good else "FAIL", retry, sorted(got), sorted(done)))
sys.exit(1 if bad else 0)
