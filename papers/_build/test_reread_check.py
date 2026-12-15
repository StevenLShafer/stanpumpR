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
TIME = "\n### Time-dependent clearance\n```yaml\ntime_dependence: []   # none in the text or Table 2\n```\n"
QT = "\n### QT and hERG\n```yaml\nqt: []   # nothing in the text or Table 3\n```\n"
INTER = "### Interactions\n```yaml\ninteractions:\n  - {perpetrator: grapefruit juice, parameter: F, retained: false}\n```\n"


def card(var=False, qt=False, inter=False, gene=False, qt_under="covariates", time=False, time_under="model"):
    t = FM_NEW
    if var:
        t = t.replace("Two compartments.\n", "Two compartments.\n" + VAR)
    if time and time_under == "model":
        t = t.replace("\n## Covariates", TIME + "\n## Covariates")
    if time and time_under == "covariates":
        t = t.replace("\n## Caveats", TIME + "\n## Caveats")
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
    ("all: variability, interactions, QT, time and a gene added", card(True, True, True, True, time=True), "all", True),
    ("all without the time-dependent clearance subsection", card(True, True, True, True), "all", False),
    ("time alone, under Model and parameters", card(time=True), "time", True),
    ("time-dependent clearance under Covariates is refused", card(time=True, time_under="covariates"), "time", False),
    ("a time subsection added under a qt-only focus", card(qt=True, time=True), "qt", False),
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
for f, want in [("all", ("variability", "interactions", "qt", "time")), ("qt+variability", ("variability", "qt")),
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
# check_reread(): an empty or null finding must be a list with a comment saying where the paper was searched
for name, after, ok in [
        ("qt: null is refused", card(qt=True).replace("qt: []   # nothing in the text or Table 3", "qt:"), False),
        ("qt: [] with no comment is refused", card(qt=True).replace("qt: []   # nothing in the text or Table 3", "qt: []"), False),
        ("qt: [] with a comment is accepted", card(qt=True), True)]:
    why = rr.check_reread(BEFORE, after, "qt")
    good = (why == "") == ok
    bad += not good
    print("%s  %s%s" % ("PASS" if good else "FAIL", name, "" if why == "" else "  (" + why + ")"))

# choose(): a published re-read covers only the parts its focus named (Devin, PR #1325); a skip that read nothing
# covers nothing, and an entry made before the 2026-12-14 rules covers only variability (CodeRabbit, PR #1325)
R = rr.RULES
log = [{"stem": "PMID_1", "focus": "both", "published": "b1", "rules": R},
       {"stem": "PMID_2", "focus": "qt", "result": "rejected: section changed", "rules": R},
       {"stem": "PMID_3", "focus": "all", "published": "b3", "rules": R},
       {"stem": "PMID_5", "focus": "all", "result": "card waiting in claude/digests-x", "rules": R},
       {"stem": "PMID_6", "focus": "both", "published": "b6"}]
rows = [{"stem": "PMID_1", "focus": "all"}, {"stem": "PMID_2", "focus": "all"}, {"stem": "PMID_3", "focus": "qt"},
        {"stem": "PMID_4", "focus": "all"}, {"stem": "PMID_5", "focus": "all"}, {"stem": "PMID_6", "focus": "all"}]
for retry, want_todo, want_done in [
        (False, [("PMID_1", "qt+time"), ("PMID_2", "variability+interactions+time"),
                 ("PMID_5", "variability+interactions+qt+time"), ("PMID_6", "interactions+qt+time")],
         {"PMID_3"}),
        (True, [("PMID_1", "qt+time"), ("PMID_2", "variability+interactions+qt+time"),
                ("PMID_5", "variability+interactions+qt+time"), ("PMID_6", "interactions+qt+time")],
         {"PMID_3"})]:
    done, todo = rr.choose(rows, log, {"PMID_4": {}}, retry=retry)
    got = sorted((r["stem"], r["focus"]) for r in todo)
    good = got == sorted(want_todo) and done == want_done
    bad += not good
    print("%s  choose(retry=%s): todo %s, done %s" % ("PASS" if good else "FAIL", retry, got, sorted(done)))
sys.exit(1 if bad else 0)
