"""A PDF replaced by another copy of the same article does not make its cards stale.  python test_recopied.py

digest_prep.py stamps `content_changed` from the PDF's sha256, but a card is written from the
EXTRACTED TEXT.  Two downloads of one article differ in bytes whenever the producer, the
compression, a proxy stamp or the embedded timestamps differ, while the words are identical --
measured on PMID_33363469.pdf, whose bytes change completely on a bare open-and-re-save and
whose pdftotext output does not move a byte.  Before 2026-12-27 that marked every card for the
paper stale, sending a person to re-read a paper that had not changed.

digest_prep.py does its work at import, and the decision lives inside a loop, so `lift()` cannot
reach it: the real if/elif chain is pulled out by syntax tree and run on controlled values.  That
is deliberate -- the test executes the shipped source, so reverting the fix reddens it.

Exits non-zero on the first failure, and prints what it checked, so a run that checked nothing
cannot pass for one that checked everything.
"""
import ast
import os
import sys

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
PREP = os.path.join(HERE, "digest_prep.py")
OK = FAIL = 0


def lift_decision():
    """The real `if before ... reextracted.append(stem)` chain from digest_prep.py, as a code object."""
    tree = ast.parse(open(PREP, encoding="utf-8").read())
    def appends(stmt):
        """`reextracted.append(...)` as a statement of this branch's own body, not a nested one."""
        return (isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Call)
                and isinstance(stmt.value.func, ast.Attribute) and stmt.value.func.attr == "append"
                and getattr(stmt.value.func.value, "id", None) == "reextracted")

    found = [n for n in ast.walk(tree) if isinstance(n, ast.If) and any(appends(s) for s in n.body)]
    if len(found) != 1:
        sys.exit("FAIL: digest_prep.py no longer has exactly one `reextracted.append` branch (%d)" % len(found))
    node = found[0]
    if not node.orelse:
        sys.exit("FAIL: digest_prep.py's re-extraction branch has no `elif`: the byte-only-change "
                 "rollback is gone, so a replaced copy marks every card for that paper stale again")
    return compile(ast.Module(body=[node], type_ignores=[]), PREP, "exec")


DECISION = lift_decision()
WAS, NOW = 1000.0, 2000.0


class Extraction:
    def __init__(self, returncode):
        self.returncode = returncode


def run(before, after, in_changed, returncode=0, has_previous=True):
    """Play the decision over one PDF and report what became of its staleness stamp."""
    known = {"content_changed": NOW if in_changed else WAS}
    if has_previous:
        known["previous"] = {"content_changed": WAS}
    ns = {"before": before, "after": after, "stem": "PMID_1", "known": known,
          "extraction": Extraction(returncode),
          "changed": ["PMID_1"] if in_changed else [], "reextracted": [], "recopied": []}
    exec(DECISION, ns)
    return {"stale": ns["known"]["content_changed"] == NOW, "changed": ns["changed"],
            "reextracted": ns["reextracted"], "recopied": ns["recopied"]}


def check(label, got, want):
    global OK, FAIL
    if got == want:
        OK += 1
        print("  ok   %s" % label)
    else:
        FAIL += 1
        print("  FAIL %s\n       got  %r\n       want %r" % (label, got, want))


TEXT = b"Population Pharmacokinetics of Teicoplanin"

# The case this was written for: same words, different bytes.
r = run(TEXT, TEXT, in_changed=True)
check("a replaced copy with identical text is not stale", r["stale"], False)
check("...and is reported as recopied, not as changed", (r["recopied"], r["changed"]), (["PMID_1"], []))

# A real change must still be caught.
r = run(TEXT, b"Something else entirely", in_changed=True)
check("a PDF whose text really changed stays stale", r["stale"], True)
check("...and is reported as re-extracted", r["reextracted"], ["PMID_1"])

# pdftotext failing leaves the OLD text in place, which reads as "unchanged" when nothing was read.
r = run(TEXT, TEXT, in_changed=True, returncode=1)
check("a failed extraction is not taken for an unchanged paper", r["stale"], True)

# No text to compare with: nothing can be concluded, so the stamp stands.
r = run(None, TEXT, in_changed=True)
check("a PDF with no previous text stays stale", r["stale"], True)

# First sight of a PDF: never in `changed`, so there is nothing to roll back.
r = run(TEXT, TEXT, in_changed=False, has_previous=False)
check("a first-seen PDF is left alone", (r["stale"], r["recopied"]), (False, []))

print("\n%d checked, %d failed" % (OK + FAIL, FAIL))
sys.exit(1 if FAIL else 0)
