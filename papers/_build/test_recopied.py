"""A PDF replaced by another copy of the same article does not make its cards stale.  python test_recopied.py

digest_prep.py stamps `content_changed` from the PDF's sha256, but a card is written from the
EXTRACTED TEXT.  Two downloads of one article differ in bytes whenever the producer, the
compression, a proxy stamp or the embedded timestamps differ, while the words are identical --
measured on the archive's own PMID_33363469.pdf, whose bytes change completely on a bare
open-and-re-save and whose pdftotext output does not move a byte.  Before 2026-12-27 that marked
every card for the paper stale, sending a person to re-read a paper that had not changed.

TWO tests decide staleness, and either alone is enough: the card older than the FILE and the card
older than the recorded content change.  The first version of this fix changed only the second,
so it did nothing at all -- a replacement always bumps the modification time (Devin and
CodeRabbit on PR #1466, both right).  That is why digest_state() is tested here directly, over
two successive runs: a test of the extraction decision alone passes while the card stays queued.

digest_prep.py does its work at import and the extraction decision sits inside a loop, so the
real if/elif chain is pulled out by syntax tree and run on controlled values; digest_state() is
lifted by name.  Both execute the shipped source, so reverting either fix reddens this.

Exits non-zero on the first failure, and prints what it checked, so a run that checked nothing
cannot pass for one that checked everything.
"""
import ast
import json
import os
import sys
import tempfile
import time

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
PREP = os.path.join(HERE, "digest_prep.py")
TREE = ast.parse(open(PREP, encoding="utf-8").read())
OK = FAIL = 0


def lift_decision():
    """The real `if before ... reextracted.append(stem)` chain from digest_prep.py, as a code object."""
    def appends(stmt):
        """`reextracted.append(...)` as a statement of this branch's own body, not a nested one."""
        return (isinstance(stmt, ast.Expr) and isinstance(stmt.value, ast.Call)
                and isinstance(stmt.value.func, ast.Attribute) and stmt.value.func.attr == "append"
                and getattr(stmt.value.func.value, "id", None) == "reextracted")

    found = [n for n in ast.walk(TREE) if isinstance(n, ast.If) and any(appends(s) for s in n.body)]
    if len(found) != 1:
        sys.exit("FAIL: digest_prep.py no longer has exactly one `reextracted.append` branch (%d)" % len(found))
    if not found[0].orelse:
        sys.exit("FAIL: digest_prep.py's re-extraction branch has no `elif`: the byte-only-change "
                 "rollback is gone, so a replaced copy marks every card for that paper stale again")
    return compile(ast.Module(body=[found[0]], type_ignores=[]), PREP, "exec")


def lift_state():
    """digest_prep.py's own digest_state(), by name."""
    found = [n for n in TREE.body if isinstance(n, ast.FunctionDef) and n.name == "digest_state"]
    if not found:
        sys.exit("FAIL: digest_prep.py no longer defines digest_state(): the staleness decision is back "
                 "inline and the file-time test is no longer covered here")
    ns = {"os": os}
    exec(compile(ast.Module(body=found, type_ignores=[]), PREP, "exec"), ns)
    return ns["digest_state"]


def lift_bookkeeping():
    """The real `if unrecorded: ... elif known["sha256"] != digest_sha: ...` chain, as a code object."""
    found = [n for n in ast.walk(TREE)
             if isinstance(n, ast.If) and isinstance(n.test, ast.Name) and n.test.id == "unrecorded"]
    if len(found) != 1:
        sys.exit("FAIL: digest_prep.py no longer has exactly one `if unrecorded:` chain (%d)" % len(found))
    return compile(ast.Module(body=[found[0]], type_ignores=[]), PREP, "exec")


def lift_hashes_io():
    """digest_prep.py's OWN write and read of pdf_hashes.json, as two code objects.

    Not a json round trip of the test's own: the point is that the SHIPPED writer keeps the key.  A
    filter added to the real write is exactly the regression this has to catch (CodeRabbit on PR #1466).
    """
    def is_dump(n):
        return (isinstance(n, ast.Expr) and isinstance(n.value, ast.Call)
                and isinstance(n.value.func, ast.Attribute) and n.value.func.attr == "dump"
                and getattr(n.value.func.value, "id", None) == "json"
                and n.value.args and getattr(n.value.args[0], "id", None) == "hashes")

    def is_load(n):
        return (isinstance(n, ast.Assign) and any(getattr(x, "id", None) == "hashes" for x in n.targets)
                and "json.load" in ast.unparse(n.value))

    dumps = [n for n in TREE.body if is_dump(n)]
    loads = [n for n in TREE.body if is_load(n)]
    if len(dumps) != 1 or len(loads) != 1:
        sys.exit("FAIL: digest_prep.py no longer has exactly one json.dump(hashes) and one hashes = json.load "
                 "(%d, %d): the production write and read of pdf_hashes.json cannot be tested" % (len(dumps), len(loads)))
    return (compile(ast.Module(body=dumps, type_ignores=[]), PREP, "exec"),
            compile(ast.Module(body=loads, type_ignores=[]), PREP, "exec"))


DECISION, digest_state, BOOKKEEPING = lift_decision(), lift_state(), lift_bookkeeping()
WRITE_HASHES, READ_HASHES = lift_hashes_io()
WAS, WRITTEN, NOW = 500.0, 1000.0, 2000.0      # last real change, the card, the replacement


class Extraction:
    def __init__(self, returncode):
        self.returncode = returncode


def decide(before, after, in_changed, returncode=0, from_previous=True, has_previous=True):
    """Play the extraction decision over one PDF and report what became of its record."""
    known = {"content_changed": NOW if in_changed else WAS}
    if in_changed:
        known["previous"] = {"content_changed": WAS}
    elif has_previous:
        known["previous"] = {"content_changed": WAS}
    ns = {"before": before, "after": after, "stem": "PMID_1", "known": known,
          "extraction": Extraction(returncode), "from_previous": from_previous and before is not None,
          "changed": ["PMID_1"] if in_changed else [], "reextracted": [], "recopied": []}
    exec(DECISION, ns)
    return known, {"changed": ns["changed"], "reextracted": ns["reextracted"], "recopied": ns["recopied"]}


def state_of(known, pdf_mtime=NOW, written=WRITTEN):
    """digest_state() against a real file whose modification time is the replacement's."""
    fd, path = tempfile.mkstemp(suffix=".pdf")
    os.close(fd)
    try:
        os.utime(path, (pdf_mtime, pdf_mtime))
        return digest_state(written, path, known)
    finally:
        os.unlink(path)


def check(label, got, want):
    global OK, FAIL
    if got == want:
        OK += 1
        print("  ok   %s" % label)
    else:
        FAIL += 1
        print("  FAIL %s\n       got  %r\n       want %r" % (label, got, want))


TEXT = b"Population Pharmacokinetics of Teicoplanin"

# --- the extraction decision -------------------------------------------------------------------
known, lists = decide(TEXT, TEXT, in_changed=True)
check("a replaced copy with identical text keeps its old change date", known["content_changed"], WAS)
check("...and is reported as recopied, not as changed", (lists["recopied"], lists["changed"]), (["PMID_1"], []))

_, lists = decide(TEXT, b"Something else entirely", in_changed=True)
check("a PDF whose text really changed is still reported changed", lists["changed"], ["PMID_1"])
check("...and as re-extracted", lists["reextracted"], ["PMID_1"])

changed_known, _ = decide(TEXT, b"Something else entirely", in_changed=True)
check("a real change keeps the new change date", changed_known["content_changed"], NOW)

failed, _ = decide(TEXT, TEXT, in_changed=True, returncode=1)
check("a failed extraction is not taken for an unchanged paper", failed["content_changed"], NOW)

none_before, _ = decide(None, TEXT, in_changed=True)
check("a PDF with no previous text is not rolled back", none_before["content_changed"], NOW)

# A run that wrote text and died before saving pdf_hashes.json leaves text from the NEW PDF.
interrupted, lists = decide(TEXT, TEXT, in_changed=True, from_previous=False)
check("text that is not from the previous file proves nothing", interrupted["content_changed"], NOW)
check("...and the paper is not called recopied", lists["recopied"], [])

first, lists = decide(TEXT, TEXT, in_changed=False, has_previous=False)
check("a first-seen PDF is left alone", (first["content_changed"], lists["recopied"]), (WAS, []))

# --- the staleness decision, which the first version of this fix never reached -------------------
recopied_known, _ = decide(TEXT, TEXT, in_changed=True)
check("a recopied paper is NOT stale on the run that detects it", state_of(recopied_known), "done")
# Later runs: the hash now matches, so the extraction decision never runs again.  Only a value kept
# in pdf_hashes.json can carry this, which is what content_mtime is for.
check("...nor on every later run, with the replacement's file time", state_of(recopied_known), "done")
check("...and content_mtime is what persists it", "content_mtime" in recopied_known, True)

# A later run is a NEW process that loads pdf_hashes.json from disk, so the check above -- which reuses
# the record in memory -- does not reach the part that has to survive.  digest_prep.py writes and reads
# the whole record (json.dump(hashes) / json.load), so nothing filters the key out, but that is the
# claim this PR makes and it should be held rather than reasoned about (CodeRabbit on PR #1466).
def through_hashes_file(record):
    """Write the record with digest_prep.py's own writer, read it back with its own reader."""
    fd, path = tempfile.mkstemp(suffix=".json")
    os.close(fd)
    try:
        exec(WRITE_HASHES, {"json": json, "hashes": {"PMID_1": record}, "HASHES": path, "open": open})
        ns = {"json": json, "os": os, "HASHES": path, "open": open}
        exec(READ_HASHES, ns)
        return ns["hashes"]["PMID_1"]
    finally:
        os.unlink(path)


reloaded = through_hashes_file(recopied_known)
check("a recopy survives digest_prep.py's own write and read of pdf_hashes.json",
      state_of(reloaded), "done")
check("...with the date intact", reloaded.get("content_mtime"), WAS)

check("a genuinely changed paper IS stale", state_of(changed_known), "stale")
check("a paper whose card predates a real change stays stale",
      state_of({"content_changed": NOW}), "stale")
check("an untouched paper older than its card is not stale",
      state_of({"content_changed": WAS}, pdf_mtime=WAS), "done")

# --- a paper that was a verified copy and then really changes --------------------------------------
# content_mtime says "judge this one on its old date".  A genuine change must take it away, or the
# paper would be judged on that date for ever and never go stale again.
def bookkeep(known, digest_sha="new", ocr_rewrites=()):
    ns = {"unrecorded": False, "known": known, "digest_sha": digest_sha, "stem": "PMID_1",
          "ocr_rewrites": set(ocr_rewrites), "time": time, "changed": [], "hashes": {},
          "os": os, "pdf": __file__}
    exec(BOOKKEEPING, ns)
    return known, ns["changed"]

was_a_copy = {"sha256": "old", "content_changed": WAS, "content_mtime": WAS}
after, changed_list = bookkeep(dict(was_a_copy))
check("a real change takes content_mtime away", "content_mtime" in after, False)
check("...so the paper can go stale again", state_of(after), "stale")
check("...and it is reported as changed", changed_list, ["PMID_1"])

ocr = {"sha256": "old", "content_changed": WAS, "content_mtime": WAS}
after_ocr, ocr_changed = bookkeep(ocr, ocr_rewrites=[("old", "new")])
check("an OCR rewrite is still not a content change", (after_ocr["content_changed"], ocr_changed), (WAS, []))

print("\n%d checked, %d failed" % (OK + FAIL, FAIL))
sys.exit(1 if FAIL else 0)
