"""Check the supplement name rules and truncated-card recovery. python test_name_rules.py

Two scripts here do their work at import -- file_supplements.py files the inbox, digest_prep.py
rebuilds STATUS.md -- so neither can be imported to test. Instead the pieces under test are lifted
out of each source file by its syntax tree and run on their own: the SAGE and ELIFE patterns and
sage_doi() from file_supplements.py.  cards.py does nothing at import, so card_author(),
card_truncated() and its heading list (moved there from digest_prep.py, 2026-12-02) are imported as they are.

Asked for by Devin's review of PR 1094 (2026-11-30): nothing protected the eLife rule from taking
an ARTICLE for a supplement -- which matters because update.bat files supplements before articles,
so a false match would move the paper before file_downloads.py ever saw it -- and nothing checked
that recovery retries an unattended fragment while leaving one a person wrote alone.

Exits non-zero on the first failure, and prints what it checked, so a run that checked nothing
cannot pass for one that checked everything.
"""
import ast
import os
import re
import sys
import tempfile

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)


def lift(path, names):
    """Run just the module-level assignments and functions called `names` from a source file."""
    tree = ast.parse(open(os.path.join(HERE, path), encoding="utf-8").read())
    keep = [n for n in tree.body
            if (isinstance(n, ast.FunctionDef) and n.name in names)
            or (isinstance(n, ast.Assign) and any(getattr(t, "id", None) in names for t in n.targets))]
    found = {getattr(n, "name", None) or n.targets[0].id for n in keep}
    missing = set(names) - found
    if missing:
        sys.exit("FAIL: %s no longer defines %s" % (path, ", ".join(sorted(missing))))
    ns = {"re": re, "os": os}
    exec(compile(ast.Module(keep, []), path, "exec"), ns)
    return ns


checked = 0


def check(cond, what):
    global checked
    if not cond:
        sys.exit("FAIL: " + what)
    checked += 1
    print("  ok  " + what)


# ------------------------------------------------------------------ supplement name rules
s = lift("file_supplements.py", {"SAGE", "ELIFE", "sage_doi"})
SAGE, ELIFE, sage_doi = s["SAGE"], s["ELIFE"], s["sage_doi"]
print("supplement name rules")
for name, label in [("elife-13410-supp1-v2.docx", "supp1"), ("elife-13410-supp3-v2.xlsx", "supp3"),
                    ("elife-13410-fig1-data1-v1.xlsx", "fig1data1")]:
    m = ELIFE.match(name)
    check(m is not None and m.group(1) == "13410"
          and re.sub(r"[^0-9a-z]+", "", m.group(2).lower()) == label,
          "eLife supplement %s -> article 13410, label %s" % (name, label))
for name in ("elife-13410-v2.pdf", "elife-13410-v12.pdf", "elife-13410-v1.docx"):
    check(ELIFE.match(name) is None, "eLife ARTICLE %s is not taken for a supplement" % name)
for name, doi, n in [("sj-pdf-1-prf-10.1177_02676591251385838.pdf", "10.1177/02676591251385838", 1),
                     ("sj-docx-2-jop-10.1177_1078155220.4.docx", "10.1177/1078155220.4", 2)]:
    m = SAGE.match(name)
    check(m is not None and int(m.group(1)) == n and sage_doi(name) == doi,
          "SAGE %s -> %s, supplement %d" % (name, doi, n))
for name in ("mmc1.pdf", "elife-13410-supp1-v2.docx", "PMID_123.pdf"):
    check(SAGE.match(name) is None, "%s is not read as a SAGE name" % name)

# ------------------------------------------------------------------ truncated-card recovery
from cards import card_author, card_truncated, TRUNCATION_HEADINGS as HEADINGS   # noqa: E402  (no side effects)

BODY = "".join("\n## %s\nText.\n" % h for h in HEADINGS) + "\n```yaml\nparameters: []\n```\n"
FULL = "---\nfile: X.pdf\ndigest_by: Claude (unattended digest_run.py), 2026-11-30\nverification: matches\n---\n" + BODY
cases = {
    # the real fault, PMID_28811141.md: cut off mid-field, no closing ---, no body
    "fragment_unattended": ("---\r\nfile: X.pdf\r\nkind: other\r\ndigest_by: Claude (unattended digest_run.py), ", True, False),
    "fragment_by_hand": ("---\nfile: X.pdf\ndigest_by: Steven L. Shafer, ", True, True),
    "fragment_unattended_revised": ("---\nfile: X.pdf\nrevised: 2026-11-29\ndigest_by: Claude (unattended digest_run.py), ", True, True),
    "complete": (FULL, False, False),
    # a template nit (one section missing) must not be re-queued: rewriting would destroy work
    "missing_one_section": (FULL.replace("\n## Caveats\nText.\n", "\n"), False, False),
    # a YAML quoting fault in a hand edit keeps its closing --- and its body
    "bad_yaml_quote": (FULL.replace("verification: matches", 'q: "a ("x") b"\nverification: matches'), False, False),
    # a "---" pair inside a body is not frontmatter; the body's headings keep it a card
    "rules_in_body_no_frontmatter": ("Intro\n---\nnot: frontmatter\n---\n" + BODY, False, False),
}
print("truncated-card recovery")
# bytes, not text: a write interrupted MID-CHARACTER leaves invalid UTF-8, which must neither abort
# digest_prep.py (a strict decode raised there, before the manifest was written) nor hide the fault
FRAG = "---\nfile: X.pdf\ndigest_by: Claude (unattended digest_run.py), Wü".encode("utf-8")
assert FRAG[-2:] == b"\xc3\xbc"   # 'ü' is two bytes; dropping the last leaves a lone lead byte
raw = {
    "fragment_cut_mid_character": (FRAG[:-1], True, False),          # ends on b"\xc3", half of 'ü'
    "complete_with_one_bad_byte": (FULL.encode("utf-8").replace(b"Text.", b"T\xffext.", 1), False, False),
    # a bad byte INSIDE a `reviewed:` key, on a line that is not the cut: cannot be told from a
    # reviewed card, so it must keep the card for a person (CodeRabbit, PR 1094)
    "fragment_mangled_reviewed_key": (b"---\nfile: X.pdf\nr\xffviewed: 2026-11-29 (Shafer)\n"
                                      b"digest_by: Claude (unattended digest_run.py), W", True, True),
}
with tempfile.TemporaryDirectory() as tmp:
    items = [(n, t.encode("utf-8"), tr, pr) for n, (t, tr, pr) in cases.items()]
    items += [(n, b, tr, pr) for n, (b, tr, pr) in raw.items()]
    for name, data, truncated, protected in items:
        p = os.path.join(tmp, name + ".md")
        open(p, "wb").write(data)
        try:
            got = card_truncated(p)
        except Exception as e:  # noqa: BLE001  -- any exception here is the regression
            sys.exit("FAIL: %s: card_truncated raised %s" % (name, type(e).__name__))
        check(got is truncated, "%s: truncated is %s" % (name, truncated))
        if truncated:
            # digest_run.py re-writes a non-done card only when card_author() says it is not protected
            check(card_author(p)[1] is protected,
                  "%s: %s" % (name, "kept for a person" if protected else "retried by the unattended run"))

print("card_unfinished(): what the runner will not count as a card")
from cards import card_unfinished   # noqa: E402
with tempfile.TemporaryDirectory() as tmp:
    body_cut = FULL[:FULL.index("\n## Covariates")] + "\n- a line cut off mid"
    for name, text, unfinished in [("complete", FULL, False), ("fragment", FRAG.decode("utf-8"), True),
                                   ("cut off in the body", body_cut, True)]:
        p = os.path.join(tmp, name + ".md")
        open(p, "w", encoding="utf-8").write(text)
        check(card_unfinished(p) is unfinished, "%s: unfinished is %s" % (name, unfinished))
        if name == "cut off in the body":
            check(card_truncated(p) is False, "...which card_truncated() alone does not see")
            check(card_author(p)[1] is False,
                  "...and, being unattended, digest_prep re-queues it through card_unfinished() (#1173)")

print("card_author() on complete cards")
with tempfile.TemporaryDirectory() as tmp:
    for name, data, protected in [
        # a complete unattended card whose `revised:` key holds a bad byte stays protected
        ("complete_mangled_revised_key",
         FULL.encode("utf-8").replace(b"verification:", b"re\xffised: 2026-11-29\nverification:", 1), True),
        # control: a bad byte in the BODY is not a header key and must not over-protect the card
        ("complete_bad_byte_in_body", FULL.encode("utf-8").replace(b"Text.", b"T\xffext.", 1), False),
        # control: a long frontmatter (past card_author's old 4000-character read) keeps its key
        ("revised_key_past_4000_chars",
         FULL.replace("verification: matches",
                      "note: " + "x" * 5000 + "\nrevised: 2026-11-29\nverification: matches").encode("utf-8"), True),
    ]:
        p = os.path.join(tmp, name + ".md")
        open(p, "wb").write(data)
        check(card_author(p)[1] is protected,
              "%s: %s" % (name, "protected" if protected else "not protected"))

print("\n%d checks passed" % checked)
