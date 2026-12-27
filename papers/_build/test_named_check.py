"""Check that a PDF named PMID_<n>.pdf is read before it is filed.  python test_named_check.py

file_downloads.py does its work at import, so the pieces under test are lifted out by syntax
tree and run on their own, as test_name_rules.py does.

Why this exists: until 2026-12-23 identify() skipped every check for a file that arrived
already named PMID_<n>.pdf ("a file already named PMID_ is taken as named"), which is more than
half of the archive, and eighteen PDFs came through wearing the wrong PMID -- each holding a
different paper from the same corpus, each making the download queue and arrivals.py report the
wanted paper as obtained.  The cases below are those real files: four of the renamed PDFs, asked
for under the PMID they used to carry (must be refused) and under their own (must be confirmed),
plus Warnaby 2017, whose funding page prints "Horizon 2020 ... H2020-FETOPEN-2014-2015-RIA" and
was the one false refusal when the year rule was first measured over all 3,605 by-name filings.

Exits non-zero on the first failure, and prints what it checked, so a run that checked nothing
cannot pass for one that checked everything.
"""
import ast
import os
import re
import shutil
import subprocess
import sys
import time
import unicodedata

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
ARCHIVE = os.path.dirname(HERE)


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
    ns = {"re": re, "os": os, "shutil": shutil, "subprocess": subprocess, "sys": sys,
          "time": time, "unicodedata": unicodedata}
    exec(compile(ast.Module(keep, []), path, "exec"), ns)
    return ns


f = lift("file_downloads.py", {"words", "pdf_text", "_informative", "_doi_key", "_printed_run",
                               "named_content_check", "UNINFORMATIVE", "JOURNAL_NOISE",
                               "YEAR_RE", "NOT_A_YEAR", "own_doi_readings", "ELIFE_ELEMENT"})
named_content_check = f["named_content_check"]
# journal_n is norm()ed in production (requested_ref), so the fixture below has to be too: with the
# raw string this test exercised a value the filer never sees, which is how the glued-token fault
# in the journal rule survived a passing suite (CodeRabbit, PR #1456).
norm = lift("ncbi.py", {"norm"})["norm"]

checked = 0
skipped = []


def ref(pmid, doi="", title="", surname="", year="", journal=""):
    return {"pmid": pmid, "doi": doi, "title": title, "surname": surname, "year": year,
            "journal_n": norm(journal), "journal_w": journal,
            "label": "%s %s" % (surname, year), "file": "PMID_%s.pdf" % pmid}


STOLLBERGER = ref("37541924", doi="10.1016/j.ejim.2023.07.029", surname="Stollberger", year="2023",
                  title="Cannabidiol's impact on drug-metabolization",
                  journal="European journal of internal medicine")
SCHLATTER = ref("10506872", title="[Drug interactions with methadone].", surname="Schlatter",
                year="1999", journal="Presse medicale")
BLAIN = ref("7332730", doi="10.1111/j.1365-2125.1981.tb01285.x", surname="Blain", year="1981",
            title="Pharmacokinetics of phenytoin in children.",
            journal="British journal of clinical pharmacology")
PYNNONEN = ref("7450925", surname="Pynnonen", year="1980",
               title="The auto-induction of carbamazepine during long-term therapy.",
               journal="International journal of clinical pharmacology, therapy, and toxicology")
DARNIS = ref("995305", title="[The liver and metabolism of drugs].", surname="Darnis", year="1976",
             journal="Minerva medica")
BEN_MAHMOUD = ref("28320517", doi="10.1016/j.neurol.2017.02.004", surname="Ben Mahmoud", year="2017",
                  title="Influence of age and co-medication on the steady-state pharmacokinetics "
                        "of valproic acid in Tunisian patients with epilepsy",
                  journal="Revue neurologique")
KOSAKI = ref("15533655", doi="10.1016/j.braindev.2004.02.010", surname="Kosaki", year="2004",
             title="A major influence of CYP2C19 genotype on the steady-state concentration of "
                   "N-desmethylclobazam",
             journal="Brain & development")
WARNABY = ref("28665814", doi="10.1097/aln.0000000000001759", surname="Warnaby", year="2017",
              title="Investigation of Slow-wave Activity Saturation during Surgical Anesthesia "
                    "Reveals a Signature of Neural Inertia in Humans",
              journal="Anesthesiology")

CASES = [
    # (archive file, the ref the file name would claim, wanted verdict, what it is)
    ("PMID_37541924.pdf", STOLLBERGER, "confirm", "its own PMID, DOI printed on page 1"),
    ("PMID_37541924.pdf", SCHLATTER, "refuse", "was PMID_10506872.pdf; a 1999 paper cannot be a 2023 one"),
    ("PMID_24742983.pdf", BLAIN, "refuse", "was PMID_7332730.pdf"),
    ("PMID_28320517.pdf", PYNNONEN, "refuse", "was PMID_7450925.pdf"),
    ("PMID_14751214.pdf", DARNIS, "refuse", "was PMID_995305.pdf; a two-word title is no evidence"),
    ("PMID_28320517.pdf", BEN_MAHMOUD, "confirm", "its own PMID"),
    ("PMID_28665814.pdf", WARNABY, "confirm", "Horizon 2020 on the funding page is not a date"),
    # Beers 2021 stood at PMID_15533655.pdf, the name Kosaki 2004 belongs at, and a title matched
    # by SUBJECT confirmed it: both print CYP2C19 and clobazam, because that is the interaction
    # Beers is about.  It is why the title now has to be printed as a run.
    ("PMID_34330718.pdf", KOSAKI, "refuse", "was PMID_15533655.pdf; a shared subject is not a title"),
]

print("a PDF named PMID_<n>.pdf is read before it is filed")
for name, r, want, what in CASES:
    path = os.path.join(ARCHIVE, name)
    if not os.path.exists(path):
        skipped.append(name)
        print("  --  %s is not in the archive; skipped (%s)" % (name, what))
        continue
    confirmed, contradiction = named_content_check(path, r)
    got = "refuse" if contradiction else ("confirm" if confirmed else "unconfirmed")
    if got != want:
        sys.exit("FAIL: %s as PMID %s: wanted %s, got %s (%s)" % (
            name, r["pmid"], want, got, confirmed or contradiction or ""))
    checked += 1
    print("  ok  %s as PMID %-9s -> %-8s  %s" % (name, r["pmid"], got, what))

# Journal-and-year is the only evidence here, so this is the one case that exercises that rule.
# It needs synthetic text, the archive holding no paper whose row confirms by journal alone, so
# pdf_text is replaced in the lifted namespace.  The rule must read journal_w: production norm()s
# journal_n, which glues it to one token ("britishjournalofanaesthesia") that can never meet the
# printed words.  Until this check existed the suite passed with the glued field either way, which
# is how the fault reached CodeRabbit in PR #1456 instead of a test.
_real_pdf_text = f["pdf_text"]
f["pdf_text"] = lambda _path: "British Journal of Anaesthesia\nVolume 53, 1981\n" + "filler " * 40
try:
    _jr = ref("7332730", surname="Zzzzz", year="1981",
              title="A paper whose title is nowhere on this page",
              journal="British journal of anaesthesia")
    _confirmed, _contradiction = named_content_check("synthetic", _jr)
finally:
    f["pdf_text"] = _real_pdf_text
if _confirmed != "journal and year on page 1-2":
    sys.exit("FAIL: journal and year did not confirm (got %r / %r) -- the rule must compare WORDS, "
             "so it has to read journal_w and not the norm()ed journal_n"
             % (_confirmed, _contradiction))
checked += 1
print("  ok  journal and year confirm when nothing else does")

# Three more rules that nothing exercised until PR #1456, each measured by reverting its fix: with
# the fix out, the check below fails; with it in, it passes.  All three use synthetic page text.
def _with_text(text, r):
    real = f["pdf_text"]
    f["pdf_text"] = lambda _path: text + "\n" + "filler " * 40
    try:
        return named_content_check("synthetic", r)
    finally:
        f["pdf_text"] = real


# A DOI confirms on EXACT identity only.  A longer printed DOI is a different work, and comparing by
# prefix confirmed the file as the shorter paper -- the point own_doi_readings' docstring already
# settled for PR #1063, which this rule then ignored.
_c, _x = _with_text("Some Journal 1999\ndoi:10.1000/article.1234",
                    ref("1", doi="10.1000/article.123", surname="Zzzzz", year="1999",
                        title="A title nowhere on this page", journal="Some journal"))
if _c == "doi on page 1-2":
    sys.exit("FAIL: a longer printed DOI confirmed the file: 10.1000/article.1234 is not "
             "10.1000/article.123")
checked += 1
print("  ok  a longer printed DOI does not confirm")

# ...and the one publisher shortening own_doi_readings knows still does, so the rule above is not
# simply tightened into uselessness.
_c, _x = _with_text("eLife 2016\n10.7554/eLife.13410.001",
                    ref("2", doi="10.7554/elife.13410", surname="Zzzzz", year="2016",
                        title="A title nowhere on this page", journal="eLife"))
if _c != "doi on page 1-2":
    sys.exit("FAIL: eLife's element DOI no longer confirms its article (got %r)" % (_c,))
checked += 1
print("  ok  eLife's element DOI still confirms its article")

# A year beside ANY dash is a page range, not a date.  YEAR_RE excluded only the ASCII hyphen, so an
# en-dash range such as 2001-2008 (en dash) read as two publication years and refused a correctly
# named older paper as somebody else's.
_c, _x = _with_text("Some Journal, pages 2001\u20132008\nA paper from long ago",
                    ref("3", surname="Zzzzz", year="1990",
                        title="A title nowhere on this page", journal="Some journal"))
if _x:
    sys.exit("FAIL: an en-dash page range was read as a citation year and refused the file: %s" % _x)
checked += 1
print("  ok  an en-dash page range is not a citation year")

# ...but journal-and-year is WEAK, so it must not mask a contradiction.  A 2017 paper from the
# expected journal that cites something of 1981 would otherwise be confirmed as the 1981 paper, and
# the filer would archive the newer work under the older PMID (Devin, PR #1459).
_c, _x = _with_text("British Journal of Clinical Pharmacology 2017\nSee Blain 1981 for the earlier series",
                    ref("7332730", surname="Zzzzz", year="1981",
                        title="A title nowhere on this page",
                        journal="British journal of clinical pharmacology"))
if not _x:
    sys.exit("FAIL: journal and year confirmed a paper the pages contradict (got %r)" % (_c,))
checked += 1
print("  ok  journal and year do not mask a later-year contradiction")

if not checked:
    sys.exit("FAIL: none of the cases could be run -- every file was missing, so nothing was checked")
if skipped:
    print("\n%d case(s) skipped because the file is no longer in the archive: %s"
          % (len(skipped), ", ".join(skipped)))
print("\n%d check(s) passed" % checked)
