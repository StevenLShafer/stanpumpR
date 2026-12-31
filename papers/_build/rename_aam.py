"""Files an author manuscript under the _aam name the rest of the pipeline already uses.

87 PDFs carry the PMC author-manuscript banner on page 1 and sit under the plain
PMID_<pmid>.pdf name, which is the name a PUBLISHED paper gets.  fetch_pmc.py sets its
destination at the top of the loop, before it reads the metadata, so every PMC author
manuscript it filed took the published paper's name.  unpaywall_fetch.py, which does know
the difference, writes PMID_<pmid>_aam.pdf and leaves the work "to download" until the
publisher's PDF arrives (its own docstring says so).

The cost is not the name.  All 87 rows in stanpumpr-queue.csv read "done", so the published
paper is never sought again, and 87 cards were written from the accepted text -- which is the
text BEFORE copy-editing and proof corrections, so its tables can differ from the published
paper's.  None of the 87 has a published twin.

WHAT IS AUTHORITATIVE HERE, because three sources disagree (measured 2026-12-30):
  * the banner on page 1 of the PDF's own extracted text -- 87 files.  This is the authority:
    it is what the document says it is.
  * the cards' `edition:` field -- 61 files, every one of them banner-positive, but silent for
    the other 26, because recording it depended on the digesting session noticing.
  * pmc_fetch_log.json's dataset == "author_manuscript" -- 86 files under a plain name, of
    which 44 carry NO banner anywhere in their text.  That flag describes the PMC RECORD (a
    manuscript was deposited), not the PDF that was served.  Naming from it would rename 44
    published papers as manuscripts, which is the same error in the other direction.

So: read the banner, never the log, and never the cards.

A card moves with its PDF (PMID_n_aam.pdf <-> PMID_n_aam.md, `file:` updated), or digest_prep
sees an orphan card and an undigested PDF and queues 87 re-digests.  The cards are in the
repository, so this script REPORTS them and does not touch them; `--cards` writes the list.

Dry run by default.  --apply renames in the archive; --reopen also returns to "pending" the
queue rows of the papers whose cards cite an R/ file, those being the ones whose numbers
reached a model and where a proof correction could therefore have moved a parameter.
"""

import csv
import io
import json
import os
import re
import sys
import tempfile

__all__ = ["find", "feeds_a_model", "banner_on_page_one"]

HERE = os.path.dirname(os.path.abspath(__file__))
ARCH = os.path.dirname(HERE)
# --repo, because C:\dev\stanpumpR is not reliably current: on 2026-12-30 it sat in detached
# HEAD at a merge from weeks before, holding 1,506 cards against master's 6,444, and this
# script read it and reported 75 of the 87 cards missing.  A default that resolves to a stale
# checkout is the same hazard as a drive letter that resolves to an abandoned archive.
_argv = sys.argv[1:] if __name__ == "__main__" else []
REPO = _argv[_argv.index("--repo") + 1] if "--repo" in _argv else r"C:\dev\stanpumpR"
CARDS = os.path.join(REPO, "papers", "digests")
TEXT = os.path.join(HERE, "text")
CONTEXT = os.path.join(HERE, "context")
QUEUE = os.path.join(ARCH, "stanpumpr-queue.csv")
HASHES = os.path.join(HERE, "pdf_hashes.json")
STATCACHE = os.path.join(HERE, "pdf_stat_cache.json")

BANNER = re.compile(r"Author\s+manuscript|HHS\s+Public\s+Access", re.I)
PLAIN = re.compile(r"^PMID_(\d+)$")
HEAD_BYTES = 4000          # page 1; the banner is PMC's own stamp at the top of it
USES_R_FILE = re.compile(r"\bR/[A-Za-z0-9_]+\.R")


def load(path):
    with io.open(path, encoding="utf-8") as f:
        return json.load(f)


def save(path, obj):
    """Atomic, so an interrupted run cannot leave a half-written index."""
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), suffix=".tmp")
    with os.fdopen(fd, "w", encoding="utf-8") as f:
        json.dump(obj, f, indent=0, sort_keys=True)
    os.replace(tmp, path)


def banner_on_page_one(stem):
    """True when the PDF's own first page carries PMC's author-manuscript stamp."""
    p = os.path.join(TEXT, stem + ".txt")
    if not os.path.exists(p):
        return None                      # cannot tell; never guess
    with io.open(p, encoding="utf-8", errors="replace") as f:
        return bool(BANNER.search(f.read(HEAD_BYTES)))


def feeds_a_model(stem):
    """True when the card's `Used by stanpumpR` section cites an R/ file."""
    p = os.path.join(CARDS, stem + ".md")
    if not os.path.exists(p):
        return False
    with io.open(p, encoding="utf-8", errors="replace") as f:
        t = f.read()
    m = re.search(r"^## Used by stanpumpR(.*?)(?=^## |\Z)", t, re.M | re.S)
    return bool(m and USES_R_FILE.search(m.group(1)))


def find():
    """Every plain-named PDF whose own page 1 says it is an author manuscript."""
    out, unreadable = [], []
    for e in sorted(os.scandir(ARCH), key=lambda e: e.name):
        if not (e.is_file() and e.name.lower().endswith(".pdf")):
            continue
        stem = e.name[:-4]
        if not PLAIN.match(stem):
            continue                     # already _aam, or not a PMID name
        verdict = banner_on_page_one(stem)
        if verdict is None:
            unreadable.append(stem)
        elif verdict:
            out.append(stem)
    return out, unreadable


def main(argv):
    apply = "--apply" in argv
    reopen = "--reopen" in argv

    stems, unreadable = find()
    print("  author manuscripts filed under a plain name: %d" % len(stems))
    if unreadable:
        print("    %d have no extracted text and were NOT judged: %s"
              % (len(unreadable), ", ".join(unreadable[:5])))

    # Refuse the whole run rather than do half of it.
    blocked = []
    for stem in stems:
        dst = stem + "_aam"
        if os.path.exists(os.path.join(ARCH, dst + ".pdf")):
            blocked.append("%s: %s.pdf already exists" % (stem, dst))
        if not os.path.exists(os.path.join(CARDS, stem + ".md")):
            blocked.append("%s: no card in the repository" % stem)
    if blocked:
        print("\n  REFUSING: %d conflict(s)" % len(blocked))
        for b in blocked[:10]:
            print("     " + b)
        return 1

    model = [s for s in stems if feeds_a_model(s)]
    print("    of which a card cites an R/ file (numbers reached a model): %d" % len(model))

    if not apply:
        print("\n  DRY RUN.  --apply renames; --reopen also returns %d queue row(s) to pending."
              % len(model))
        for stem in stems[:5]:
            print("     %s.pdf -> %s_aam.pdf   (+ text, context, card)" % (stem, stem))
        return 0

    hashes, cache = load(HASHES), load(STATCACHE)
    renamed = 0
    for stem in stems:
        dst = stem + "_aam"
        os.rename(os.path.join(ARCH, stem + ".pdf"), os.path.join(ARCH, dst + ".pdf"))
        for folder, ext in ((TEXT, ".txt"), (CONTEXT, ".json")):
            a = os.path.join(folder, stem + ext)
            if os.path.exists(a):
                os.rename(a, os.path.join(folder, dst + ext))
        if stem in hashes:
            hashes[dst] = hashes.pop(stem)
        if stem + ".pdf" in cache:
            cache[dst + ".pdf"] = cache.pop(stem + ".pdf")
        renamed += 1
    save(HASHES, hashes)
    save(STATCACHE, cache)
    print("\n  renamed %d PDF(s) with their text, context and index records" % renamed)

    if reopen:
        want = {PLAIN.match(s).group(1) for s in model}
        with io.open(QUEUE, encoding="utf-8-sig", newline="") as f:
            rows = list(csv.DictReader(f))
            cols = rows[0].keys()
        n = 0
        for r in rows:
            if r["pmid"].strip() in want and r["status"].strip() == "done":
                r["status"] = "pending"
                r["notes"] = ((r.get("notes") or "").strip() + "; only the author manuscript is "
                              "held (PMID_%s_aam.pdf); the published paper is still wanted"
                              % r["pmid"].strip()).lstrip("; ")
                n += 1
        fd, tmp = tempfile.mkstemp(dir=os.path.dirname(QUEUE), suffix=".tmp")
        with os.fdopen(fd, "w", encoding="utf-8-sig", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(cols))
            w.writeheader()
            w.writerows(rows)
        os.replace(tmp, QUEUE)
        print("  returned %d queue row(s) to pending" % n)

    print("\n  STILL TO DO, in the repository (this script does not touch git):")
    print("    git mv papers/digests/PMID_<n>.md papers/digests/PMID_<n>_aam.md")
    print("    and set `file:` to PMID_<n>_aam.pdf, for each of the %d" % len(stems))
    with io.open(os.path.join(HERE, "aam_renamed.txt"), "w", encoding="utf-8") as f:
        f.write("\n".join(stems))
    print("    the list is in _build/aam_renamed.txt")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
