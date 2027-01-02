"""Prepare per-paper inputs for the markdown digests (evidence cards).

For every PDF in the archive folder this writes
  _build/text/<stem>.txt      pdftotext -layout output (form feeds between pages; see below)
  _build/context/<stem>.json  the works.json records for that paper: citation, repo locations, drugs, used_for
and writes ../digests/STATUS.md plus _build/digest_manifest.json listing every PDF with its digest state.

A digest is <cards.CARDS>/<stem>.md -- in the stanpumpR repository since 2026-10-29, read through a worktree
pinned to master (see _build/cards.py); this archive's ../digests/ now holds only the generated STATUS.md and
REVIEW.md. Run after update.bat files new PDFs (update.bat calls this), so a new paper
shows up as "needs digest" at once. Usage: python digest_prep.py

2026-10-27, after two audit errors:
- A form-feed chunk of the text is not always a PDF page: some PDFs carry literal form feeds inside a page's text
  (PMID_26257511's pages 5 and 6 split into 12 chunks), and an agent counting chunks cited "PDF p. 16" for p. 6.
  `pages` is now the PDF's own page count (pypdf); where the chunks differ, the context records `text_chunks` and
  `chunk_page`, the PDF page of each chunk.
- A replaced PDF can keep its old modification time (PMID_32667154: the erratum was replaced by the full article,
  and the text layer stayed the erratum's). Each PDF's SHA-256 is now recorded in _build/pdf_hashes.json; the text
  is re-extracted when the hash changes, and a digest written before that change is listed as stale (unless the
  change is an OCR rewrite logged by ocr_scans.py, which adds a text layer to the same pages).
"""
import atexit, hashlib, json, logging, os, re, socket, subprocess, sys, time

try:
    import pypdf
    logging.getLogger("pypdf").setLevel(logging.ERROR)
except ImportError:
    pypdf = None

HERE = os.path.dirname(os.path.abspath(__file__))
ARCH = os.path.dirname(HERE)
TEXT = os.path.join(HERE, "text")
CTX = os.path.join(HERE, "context")
import pdf_cache                        # what is already known about each archived PDF (2026-12-16)
import cards                            # the one place that says where the cards live (the repo worktree)
CARDS = cards.CARDS                     # papers/digests in the stanpumpR worktree: the cards themselves
DIG = cards.DIG                         # this archive's digests/: the generated STATUS.md and REVIEW.md only
PDFTOTEXT = r"C:\Program Files\Git\mingw64\bin\pdftotext.exe"
for d in (TEXT, CTX, DIG):
    os.makedirs(d, exist_ok=True)
if not os.path.isdir(CARDS):            # first run after the move, or the worktree was removed
    cards.sync()

# --- The two guards on the caches this script rewrites (2027-01-02) -------------------------------
# Two copies of this script writing digest_manifest.json and pdf_hashes.json at once interleave their
# output and leave BOTH unreadable.  That happened on 2027-01-01 at 16:16: update.bat was started while
# a digest run was still going, so the run's own closing digest_prep (digest_run.py section 5) met the
# new chain's, and the spliced files had to be restored from another computer's copy before
# check_index.py could report at all.  The two guards answer different halves of it, which is why
# neither replaces the other: the LOCK stops two copies running together, and the ATOMIC WRITE stops a
# torn file when a single copy is killed mid-write -- which is how the first repair attempt was lost
# the same evening.  digest_run.py holds digest_run.lock and CALLS this script, so this is a lock of
# its own and must never be that one.
PREP_LOCK = os.path.join(HERE, "digest_prep.lock")
PREP_LOCK_FOREIGN_HOURS = 12     # another computer's lock older than this is a dead run's (digest_run.py's figure)
PREP_LOCK_WAIT_SECONDS = 600     # how long to wait for a live copy HERE: a scan is a couple of minutes
PREP_LOCK_POLL_SECONDS = 5
PREP_HELD = {"pid": os.getpid(), "host": socket.gethostname(),
             "started": time.strftime("%Y-%m-%d %H:%M:%S")}


def release_prep_lock():
    """Give the lock up, but only while it still holds exactly what this copy wrote.

    A lock another copy took over must not be deleted on the way out, or the run holding it loses its
    protection without knowing (the shape CodeRabbit found in digest_run.py's refresh, PR #1169).
    Reading it here and removing it by pathname would be two operations with a window between them, so
    the identity test and the removal happen together inside cards.release_run_lock()'s gate
    (CodeRabbit, PR #1514)."""
    cards.release_run_lock(PREP_LOCK, PREP_HELD)


def read_prep_lock():
    """The lock's text, its record and its age in hours, all from ONE open file.

    Reading the file and then asking os.path.getmtime() for its time by PATH is two operations, and
    the holder may finish between them: getmtime then raises FileNotFoundError, which is not caught
    here, so this script would exit non-zero and take the rest of update.bat's chain down with it --
    the very failure the exit-0 rule in take_prep_lock() exists to avoid (Devin, PR #1514).  One
    open file answers both questions of the same bytes, and a file already gone at open() is simply
    an unheld lock.  Returns (None, {}, 0.0) when there is no lock to read.
    """
    try:
        with open(PREP_LOCK, encoding="utf-8", errors="replace") as f:
            text = f.read()
            age_h = (time.time() - os.fstat(f.fileno()).st_mtime) / 3600
    except OSError:
        return None, {}, 0.0
    try:
        held = json.loads(text)
    except ValueError:
        return text, {}, age_h          # an unreadable lock: judged stale, replaced under the gate
    # "[]" and "5" are valid JSON and have no .get(): held.get() would raise AttributeError, and an
    # unhandled error here exits non-zero and stops update.bat's chain, which is what the exit-0 rule
    # below exists to prevent.  Anything that is not an object is a malformed lock (CodeRabbit, PR #1514).
    return text, held if isinstance(held, dict) else {}, age_h


def take_prep_lock():
    """Take PREP_LOCK, waiting for a live copy on this computer, or name who holds it and return False.

    Judged as digest_run.py judges its own (its section 1): Google Drive syncs this archive between
    computers, so a pid in another computer's lock means nothing here and that lock is respected until
    it is older than PREP_LOCK_FOREIGN_HOURS; this computer's is cleared as soon as its process is gone.
    The swap goes through cards.take_run_lock(), whose OS gate replaces the file only while it still
    holds exactly the text judged stale, so two copies starting in the same second cannot both come
    away with it -- and when that gate refuses, this waits and looks again rather than giving up.

    It WAITS for a live copy on this computer rather than returning at once, because simply skipping
    loses work: update.bat files PDFs before it runs this script, and the copy already going listed
    the archive before those arrived, so nothing would index them and they would reach neither the
    text, the context nor the digest queue until some later run (Devin, PR #1514).  A scan is a couple
    of minutes, so PREP_LOCK_WAIT_SECONDS is generous; past it this gives up and says so, which keeps
    arrivals.py running.  A lock from another computer is not waited for: there is no way to know from
    here when that run will end.
    """
    deadline = time.time() + PREP_LOCK_WAIT_SECONDS
    waiting = False
    while True:
        judged, held, age_h = read_prep_lock()
        if judged is None:
            taken = cards.take_run_lock(PREP_LOCK, PREP_HELD, None)
        else:
            other = held.get("host", PREP_HELD["host"]) != PREP_HELD["host"]
            if other and age_h < PREP_LOCK_FOREIGN_HOURS:
                print("digest_prep: a run on %s (started %s) holds %s; leaving the caches alone"
                      % (held.get("host"), held.get("started"), PREP_LOCK))
                return False
            if not other and held.get("pid") and cards.pid_alive(held["pid"]):
                if time.time() >= deadline:
                    print("digest_prep: another copy (pid %s, started %s) is still going after %d s; "
                          "leaving the caches alone" % (held["pid"], held.get("started"),
                                                        PREP_LOCK_WAIT_SECONDS))
                    return False
                if not waiting:
                    print("digest_prep: another copy (pid %s, started %s) is going; waiting up to %d s "
                          "for it, so that anything filed since its scan is not left unindexed"
                          % (held["pid"], held.get("started"), PREP_LOCK_WAIT_SECONDS))
                    waiting = True
                time.sleep(PREP_LOCK_POLL_SECONDS)
                continue
            print("digest_prep: cleared a stale lock (%s, pid %s, started %s)"
                  % (held.get("host", PREP_HELD["host"]), held.get("pid"), held.get("started")))
            taken = cards.take_run_lock(PREP_LOCK, PREP_HELD, judged)
        if taken:
            return True
        if time.time() >= deadline:       # the gate kept refusing: another copy took it each time
            print("digest_prep: could not take %s; leaving the caches alone" % PREP_LOCK)
            return False
        time.sleep(PREP_LOCK_POLL_SECONDS)


def write_json(path, data, **kw):
    """Write the file beside `path` and swap it in, so a reader never sees half of it.

    json.dump straight into open(path, "w") truncates the file before a word is written, so a copy
    killed mid-write leaves an unreadable cache -- and the NEXT run reads pdf_hashes.json with a bare
    json.load, so this script cannot repair its own damage and a person has to.  digest_run.py's
    save_log() and fetch_pmc.py's take the same precaution for the same reason.
    """
    tmp = path + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(data, f, **kw)
    os.replace(tmp, path)


if not take_prep_lock():
    # Exit 0, NEVER non-zero: this script runs inside update.bat's && chain, so a non-zero exit here
    # takes its successors down with it -- on 2027-01-01 a KeyError in build.py silenced arrivals.py
    # exactly that way, and nothing said what had arrived.  Skipping is safe: the copy that holds the
    # lock is rewriting these same files anyway.
    sys.exit(0)
atexit.register(release_prep_lock)


AAM = re.compile(r"PMID_(\d+)_aam$")  # authors' accepted manuscript, filed by unpaywall_fetch.py (2026-10-28)


def stem_keys(stem):
    """Identifiers a works.json record can match a PDF stem by."""
    m = AAM.match(stem)
    if m:
        return ("pmid", m.group(1))  # the manuscript is the same work as PMID_n
    if stem.startswith("PMID_"):
        return ("pmid", stem[5:])
    if stem.startswith("DOI_"):
        return ("doi", stem[4:])
    return (None, None)


def norm_doi(d):
    return re.sub(r"[^a-z0-9]", "_", (d or "").lower())


works = json.load(open(os.path.join(HERE, "works.json"), encoding="utf-8"))
by_pmid, by_doi = {}, {}
for w in works:
    for r in w.get("records", []):
        pm = (r.get("res") or {}).get("pmid") or r.get("pmid") or (r.get("pm") or {}).get("pmid")
        doi = (r.get("res") or {}).get("doi") or r.get("doi") or (r.get("pm") or {}).get("doi")
        if pm:
            by_pmid.setdefault(str(pm), []).append(r)
        if doi:
            by_doi.setdefault(norm_doi(doi), []).append(r)

# Non-journal documents (labels, FDA reviews, guidelines, posters): NJ_<group>_... files, listed by group in
# nonjournal_manifest.json; the work for a group has key "g:<group>" or "t:<group>".
NJ_MAN = json.load(open(os.path.join(HERE, "nonjournal_manifest.json"), encoding="utf-8")) \
    if os.path.exists(os.path.join(HERE, "nonjournal_manifest.json")) else {}
nj_group = {e["file"][:-4]: g for g, es in NJ_MAN.items() for e in es}
nj_meta = {e["file"][:-4]: e for es in NJ_MAN.values() for e in es}
by_key = {w.get("key"): w for w in works}


def nj_records(stem):
    g = nj_group.get(stem)
    if not g:
        return []
    w = by_key.get("g:" + g) or by_key.get("t:" + g) or by_key.get("t:" + g.replace("-", ":", 1))
    if not w:
        return []
    return [{"locations": w.get("locations", []), "drugs": w.get("drugs", []),
             "used_for": w.get("used_for"), "notes": w.get("notes"), "citation_text": w.get("citation_text"),
             "pm": {"title": w.get("title"), "first_author": w.get("first_author"), "year": w.get("year")}}]


def sha256(path):
    # Through pdf_cache.py, like the page count and form feeds below: an archived PDF whose size and modification
    # time have not changed is not read again, so the archive can be Online only in Google Drive (2026-12-16).
    return pdf_cache.sha256(path)


def digest_state(written, pdf, known):
    """"stale" when the card predates the paper, else "done".

    Two tests, because either can be the only evidence: the card older than the FILE, and the card older than
    the recorded content change.  A PDF verified as another copy of the same article (same extracted text)
    carries `content_mtime`, the date its content really dates from, and is judged on that instead of on the
    replacement's modification time -- otherwise the file test alone would keep it stale for ever, since a
    replacement always bumps the modification time and later runs never re-extract (Devin and CodeRabbit on
    PR #1466, both right: the first version of this fix changed only `content_changed` and so did nothing).
    """
    content_at = known.get("content_mtime", os.path.getmtime(pdf))
    return "stale" if written < content_at or written < known["content_changed"] else "done"


def pdf_pages(pdf):
    """The PDF's own page reader, or None when pypdf is missing or cannot read it."""
    if pypdf is None:
        return None
    try:
        return pypdf.PdfReader(pdf).pages
    except Exception:
        return None


def pdf_page_count(pdf):
    """The PDF's own page count (pypdf), remembered by pdf_cache.py; None when pypdf cannot read it."""
    def count(p):
        pages = pdf_pages(p)
        return len(pages) if pages is not None else None
    return pdf_cache.remembered(pdf, "pages", count)


def pdf_form_feeds(pdf):
    """The number of form feeds inside each page's own text, remembered by pdf_cache.py; None when pypdf cannot
    read the file.  Asked for only when pdftotext's chunks and the page count differ."""
    def feeds(p):
        pages = pdf_pages(p)
        if pages is None:
            return None
        out = []
        for page in pages:
            try:
                out.append((page.extract_text() or "").count("\f"))
            except Exception:
                out.append(0)
        return out
    return pdf_cache.remembered(pdf, "form_feeds", feeds)



# PDF hashes: {stem: {"sha256": ..., "changed": epoch seconds when these bytes were first seen, "content_changed":
# the same for the last change that was not an OCR rewrite}}. Any change re-extracts the text; only a non-OCR
# change makes the digest stale, since ocr_scans.py adds a text layer to the same pages (it logs SHA-256 before
# and after, and keeps the modification time for exactly this reason). A PDF with no record yet is recorded with
# its modification time, so the first run marks nothing stale.
HASHES = os.path.join(HERE, "pdf_hashes.json")
hashes = json.load(open(HASHES, encoding="utf-8")) if os.path.exists(HASHES) else {}
OCR_LOG = os.path.join(HERE, "ocr_log.json")
ocr_rewrites = {(e.get("sha_before"), e.get("sha_after"))
                for e in (json.load(open(OCR_LOG, encoding="utf-8")) if os.path.exists(OCR_LOG) else [])}
reextracted, changed, recopied = [], [], []


# card_truncated() and TRUNCATION_HEADINGS live in cards.py, so that digest_run.py can test a card the
# moment a model writes it (2026-12-02); this script works at import and so cannot be imported.
from cards import card_author, card_truncated, card_unfinished, TRUNCATION_HEADINGS   # noqa: E402


def card_write_times():
    """When each card was last WRITTEN, for the staleness test (2026-10-29).

    The cards are in a git worktree now, and git does not store modification times: a card's file mtime is
    whenever git last checked it out, not when it was authored, so comparing it with the PDF's would call an old
    card current after any checkout.  A committed card's time is the commit date of its last change, from one
    `git log` pass (newest first, the first date seen per path).  A card with uncommitted changes (a run
    writing, or one that crashed before committing) keeps its file mtime, which is then the true write time.
    """
    times, cur = {}, None
    log = cards.git("log", "--format=%x01%ct", "--name-only", "--", "papers/digests").stdout
    for line in log.splitlines():
        if line.startswith("\x01"):
            cur = int(line[1:])
        elif line.strip().endswith(".md") and cur is not None:
            times.setdefault(os.path.basename(line.strip())[:-3], cur)
    dirty = {os.path.basename(l[3:].strip().strip('"'))[:-3]
             for l in cards.git("status", "--porcelain", "--", "papers/digests").stdout.splitlines()
             if l.strip().endswith(".md")}
    return times, dirty


card_times, cards_dirty = card_write_times()
manifest = []
for fn in sorted(os.listdir(ARCH)):
    if not fn.lower().endswith(".pdf"):
        continue
    stem = fn[:-4]
    pdf = os.path.join(ARCH, fn)
    txt = os.path.join(TEXT, stem + ".txt")
    digest_sha = sha256(pdf)
    known = hashes.get(stem)
    unrecorded = known is None
    if unrecorded:
        first_seen = os.path.getmtime(pdf)
        hashes[stem] = known = {"sha256": digest_sha, "changed": first_seen, "content_changed": first_seen}
    elif known["sha256"] != digest_sha:
        now = time.time()
        known["previous"] = {"sha256": known["sha256"], "content_changed": known["content_changed"]}
        known.pop("content_mtime", None)     # a change dates the content from the new file until proved a copy
        if (known["sha256"], digest_sha) not in ocr_rewrites:
            known["content_changed"] = now
            changed.append(stem)
        known.update(sha256=digest_sha, changed=now)
    elif ("previous" in known and (known["previous"]["sha256"], digest_sha) in ocr_rewrites
          and known["content_changed"] != known["previous"]["content_changed"]):
        # ocr_scans.py writes its log only when it finishes, so a run during OCR sees the change first: once the
        # log records the pair, it was an OCR rewrite after all and the digest is not stale.
        known["content_changed"] = known["previous"]["content_changed"]
    # A PDF seen for the first time is always re-extracted: a text file of unknown origin is not trusted (on the
    # first run, two text files held an erratum and a supplement in place of the articles now archived).
    if (unrecorded or not os.path.exists(txt) or os.path.getmtime(txt) < os.path.getmtime(pdf)
            or os.path.getmtime(txt) < known["changed"]):
        before = open(txt, "rb").read() if os.path.exists(txt) else None
        # The text says something about the PREVIOUS file only if it was extracted before this PDF arrived: a
        # run that wrote text and then died before saving pdf_hashes.json leaves text from the NEW PDF, which
        # would compare equal with itself and prove nothing (CodeRabbit on PR #1466).
        from_previous = before is not None and os.path.getmtime(txt) < os.path.getmtime(pdf)
        # pdftotext gets ANSI-code-page args; archive names are ASCII, so direct paths are safe here
        extraction = subprocess.run([PDFTOTEXT, "-layout", "-enc", "UTF-8", pdf, txt], capture_output=True)
        after = open(txt, "rb").read() if os.path.exists(txt) else None
        if before is not None and before != after:
            reextracted.append(stem)
        elif from_previous and stem in changed and extraction.returncode == 0:
            # The bytes moved and the words did not: another copy of the same article -- a re-save, a proxy
            # stamp, a publisher's re-compression. A card is written from the TEXT, so it has NOT gone stale,
            # and flagging it only sends a person to re-read a paper that has not changed (2026-12-27, after
            # two teicoplanin cards were flagged by a replaced copy). Roll the stamp back, as the OCR branch
            # above does; "stem in changed" is what guarantees known["previous"] was just written. Only on a
            # successful extraction: a pdftotext that failed leaves the old text in place, which would read
            # as "unchanged" when in truth nothing was read at all.  The LIMIT of this test: it compares
            # words, so a replacement that changes only a figure, a plot line or an image-only table reads as
            # the same paper and the card is left alone, although a card may cite a number read off a rendered
            # page (Devin on PR #1466).  Accepted: in this archive a replacement is a re-download, an erratum
            # is filed as its own _erratum file, and copy_equivalent() recycles a differently stamped copy
            # rather than filing it over the original.  A figure-level check would mean rendering every page.
            known["content_changed"] = known["previous"]["content_changed"]
            known["content_mtime"] = known["content_changed"]   # judged on this, not on the replacement's time
            changed.remove(stem)
            recopied.append(stem)
    text = open(txt, encoding="utf-8", errors="replace").read() if os.path.exists(txt) else ""
    chunks = text.count("\f") + (1 if text and not text.endswith("\f") else 0)
    page_count = pdf_page_count(pdf)
    pages = page_count if page_count is not None else chunks
    form_feeds = pdf_form_feeds(pdf) if page_count is not None and chunks != pages else None
    chunk_page = [i + 1 for i, inner in enumerate(form_feeds) for _ in range(inner + 1)] if form_feeds else None
    if chunk_page is not None and len(chunk_page) != chunks:
        chunk_page = None   # embedded form feeds do not explain the difference: render the pages instead
    letters = len(re.findall(r"[A-Za-z]", text))
    kind, key = stem_keys(stem)
    recs = by_pmid.get(key, []) if kind == "pmid" else by_doi.get(norm_doi(key), []) if kind == "doi" \
        else nj_records(stem) if stem.startswith("NJ_") else []
    locs, drugs, used = [], [], []
    for r in recs:
        locs += [l for l in r.get("locations", []) if l not in locs]
        drugs += [d for d in r.get("drugs", []) if d not in drugs]
        if r.get("used_for") and r["used_for"] not in used:
            used.append(r["used_for"])
    pm = next((r.get("pm") for r in recs if r.get("pm")), None) or {}
    ctx = {
        "stem": stem,
        "pdf": pdf,
        "sha256": digest_sha,
        "text": txt,
        "pages": pages,                # the PDF's own page count (pypdf), not the number of form-feed chunks
        "text_chunks": chunks if chunks != pages else None,
        "chunk_page": chunk_page,      # PDF page of each text chunk, when the two counts differ
        "scan": letters < 500 * max(pages, 1) * 0.2,  # almost no text layer -> read page images instead
        "pubmed": pm,
        "citation_text": [r.get("citation_text") for r in recs if r.get("citation_text")],
        "drugs": drugs,
        "used_for": used,
        "locations": locs,
        "notes": [r.get("notes") for r in recs if r.get("notes")],
        "cited_in_repo": bool(recs),
        "nonjournal": nj_meta.get(stem),   # source URL, application number, date, kind, note (NJ_ files only)
    }
    json.dump(ctx, open(os.path.join(CTX, stem + ".json"), "w", encoding="utf-8"), indent=1, ensure_ascii=False)
    dig = os.path.join(CARDS, stem + ".md")
    state = "missing"
    # An UNATTENDED card cut off in its body is re-queued too (CodeRabbit, PR #1173): one the runner could not
    # move aside, and the two on master that stopped mid-body (PMID_11719729, PMID_28819726).  A hand-written
    # card keeps the narrow test, since it may follow an older template.
    if os.path.exists(dig) and (card_truncated(dig)
                                or (card_unfinished(dig) and not card_author(dig)[1])):
        state = "truncated"
    elif os.path.exists(dig):
        # git's record of when the card was written, not the checkout's file time (card_write_times())
        written = card_times.get(stem) if stem in card_times and stem not in cards_dirty else os.path.getmtime(dig)
        state = digest_state(written, pdf, known)
    manifest.append({"stem": stem, "drugs": drugs, "pages": pages, "text_chunks": ctx["text_chunks"],
                     "scan": ctx["scan"], "edition": "accepted_manuscript" if AAM.match(stem) else "published",
                     "cited": bool(recs), "digest": state,
                     "title": pm.get("title"), "first_author": pm.get("first_author"), "year": pm.get("year")})

write_json(os.path.join(HERE, "digest_manifest.json"), manifest, indent=1, ensure_ascii=False)
write_json(HASHES, hashes, indent=1, sort_keys=True)
done = sum(m["digest"] == "done" for m in manifest)
todo = [m for m in manifest if m["digest"] != "done"]
aams = [m for m in manifest if m["edition"] == "accepted_manuscript"]
by_stem = {m["stem"]: m for m in manifest}
with open(os.path.join(DIG, "STATUS.md"), "w", encoding="utf-8") as f:
    f.write("# Digest status\n\nGenerated by `_build/digest_prep.py` (run by `update.bat`). "
            f"{done} of {len(manifest)} archived PDFs have a digest.\n\n")
    if any(m["edition"] == "published" for m in todo):
        f.write("## Needing a digest\n\n| File | State | First author | Year | Drugs | Scan |\n|---|---|---|---|---|---|\n")
        for m in todo:
            if m["edition"] == "published":
                f.write(f"| {m['stem']} | {m['digest']} | {m['first_author'] or ''} | {m['year'] or ''} | "
                        f"{', '.join(m['drugs'])} | {'yes' if m['scan'] else ''} |\n")
    # Accepted manuscripts (2026-10-28): "needs a digest" and "needs the published PDF" are two facts about one work,
    # so they get their own table; see digests/README.md for how such a card cites pages (PDF pages only).
    if aams:
        f.write("\n## Accepted manuscripts\n\nAuthors' accepted manuscripts filed by `_build/unpaywall_fetch.py` as "
                "`PMID_n_aam.pdf`. The work stays *To download* until the publisher's PDF is archived as `PMID_n.pdf`; "
                "both files are kept.\n\n| File | Digest | Published PDF | First author | Year | Drugs |\n"
                "|---|---|---|---|---|---|\n")
        for m in aams:
            pub = by_stem.get(m["stem"][:-4])
            f.write(f"| {m['stem']} | {m['digest']} | {'archived' if pub else 'not yet'} | {m['first_author'] or ''} | "
                    f"{m['year'] or ''} | {', '.join(m['drugs'])} |\n")
    # The transition where a proof correction could slip past: a manuscript was digested, then the published PDF
    # arrived. Listed until the published file has its own current digest.
    recheck = [m for m in aams if m["digest"] != "missing" and m["stem"][:-4] in by_stem
               and by_stem[m["stem"][:-4]]["digest"] != "done"]
    if recheck:
        f.write("\n## Published version arrived, accepted-manuscript digest to re-check\n\nThe publisher's PDF is now "
                "archived for these works. Re-walk the manuscript digest's numbers (those an implemented model pins "
                "first) against the published PDF and write its digest; the entry clears when `PMID_n.md` is current."
                "\n\n| Published | Manuscript digest | Published digest |\n|---|---|---|\n")
        for m in recheck:
            p = by_stem[m["stem"][:-4]]
            f.write(f"| {p['stem']} | {m['stem']}.md ({m['digest']}) | {p['digest']} |\n")
    # file_supplements.py (run first by update.bat) leaves here what it could not place (2026-10-27)
    wp = os.path.join(HERE, "supplements_waiting.json")
    waiting = json.load(open(wp, encoding="utf-8")) if os.path.exists(wp) else []
    if waiting:
        f.write("\n## Supplements waiting\n\nSupplementary files in Downloads that `_build/file_supplements.py` could "
                "not match to a reference. To file one, add `{\"sha256\", \"size\", \"parent\": \"PMID_n\", \"note\"}` "
                "to `_build/supplement_map.json`; to silence one, `{\"sha256\", \"size\", \"ignore\": true}`.\n\n"
                "| File | Size | Why | First line | sha256 |\n|---|---|---|---|---|\n")
        for w in waiting:
            fl = (w.get("first_line") or "").replace("|", "/")[:110]
            f.write(f"| {os.path.basename(w['file'])} | {w['size']} | {w['why']} | {fl} | {w['sha256'][:16]} |\n")
    split = [m for m in manifest if m["text_chunks"] is not None]
    if split:
        f.write("\n## Text chunks that are not PDF pages\n\nIn these files the text layer's form-feed chunks do "
                "not match the PDF's pages, so chunk N is not PDF page N. Use `chunk_page` in "
                "`_build/context/<stem>.json`, or render the page.\n\n| File | PDF pages | Text chunks | Digest |\n"
                "|---|---|---|---|\n")
        for m in split:
            f.write(f"| {m['stem']} | {m['pages']} | {m['text_chunks']} | {m['digest']} |\n")

# Machine-readability check (adversarial review 2026-10-14, section E): every card's frontmatter and fenced yaml
# blocks must parse, each card needs a yaml parameters block, and `verification:` must be one of the four fixed
# values. Needs PyYAML (C:\Python314 has it); without it the check is reported as skipped.
VERDICTS = {"matches", "discrepancy", "partly-verified", "not-applicable"}
REQUIRED_HEADINGS = ["Study", "Model and parameters", "Pharmacodynamics and end points", "Covariates",
                     "Caveats", "Used by stanpumpR", "Verification against stanpumpR"]
problems = []
cards = []   # (card file, frontmatter) for REVIEW.md
try:
    import yaml
except ImportError:
    yaml = None
if yaml:
    for fn in sorted(os.listdir(CARDS)):
        if not fn.endswith(".md") or fn in ("README.md", "STATUS.md", "REVIEW.md"):
            continue
        card = open(os.path.join(CARDS, fn), encoding="utf-8", errors="replace").read()  # as card_truncated() reads it: a card cut off mid-character must not stop the run before REVIEW.md (PR 1094)
        fm_match = re.match(r"---\n(.*?)\n---\n", card, re.S)
        try:
            fm = yaml.safe_load(fm_match.group(1)) if fm_match else None
            if not isinstance(fm, dict):
                problems.append((fn, "no frontmatter"))
            else:
                if fm.get("verification") not in VERDICTS:
                    problems.append((fn, f"verification is {fm.get('verification')!r}"))
                # an accepted manuscript's card must say so, and only such a card may (2026-10-28)
                if AAM.match(fn[:-3]) and fm.get("edition") != "accepted_manuscript":
                    problems.append((fn, "an _aam card needs `edition: accepted_manuscript`"))
                elif not AAM.match(fn[:-3]) and fm.get("edition") == "accepted_manuscript":
                    problems.append((fn, "`edition: accepted_manuscript` on a card that is not an _aam file"))
                oq = fm.get("open_questions")
                if oq is not None and not (isinstance(oq, list) and all(isinstance(q, str) for q in oq)):
                    problems.append((fn, "`open_questions` must be a list of strings"))
                if fm.get("reviewed") is not None and not re.match(r"\d{4}-\d{2}-\d{2}", str(fm["reviewed"])):
                    problems.append((fn, "`reviewed` must start with a date, YYYY-MM-DD"))
                cards.append((fn, fm))
        except yaml.YAMLError as e:
            problems.append((fn, "frontmatter: " + str(e).splitlines()[0]))
        # A card cut off mid-write still parses, so also require every template heading (2026-10-27).
        missing = [h for h in REQUIRED_HEADINGS if not re.search(r"^## " + re.escape(h) + r"\b", card, re.M)]
        if missing:
            problems.append((fn, "missing sections: " + ", ".join(missing)))
        blocks = re.findall(r"```yaml\n(.*?)```", card, re.S)
        if not blocks:
            problems.append((fn, "no yaml parameters block"))
        for b in blocks:
            try:
                yaml.safe_load(b)
            except yaml.YAMLError as e:
                problems.append((fn, "yaml block: " + str(e).splitlines()[0]))
with open(os.path.join(DIG, "STATUS.md"), "a", encoding="utf-8") as f:
    if yaml is None:
        f.write("\n## Card format\n\nNot checked: PyYAML is not installed (`python -m pip install pyyaml`).\n")
    elif problems:
        f.write("\n## Card format problems\n\n| Card | Problem |\n|---|---|\n")
        for fn, why in problems:
            f.write(f"| {fn} | {why} |\n")
    else:
        f.write("\n## Card format\n\nEvery card's frontmatter and yaml blocks parse.\n")
# Review queue (2026-10-28): what a person still has to look at after the digests are written, above all after the
# unattended runs of digest_run.py.  A question is closed by revising its card (drop it from `open_questions`, record
# the answer under Verification, add `revised:`); a card is closed by `reviewed: YYYY-MM-DD (who)`, which neither the
# session that wrote it nor an unattended run may write (digests/README.md).
if yaml:
    def unattended(fm):
        return "unattended" in str(fm.get("digest_by") or "")

    KINDS = [("[decision]", "Only Shafer can settle (a dose basis or modelling choice the source leaves open)"),
             ("[source]", "Another paper or the full text would settle it"),
             ("[check]", "Re-reading this PDF's rendered page would settle it"),
             ("", "Not classified")]
    questions = [(fn, str(q)) for fn, fm in cards for q in (fm.get("open_questions") or [])]
    pending = [(fn, fm) for fn, fm in cards if unattended(fm) and not fm.get("reviewed")]
    older = [(fn, fm) for fn, fm in cards if not unattended(fm) and not fm.get("reviewed")
             and fm.get("verification") in ("discrepancy", "partly-verified")]
    with open(os.path.join(DIG, "REVIEW.md"), "w", encoding="utf-8") as f:
        f.write("# Digest review queue\n\nGenerated by `_build/digest_prep.py`. Close a question by revising its card "
                "(remove it from `open_questions`, record the answer under *Verification against stanpumpR*, add a "
                "`revised:` line); close a card with `reviewed: YYYY-MM-DD (who)`, which the session that wrote the card "
                "and the unattended runs never write.\n\n"
                f"Open questions: {len(questions)} · unattended cards not yet reviewed: {len(pending)} · earlier "
                f"discrepancy/partly-verified cards not marked reviewed: {len(older)}\n")
        f.write("\n## Open questions\n")
        for tag, what in KINDS:
            sub = [(fn, q) for fn, q in questions
                   if (q.lstrip().lower().startswith(tag) if tag else not re.match(r"\s*\[(decision|source|check)\]", q, re.I))]
            if sub:
                f.write(f"\n### {tag or 'Other'} {what} ({len(sub)})\n\n| Card | Question |\n|---|---|\n")
                for fn, q in sub:
                    f.write(f"| {fn[:-3]} | {q.replace('|', '/')} |\n")
        if not questions:
            f.write("\nNone.\n")
        f.write("\n## Unattended cards not yet reviewed, every verdict\n\nA wrong `matches` is silent: it tells later "
                "sessions a number was checked when it was not, so these are listed whatever their verdict.\n\n"
                "| Card | Verdict | Open questions | Source read | Digest by |\n|---|---|---|---|---|\n")
        for fn, fm in pending:
            f.write(f"| {fn[:-3]} | {fm.get('verification')} | {len(fm.get('open_questions') or [])} | "
                    f"{str(fm.get('source_read') or '').replace('|', '/')[:60]} | {fm.get('digest_by')} |\n")
        f.write("\n## Earlier cards with a discrepancy or partial verification, not marked reviewed\n\n"
                "| Card | Verdict | Checked against |\n|---|---|---|\n")
        for fn, fm in older:
            f.write(f"| {fn[:-3]} | {fm.get('verification')} | {fm.get('checked_against') or ''} |\n")
    with open(os.path.join(DIG, "STATUS.md"), "a", encoding="utf-8") as f:
        f.write(f"\n## Review queue\n\nSee `REVIEW.md`: {len(questions)} open questions, {len(pending)} unattended cards "
                f"not yet reviewed, {len(older)} earlier discrepancy/partly-verified cards.\n")
print(f"digests: {done} done, {len(todo)} needed (see digests\\STATUS.md)")
if pypdf is None:
    print("pypdf is not installed: page counts fall back to form-feed chunks (python -m pip install pypdf)")
if changed:
    print(f"PDFs whose content changed since last run: {', '.join(changed)}")
if reextracted:
    print(f"text files whose content changed on re-extraction: {', '.join(reextracted)}")
if recopied:
    print(f"replaced by another copy of the same article, text identical, previous change date kept: {', '.join(recopied)}")
if problems:
    print(f"card format problems: {len(problems)} (see digests\\STATUS.md)")
