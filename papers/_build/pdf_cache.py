"""What the pipeline has already read from each archived file, keyed by the file's size and modification time.

The archive lives on Google Drive in stream mode.  Drive keeps a local copy of every file that is READ, and until
2026-12-16 four scripts read every archived file on every run of update.bat (file_supplements.py and
file_downloads.py hashed them all, digest_prep.py hashed them and opened each with pypdf for its page count,
ocr_scans.py ran pdftotext over each to find the scans).  So the whole archive, 10.6 GB, sat in Drive's cache on C:
however the folder was set, and setting it to "Online only" would only have made the next run download it again.
Shafer, 2026-12-16, with C: nearly full: "Can we move processed manuscripts entirely to my Google Drive?"

Now each of those reads goes through here.  A file whose size and modification time match what was recorded is not
opened: its SHA-256, page count, per-page letters and per-page form feeds come from `_build/pdf_stat_cache.json`.
Only new or changed files are read, which is what lets the folder be Online only.

The key is (size, modification time in milliseconds).  A rewrite that keeps both is the one way to fool it, and
the pipeline has exactly one writer that keeps the modification time: ocr_scans.py, which restores it after adding a
text layer so that digests written from the page images are not reported stale.  OCR changes the size, but
ocr_scans.py also calls forget() on every file it replaces, so the guarantee does not rest on that.

Entries are keyed by file NAME (the archive is flat), and an entry whose stat no longer matches is simply replaced.
save() merges with what is on disk and replaces the file atomically, so two scripts saving one after the other keep
both sets of entries; a lost entry only costs one re-read, never a wrong answer.
"""
import atexit, hashlib, json, os, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
CACHE = os.path.join(HERE, "pdf_stat_cache.json")

_entries = None
_dirty = set()
_forgotten = set()
reads = 0          # files actually opened this run
known = set()      # archived files asked about this run
opened = set()     # archived files this run had to read


def _load():
    global _entries
    if _entries is None:
        try:
            with open(CACHE, encoding="utf-8") as f:
                _entries = json.load(f)
        except (OSError, ValueError):
            _entries = {}
    return _entries


def _stamp(path):
    st = os.stat(path)
    return st.st_size, st.st_mtime_ns // 1_000_000


ARCH = os.path.normcase(os.path.dirname(HERE))


def _archived(path):
    """Only files in the archive itself are remembered: entries are keyed by name, and a download in Downloads may
    carry the very name of the archived file it duplicates."""
    return os.path.normcase(os.path.dirname(os.path.abspath(path))) == ARCH


def _entry(path):
    """This file's record, emptied first if the file has changed since it was written.  A file outside the archive
    gets a scratch record that is never saved."""
    if not _archived(path):
        return None, {}
    entries = _load()
    name = os.path.basename(path)
    size, mtime = _stamp(path)
    e = entries.get(name)
    if not e or e.get("size") != size or e.get("mtime_ms") != mtime:
        e = entries[name] = {"size": size, "mtime_ms": mtime}
        _dirty.add(name)
    known.add(name)
    return name, e


def _hash(path):
    global reads
    reads += 1
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def sha256(path):
    """The file's SHA-256, read only if the file is new or changed."""
    name, e = _entry(path)
    if "sha256" not in e:
        e["sha256"] = _hash(path)
        if name:
            _dirty.add(name)
            opened.add(name)
    return e["sha256"]


def remembered(path, key, compute):
    """A value derived from the file (`compute(path)`), computed only if the file is new or changed.
    `compute` may return None (a failure), which is NOT remembered, so the next run tries again."""
    name, e = _entry(path)
    if key not in e:
        value = compute(path)
        if value is None:
            return None
        e[key] = value
        if name:
            _dirty.add(name)
            opened.add(name)
    return e[key]


def forget(path):
    """Drop what is known about a file the caller has just rewritten."""
    name = os.path.basename(path)
    _load().pop(name, None)
    _dirty.discard(name)
    _forgotten.add(name)


def save():
    if not _dirty and not _forgotten:
        return
    entries = _load()
    try:
        with open(CACHE, encoding="utf-8") as f:
            on_disk = json.load(f)
    except (OSError, ValueError):
        on_disk = {}
    for name in _forgotten:
        on_disk.pop(name, None)
    for name in _dirty:
        if name in entries:
            on_disk[name] = entries[name]
    fd, tmp = tempfile.mkstemp(dir=HERE, prefix="pdf_stat_cache.", suffix=".tmp")
    with os.fdopen(fd, "w", encoding="utf-8") as f:
        json.dump(on_disk, f, indent=0, sort_keys=True)
    os.replace(tmp, CACHE)
    _dirty.clear()
    _forgotten.clear()


# Saved however the script ends (a sys.exit() included), so a caller cannot forget to; a run that is killed loses
# only this run's new entries, which the next run reads again.
atexit.register(save)


@atexit.register
def _report():
    if known:
        print("pdf_cache: %d archived file(s) looked at, %d read (new or changed); the rest were already known"
              % (len(known), len(opened)), flush=True)
