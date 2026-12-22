"""Tests for pdf_cache.py, what the pipeline scripts already know about each archived file (2026-12-16).

    python test_pdf_cache.py

pdf_cache.py finds the archive and its cache file from its own location, so each test copies it into a scratch
archive's _build folder and runs it there in a fresh interpreter:

1. A second sha256() of an unchanged archived file does not read it; a file outside the archive is never cached.
2. remembered() keeps a value and does not compute it again; a None (a failure) is not kept.
3. save() writes only archived files, and a change of size is seen: the file is read again and loses what was kept.
4. The blind spot forget() covers: the same size and a restored modification time (ocr_scans.py keeps the time
   when it replaces a file) still read as unchanged, and forget() makes the next call read the file.
5. save() merges with what another process wrote meanwhile rather than overwriting it.
"""
import os
import shutil
import subprocess
import sys
import tempfile
import textwrap

HERE = os.path.dirname(os.path.abspath(__file__))

SCRIPT = textwrap.dedent(r'''
    import hashlib, json, os, sys, time
    sys.path.insert(0, os.path.join(os.getcwd(), "arch", "_build"))
    import pdf_cache as c
    a = os.path.abspath("arch/PMID_1.pdf"); o = os.path.abspath("elsewhere/PMID_1.pdf")

    # 1
    h1 = c.sha256(a); assert c.reads == 1, c.reads
    assert c.sha256(a) == h1 and c.reads == 1, "a second call must not read an unchanged file"
    c.sha256(o); c.sha256(o); assert c.reads == 3, "a file outside the archive is never cached"

    # 2
    n = []
    assert c.remembered(a, "letters", lambda p: n.append(1) or [5]) == [5]
    assert c.remembered(a, "letters", lambda p: n.append(1) or [6]) == [5] and len(n) == 1, "computed again"
    assert c.remembered(a, "pages", lambda p: None) is None
    assert c.remembered(a, "pages", lambda p: 3) == 3, "a failure must not be remembered"
    # A False is an answer, not a failure: file_downloads.py's envelope probe relies on it, or every archived
    # PDF would be opened again on every run.
    assert c.remembered(a, "envelope", lambda p: n.append(1) or False) is False and len(n) == 2
    assert c.remembered(a, "envelope", lambda p: n.append(1) or True) is False and len(n) == 2, "False not kept"

    # 3
    c.save(); d = json.load(open(c.CACHE))
    assert list(d) == ["PMID_1.pdf"] and d["PMID_1.pdf"]["sha256"] == h1, d
    time.sleep(0.05); open(a, "wb").write(b"bbbb")
    assert c.sha256(a) == hashlib.sha256(b"bbbb").hexdigest() and c.reads == 4, "a change of size was missed"
    assert c.remembered(a, "letters", lambda p: [9]) == [9], "a changed file kept its old letters"

    # 4
    st = os.stat(a); open(a, "wb").write(b"cccc"); os.utime(a, ns=(st.st_atime_ns, st.st_mtime_ns))
    assert c.sha256(a) == hashlib.sha256(b"bbbb").hexdigest(), "the blind spot forget() exists for has moved"
    c.forget(a); assert c.sha256(a) == hashlib.sha256(b"cccc").hexdigest(), "forget() did not force a read"

    # 5
    c.save(); d = json.load(open(c.CACHE)); d["PMID_2.pdf"] = {"size": 1, "mtime_ms": 1, "sha256": "x"}
    json.dump(d, open(c.CACHE, "w"))
    open("arch/PMID_3.pdf", "wb").write(b"z"); c.sha256(os.path.abspath("arch/PMID_3.pdf")); c.save()
    d = json.load(open(c.CACHE)); assert set(d) == {"PMID_1.pdf", "PMID_2.pdf", "PMID_3.pdf"}, d
    print("ok")
''')


def main():
    tmp = tempfile.mkdtemp(prefix="pdf_cache_test_")
    try:
        os.makedirs(os.path.join(tmp, "arch", "_build"))
        os.makedirs(os.path.join(tmp, "elsewhere"))
        shutil.copy(os.path.join(HERE, "pdf_cache.py"), os.path.join(tmp, "arch", "_build"))
        for d in ("arch", "elsewhere"):
            with open(os.path.join(tmp, d, "PMID_1.pdf"), "wb") as f:
                f.write(b"aa")
        r = subprocess.run([sys.executable, "-c", SCRIPT], cwd=tmp, capture_output=True, text=True)
        sys.stdout.write(r.stdout)
        sys.stderr.write(r.stderr)
        if r.returncode != 0 or "ok" not in r.stdout:
            print("FAILED")
            sys.exit(1)
        print("all pdf_cache tests pass")
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    main()
