"""Stamp every recorded PDF with the date its content really dates from, before the archive moves.

    python prestamp_content_mtime.py [--apply]

Why this exists.  digest_prep.py decides staleness with

    content_at = known.get("content_mtime", os.path.getmtime(pdf))
    state = "stale" if written < content_at or written < known["content_changed"] else "done"

so where a stem carries no `content_mtime` the test reads the FILE's modification time.  Copying the
archive to another Google account resets those times, which would make `written < content_at` true for
every card at once: about 5,700 digests reported stale in one run, none of them really stale, because
not one byte of any paper changed.

`content_mtime` was added on 2026-12-27 (PR #1466) for a narrower case, a PDF replaced by another copy
of the same article.  Its meaning is general: the date this content really dates from.  For a file that
has never been replaced that date is `content_changed`, which is what this writes.  The two clauses of
the test then coincide and staleness becomes purely a question of the CONTENT, which is what it is meant
to be, and the move becomes invisible to it.

It is deliberately not a no-op dressed as one: a stem whose bytes later change takes the ordinary
changed branch, which pops `content_mtime` again, so nothing here can hide a real change.

Run with no argument to see what it would do.  Run with --apply to write.  Exits non-zero if the
records cannot be read, so a run that stamped nothing cannot pass for one that stamped everything.
"""
import json
import os
import sys
import tempfile

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
ARCH = os.path.dirname(HERE)
HASHES = os.path.join(HERE, "pdf_hashes.json")


def main(apply_it):
    if not os.path.exists(HASHES):
        sys.exit("FAIL: %s is not there; run digest_prep.py first" % HASHES)
    with open(HASHES, encoding="utf-8") as f:
        hashes = json.load(f)

    stamped = already = nofile = nodate = 0
    for stem, rec in hashes.items():
        if not isinstance(rec, dict):
            continue
        if "content_mtime" in rec:
            already += 1
            continue
        when = rec.get("content_changed")
        if not isinstance(when, (int, float)):
            nodate += 1
            continue
        # pdf_hashes.json is keyed by the stem WITHOUT the extension; pdf_stat_cache.json keeps the
        # file name.  Reading the wrong one reports the whole archive missing (caught on the dry run).
        if not os.path.exists(os.path.join(ARCH, stem + ".pdf")):
            # Recorded but not in the archive: leave it alone, the move cannot affect it.
            nofile += 1
            continue
        if apply_it:
            rec["content_mtime"] = when
        stamped += 1

    print("  records            : %d" % len(hashes))
    print("  stamped%s     : %d" % (" (would be)" if not apply_it else "            ", stamped))
    print("  already carried one: %d" % already)
    print("  no file in archive : %d" % nofile)
    print("  no content date    : %d" % nodate)

    if not apply_it:
        print("\n  nothing written.  Re-run with --apply to write.")
        return

    fd, tmp = tempfile.mkstemp(dir=HERE, suffix=".tmp")
    with os.fdopen(fd, "w", encoding="utf-8") as f:
        json.dump(hashes, f, indent=1, sort_keys=True)
    os.replace(tmp, HASHES)
    print("\n  written to %s" % os.path.basename(HASHES))


if __name__ == "__main__":
    main("--apply" in sys.argv[1:])
