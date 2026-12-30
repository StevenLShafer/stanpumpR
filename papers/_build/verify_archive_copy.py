"""Prove a copied archive is byte-for-byte the archive, and keep the read cache alive across the move.

    python verify_archive_copy.py --baseline         # BEFORE the move: record what is actually here
    python verify_archive_copy.py --sizes            # fast: name, presence and size only
    python verify_archive_copy.py                    # thorough: sha256 of every file
    python verify_archive_copy.py --repair-mtimes    # thorough, and keep pdf_stat_cache.json usable
    python verify_archive_copy.py --limit 25         # a smoke test over the first 25

Why this exists.  Moving stanpumpRPapers to another Google account rewrites every file's modification
time, and pdf_cache.py keys its records on (size, modification time), so every one of the 6,470 entries
would be discarded and the whole 7.7 GB re-read -- undoing the cache added on 2026-12-16 that lets the
archive stay Online only in Drive.

The sha256 of each file is already recorded in pdf_stat_cache.json, so the move can be PROVED clean
rather than assumed clean: recompute each hash and compare.  Where a file's hash still matches, its
bytes survived, and its new modification time can be written into the record instead of the record
being thrown away.  Where a hash does NOT match, nothing is repaired and the file is named: a silent
repair there would paper over exactly the corruption this is looking for.

The hashes are computed here from the file itself, never through pdf_cache.py, so the cache is not
used to verify itself.

Run --baseline FIRST, before the move.  It enumerates the ARCHIVE, not the cache, so it covers every
file in the root -- 6,470 PDFs and also 432 .docx, 40 .tif, 33 .zip and the rest, all supplements --
and the 16 the read cache never covered at all, which include update.bat, digests.bat,
stanpumpr-queue.csv and stanpumpR-references.xlsx.  A cache-driven baseline omitted those, and a copy
that dropped the download queue would have passed both passes in silence.

It also refuses to trust a recorded hash whose (size, modification time) no longer matches the file,
the same check pdf_cache.py makes before trusting its own record: a paper replaced under its own name
since the last read has a stale recorded hash, and a perfect copy of the replacement would fail
against it.  Such a file is hashed now instead.  pdf_stat_cache.json also carries 46 keys for files no
longer in the archive, and those simply do not arise, the baseline being built from what is there.

Exits non-zero if anything is missing or does not match, and prints what it checked, so a run that
checked nothing cannot pass for one that checked everything.
"""
import hashlib
import json
import os
import sys
import tempfile
import time

sys.stdout.reconfigure(encoding="utf-8")
HERE = os.path.dirname(os.path.abspath(__file__))
ARCH = os.path.dirname(HERE)
CACHE = os.path.join(HERE, "pdf_stat_cache.json")
BASELINE = os.path.join(HERE, "move_baseline.json")
CHUNK = 1 << 20


def sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        while True:
            b = f.read(CHUNK)
            if not b:
                break
            h.update(b)
    return h.hexdigest()


def main(argv):
    sizes_only = "--sizes" in argv
    repair = "--repair-mtimes" in argv
    limit = None
    if "--limit" in argv:
        limit = int(argv[argv.index("--limit") + 1])

    if not os.path.exists(CACHE):
        sys.exit("FAIL: %s is not there; nothing to verify against" % CACHE)
    with open(CACHE, encoding="utf-8") as f:
        cache = json.load(f)

    if "--baseline" in argv:
        # Enumerate the ARCHIVE, not the cache.  A paper filed straight into the archive -- as
        # unpaywall_fetch.py does -- has no cache record, so a cache-driven baseline would leave it
        # out, and a copy that dropped it would pass both passes in silence (Devin on PR #1487).
        names = sorted(e.name for e in os.scandir(ARCH) if e.is_file())
        here, reused, rehashed = {}, 0, 0
        for n in names:
            path = os.path.join(ARCH, n)
            st = os.stat(path)
            stamp = st.st_mtime_ns // 1_000_000
            v = cache.get(n)
            # Reuse a recorded hash only on the same (size, modification time) pdf_cache.py itself
            # checks.  A file replaced under its own name since the last read has a STALE recorded
            # hash, and trusting it would fail a perfect copy of the replacement (Devin, same review).
            if (isinstance(v, dict) and v.get("sha256")
                    and v.get("size") == st.st_size and v.get("mtime_ms") == stamp):
                digest = v["sha256"]
                reused += 1
            else:
                digest = sha256(path)
                rehashed += 1
            here[n] = {"size": st.st_size, "sha256": digest, "mtime_ms": stamp}
        if not here:
            sys.exit("FAIL: no file found in %s; refusing to write an empty baseline" % ARCH)
        fd, tmp = tempfile.mkstemp(dir=HERE, suffix=".tmp")
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(here, f, indent=0, sort_keys=True)
        os.replace(tmp, BASELINE)
        print("  %d files in the archive -> %s" % (len(here), os.path.basename(BASELINE)))
        print("    recorded hash reused: %d" % reused)
        print("    hashed now          : %d  (no record, or the record was stale)" % rehashed)
        return 0

    against = cache
    source = "pdf_stat_cache.json (no baseline taken; stale keys will read as MISSING)"
    if os.path.exists(BASELINE):
        with open(BASELINE, encoding="utf-8") as f:
            against = json.load(f)
        source = "move_baseline.json"
    print("  verifying against %s" % source)
    cache = against

    names = sorted(n for n, v in cache.items() if isinstance(v, dict) and v.get("sha256"))
    if limit:
        names = names[:limit]

    missing, wrong_size, wrong_hash, ok, repaired = [], [], [], 0, 0
    verified_stats = {}      # name -> (size, mtime_ms, hash) for what this run hashed and matched
    started = time.time()
    for i, name in enumerate(names, 1):
        path = os.path.join(ARCH, name)
        rec = cache[name]
        if not os.path.exists(path):
            missing.append(name)
            continue
        st = os.stat(path)
        if rec.get("size") is not None and st.st_size != rec["size"]:
            wrong_size.append((name, rec["size"], st.st_size))
            continue
        if not sizes_only:
            got = sha256(path)
            if got != rec["sha256"]:
                wrong_hash.append((name, rec["sha256"][:12], got[:12]))
                continue
            stamp = st.st_mtime_ns // 1_000_000
            if repair:
                verified_stats[name] = (st.st_size, stamp, got)
                if rec.get("mtime_ms") != stamp:
                    repaired += 1
        ok += 1
        if i % 250 == 0:
            print("    ... %d of %d  (%.0f s)" % (i, len(names), time.time() - started))

    extra = []
    if not limit:
        # every file, not only .pdf: the archive root also holds 432 .docx, 40 .tif, 33 .zip and
        # more, all of them supplements whose loss in a move would matter just as much
        for e in os.scandir(ARCH):
            if e.is_file() and e.name not in cache:
                extra.append(e.name)

    print()
    print("  checked        : %d  (%s)" % (len(names), "sizes only" if sizes_only else "sha256"))
    print("  verified       : %d" % ok)
    print("  MISSING        : %d" % len(missing))
    print("  size differs   : %d" % len(wrong_size))
    print("  HASH DIFFERS   : %d" % len(wrong_hash))
    print("  in archive, unrecorded: %d" % len(extra))
    if repair:
        print("  mtimes repaired: %d" % repaired)
    for n in missing[:20]:
        print("    missing      %s" % n)
    for n, a, b in wrong_size[:20]:
        print("    size         %s  recorded %d, found %d" % (n, a, b))
    for n, a, b in wrong_hash[:20]:
        print("    HASH         %s  recorded %s..., found %s..." % (n, a, b))
    for n in extra[:20]:
        print("    unrecorded   %s" % n)

    bad = missing or wrong_size or wrong_hash
    if repair and not bad and verified_stats:
        # the repair belongs in the read cache, which is what pdf_cache.py consults, not in the baseline
        with open(CACHE, encoding="utf-8") as f:
            live = json.load(f)
        # Only the files hashed and matched in THIS run.  Writing the whole baseline back would
        # restore PRE-MOVE times over entries an earlier full run had already repaired, which with
        # --limit would undo thousands of them (Devin, same review).
        #
        # And only where the live record already holds the hash this run verified.  A record that
        # holds a DIFFERENT hash describes different bytes -- the source changed after the baseline
        # was taken and the cache was read again before _build was copied -- and stamping it would
        # make pdf_cache.py trust that hash for the bytes actually on disk, so a later real change
        # could read as none (CodeRabbit on PR #1487).  Such a record keeps its old stamp, which is
        # what makes pdf_cache.py read the file again and correct itself.
        left = 0
        for n, (size, stamp, digest) in verified_stats.items():
            if n not in live or not isinstance(live[n], dict):
                continue
            if live[n].get("sha256") != digest:
                left += 1
                continue
            live[n]["mtime_ms"] = stamp
            live[n]["size"] = size
        if left:
            print("  %d record(s) left for pdf_cache.py to re-read: the cached hash is not the one "
                  "verified here" % left)
        fd, tmp = tempfile.mkstemp(dir=HERE, suffix=".tmp")
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(live, f, indent=0, sort_keys=True)
        os.replace(tmp, CACHE)
        print("\n  pdf_stat_cache.json rewritten with the new modification times")
    elif repair and bad:
        print("\n  NOTHING repaired: fix what is listed above first")

    print("\n  %.1f s" % (time.time() - started))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
