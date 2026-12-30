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

Run --baseline FIRST, before the move.  pdf_stat_cache.json carries 46 keys for files that are no
longer in the archive (renamed, retired or recycled), and verifying against it directly would report
those as MISSING on every run afterwards -- 46 false alarms is how a real one gets ignored.  The
baseline is the subset whose file is present now, so anything missing later is genuinely lost.  It
costs nothing to take: the hashes are already recorded, so no file is read.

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
        here = {n: {"size": v.get("size"), "sha256": v["sha256"], "mtime_ms": v.get("mtime_ms")}
                for n, v in sorted(cache.items())
                if isinstance(v, dict) and v.get("sha256")
                and os.path.exists(os.path.join(ARCH, n))}
        fd, tmp = tempfile.mkstemp(dir=HERE, suffix=".tmp")
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(here, f, indent=0, sort_keys=True)
        os.replace(tmp, BASELINE)
        print("  %d files present and recorded -> %s" % (len(here), os.path.basename(BASELINE)))
        print("  (%d recorded keys have no file and are deliberately left out)"
              % (sum(1 for v in cache.values() if isinstance(v, dict) and v.get("sha256")) - len(here)))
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
            if repair and rec.get("mtime_ms") != stamp:
                rec["mtime_ms"] = stamp
                rec["size"] = st.st_size
                repaired += 1
        ok += 1
        if i % 250 == 0:
            print("    ... %d of %d  (%.0f s)" % (i, len(names), time.time() - started))

    extra = []
    if not limit:
        for fn in os.listdir(ARCH):
            if fn.lower().endswith(".pdf") and fn not in cache:
                extra.append(fn)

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
    if repair and not bad and repaired:
        # the repair belongs in the read cache, which is what pdf_cache.py consults, not in the baseline
        with open(CACHE, encoding="utf-8") as f:
            live = json.load(f)
        for n, v in cache.items():
            if n in live and isinstance(live[n], dict) and isinstance(v, dict):
                live[n]["mtime_ms"] = v.get("mtime_ms")
                live[n]["size"] = v.get("size")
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
