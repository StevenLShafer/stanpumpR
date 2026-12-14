"""Tests for cards.take_run_lock(), the run lock digest_run.py and reread_run.py share (CodeRabbit, PR #1306).

    python test_run_lock.py

1. Races: many processes released together at the same stale lock, some judging it stale (they hold its text) and
   some having seen no lock at all.  Exactly one may take it, and the lock must then name that one.  Repeated.
2. The interleaving the review described: runner A judges the stale lock and takes it; runner B, which judged the same
   stale text earlier, must not displace A's lock; runner C, which saw no lock, must not take it either.
3. A gate left by a runner that died inside the step is cleared once it is older than GATE_STALE_SECONDS.
"""
import json
import multiprocessing as mp
import os
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cards  # noqa: E402

STALE = json.dumps({"pid": 999999, "host": "gone", "started": "old"})


def racer(path, judged, start, results, i):
    start.wait()
    ok = cards.take_run_lock(path, {"pid": os.getpid(), "host": "test", "who": i}, judged, wait=20)
    results.put((i, ok))


def race(n_stale, n_fresh, rounds):
    failures = 0
    for r in range(rounds):
        d = tempfile.mkdtemp()
        path = os.path.join(d, "run.lock")
        with open(path, "w", encoding="utf-8") as f:
            f.write(STALE)
        start, results = mp.Event(), mp.Queue()
        procs = [mp.Process(target=racer, args=(path, STALE if i < n_stale else None, start, results, i))
                 for i in range(n_stale + n_fresh)]
        for p in procs:
            p.start()
        time.sleep(0.5)
        start.set()
        for p in procs:
            p.join(60)
        got = [results.get() for _ in procs]
        winners = [i for i, ok in got if ok]
        held = json.load(open(path, encoding="utf-8"))
        leftovers = [f for f in os.listdir(d) if f != "run.lock"]
        if len(winners) != 1 or held.get("who") != winners[0] or leftovers:
            failures += 1
            print("  round %d: winners %s, lock names %s, leftovers %s" % (r, winners, held.get("who"), leftovers))
    return failures


def main():
    bad = 0
    f = race(4, 4, 15)
    print("1. %d races of 8 processes at one stale lock: %s" % (15, "PASS" if not f else "FAIL (%d)" % f))
    bad += f

    d = tempfile.mkdtemp()
    path = os.path.join(d, "run.lock")
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(STALE)
    a = cards.take_run_lock(path, {"who": "A"}, STALE)
    b = cards.take_run_lock(path, {"who": "B"}, STALE)       # judged the same stale text, but A has replaced it
    c = cards.take_run_lock(path, {"who": "C"}, None)        # saw no lock
    who = json.load(open(path, encoding="utf-8")).get("who")
    ok = a and not b and not c and who == "A"
    print("2. A takes the stale lock, B (same stale judgement) and C (no lock seen) do not: %s"
          % ("PASS" if ok else "FAIL (A %s, B %s, C %s, lock names %s)" % (a, b, c, who)))
    bad += not ok

    d = tempfile.mkdtemp()
    path = os.path.join(d, "run.lock")
    gate = path + ".gate"
    with open(gate, "w") as fh:
        fh.write("dead")
    old = time.time() - cards.GATE_STALE_SECONDS - 5
    os.utime(gate, (old, old))
    ok = cards.take_run_lock(path, {"who": "D"}, None, wait=5) and not os.path.exists(gate)
    print("3. a dead runner's gate is cleared and the lock taken: %s" % ("PASS" if ok else "FAIL"))
    bad += not ok

    gate2 = path + "2.gate"
    with open(gate2, "w") as fh:
        fh.write("live")
    t0 = time.time()
    ok = not cards.take_run_lock(path + "2", {"who": "E"}, None, wait=1)
    os.remove(gate2)
    print("   a live gate makes a runner wait and then give up: %s" % ("PASS" if ok and time.time() - t0 >= 1 else "FAIL"))
    bad += not ok

    print("\nALL PASS" if not bad else "\n%d FAILED" % bad)
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
