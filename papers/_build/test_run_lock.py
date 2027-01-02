"""Tests for cards.take_run_lock(), the run lock digest_run.py and reread_run.py share (CodeRabbit, PR #1306).

    python test_run_lock.py

1. Races: many processes released together at the same stale lock, some judging it stale (they hold its text) and
   some having seen no lock at all.  Exactly one may take it, and the lock must then name that one.  Repeated.
2. The interleaving the review described: runner A judges the stale lock and takes it; runner B, which judged the same
   stale text earlier, must not displace A's lock; runner C, which saw no lock, must not take it either.
3. The gate is an OS file lock: a runner killed while holding it releases it at once, two contenders arriving
   together after that death leave exactly one winner, and a live holder makes a runner wait and give up.
4. Through reread_run.take_lock(): a lock naming a LIVE process on this host is left alone (the run stops), and one
   naming a dead process is replaced.
5. cards.release_run_lock(): it gives up this copy's own lock and NEVER removes one it did not write -- a successor's,
   a malformed one, an empty one -- and it leaves no .tmp behind.  Including the interleaving CodeRabbit reported on
   PR #1514: a lock replaced while the release is running (Google Drive delivering another computer's takeover, which
   the gate cannot stop, since _gate_path() keeps the gate in this computer's temp directory) must survive.  That was
   reproducible against the read-then-remove form, which is why the lock is now taken aside with os.replace() before
   it is read: the bytes removed are then the bytes inspected.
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


def hold_gate(path, holding, release):
    g = cards._hold_gate(path, 10)
    holding.set()
    release.wait(120)                      # killed before this returns
    cards._release_gate(g)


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
    holding, release = mp.Event(), mp.Event()
    holder = mp.Process(target=hold_gate, args=(path, holding, release))
    holder.start()
    holding.wait(30)
    t0 = time.time()
    busy = not cards.take_run_lock(path, {"who": "E"}, None, wait=1)
    waited = time.time() - t0 >= 1
    holder.terminate()                     # dies holding the gate
    holder.join(30)
    start, results = mp.Event(), mp.Queue()
    two = [mp.Process(target=racer, args=(path, None, start, results, i)) for i in range(2)]
    for p in two:
        p.start()
    time.sleep(0.5)
    start.set()
    for p in two:
        p.join(60)
    got = [results.get() for _ in two]
    winners = [i for i, ok in got if ok]
    ok = busy and waited
    print("3. a live gate makes a runner wait and then give up: %s" % ("PASS" if ok else "FAIL"))
    bad += not ok
    ok = len(winners) == 1 and json.load(open(path, encoding="utf-8")).get("who") == winners[0]
    print("   after the holder is killed, two contenders together leave exactly one winner: %s"
          % ("PASS" if ok else "FAIL (winners %s)" % winners))
    bad += not ok

    import importlib.util
    import socket
    import subprocess
    argv, sys.argv = sys.argv, ["reread_run.py", "x.csv", "--dry"]
    spec = importlib.util.spec_from_file_location(
        "rr", os.path.join(os.path.dirname(os.path.abspath(__file__)), "reread_run.py"))
    rr = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rr)
    sys.argv = argv
    d = tempfile.mkdtemp()
    rr.LOCK, rr.HOLD = os.path.join(d, "run.lock"), os.path.join(d, "hold")
    live = subprocess.Popen([sys.executable, "-c", "import time; time.sleep(60)"])
    try:
        mine = json.dumps({"pid": live.pid, "host": socket.gethostname(), "started": "live"})
        with open(rr.LOCK, "w", encoding="utf-8") as fh:
            fh.write(mine)
        try:
            rr.take_lock()
            kept = False
        except SystemExit:
            kept = open(rr.LOCK, encoding="utf-8").read() == mine
    finally:
        live.kill()
        live.wait()
    print("4. reread_run.take_lock() leaves a live owner's lock alone: %s" % ("PASS" if kept else "FAIL"))
    bad += not kept
    with open(rr.LOCK, "w", encoding="utf-8") as fh:
        fh.write(json.dumps({"pid": live.pid, "host": socket.gethostname(), "started": "dead"}))
    try:
        rr.take_lock()
        took = json.load(open(rr.LOCK, encoding="utf-8")).get("pid") == os.getpid()
    except SystemExit:
        took = False
    print("   and replaces a dead owner's: %s" % ("PASS" if took else "FAIL"))
    bad += not took
    print("   pid_alive(): live %s, dead %s" % (rr.pid_alive(os.getpid()), rr.pid_alive(live.pid)))
    bad += not (rr.pid_alive(os.getpid()) and not rr.pid_alive(live.pid))

    # 5. release_run_lock(): never remove a lock this copy did not write
    d = tempfile.mkdtemp()
    path = os.path.join(d, "run.lock")
    mine = {"pid": os.getpid(), "host": socket.gethostname(), "started": "mine"}
    other = {"pid": 424242, "host": "another-computer", "started": "theirs"}

    def release_case(name, setup, expect_removed, expect_left):
        global_bad = 0
        if os.path.exists(path):
            os.remove(path)
        if setup is not None:
            with open(path, "w", encoding="utf-8") as fh:
                fh.write(setup)
        got = cards.release_run_lock(path, mine)
        left = open(path, encoding="utf-8").read() if os.path.exists(path) else None
        strays = [f for f in os.listdir(d) if f != "run.lock"]
        good = got == expect_removed and left == expect_left and not strays
        print("5. release_run_lock, %-34s %s" % (name + ":", "PASS" if good else "FAIL"))
        return 0 if good else 1

    bad += release_case("this copy's own lock", json.dumps(mine), True, None)
    bad += release_case("a successor's lock", json.dumps(other), False, json.dumps(other))
    bad += release_case("no lock at all", None, False, None)
    bad += release_case("a malformed lock", "{", False, "{")
    bad += release_case("valid json, not an object", "[]", False, "[]")
    bad += release_case("an empty lock file", "", False, "")

    # The interleaving: the lock is replaced WHILE the release runs.  cards.open shadows the builtin
    # inside that module, so this delivers the successor at the one moment that used to lose it --
    # after the bytes are read and before they are removed.
    if os.path.exists(path):
        os.remove(path)
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(json.dumps(mine))
    real_open = open

    def delivered_mid_release(*a, **k):
        fh = real_open(*a, **k)

        class Swapper(object):
            def read(self, *ra):
                text = fh.read(*ra)
                fh.close()
                with real_open(path, "w", encoding="utf-8") as successor:
                    successor.write(json.dumps(other))
                return text

            def __getattr__(self, n):
                return getattr(fh, n)

        return Swapper()

    cards.open = delivered_mid_release
    try:
        cards.release_run_lock(path, mine)
    finally:
        del cards.open
    survived = os.path.exists(path) and real_open(path, encoding="utf-8").read() == json.dumps(other)
    strays = [f for f in os.listdir(d) if f != "run.lock"]
    print("5. a lock delivered mid-release survives:      %s" % ("PASS" if survived and not strays else "FAIL"))
    bad += not (survived and not strays)

    print("\nALL PASS" if not bad else "\n%d FAILED" % bad)
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
