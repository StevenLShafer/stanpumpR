r"""`--cap all`: the whole backlog in one run (Shafer, 2026-12-02, "do all of them"), and a numeric cap still
capping.  digests.bat passes `all` by default now, and update.bat calls `digests.bat all`.

Runs the SHIPPED digest_run.py with --dry in a temporary archive built by test_digest_queue.build(), and reads
the queue it prints.  Nothing here touches the archive, the repository or the claude CLI.

    C:\Python314\python.exe -E test_cap_all.py
"""
import io, json, os, re, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))
import test_digest_queue as tdq   # noqa: E402  (build() only; its main() is guarded)

BUILD = os.path.dirname(HERE)
TEXT = "Warfarin population pharmacokinetics in 120 patients."
WAITING = ["PMID_40%d" % n for n in range(10, 33)]        # 23 papers: more than the old cap of 20
tdq.PAPERS = [(s, TEXT, False) for s in WAITING]
# one paper refused on the default model in an earlier run, so that `all` is seen to cover the carried-over
# papers too -- they are appended after the capped queue, and `all` must not leave them out
REFUSED = WAITING[0]
LOG = [{"stem": REFUSED, "flagged": True, "batch_size": 1, "card_written": False}]
fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


def listed(tmp, build_dir, *extra):
    r = subprocess.run([sys.executable, "-E", os.path.join(build_dir, "digest_run.py"), "--dry"] + list(extra),
                       capture_output=True, text=True, cwd=tmp)
    out = r.stdout + r.stderr
    line = next((l for l in out.splitlines() if l.startswith("queue (")), None)
    if line is None:
        print("THE RUN NEVER PRINTED A QUEUE, so nothing here is evidence of anything.\n" + out[-2000:])
        sys.exit(1)
    return out, (line.split(": ", 1)[1].split(", ") if ": " in line else [])


with tempfile.TemporaryDirectory() as tmp:
    build_dir = tdq.build(tmp)
    io.open(os.path.join(build_dir, "digest_run_log.json"), "w", encoding="utf-8").write(json.dumps(LOG))

    out, all_q = listed(tmp, build_dir, "--cap", "all")
    check(sorted(all_q) == sorted(WAITING),
          "--cap all queues every paper waiting for a card, all %d of them (%d queued)"
          % (len(WAITING), len(all_q)))
    check(all_q[-1] == REFUSED, "the carried-over paper is there too, after the capped queue (%s)" % all_q[-1])
    check("cap all," in out, "the report says the cap was `all`")
    check(len(set(all_q)) == len(all_q), "no paper is queued twice")

    # a numeric cap counts the ordinary papers only: a carried-over one is appended after them, by design
    out20, q20 = listed(tmp, build_dir, "--cap", "20")
    capped = [s for s in q20 if s != REFUSED]
    check(len(capped) == 20 and set(q20) < set(WAITING), "--cap 20 still queues exactly 20 (%d)" % len(capped))
    check(capped == [s for s in all_q if s != REFUSED][:20],
          "`all` takes the same two-lane order as a numeric cap, paper for paper (%s / %s)"
          % (capped[:4], all_q[:4]))
    _, q3 = listed(tmp, build_dir, "--cap", "3")
    check(len([s for s in q3 if s != REFUSED]) == 3, "--cap 3 still queues exactly 3 (%s)" % q3)
    _, dflt = listed(tmp, build_dir)
    check(len([s for s in dflt if s != REFUSED]) == 20,
          "a run with no --cap at all keeps the old 20, for a hand top-up (%d)" % len(dflt))

    # digests.bat defaults to `all`, and update.bat asks for `all`
    # both .bat files live at the archive ROOT, not in _build (digests.bat pushd's into it)
    ROOT = os.path.dirname(BUILD)
    bat = io.open(os.path.join(ROOT, "digests.bat"), encoding="utf-8").read()
    check(re.search(r'(?im)^if "%CAP%"=="" set CAP=all$', bat), "digests.bat defaults its cap to all")
    upd = io.open(os.path.join(ROOT, "update.bat"), encoding="utf-8").read()
    check(re.search(r'call "%~dp0digests\.bat" all', upd), "update.bat calls digests.bat all")

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
