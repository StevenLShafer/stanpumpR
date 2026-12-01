r"""Which refused papers the queue retries on FALLBACK_MODEL, and which it leaves for a hand digest (2026-12-01).

Runs the SHIPPED digest_run.py with --dry in a temporary archive built by test_digest_queue.build(), with a
synthetic digest_run_log.json beside it, and reads the queue and the not-queued list it prints.  Nothing here
touches the archive, the repository or the claude CLI.

    C:\Python314\python.exe -E test_fallback_queue.py
"""
import io, json, os, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))
import test_digest_queue as tdq   # noqa: E402  (build() only; its main() is guarded)

TEXT = "Warfarin population pharmacokinetics in 120 patients."
tdq.PAPERS = [(s, TEXT, False) for s in ("PMID_201", "PMID_202", "PMID_203", "PMID_204", "PMID_205",
                                         "PMID_206", "PMID_207", "PMID_208")]
LOG = [
    # refused alone by the default model only (an entry from before the retry: no `model` key) -> retried
    {"stem": "PMID_201", "flagged": True, "batch_size": 1},
    # refused alone by the default model, recorded with model None as the new code writes it -> retried
    {"stem": "PMID_202", "flagged": True, "batch_size": 1, "model": None},
    # refused alone by the default model AND by the fallback -> left for a hand digest
    {"stem": "PMID_203", "flagged": True, "batch_size": 1},
    {"stem": "PMID_203", "flagged": True, "batch_size": 1, "model": "claude-opus-5"},
    # refused in a pair only -> retried alone on the default model, as before
    {"stem": "PMID_204", "flagged": True, "batch_size": 2},
    # never refused -> ordinary (PMID_205)
    # refused alone by the default model, then two retries that wrote no card and were not flagged (a plain-text
    # refusal, a timeout) -> out of tries, left for a hand digest (CodeRabbit, PR #1141)
    {"stem": "PMID_206", "flagged": True, "batch_size": 1},
    {"stem": "PMID_206", "flagged": False, "batch_size": 1, "model": "claude-opus-5", "card_written": False},
    {"stem": "PMID_206", "flagged": False, "batch_size": 1, "model": "claude-opus-5", "card_written": False},
    # ...and after ONE such retry -> still queued: one transient failure does not end it
    {"stem": "PMID_207", "flagged": True, "batch_size": 1},
    {"stem": "PMID_207", "flagged": False, "batch_size": 1, "model": "claude-opus-5", "card_written": False},
    # ...and after two batches that never reached the model (unavailable, logged out) -> still queued
    {"stem": "PMID_208", "flagged": True, "batch_size": 1},
    {"stem": "PMID_208", "flagged": False, "batch_size": 1, "model": "claude-opus-5", "card_written": False,
     "untried": True},
    {"stem": "PMID_208", "flagged": False, "batch_size": 1, "model": "claude-opus-5", "card_written": False,
     "untried": True},
]
fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


with tempfile.TemporaryDirectory() as tmp:
    build_dir = tdq.build(tmp)
    io.open(os.path.join(build_dir, "digest_run_log.json"), "w", encoding="utf-8").write(json.dumps(LOG))
    r = subprocess.run([sys.executable, "-E", os.path.join(build_dir, "digest_run.py"), "--dry", "--cap", "10"],
                       capture_output=True, text=True, cwd=tmp)
    out = r.stdout + r.stderr
    queued = next((l for l in out.splitlines() if l.startswith("queue (")), None)
    kept = next((l for l in out.splitlines() if l.startswith("not queued (")), "")
    if queued is None:
        print("THE RUN NEVER PRINTED A QUEUE, so nothing here is evidence of anything.\n" + out[-2000:])
        sys.exit(1)
    for s in ("PMID_201", "PMID_202"):
        check(s in queued, "%s, refused alone by the default model only, is queued for the retry" % s)
    check("PMID_203" not in queued, "PMID_203, refused alone on both models, is not queued")
    check("PMID_203 (refused by the safeguards even alone, on the default model and on claude-opus-5; "
          "digest it by hand)" in kept, "PMID_203 is named for a hand digest, with both models")
    check("PMID_204" in queued and "PMID_205" in queued, "a pair refusal and an unrefused paper are queued as before")
    check("PMID_206" not in queued and "PMID_206 (refused by the default model's safeguards alone, and 2 tries on "
          "claude-opus-5 wrote no card; digest it by hand)" in kept,
          "PMID_206, two retries with no card and no refusal, is left for a hand digest")
    check("PMID_207" in queued, "PMID_207, one retry with no card, is still queued")
    check("PMID_208" in queued, "PMID_208, two batches that never reached the model, is still queued")

    # a run with a cap of 2: the retries take none of its places (CodeRabbit, PR #1141)
    r = subprocess.run([sys.executable, "-E", os.path.join(build_dir, "digest_run.py"), "--dry", "--cap", "2"],
                       capture_output=True, text=True, cwd=tmp)
    q2 = next((l for l in (r.stdout + r.stderr).splitlines() if l.startswith("queue (")), "")
    listed = q2.split(": ", 1)[1].split(", ") if ": " in q2 else []
    retry = {"PMID_201", "PMID_202", "PMID_207", "PMID_208"}
    check(len([s for s in listed if s not in retry]) == 2 and retry <= set(listed),
          "at --cap 2 the queue holds two ordinary papers AND every retry, after them (%s)" % listed)
    check(listed[2:] == sorted(retry, key=lambda s: int(s[5:])), "the retries come after the capped queue")

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
