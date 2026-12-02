r"""Where the log makes each refused paper START in MODEL_CHAIN, and which papers it leaves for a hand digest
(the chain of 2026-12-02; the single fallback of 2026-12-01 before it).

A run walks the whole chain itself, but it can end between the steps (the deadline, a kill, a model that went
away), so the log says where to resume: a refusal on model k starts the paper at k + 1, a refusal on the last
model is a hand digest, and MODEL_TRIES no-card tries on the fallback a paper has reached is a hand digest too.

Runs the SHIPPED digest_run.py with --dry in a temporary archive built by test_digest_queue.build(), with a
synthetic digest_run_log.json beside it, and reads the queue, the per-paper lines and the not-queued list it
prints.  Nothing here touches the archive, the repository or the claude CLI.

    C:\Python314\python.exe -E test_fallback_queue.py
"""
import io, json, os, re, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))
import test_digest_queue as tdq   # noqa: E402  (build() only; its main() is guarded)

SRC = os.path.join(os.path.dirname(HERE), "digest_run.py")
TEXT = "Warfarin population pharmacokinetics in 120 patients."
# PMID_306, PMID_312 and PMID_313 are never refused: the ordinary papers, which a numeric cap counts
tdq.PAPERS = [("PMID_%d" % n, TEXT, False) for n in range(301, 315)]

# The chain and the per-model try limit are read from the shipped file, so a change to either shows up here
# rather than leaving this test asserting yesterday's models.
src = io.open(SRC, encoding="utf-8").read()
CHAIN = eval(re.search(r"^MODEL_CHAIN = (\[[^\]]*\])$", src, re.M).group(1))   # noqa: S307 (our own line)
TRIES = int(re.search(r"^MODEL_TRIES = (\d+)$", src, re.M).group(1))
DEFAULT, FIRST, LAST = CHAIN[0], CHAIN[1], CHAIN[-1]


def refused(stem, model=None):
    """A safeguard refusal, as the loop logs one."""
    e = {"stem": stem, "flagged": True, "batch_size": 1, "card_written": False}
    if model:
        e["model"] = model
    return e


def no_card(stem, model, untried=False):
    """A try that wrote no card and was not refused: a timeout, a crash, a plain-text refusal."""
    return {"stem": stem, "flagged": False, "batch_size": 1, "card_written": False, "model": model,
            "untried": untried}


LOG = (
    # refused on the default model only.  PMID_301 is an entry from before the chain, with no `model` key;
    # PMID_302 carries model None as the loop wrote it on 2026-12-01; both start at the first fallback.
    [refused("PMID_301"), dict(refused("PMID_302"), model=None)]
    # refused on the default model AND on the first fallback -> starts at the last model
    + [refused("PMID_303"), refused("PMID_303", FIRST)]
    # refused on every model -> a hand digest, never retried automatically
    + [refused("PMID_304", m) for m in CHAIN]
    # flagged in one of the old PAIRED batches: Shafer's decision of 2026-12-02 is that it counts as a
    # refusal on the default model for that paper alone, so it starts at the first fallback like any other
    + [dict(refused("PMID_305"), batch_size=2)]
    # PMID_306 was never refused -> an ordinary paper, on the default model
    # refused, then MODEL_TRIES tries on the fallback that wrote no card -> out of tries, a hand digest
    + [refused("PMID_307")] + [no_card("PMID_307", FIRST)] * TRIES
    # ...and after one such try -> still queued: one transient failure does not end it
    + [refused("PMID_308"), no_card("PMID_308", FIRST)]
    # ...and after tries that never reached the model (unavailable, logged out) -> still queued
    + [refused("PMID_309")] + [no_card("PMID_309", FIRST, untried=True)] * TRIES
    # the counts are PER MODEL: tries spent on the LAST model end it, though the first fallback's are not
    + [refused("PMID_310"), refused("PMID_310", FIRST)] + [no_card("PMID_310", LAST)] * TRIES
    # ...and a refusal moves a paper PAST a model whose tries are part-spent
    + [refused("PMID_311"), no_card("PMID_311", FIRST), refused("PMID_311", FIRST)]
    # a card cut off mid-write on the default model (2026-12-02): not a refusal, but it starts at the first
    # fallback as one does
    + [{"stem": "PMID_314", "flagged": False, "cut_off": True, "batch_size": 1, "card_written": False,
        "model": CHAIN[0]}]
)
fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


def run(tmp, build_dir, *extra):
    r = subprocess.run([sys.executable, "-E", os.path.join(build_dir, "digest_run.py"), "--dry"] + list(extra),
                       capture_output=True, text=True, cwd=tmp)
    out = r.stdout + r.stderr
    queued = next((l for l in out.splitlines() if l.startswith("queue (")), None)
    if queued is None:
        print("THE RUN NEVER PRINTED A QUEUE, so nothing here is evidence of anything.\n" + out[-2000:])
        sys.exit(1)
    return out, queued, next((l for l in out.splitlines() if l.startswith("not queued (")), "")


with tempfile.TemporaryDirectory() as tmp:
    build_dir = tdq.build(tmp)
    io.open(os.path.join(build_dir, "digest_run_log.json"), "w", encoding="utf-8").write(json.dumps(LOG))
    out, queued, kept = run(tmp, build_dir, "--cap", "10")
    # the per-paper lines say where each one starts, which is what the loop then does
    starts = dict(re.findall(r"^ +\d+\. (PMID_\d+).*\[carried over, starting on (\S+)\]", out, re.M))

    print("\n1. where a paper refused in an earlier run starts")
    for s in ("PMID_301", "PMID_302", "PMID_305"):
        check(s in queued and starts.get(s) == FIRST,
              "%s, refused on the default model, starts at %s" % (s, FIRST))
    check(starts.get("PMID_314") == FIRST, "a card cut off on the default model starts the next run at %s" % FIRST)
    check("PMID_303" in queued and starts.get("PMID_303") == LAST,
          "PMID_303, refused on the default model and on %s, starts at %s" % (FIRST, LAST))
    check("PMID_311" in queued and starts.get("PMID_311") == LAST,
          "a refusal moves a paper past a model whose tries are part-spent (%s)" % starts.get("PMID_311"))
    check("PMID_306" in queued and "PMID_306" not in starts,
          "a paper nothing refused is an ordinary one, on the default model")
    check(set(starts) == {"PMID_301", "PMID_302", "PMID_303", "PMID_305", "PMID_308", "PMID_309", "PMID_311", "PMID_314"},
          "exactly the refused papers are carried over (%s)" % sorted(starts))

    print("\n2. the hand list")
    check("PMID_304" not in queued, "a paper refused on every model is not queued")
    check("PMID_304 (the safeguards refused it on every model: %s; digest it by hand, or hand it to ChatGPT "
          "after Shafer's retention check)" % ", ".join(CHAIN) in kept,
          "...and is named for a hand digest, with every model it was refused on")
    check("PMID_307" not in queued and "PMID_307 (refused by the safeguards, and %d tries on %s wrote no card; "
          "digest it by hand)" % (TRIES, FIRST) in kept,
          "%d tries that wrote no card leave a paper for a hand digest" % TRIES)
    check("PMID_310" not in queued and "%d tries on %s" % (TRIES, LAST) in kept,
          "the try counts are per model: %d on %s ends it, though %s's are unspent" % (TRIES, LAST, FIRST))
    check("PMID_308" in queued, "one try with no card leaves the paper queued")
    check("PMID_309" in queued, "tries that never reached the model leave the paper queued")

    print("\n3. the carried-over papers take none of a numeric cap's places")
    out2, q2, _ = run(tmp, build_dir, "--cap", "2")
    listed = q2.split(": ", 1)[1].split(", ") if ": " in q2 else []
    retry = {"PMID_301", "PMID_302", "PMID_303", "PMID_305", "PMID_308", "PMID_309", "PMID_311", "PMID_314"}
    check(len([s for s in listed if s not in retry]) == 2 and retry <= set(listed),
          "at --cap 2 the queue holds two ordinary papers AND every carried-over paper (%s)" % listed)
    check(listed[2:] == sorted(retry, key=lambda s: int(s[5:])), "they come after the capped queue")

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
