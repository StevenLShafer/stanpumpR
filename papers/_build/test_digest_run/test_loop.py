"""Test the real batch loop out of _build\\digest_run.py: a batch that times out must be logged, counted and
followed by the next batch, and a card must be logged the moment it appears rather than when the batch returns.

The loop's text is exec'd verbatim from the file; only run_claude is stubbed (it has its own tests), so this is
the shipped loop, not a copy.  The stub stands in for: batch 1, a claude that writes nothing and has to be
killed at the deadline; batch 2, a claude that writes both cards while it runs and exits 0.
"""
import io, json, os, re, subprocess, sys, tempfile, time, types

HERE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(os.path.dirname(HERE), "digest_run.py")   # the shipped script, beside us
WORK = tempfile.mkdtemp(prefix="digest_run_test_")   # never write into the archive
CARDS = os.path.join(WORK, "loopcards")
os.makedirs(CARDS, exist_ok=True)
for f in os.listdir(CARDS):
    os.remove(os.path.join(CARDS, f))

text = io.open(SRC, encoding="utf-8").read()
start = text.index("    for i, planned in enumerate(batches):")
end = text.index("    # 5. refresh STATUS.md")
loop = "if True:\n" + text[start:end]
# The loop calls save_log() (atomic since 2026-11-21, CodeRabbit PR #844), so the namespace needs
# it.  Taken from the file rather than stubbed, so the log writing under test is the shipped one.
saver = text[text.index("def save_log(entries):"):text.index("\n# THIS interpreter")]
print("exec'ing %d lines of the real batch loop, plus save_log()" % loop.count("\n"))

said, written_log = [], os.path.join(WORK, "loop_log.json")


def say(msg):
    said.append(msg)
    print("   report| " + msg.replace("\n", "\n   report| ")[:300])


calls = []
on_disk = []      # (stem, was its entry already ON DISK when tick() returned?) -- checked below


def logged_now(stem):
    """Is `stem` in the log FILE right now, with a card recorded?

    Read INSIDE the batch, not after it.  The end-of-run check below reads the file once
    everything has finished, so it would pass just as well if save_log() were deferred to the
    end of a batch -- and the mid-batch ordering check compares only the report's lines, never
    the file.  Between them nothing held save_log() to writing when tick() says it does, which
    is the behaviour run 20261119-1542 made necessary (CodeRabbit, PR #926)."""
    try:
        return any(e.get("stem") == stem and e.get("card_written")
                   for e in json.load(io.open(written_log, encoding="utf-8")))
    except Exception:
        return False


def stub_run_claude(cmd, prompt, scratch, timeout, tick=None, poll=5.0):
    """batch 1: nothing written, killed at the deadline.  batch 2: cards appear while it runs."""
    n = len(calls) + 1
    stems = re.findall(r"T_LOOP_\w+", prompt)   # the loop puts the batch in the prompt
    calls.append({"n": n, "stems": stems, "timeout": timeout, "cmd": list(cmd), "prompt": prompt})
    if n == 1:
        for _ in range(3):
            tick()                                  # no card appears, so no entry should be made
            time.sleep(0.2)
        on_disk.append(("T_LOOP_A", logged_now("T_LOOP_A")))   # still false: no card yet
        return "timed out after 75 min; its process tree was ended and the run went on.\nnothing to show", "timeout"
    if n == 3:     # the retry on FALLBACK_MODEL, refused there too: no card, flagged
        return "API Error: Opus 5's safeguards flagged this session", 1
    if n == 4:     # the next retry: FALLBACK_MODEL is unavailable, and the CLI says so at startup
        return "There's an issue with the selected model (claude-opus-5). It may not exist.", 1
    time.sleep(0.4)    # as a real batch does: a card cannot appear within the ~1.4 ms in which a
                       # file's timestamp can still read as older than t0 (measured on this machine)
    for s in stems:
        open(os.path.join(CARDS, s + ".md"), "w", encoding="utf-8").write("card\n")
        time.sleep(0.1)
        tick()                                      # each card is logged here, mid-batch
        on_disk.append((s, logged_now(s)))          # ...and on disk before the next one
    return "fake: wrote the cards", 0


ns = {"os": os, "time": time, "json": json, "re": re, "subprocess": subprocess, "sys": sys,
      "say": say, "run_claude": stub_run_claude,
      "CARDS": CARDS, "LOG": written_log, "LOCAL": WORK, "SNAP": r"C:\snap", "ARCH": HERE,
      "CLAUDE": "claude.exe", "BATCH_TIMEOUT": 75 * 60, "stamp": "TEST-0000", "sha": "deadbeef",
      "today": "2026-11-19", "base": "PROMPT {CHECKOUT} {SHA} {CARDS}\n", "log": [],
      "queued_at": time.time(), "cards": types.SimpleNamespace(card_author=lambda p: (None, False)),
      # T_LOOP_E was refused alone by the default model, so the loop retries it on FALLBACK_MODEL (2026-12-01)
      "on_fallback": {"T_LOOP_E", "T_LOOP_F", "T_LOOP_G"}, "FALLBACK_MODEL": "claude-opus-5",
      "FALLBACK_DIGEST_BY": "Claude Opus 5 (unattended digest_run.py, retried on claude-opus-5)",
      "UNTRIED_MAX_MINUTES": 1}
# The batches come from the SHIPPED batch construction, not a hand-built list (CodeRabbit, PR #1141): a
# mixed queue first, to check that a paper on the fallback runs alone and the others still pair, then the
# queue whose batches the loop below runs.
build = "if True:\n" + text[text.index("    batches, pair = [], []"):start]
mixed = {"queue": ["P1", "F1", "P2", "P3", "R1", "P4", "F2", "P5"], "flagged_pair": {"R1"},
         "on_fallback": {"F1", "F2"}, "BATCH": 2}
exec(compile(build, SRC, "exec"), mixed)
built_mixed = mixed["batches"]
ns["queue"], ns["flagged_pair"], ns["BATCH"] = (["T_LOOP_A", "T_LOOP_B", "T_LOOP_C", "T_LOOP_D", "T_LOOP_E",
                                                "T_LOOP_F", "T_LOOP_G"], set(), 2)
exec(compile(build, SRC, "exec"), ns)
exec(compile(saver, SRC, "exec"), ns)     # def save_log, as shipped
# the startup-diagnostic pattern the loop reads, as shipped (CodeRabbit, PR #1141)
pat = text[text.index("STARTUP_FAILURE = re.compile("):]
exec(compile(pat[:pat.index("re.I)"+chr(10)) + len("re.I)"+chr(10))], SRC, "exec"), ns)
exec(compile(loop, SRC, "exec"), ns)

log = ns["log"]
fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


print("\nlog entries: %s" % json.dumps(log, indent=None))
check(len(calls) == 4, "batches 1-4 ran: the timed-out batch 1 was FOLLOWED BY the rest (%d calls)" % len(calls))
check(not any("T_LOOP_G" in c["stems"] for c in calls) and "T_LOOP_G" not in {e["stem"] for e in log},
      "once the fallback model was unavailable, the run's next retry was skipped, and not logged as a try")
check("- T_LOOP_G: retry skipped, claude-opus-5 is not available this run; it stays queued" in "\n".join(said),
      "the skipped retry is reported")
t = {e["stem"]: e for e in log}
check(sorted(t) == ["T_LOOP_A", "T_LOOP_B", "T_LOOP_C", "T_LOOP_D", "T_LOOP_E", "T_LOOP_F"],
      "every stem of every batch that ran is logged")
check(t["T_LOOP_F"]["untried"] is True and not t["T_LOOP_F"]["flagged"],
      "a retry the unavailable model never saw is logged untried, not flagged")
check(all(t[s]["exit"] == "timeout" and not t[s]["card_written"] for s in ("T_LOOP_A", "T_LOOP_B")),
      "batch 1's stems are counted with exit 'timeout' and no card")
check(all(t[s]["exit"] == 0 and t[s]["card_written"] for s in ("T_LOOP_C", "T_LOOP_D")),
      "batch 2's stems are counted with exit 0 and a card")
check(not any(e["exit"] == "running" for e in log), "no entry is left at the provisional 'running'")
check(all(isinstance(e["minutes"], float) or isinstance(e["minutes"], int) for e in log), "every entry has minutes")
# the whole point of item 4: the card line is in the report BEFORE the batch's output block
lines = "\n".join(said)
i_card = lines.index("- T_LOOP_C: card written")
i_out = lines.index("fake: wrote the cards")
check(i_card < i_out, "the card was reported as it appeared, before the batch's output block")
check(json.load(open(written_log))[0]["stem"] == "T_LOOP_A", "digest_run_log.json was written during the run")
seen = dict(on_disk)
check(seen.get("T_LOOP_A") is False, "batch 1's stem is NOT logged as carded while no card exists")
check(on_disk and all(seen.get(s) for s in ("T_LOOP_C", "T_LOOP_D")),
      "each of batch 2's cards was on disk in the log by the time its own tick() returned, "
      "not at the end of the batch (observed: %s)" % on_disk)
check("NO CARD" in lines and "- T_LOOP_A: NO CARD (see output)" in lines, "a batch with no card still says so")
check(lines.count("## Batch") == 4, "every batch that ran appears in the report")
check(built_mixed == [["F1"], ["P1", "P2"], ["R1"], ["P3", "P4"], ["F2"], ["P5"]],
      "the shipped batch construction runs each fallback and pair-refused paper alone and pairs the rest (%s)"
      % built_mixed)
check(ns["batches"] == [["T_LOOP_A", "T_LOOP_B"], ["T_LOOP_C", "T_LOOP_D"], ["T_LOOP_E"], ["T_LOOP_F"],
                        ["T_LOOP_G"]],
      "the loop ran the batches the shipped construction built (%s)" % ns["batches"])
# the retry on FALLBACK_MODEL (2026-12-01)
check([c["cmd"][1:4] for c in calls] == [["-p", "--output-format", "text"], ["-p", "--output-format", "text"],
                                         ["-p", "--model", "claude-opus-5"], ["-p", "--model", "claude-opus-5"]],
      "only the retried stem's batch passes --model claude-opus-5")
check("digest_by: Claude Opus 5 (unattended digest_run.py, retried on claude-opus-5), 2026-11-19" in calls[2]["prompt"]
      and "digest_by: Claude (unattended digest_run.py), 2026-11-19" in calls[1]["prompt"],
      "the retry's card is told to name Opus 5 in digest_by; an ordinary batch's is not")
check(t["T_LOOP_E"]["flagged"] and t["T_LOOP_E"]["model"] == "claude-opus-5" and t["T_LOOP_E"]["batch_size"] == 1,
      "a refusal on the retry is logged as flagged, alone, on claude-opus-5 (so the next run leaves it for a person)")
check(t["T_LOOP_E"]["untried"] is False and t["T_LOOP_A"]["untried"] is False,
      "a refusal or a timeout is a try; only an unavailable model or a logged-out CLI is not")
check(all(t[s]["model"] is None for s in ("T_LOOP_A", "T_LOOP_B", "T_LOOP_C", "T_LOOP_D")),
      "ordinary batches are logged with model None")
check("## Batch 3: T_LOOP_E (on claude-opus-5)" in lines, "the report names the model a retry ran on")

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
