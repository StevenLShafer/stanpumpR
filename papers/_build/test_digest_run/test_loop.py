"""Test the real batch loop out of _build\\digest_run.py: one paper per call, each paper walked down the model
chain within the run, a batch that times out logged, counted and followed by the next, and a card logged the
moment it appears rather than when the batch returns.

The loop's text is exec'd verbatim from the file; only run_claude is stubbed (it has its own tests), so this is
the shipped loop, not a copy.  The stub stands in for, in order: a claude that writes nothing and has to be
killed at the deadline; one that writes the card; the whole chain on one paper (refused on Opus 5.5, refused on
Opus 5, a card on Sonnet 5); a paper refused on all three; a Sonnet 5 that reports itself unavailable; and the
paper after it, whose Sonnet 5 step is then skipped; and a write cut off partway on Opus 5.5 (exit 0), whose
fragment is discarded and the paper carded by Opus 5 (2026-12-02).
"""
import io, json, os, re, shutil, subprocess, sys, tempfile, time, types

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
# The loop calls save_log() (atomic since 2026-11-21, CodeRabbit PR #844) and touch_lock() (the lock
# refresh, 2026-12-02), so the namespace needs both.  Taken from the file rather than stubbed, so the
# log writing and the lock refresh under test are the shipped ones.
saver = text[text.index("def save_log(entries):"):text.index("\n# THIS interpreter")]
print("exec'ing %d lines of the real batch loop, plus save_log() and touch_lock()" % loop.count("\n"))

said, written_log = [], os.path.join(WORK, "loop_log.json")
LOCK = os.path.join(WORK, "loop.lock")
LOCK_HELD = {"pid": 4242, "host": "TESTHOST", "started": "TEST-0000"}
json.dump(LOCK_HELD, io.open(LOCK, "w", encoding="utf-8"))    # the run takes the lock in section 1


def say(msg):
    said.append(msg)
    print("   report| " + msg.replace("\n", "\n   report| ")[:300])


calls = []
on_disk = []      # (stem, was its entry already ON DISK when tick() returned?) -- checked below
lock_seen = []    # the calls that FOUND the lock file; each one then deletes it, so the next call
                  # finds it again only if the loop rewrote it after the paper (touch_lock(), 2026-12-02).
                  # Deleting it is how the refresh is observed without reading an mtime: the whole run
                  # takes under a second here, so two writes could share a timestamp.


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


REFUSED = "API Error: this request's safeguards flagged the conversation"
GONE = "There's an issue with the selected model (claude-sonnet-5). It may not exist."
# What each call does, in the order the chain makes them.  A, timed out on the default model; B, a card at
# once; C, refused twice and carded by Sonnet 5; D, refused on all three; E, refused twice and then Sonnet 5
# reports itself unavailable; F, carried over to Opus 5 by the log, refused there, its Sonnet 5 step skipped.
# G, a write cut off partway on 5.5 (the CLI exits 0) and a card on Opus 5.  H, the same for a REWRITE of a
# committed unattended card: the cut-off puts the old card back, and Opus 5 must still be tried (Devin, #1173).
PLAN = {1: "timeout", 2: "card", 3: REFUSED, 4: REFUSED, 5: "card", 6: REFUSED, 7: REFUSED, 8: REFUSED,
        9: REFUSED, 10: REFUSED, 11: GONE, 12: REFUSED, 13: "fragment", 14: "card", 15: "fragment", 16: "card",
        17: "draft", 18: "stopped", 19: "card"}
# K, a safety classifier stops 5.5 before it writes anything (exit 0, no file): Opus 5 is tried at once.
STOPPED = "The card was not written. A safety classifier stopped my write, so nothing is in the worktree."
# I, a session saves an unfinished card of its own while the model runs, which writes nothing: the draft is
# left where it is and no other model is tried (CodeRabbit, #1173).
DRAFT = "---\nfile: X.pdf\ndigest_by: Claude Code (digest session), 2026-12-02\nverification: \n"
sys.path.insert(0, os.path.dirname(HERE))
from cards import card_author, card_truncated, card_unfinished, TRUNCATION_HEADINGS   # noqa: E402
CARD = ("---\nfile: X.pdf\ndigest_by: Claude Opus 5.5 (unattended digest_run.py), 2026-12-02\n---\n"
        + "".join("\n## %s\nText.\n" % h for h in TRUNCATION_HEADINGS))
FRAGMENT = "---\nfile: X.pdf\npmid: 1\ncitation: \"Hung OR, Varvel JR, Shafer SL. Thiopental pharm"


def stub_run_claude(cmd, prompt, scratch, timeout, tick=None, poll=5.0):
    """One call per paper per model.  The cmd says which model, the prompt which paper."""
    n = len(calls) + 1
    stems = re.findall(r"T_LOOP_\w+", prompt)   # the loop puts the batch in the prompt
    model = cmd[cmd.index("--model") + 1]
    calls.append({"n": n, "stems": stems, "model": model, "timeout": timeout, "cmd": list(cmd),
                  "prompt": prompt})
    if os.path.exists(LOCK):
        lock_seen.append(n)
        os.remove(LOCK)
    what = PLAN.get(n, REFUSED)
    if what == "timeout":
        for _ in range(3):
            tick()                              # no card appears, so no entry should be made
            time.sleep(0.2)
        on_disk.append((stems[0], logged_now(stems[0])))        # still false: no card yet
        return "timed out after 75 min; its process tree was ended and the run went on.\nnothing to show", "timeout"
    if what == "stopped":
        return STOPPED, 0
    if what == "draft":
        time.sleep(0.4)
        open(os.path.join(CARDS, stems[0] + ".md"), "w", encoding="utf-8").write(DRAFT)
        tick()
        return "fake: wrote nothing", 0
    if what == "fragment":
        time.sleep(0.4)
        open(os.path.join(CARDS, stems[0] + ".md"), "w", encoding="utf-8").write(FRAGMENT)
        tick()                                  # logged as a card as it appears, like any write
        return "fake: my write of the card was stopped partway", 0
    if what != "card":
        return what, 1
    time.sleep(0.4)    # as a real batch does: a card cannot appear within the ~1.4 ms in which a
                       # file's timestamp can still read as older than t0 (measured on this machine)
    for s in stems:
        open(os.path.join(CARDS, s + ".md"), "w", encoding="utf-8").write(CARD)
        time.sleep(0.1)
        tick()                                      # each card is logged here, mid-batch
        on_disk.append((s, logged_now(s)))          # ...and on disk before the next one
    return "fake: wrote the card", 0


OLD_H = CARD.replace("2026-12-02", "2026-11-01")   # T_LOOP_H's committed card, stale
open(os.path.join(CARDS, "T_LOOP_H.md"), "w", encoding="utf-8").write(OLD_H)
os.utime(os.path.join(CARDS, "T_LOOP_H.md"), (time.time() - 3600,) * 2)   # written before the run


def stub_git(*args, **kw):
    """Only T_LOOP_H has a card in HEAD; checking it out writes it back, with a NEW mtime, as git does."""
    if args[:2] == ("cat-file", "-e"):
        return types.SimpleNamespace(returncode=0 if "T_LOOP_H" in args[2] else 1)
    if args[:1] == ("checkout",):
        open(os.path.join(CARDS, "T_LOOP_H.md"), "w", encoding="utf-8").write(OLD_H)
    return types.SimpleNamespace(returncode=0)


CHAIN = ["claude-opus-5-5", "claude-opus-5", "claude-sonnet-5"]
ns = {"os": os, "time": time, "json": json, "re": re, "subprocess": subprocess, "sys": sys,
      "say": say, "run_claude": stub_run_claude,
      "CARDS": CARDS, "LOG": written_log, "LOCAL": WORK, "SNAP": r"C:\snap", "ARCH": HERE,
      "CLAUDE": "claude.exe", "BATCH_TIMEOUT": 75 * 60, "stamp": "TEST-0000", "sha": "deadbeef",
      "today": "2026-11-19", "base": "PROMPT {CHECKOUT} {SHA} {CARDS}\n", "log": [],
      "queued_at": time.time(), "cards": types.SimpleNamespace(card_author=card_author, card_truncated=card_truncated,
                                     card_unfinished=card_unfinished,
                                     # commit_cards()/push_cards() replaced commit_and_push() on
                                     # 2026-12-22; this stub did not follow and the per-batch commit
                                     # raised AttributeError, so the suite had been red since.
                                     commit_cards=lambda *a, **k: [],
                                     push_cards=lambda *a, **k: None,
                                     git=stub_git),
      "shutil": shutil,
      # T_LOOP_F was refused on 5.5 in an earlier run, so it starts this one on Opus 5 (2026-12-02)
      "start_step": {"T_LOOP_F": 1}, "start_cause": {},
      "MODEL_CHAIN": CHAIN, "MODEL_NAMES": {"claude-opus-5-5": "Claude Opus 5.5",
                                            "claude-opus-5": "Claude Opus 5",
                                            "claude-sonnet-5": "Claude Sonnet 5"},
      "UNTRIED_MAX_MINUTES": 1,
      # touch_lock() reads these; `dry` is False, so the lock really is rewritten after every call
      "LOCK": LOCK, "dry": False, "LOCK_HELD": LOCK_HELD}
# digest_by_at() and the batch construction come from the SHIPPED file, not hand-built here, so this
# tests what runs (CodeRabbit, PR #1141).
ns["queue"] = ["T_LOOP_A", "T_LOOP_B", "T_LOOP_C", "T_LOOP_D", "T_LOOP_E", "T_LOOP_F", "T_LOOP_G", "T_LOOP_H",
               "T_LOOP_I", "T_LOOP_K"]
ns["BATCH"] = int(re.search(r"^BATCH = (\d+)$", text, re.M).group(1))
ns["ocrd"], ns["manifest"] = set(), []   # none of these papers is a scan
exec(compile("if True:\n" + text[text.index("    batches = [queue["):start], SRC, "exec"), ns)
exec(compile(text[text.index("def digest_by_at(step"):text.index("\nargs = sys.argv[1:]")], SRC, "exec"), ns)
exec(compile(text[text.index("def card_state(path):"):text.index("def run_digest_prep():")], SRC, "exec"), ns)
exec(compile(saver, SRC, "exec"), ns)     # def save_log and def touch_lock, as shipped
# the startup-diagnostic pattern the loop reads, as shipped (CodeRabbit, PR #1141)
pat = text[text.index("STARTUP_FAILURE = re.compile("):]
exec(compile(pat[:pat.index("re.I)"+chr(10)) + len("re.I)"+chr(10))], SRC, "exec"), ns)
built = ns["batches"]
exec(compile(loop, SRC, "exec"), ns)

log = ns["log"]
fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


print("\nlog entries: %s" % json.dumps(log, indent=None))
lines = "\n".join(said)
by_call = [(c["stems"], c["model"]) for c in calls]

# 1. one paper per call, and the chain within the run
check(ns["BATCH"] == 1, "the shipped BATCH is 1: one paper per call to Claude")
check(built == [[s] for s in ns["queue"]],
      "the shipped batch construction gives one paper per batch (%s)" % built)
check(all(len(c["stems"]) == 1 for c in calls), "every call carried exactly one paper")
check(by_call == [(["T_LOOP_A"], CHAIN[0]),                       # timed out: no chain
                  (["T_LOOP_B"], CHAIN[0]),                       # card on the default model
                  (["T_LOOP_C"], CHAIN[0]), (["T_LOOP_C"], CHAIN[1]), (["T_LOOP_C"], CHAIN[2]),
                  (["T_LOOP_D"], CHAIN[0]), (["T_LOOP_D"], CHAIN[1]), (["T_LOOP_D"], CHAIN[2]),
                  (["T_LOOP_E"], CHAIN[0]), (["T_LOOP_E"], CHAIN[1]), (["T_LOOP_E"], CHAIN[2]),
                  (["T_LOOP_F"], CHAIN[1]),
                  (["T_LOOP_G"], CHAIN[0]), (["T_LOOP_G"], CHAIN[1]),
                  (["T_LOOP_H"], CHAIN[0]), (["T_LOOP_H"], CHAIN[1]),
                  (["T_LOOP_I"], CHAIN[0]),
                  (["T_LOOP_K"], CHAIN[0]), (["T_LOOP_K"], CHAIN[1])],
      "each paper walked the chain as far as it had to, in one run (%s)" % by_call)
check(calls[1]["cmd"][1:4] == ["-p", "--model", "claude-opus-5-5"],
      "the default model is passed explicitly, so a card always records which model wrote it")

# 2. a card on a fallback model ends the paper's turn; a refusal on all three does not retry
t = {}
for e in log:                      # the last entry per stem is its outcome
    t[e["stem"]] = e
check(t["T_LOOP_C"]["card_written"] and t["T_LOOP_C"]["model"] == "claude-sonnet-5",
      "a paper refused twice got its card from Sonnet 5, and the log says so")
check(len([e for e in log if e["stem"] == "T_LOOP_C"]) == 3
      and [e["model"] for e in log if e["stem"] == "T_LOOP_C"] == CHAIN,
      "every step of a chained paper is logged, with its own model")
check(all(e["flagged"] for e in log if e["stem"] == "T_LOOP_D") and not t["T_LOOP_D"]["card_written"],
      "a paper refused on every model is logged flagged at each step, with no card")
check("- T_LOOP_D: refused or cut off on every model (%s); digest it by hand, or hand it to ChatGPT after Shafer's "
      "retention check" % ", ".join(CHAIN) in lines,
      "the report says a paper refused on every model needs a hand digest")
refusals = [m for m in said if m.startswith("- T_LOOP_C: the safeguards refused")]
check(refusals == ["- T_LOOP_C: the safeguards refused it on claude-opus-5-5",
                   "- T_LOOP_C: the safeguards refused it on claude-opus-5"],
      "the report names the model each refusal came from (%s)" % refusals)
check(lines.count("refused or cut off on every model") == 1,
      "only the paper refused on all three is announced as needing a hand digest")

# 2b. a write cut off partway is not a card (2026-12-02): the fragment goes, the next model writes it
g = [e for e in log if e["stem"] == "T_LOOP_G"]
check([(e["model"], e["card_written"], e.get("cut_off", False)) for e in g]
      == [(CHAIN[0], False, True), (CHAIN[1], True, False)],
      "a cut-off card is logged not written and cut off, and Opus 5's card is the written one (%s)" % g)
KEPT = os.path.join(WORK, "cut_off_cards", "TEST-0000")
check("- T_LOOP_G: the card was cut off mid-write on claude-opus-5-5; the fragment is moved to %s"
      % os.path.join(KEPT, "T_LOOP_G.claude-opus-5-5.md") in lines,
      "the report says the card was cut off, on which model, and where the fragment went")
check(open(os.path.join(KEPT, "T_LOOP_G.claude-opus-5-5.md"), encoding="utf-8").read() == FRAGMENT,
      "the fragment is kept aside, never deleted: a person's draft would look the same (Devin, #1173)")
check([c["model"] for c in calls if c["stems"] == ["T_LOOP_H"]] == CHAIN[:2],
      "a cut-off REWRITE puts the old card back and still goes to Opus 5: the runner's own restore is not "
      "taken for an edit made during the run (Devin, #1173)")
check("the card it replaced restored" in [m for m in said if m.startswith("- T_LOOP_H: the card was cut")][0],
      "the report says the committed card was restored")
check(open(os.path.join(CARDS, "T_LOOP_H.md"), encoding="utf-8").read() == CARD,
      "and Opus 5's card is what is left for H")
check(open(os.path.join(CARDS, "T_LOOP_G.md"), encoding="utf-8").read() == CARD,
      "what is left on disk is Opus 5's whole card, not the fragment")
check("retried on claude-opus-5 after Claude Opus 5.5" in calls[13]["prompt"],
      "the card written after a cut-off names Opus 5 as its writer")
check(not g[0]["flagged"], "a cut-off is not logged as a refusal: the CLI exited 0")
k = [e for e in log if e["stem"] == "T_LOOP_K"]
check([(e["model"], e["card_written"], e.get("cut_off", False), e["flagged"]) for e in k]
      == [(CHAIN[0], False, True, False), (CHAIN[1], True, False, False)],
      "a classifier stop before any write is logged cut off (not flagged) and Opus 5 writes the card (%s)" % k)
check("- T_LOOP_K: a safety classifier stopped claude-opus-5-5 before it wrote the card" in lines,
      "...and the report says so")
check("after Claude Opus 5.5's write was cut off), 2026-11-19" in calls[13]["prompt"],
      "the card written after a cut-off says so in digest_by, not that the safeguards refused it (CodeRabbit, #1173)")
check(open(os.path.join(CARDS, "T_LOOP_I.md"), encoding="utf-8").read() == DRAFT,
      "a session's unfinished card saved during the call is left exactly where it is (CodeRabbit, #1173)")
check("- T_LOOP_I: an unfinished card names a session as its writer; left where it is for a person" in lines,
      "...and the report says so")
check([e.get("cut_off", False) for e in log if e["stem"] == "T_LOOP_I"] == [False],
      "...and it is neither a card nor a cut-off, so no later run carries it down the chain")

# 3. an unavailable model ends that step for the rest of the run
check(t["T_LOOP_E"]["untried"] is True and not t["T_LOOP_E"]["flagged"],
      "a step the unavailable model never saw is logged untried, not flagged")
check("NOTE: claude-sonnet-5 is not available to this CLI" in lines,
      "the unavailable model is named in the report")
check((["T_LOOP_F"], CHAIN[2]) not in by_call,
      "the next paper's Sonnet 5 step was skipped, not tried again")
check("- T_LOOP_F: not tried on claude-sonnet-5, which is not available this run; it stays queued at "
      "that step" in lines, "the skipped step is reported")
check(not any(e["stem"] == "T_LOOP_F" and e["model"] == "claude-sonnet-5" for e in log),
      "the skipped step is not logged, so it counts as no try at all")

# 4. a paper carried over from the log starts at its own step
check([c["model"] for c in calls if c["stems"] == ["T_LOOP_F"]] == ["claude-opus-5"],
      "a paper the log left on Opus 5 started there, and was not tried on Opus 5.5 again")

# 5. digest_by names the model, and says why for a fallback
check("digest_by: Claude Opus 5.5 (unattended digest_run.py), 2026-11-19" in calls[1]["prompt"],
      "the default model's card is told to say Claude Opus 5.5")
check("digest_by: Claude Opus 5 (unattended digest_run.py, retried on claude-opus-5 after Claude Opus 5.5's "
      "safeguards refused it), 2026-11-19" in calls[3]["prompt"],
      "the first fallback's card names Opus 5 and what refused it")
check("digest_by: Claude Sonnet 5 (unattended digest_run.py, retried on claude-sonnet-5 after Claude Opus 5's "
      "safeguards refused it), 2026-11-19" in calls[4]["prompt"],
      "the second fallback's card names Sonnet 5 and Opus 5 before it")
check(all("unattended" in c["prompt"].split("digest_by: ", 1)[1].split("\n")[0] for c in calls),
      "every digest_by still says 'unattended', which cards.card_author() reads")

# 6. what the earlier tests covered, unchanged by the chain
check(all(t[s]["exit"] == "timeout" and not t[s]["card_written"] for s in ("T_LOOP_A",)),
      "a timed-out paper is counted with exit 'timeout' and no card")
check(t["T_LOOP_A"]["untried"] is False and t["T_LOOP_D"]["untried"] is False,
      "a refusal or a timeout is a try; only an unavailable model or a logged-out CLI is not")
check(by_call.count((["T_LOOP_A"], CHAIN[1])) == 0,
      "a timeout does NOT descend the chain: only a safeguard refusal does")
check(not any(e["exit"] == "running" for e in log), "no entry is left at the provisional 'running'")
check(all(isinstance(e["minutes"], (float, int)) for e in log), "every entry has minutes")
i_card = lines.index("- T_LOOP_B: card written")
i_out = lines.index("fake: wrote the card")
check(i_card < i_out, "the card was reported as it appeared, before the batch's output block")
check(json.load(open(written_log))[0]["stem"] == "T_LOOP_A", "digest_run_log.json was written during the run")
seen = dict(on_disk)
check(seen.get("T_LOOP_A") is False, "a paper with no card is NOT logged as carded")
check(seen.get("T_LOOP_B") and seen.get("T_LOOP_C"),
      "each card was on disk in the log by the time its own tick() returned, not at the end of the batch "
      "(observed: %s)" % on_disk)
check("- T_LOOP_A: NO CARD (see output)" in lines, "a batch with no card still says so")
check(lines.count("## Batch") == len(calls), "every call appears in the report")
check(lines.count("## Batch 3: T_LOOP_C (on claude-opus-5)") == 1, "the report names the model each call ran on")

# 7. the lock is refreshed after every paper (2026-12-02): a whole-backlog run outlives LOCK_FOREIGN_HOURS
check(lock_seen == list(range(1, len(calls) + 1)),
      "every call found the lock file, though the call before it deleted one: the loop rewrites it after "
      "every paper (found it on calls %s of %d)" % (lock_seen, len(calls)))
check(os.path.exists(LOCK), "the lock is in place when the run ends")
held = json.load(io.open(LOCK, encoding="utf-8"))
check(held == LOCK_HELD, "the refreshed lock still names the same pid, host and started (%s)" % held)

# 8. the DEFAULT model unavailable stops the run, rather than skipping its step paper by paper: nothing
#    could be digested anyway, and a run that kept going would log a try against every paper in the queue.
#    The same loop again, in a namespace of its own.
stop_calls = []


def stub_default_gone(cmd, prompt, scratch, timeout, tick=None, poll=5.0):
    stop_calls.append(cmd[cmd.index("--model") + 1])
    return "There's an issue with the selected model (claude-opus-5-5). It may not exist.", 1


stop_said = []
ns2 = dict(ns, run_claude=stub_default_gone, log=[], say=stop_said.append, start_step={},
           queue=["T_STOP_A", "T_STOP_B"], LOG=os.path.join(WORK, "stop_log.json"))
exec(compile("if True:\n" + text[text.index("    batches = [queue["):start], SRC, "exec"), ns2)
exec(compile(saver, SRC, "exec"), ns2)     # save_log() and touch_lock() bound to ns2's log and LOG
exec(compile(loop, SRC, "exec"), ns2)
check(any(e.get("stem") == "T_STOP_A" and e.get("untried") for e in
          json.load(io.open(os.path.join(WORK, "stop_log.json"), encoding="utf-8"))),
      "the untried paper is saved to stop_log.json when the default model is unavailable (CodeRabbit, PR #1169)")
check(stop_calls == ["claude-opus-5-5"],
      "the run stopped after the first call: the default model being gone is not retried paper by paper (%s)"
      % stop_calls)
check(any(m.startswith("STOPPED: the default model claude-opus-5-5 is not available") for m in stop_said),
      "the report says why the run stopped, and which constant to check")
check(bool(ns2["stopped"]) and not ns2["model_down"],
      "the run is STOPPED rather than the default model's step being marked down and every paper skipped")
check(not any("not tried on" in m for m in stop_said),
      "the second paper is not reported as skipped: the run ended before it")
check([e["stem"] for e in ns2["log"]] == ["T_STOP_A"] and ns2["log"][0]["untried"] is True,
      "the paper the CLI never ran is logged untried, so nothing counts against its tries")

# 9. two fragments of one paper by one model are both kept: the second never overwrites the first, which may be a
#    session's draft without a digest_by line (CodeRabbit, PR #1173)
for i in range(2):
    open(os.path.join(CARDS, "T_LOOP_J.md"), "w", encoding="utf-8").write("frag %d" % i)
    ns["discard_fragment"]("T_LOOP_J", KEPT, "claude-opus-5")
both = sorted(f for f in os.listdir(KEPT) if f.startswith("T_LOOP_J."))
check(both == ["T_LOOP_J.claude-opus-5-2.md", "T_LOOP_J.claude-opus-5.md"]
      and sorted(open(os.path.join(KEPT, f), encoding="utf-8").read() for f in both) == ["frag 0", "frag 1"],
      "a second fragment of one paper goes to a file of its own (%s)" % both)

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
