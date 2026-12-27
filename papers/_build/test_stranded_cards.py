"""Cards committed by a run that died before its push are published by a later run.
python test_stranded_cards.py

Why this exists: digest_run.py commits after every batch and pushes once at the end, so a run that
stops in between leaves finished cards committed on digests/working and in no pull request.  That is
how 832 cards sat for five days, and 994 more until PR #1425, both recovered by hand.  CodeRabbit and
Devin both reported it on PR #1456; this is the check that it stays fixed.

The pieces are lifted out of cards.py by syntax, as the other suites do, so nothing in the real
archive is touched and no git repository is needed: `git` is a stub that says which paths HEAD holds.
"""

import ast
import io
import json
import os
import sys
import tempfile
import types

HERE = os.path.dirname(os.path.abspath(__file__))
NAMES = {"_read_unpushed", "_remember_unpushed", "stranded_cards", "push_cards"}

tree = ast.parse(io.open(os.path.join(HERE, "cards.py"), encoding="utf-8").read())
keep = [n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name in NAMES]
missing = NAMES - {n.name for n in keep}
if missing:
    sys.exit("FAIL: cards.py no longer defines %s" % ", ".join(sorted(missing)))

tmp = tempfile.mkdtemp(prefix="stranded_")
IN_HEAD = set()


def stub_git(*a):
    """git as it really behaves, which is the point of this stub.

    `git rev-parse HEAD:<missing>` does NOT print nothing: it ECHOES the expression to stdout and
    exits 128 (measured, PR #1459).  A stub that returned "" for a missing path modelled the
    assumption instead of git, which is why the first version of this suite passed while the code
    kept every path it meant to drop.  cat-file -e is the existence test: 0 present, 128 missing."""
    if a[0] == "cat-file" and a[1] == "-e" and a[2].startswith("HEAD:"):
        return types.SimpleNamespace(stdout="", returncode=0 if a[2][len("HEAD:"):] in IN_HEAD else 128)
    if a[0] == "rev-parse" and a[1].startswith("HEAD:"):
        p = a[1][len("HEAD:"):]
        return (types.SimpleNamespace(stdout="blob\n", returncode=0) if p in IN_HEAD
                else types.SimpleNamespace(stdout=a[1] + "\n", returncode=128))
    return types.SimpleNamespace(stdout="", returncode=0)


# Text the screen will read for each stem: "PEERREVIEW" marks one it must refuse, "" is a paper
# whose text is gone -- which is what a RENAMED paper looks like, and must NOT be refused.
TEXT_OF = {}
ns = {"json": json, "os": os, "git": stub_git, "BRANCH": "digests/working",
      "UNPUSHED": os.path.join(tmp, "unpushed.json"),
      "TREE": tmp, "ARCH": tmp, "HERE": tmp,
      "stem_of": lambda path: os.path.basename(path)[:-3],
      "extracted_text": lambda path: TEXT_OF.get(os.path.basename(path)[:-4], "body text"),
      "in_review_reason": lambda pdf, text=None: ("page 1 says for peer review"
                                                  if "PEERREVIEW" in (text or "") else None)}


def on_disk(*paths):
    """The card files themselves: a card a person removed from the worktree is not published."""
    for q in paths:
        full = os.path.join(tmp, q)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        io.open(full, "w", encoding="utf-8").write("# a card\n")
exec(compile(ast.Module(keep, []), "cards.py", "exec"), ns)
remember, stranded, read = ns["_remember_unpushed"], ns["stranded_cards"], ns["_read_unpushed"]

checked = 0


def check(cond, what):
    global checked
    if not cond:
        sys.exit("FAIL: %s" % what)
    checked += 1
    print("  ok  %s" % what)


said = []
say = said.append

check(read() == {}, "no record yet reads as nothing owed")
check(stranded("RUN-2", say=say) == [], "nothing owed means nothing to publish")

A, B, C = "papers/digests/PMID_1.md", "papers/digests/PMID_2.md", "papers/digests/PMID_3.md"
remember("RUN-1", [A, B])
IN_HEAD.update({A, B})
on_disk(A, B)
check(sorted(stranded("RUN-2", say=say)) == [A, B], "an earlier run's committed cards are published")

# The stamp has minute resolution, so a run that restarts within the same minute shares it with the
# run that died.  Its entry must NOT be skipped: push_cards() unions these with its own paths, so an
# uninterrupted run sees no duplicate, while skipping lost the predecessor's cards (CodeRabbit, #1459).
remember("RUN-2", [C])
IN_HEAD.add(C)
on_disk(C)
check(sorted(stranded("RUN-2", say=say)) == [A, B, C],
      "a run sharing a stamp with a dead predecessor still recovers its cards")

# A card renamed or retired since is DROPPED: _commit_on_master() returns None for a path HEAD does
# not hold, which would fail the push for every card in it.  Cards were renamed on 2026-12-26.
IN_HEAD.discard(B)
said[:] = []
check(sorted(stranded("RUN-2", say=say)) == [A, C], "a card no longer in HEAD is dropped, not carried")
check(any("left out" in s for s in said), "and dropping it is said out loud")

io.open(ns["UNPUSHED"], "w", encoding="utf-8").write("{ not json")
check(read() == {} and stranded("RUN-2", say=say) == [], "an unreadable record reads as nothing owed")

# A write that fails must leave the PREVIOUS record intact: open(..., "w") truncates first, so a
# stopped write lost every earlier batch in the one file meant to survive a run that dies.
io.open(ns["UNPUSHED"], "w", encoding="utf-8").write(json.dumps({"RUN-1": [A]}))
class _Boom:
    @staticmethod
    def dump(*a, **k):
        raise OSError("disk full")
    load = staticmethod(json.load)
_real_json = ns["json"]
ns["json"] = _Boom
try:
    remember("RUN-9", [C])
finally:
    ns["json"] = _real_json
check(read() == {"RUN-1": [A]}, "a failed write leaves the previous record intact")

# A card a person removed from the worktree is withdrawn, not published.
io.open(ns["UNPUSHED"], "w", encoding="utf-8").write(json.dumps({"RUN-1": [A, B]}))
IN_HEAD.clear(); IN_HEAD.update({A, B})
os.remove(os.path.join(tmp, B))
said[:] = []
check(stranded("RUN-9", say=say) == [A], "a card withdrawn from the worktree is not published")
check(any("withdrawn" in s for s in said), "and the withdrawal is said out loud")
on_disk(B)

# A paper the peer-review screen now refuses is never published: the card is the public artefact,
# and recovery would otherwise push it without the digest queue ever screening it again.
TEXT_OF[os.path.basename(B)[:-3]] = "PEERREVIEW manuscript for review"
said[:] = []
check(stranded("RUN-9", say=say) == [A], "a card whose paper now reads as under review is held back")
check(any("peer review" in s for s in said), "and the reason is said out loud")
del TEXT_OF[os.path.basename(B)[:-3]]

# ...but MISSING text is not a changed decision -- it is what a renamed paper looks like, and the
# six renamed on 2026-12-26 would every one have been held back by card_refusal()'s no-text rule.
TEXT_OF[os.path.basename(B)[:-3]] = ""
check(sorted(stranded("RUN-9", say=say)) == [A, B], "a paper whose text is gone is still published")
del TEXT_OF[os.path.basename(B)[:-3]]

# push_cards() is CALLED, not read: a source-text assertion passes even when the behaviour is wrong
# (CodeRabbit, PR #1459).  Everything it reaches outside the recovery is stubbed, and the paths it
# hands the branch builder are captured.
given = []
ns["_commit_on_master"] = lambda paths, msg: (given.append(sorted(paths)) or "cafe1234")
ns["_run_message"] = lambda stamp, stems, sha: os.path.join(tmp, "msg.txt")
io.open(os.path.join(tmp, "msg.txt"), "w", encoding="utf-8").write("a message\n")
ns["PUSH_PREFIX"] = "claude/digests-"
ns["HERE"] = tmp
os.makedirs(os.path.join(tmp, "digest_runs"), exist_ok=True)
ns["TREE"] = tmp
ns["CARDS"] = tmp
ns["subprocess"] = types.SimpleNamespace(
    run=lambda *a, **k: types.SimpleNamespace(returncode=0, stdout="https://pr", stderr=""),
    TimeoutExpired=Exception)
push_cards = ns["push_cards"]

# an interrupted run left A; this run commits nothing at all
io.open(ns["UNPUSHED"], "w", encoding="utf-8").write(json.dumps({"RUN-1": [A]}))
IN_HEAD.clear(); IN_HEAD.add(A)
given[:] = []
push_cards("RUN-9", [], ["PMID_1"], "deadbeef", say=say)
check(given == [[A]], "a run that commits nothing still publishes an earlier run's cards")
check(not os.path.exists(ns["UNPUSHED"]), "and the record is cleared once the push succeeded")

# and with cards of its own, both go in one branch
io.open(ns["UNPUSHED"], "w", encoding="utf-8").write(json.dumps({"RUN-1": [A]}))
IN_HEAD.add(C)
given[:] = []
push_cards("RUN-9", [C], ["PMID_3"], "deadbeef", say=say)
check(given == [[A, C]], "an earlier run's cards are published alongside this run's")



# The compatibility wrapper must delegate even when nothing was committed, or a caller using it
# skips recovery entirely -- and it is kept for exactly such a caller (CodeRabbit, PR #1459).
wrap = [n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name == "commit_and_push"]
if not wrap:
    sys.exit("FAIL: cards.py no longer defines commit_and_push")
asked = []
wns = dict(ns)
wns["commit_cards"] = lambda *a, **k: []                       # this run wrote nothing
wns["push_cards"] = lambda stamp, paths, *a, **k: asked.append(list(paths)) or "a-branch"
exec(compile(ast.Module(wrap, []), "cards.py", "exec"), wns)
got = wns["commit_and_push"]("RUN-9", ["PMID_1"], "deadbeef", say=say)
check(asked == [[]] and got == "a-branch",
      "commit_and_push() delegates to push_cards() even with nothing committed")

print("\n%d check(s) passed" % checked)
