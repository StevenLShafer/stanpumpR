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
NAMES = {"_read_unpushed", "_remember_unpushed", "stranded_cards"}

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


ns = {"json": json, "os": os, "git": stub_git, "BRANCH": "digests/working",
      "UNPUSHED": os.path.join(tmp, "unpushed.json")}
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
check(sorted(stranded("RUN-2", say=say)) == [A, B], "an earlier run's committed cards are published")

# The run's own cards are already in `paths`; returning them again would double them.
remember("RUN-2", [C])
IN_HEAD.add(C)
check(sorted(stranded("RUN-2", say=say)) == [A, B], "the run's own stamp is not returned to it")

# A card renamed or retired since is DROPPED: _commit_on_master() returns None for a path HEAD does
# not hold, which would fail the push for every card in it.  Cards were renamed on 2026-12-26.
IN_HEAD.discard(B)
said[:] = []
check(stranded("RUN-2", say=say) == [A], "a card no longer in HEAD is dropped, not carried")
check(any("left out" in s for s in said), "and dropping it is said out loud")

io.open(ns["UNPUSHED"], "w", encoding="utf-8").write("{ not json")
check(read() == {} and stranded("RUN-2", say=say) == [], "an unreadable record reads as nothing owed")

# push_cards() has to ASK for them, and clear the record only once the push itself succeeded.
src = io.open(os.path.join(HERE, "cards.py"), encoding="utf-8").read()
push = src[src.index("def push_cards"):]
check("stranded_cards(" in push, "push_cards() publishes the stranded cards")
check(push.index("stranded_cards(") < push.index("nothing to push"),
      "recovery runs BEFORE the empty-batch return, so a run with nothing new still publishes")
check(push.index("os.remove(UNPUSHED)") > push.index('say("cards: pushed'),
      "the record is cleared only after the push succeeded")

print("\n%d check(s) passed" % checked)
