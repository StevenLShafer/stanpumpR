"""Where the paper digests (evidence cards) live, and how a run's new cards reach the repository.

The cards moved out of this archive into the stanpumpR repository on 2026-10-29 (PR #622), under
`papers/digests/`, so that a card travels with the code its `checked_against:` line names.  The
PDFs stay here, because they are copyrighted; the cards are facts and paraphrase and are public.

For the first hours after the move the scripts still wrote to `stanpumpRPapers\\digests\\` while
master held its own copy, and the two diverged three times in one day (PRs #622 and #623).  So
the write target is now a git worktree of the repository, pinned to master, and this module is
the single place that says where that is:

    TREE   a worktree of REPO, kept on the local branch `digests/working`
    CARDS  TREE\\papers\\digests -- the cards, the only directory a run writes to
    DIG    this archive's `digests\\`, which now holds ONLY the generated STATUS.md and REVIEW.md
           (they describe the archive's PDFs and would churn in every commit)

`sync()` brings the worktree up to date with origin/master before a run, without dropping a card
master does not have yet; `commit_and_push()` puts the run's own cards on their own branch, cut
from origin/master, afterwards, so they arrive as a pull request instead of as loose files in a
checkout nobody is looking at.  Neither ever touches the shared checkout at REPO beyond fetching
it.  The digest session also commits hand-written cards here, on digests/working (2026-10-29), so
neither function may assume the worktree's commits or uncommitted files are the runner's.
"""
import json
import os
import re
import subprocess
import time

REPO = r"C:\dev\stanpumpR"
TREE = r"C:\dev\stanpumpR-digests"
CARDS = os.path.join(TREE, "papers", "digests")
BRANCH = "digests/working"              # the worktree's own branch; never pushed under this name
PUSH_PREFIX = "claude/digests-"         # one pushed branch per run, so nothing is ever force-pushed
CARD_BRANCH_DAYS = 60                   # how far back unmerged_cards() looks; see its docstring

HERE = os.path.dirname(os.path.abspath(__file__))
# Cards committed on digests/working but not yet pushed.  A run commits after every batch and pushes
# once at the end, so a run that dies in between leaves finished cards committed and in no pull
# request: that is how 832 cards sat for five days and 994 more until #1425, both recovered by hand.
# Only paths the runner itself recorded go in here, never "everything ahead of origin/master", which
# would sweep in a session's own commits (CodeRabbit and Devin, PR #1456).
UNPUSHED = os.path.join(HERE, "digest_runs", "unpushed.json")
ARCH = os.path.dirname(HERE)
from inreview import extracted_text, in_review_reason   # recovery screens again (PR #1459)
DIG = os.path.join(ARCH, "digests")     # STATUS.md and REVIEW.md only


# ------------------------------------------------------------------ the shared run lock
# digest_run.py and reread_run.py share _build/digest_run.lock, so they take it the same way (CodeRabbit, PR #1306):
#   - a lock is CREATED whole or not at all: written to a private file and moved into place by an operation that
#     refuses an existing destination (os.rename on Windows; os.link elsewhere, where rename would overwrite), so a
#     reader never sees half a lock;
#   - clearing a stale lock and taking the new one happen as ONE step, under an OPERATING-SYSTEM file lock (the
#     gate: msvcrt.locking on Windows, fcntl.flock elsewhere).  Under it a runner re-reads the lock and proceeds only
#     if it is absent or still exactly the text it judged stale; otherwise another runner has it, and it stops.  The
#     system releases the gate when its holder exits, however it exits, so a gate never goes stale and there is no
#     recovery step to race over (CodeRabbit, PR #1306: a gate that is a file to create and remove needs its own
#     stale-gate recovery, which raced as the run lock's had).  The gate file lives in the local temp folder, never
#     removed, keyed by the lock's path: OS locks are per machine, and coordination BETWEEN machines is the run
#     lock's own rule (another host's lock is respected for 12 hours).


def _gate_path(path):
    import hashlib
    import tempfile
    key = hashlib.sha256(os.path.abspath(path).lower().encode("utf-8")).hexdigest()[:16]
    return os.path.join(tempfile.gettempdir(), "stanpumpR-runlock-%s.gate" % key)


def _hold_gate(path, wait):
    """An open file holding the OS lock on `path`'s gate, or None after `wait` seconds."""
    deadline = time.time() + wait
    f = open(_gate_path(path), "a+")
    while True:
        try:
            if os.name == "nt":
                import msvcrt
                f.seek(0)
                msvcrt.locking(f.fileno(), msvcrt.LK_NBLCK, 1)
            else:
                import fcntl
                fcntl.flock(f.fileno(), fcntl.LOCK_EX | fcntl.LOCK_NB)
            return f
        except OSError:
            if time.time() > deadline:
                f.close()
                return None
            time.sleep(0.1)


def _release_gate(f):
    try:
        if os.name == "nt":
            import msvcrt
            f.seek(0)
            msvcrt.locking(f.fileno(), msvcrt.LK_UNLCK, 1)
        else:
            import fcntl
            fcntl.flock(f.fileno(), fcntl.LOCK_UN)
    finally:
        f.close()


def _create_whole(path, text):
    """True when `path` was created holding `text`; False when it already exists."""
    import socket
    tmp = "%s.%d.%s.tmp" % (path, os.getpid(), socket.gethostname())
    with open(tmp, "w", encoding="utf-8") as f:
        f.write(text)
    try:
        if os.name == "nt":
            os.rename(tmp, path)          # refuses an existing destination on Windows
            return True
        os.link(tmp, path)                # refuses an existing destination on POSIX
        os.remove(tmp)
        return True
    except FileExistsError:
        os.remove(tmp)
        return False


def pid_alive(pid):
    """Is that process still running? Reached when a lock file names one.

    tasklist exists only on Windows, and this is on the path a --dry run takes whenever a lock
    file is present -- so off Windows it raised FileNotFoundError and the run died before the
    queue (CodeRabbit, PR #846, after the same shape of failure with winreg). signal 0 asks the
    kernel without sending anything, and PermissionError means someone else's process, which is
    still a process.  It lives here, and not in digest_run.py where it was written, because
    digest_prep.py judges a stale lock the same way and a second copy of a liveness test is how
    the two come to disagree (2027-01-02).
    """
    if os.name == "nt":
        out = subprocess.run(["tasklist", "/FI", "PID eq %d" % pid, "/NH"],
                             capture_output=True, text=True).stdout
        return str(pid) in out
    try:
        os.kill(pid, 0)
    except PermissionError:
        return True
    except OSError:
        return False
    return True


def take_run_lock(path, record, judged=None, wait=30):
    """Take the run lock at `path`, holding `record` (a dict, as JSON).

    `judged` is the lock's text when the caller read it and judged it stale (None when there was no lock).  Under the
    OS gate the lock is taken only if it is absent, or still holds exactly `judged` (then it is replaced).  Returns
    True when taken, False when another runner holds it or the gate stayed busy for `wait` seconds."""
    import json
    gate = _hold_gate(path, wait)
    if gate is None:
        return False
    try:
        if os.path.exists(path):
            now = open(path, encoding="utf-8", errors="replace").read()
            if judged is None or now != judged:
                return False              # a live lock, or one another runner took since it was judged
            os.remove(path)
        return _create_whole(path, json.dumps(record))
    finally:
        _release_gate(gate)


def release_run_lock(path, record, wait=30):
    """Give up the run lock at `path`, but only while it still holds exactly `record`.

    The lock is TAKEN ASIDE first (os.replace, atomic) and only then read, because reading it by path
    and then removing it by path are two operations and the file can be rewritten in between.  The OS
    gate cannot stop that: _gate_path() puts the gate in this computer's temp directory, so it
    serialises copies HERE and the Google Drive client is not a participant -- Drive can deliver
    another computer's lock, taken over under the caller's foreign-hours rule, in that window, and a
    bare os.remove() then deletes the SUCCESSOR's lock and leaves that run unprotected.  CodeRabbit
    raised this on PR #1514, first against the read-then-remove form and then correctly against the
    gate itself; it is reproducible, by replacing the file between the read and the removal.

    Once the file has been moved aside, this copy holds the only reference to those bytes, so in the
    ordinary case -- the lock is ours -- there is no window left at all: the bytes removed are the
    bytes inspected.  When it turns out to be a successor's, it is put back exactly as it was.

    WHAT REMAINS, AND IS ACCEPTED (Steven L. Shafer, 2027-01-02, "Leave it accepted"): between taking
    the lock aside and putting it back the path is briefly free, so a lock created in that moment is
    overwritten by the restore.  Reaching it needs a takeover to have happened already and a second
    lock to arrive inside those microseconds, and the restore leaves the successor's own lock in
    place, so the run that holds the lock still has one.  The alternative was weighed and declined:
    releasing nothing at all closes the race completely, since a finished copy's pid is dead and the
    next one clears its lock anyway, but it leaves a lock file lying between runs and makes another
    computer wait out the caller's foreign-hours rule -- twelve hours for digest_prep.py -- rather
    than seconds.  Not to be reopened in an audit without his decision; Drive's sync timing is not
    testable from here, so the reasoning above is reasoned and not measured.

    Returns True when this copy's lock was removed, False when it was another's, already gone, or the
    gate stayed busy.
    """
    import json, socket
    gate = _hold_gate(path, wait)
    if gate is None:
        return False
    aside = "%s.release.%d.%s.tmp" % (path, os.getpid(), socket.gethostname())
    try:
        try:
            os.replace(path, aside)       # atomic: those bytes are now this copy's alone
        except OSError:
            return False                  # already gone: nothing of ours to give up
        if open(aside, encoding="utf-8", errors="replace").read() == json.dumps(record):
            os.remove(aside)
            return True
        os.replace(aside, path)           # a successor's lock: put it back as it was
        return False
    finally:
        _release_gate(gate)


def git(*args, tree=None, check=False):
    """Run git in TREE (or `tree`) and return the completed process."""
    return subprocess.run(["git", "-C", tree or TREE] + list(args),
                          capture_output=True, text=True, check=check)


def _in_master_history(path, blob):
    """True if `blob` was ever origin/master's content of `path`, so a squash merge or a later
    revision on master still counts as master having had it."""
    return blob in git("log", "--format=", "--raw", "--no-abbrev", "origin/master", "--", path).stdout


def cards_not_in_master(ref):
    """The card paths `ref` itself added or changed (since its merge base with origin/master) whose
    content master has never held: what a reset to master, or a re-digest, would throw away."""
    names = git("diff", "--name-only", "--diff-filter=AM", "origin/master..." + ref,
                "--", "papers/digests").stdout.split()
    out = []
    for p in names:
        if os.path.basename(p) == "README.md":
            continue
        blob = git("rev-parse", "%s:%s" % (ref, p)).stdout.strip()
        if blob and not _in_master_history(p, blob):
            # A squash-merged PR puts only its branch's LAST version of a card into master's history, so a version
            # revised on the branch before the merge is never found above.  When master's own version of the card
            # was committed after this one, this one was superseded, not left unmerged (2026-11-09: #662's runner
            # version of PMID_3364955, reviewed on the branch and squash-merged, kept being "kept" and the merge of
            # master into digests/working conflicted on it).
            m_time = git("log", "-1", "--format=%ct", "origin/master", "--", p).stdout.strip()
            r_time = git("log", "-1", "--format=%ct", ref, "--", p).stdout.strip()
            if m_time and r_time and int(m_time) > int(r_time):
                continue
            out.append(p)
    return out


def stem_of(path):
    return os.path.splitext(os.path.basename(path))[0]


def sync(say=print):
    """Make sure the worktree exists and is up to date with origin/master.  Returns master's short sha.

    The worktree is not only the runner's: the digest session commits hand-written cards on
    digests/working here and pushes them as its own PRs.  So it is moved to origin/master only when
    that loses nothing (2026-10-29, after a reset would have dropped PMID_8357297's hand-written card,
    committed and pushed for #629 but not merged, and the next run would have digested it again):
      - uncommitted cards (a crashed run's, or a session's work in progress) are kept;
      - committed cards that master has never held are kept, and origin/master is MERGED in instead;
      - otherwise the branch is reset to origin/master, as before.
    """
    if not os.path.isdir(os.path.join(TREE, ".git")) and not os.path.exists(os.path.join(TREE, ".git")):
        r = subprocess.run(["git", "-C", REPO, "worktree", "add", "-B", BRANCH, TREE, "origin/master"],
                           capture_output=True, text=True)
        if r.returncode:
            raise SystemExit("cards.sync: cannot create the worktree at %s:\n%s" % (TREE, r.stderr.strip()))
        say("cards: created the digests worktree at %s" % TREE)

    # --prune, and all branches rather than just master: a merged run's branch is deleted on the
    # remote, and without pruning its stale remote-tracking ref makes unmerged_branches() warn about
    # it for ever (it did, on the first two runs after the move).
    if git("fetch", "origin", "--prune", "-q").returncode:
        raise SystemExit("cards.sync: cannot fetch origin in %s" % TREE)

    dirty = git("status", "--porcelain", "--", "papers/digests").stdout.strip()
    ahead = cards_not_in_master("HEAD")
    if dirty or ahead:
        if dirty:
            say("cards: %d card(s) in %s are uncommitted (a run that did not finish, or a session working "
                "here); keeping them" % (len(dirty.splitlines()), CARDS))
        if ahead:
            say("cards: %d card(s) committed on %s are not in master yet (%s); keeping them"
                % (len(ahead), BRANCH, ", ".join(stem_of(p) for p in ahead[:8]) + (", ..." if len(ahead) > 8 else "")))
        # bring master's cards in without dropping anything; git refuses to overwrite a modified file
        if git("merge-base", "--is-ancestor", "origin/master", "HEAD").returncode == 0:
            say("cards: %s already contains origin/master; nothing to merge" % BRANCH)
        else:
            r = git("merge", "-q", "--no-edit", "origin/master")
            if r.returncode:
                git("merge", "--abort")
                behind = git("rev-list", "--count", "HEAD..origin/master").stdout.strip()
                say("cards: could not merge origin/master into %s (%s); the worktree stays %s commit(s) behind "
                    "master, and the queue skips every card master has"
                    % (BRANCH, (r.stderr or r.stdout).strip()[:200], behind))
            else:
                say("cards: merged origin/master into %s instead of resetting it" % BRANCH)
    else:
        if git("checkout", "-q", "-B", BRANCH, "origin/master").returncode:
            raise SystemExit("cards.sync: cannot move %s to origin/master in %s" % (BRANCH, TREE))

    sha = git("rev-parse", "--short", "origin/master").stdout.strip()
    if not sha:
        raise SystemExit("cards.sync: cannot read origin/master in %s" % TREE)
    os.makedirs(CARDS, exist_ok=True)
    return sha


def unmerged_cards():
    """{stem: branch} for every card ANY recent remote branch carries that master has never held.

    NOT `git branch --no-merged`: a squash-merged branch's commits never become ancestors of master,
    so every past run would look unmerged for ever.  What matters is only whether a branch carries a
    card master lacks (cards_not_in_master() compares the content, from the branch's merge base).

    EVERY remote branch is searched, not just this runner's.  Until 2026-11-26 the search was
    `origin/<PUSH_PREFIX>*`, i.e. the runner's own branches alone, on the belief that cards are
    written only by a digest run or by a digest session working by hand.  That has stopped being
    true: a session that BUILDS A DRUG now cards the paper it built from, on its own branch, in the
    same pull request.  Those branches are named for the drug, so the prefix never matched them and
    the run could not see their cards -- it wrote its own, and the two collided as an add/add
    conflict when both reached master.  That happened FOUR times on 2026-11-26 alone (DeJongh 2014
    in #949, Ilias 2000 in #983, and both anakinra papers in #984), each costing a hand merge of two
    cards for one paper, and it also wedged the digest queue: a worktree that cannot merge master
    skips every paper, so six consecutive runs wrote nothing.

    The cost of looking wider is a card held ONLY by a branch nobody will ever merge, which would be
    suppressed for ever and never written.  Hence CARD_BRANCH_DAYS: a branch whose tip has not moved
    in that long no longer counts, so an abandoned branch releases its hold.  A card that IS
    suppressed is visible rather than silent -- unmerged_branches() names the holding branch, and
    digest_run.py prints it as a NOTE before the queue.
    """
    cutoff = time.time() - CARD_BRANCH_DAYS * 86400
    lines = git("branch", "-r", "--format=%(refname:short) %(committerdate:unix)").stdout.splitlines()
    held = {}
    for line in lines:
        name, _, ts = line.strip().rpartition(" ")
        if not name or name.endswith("/HEAD"):
            continue
        try:
            if int(ts) < cutoff:
                continue
        except ValueError:                 # no date: keep the branch rather than lose a card
            pass
        for p in cards_not_in_master(name):
            held.setdefault(stem_of(p), name)
    return held


def unmerged_branches():
    """Remote branches holding a card master does not have, as 'branch (n card(s))'."""
    counts = {}
    for b in unmerged_cards().values():
        counts[b] = counts.get(b, 0) + 1
    return ["%s (%d card(s))" % (b, n) for b, n in sorted(counts.items())]


def master_cards():
    """Stems with a card on origin/master."""
    names = git("ls-tree", "--name-only", "origin/master", "papers/digests/").stdout.split()
    return {stem_of(p) for p in names if p.endswith(".md") and os.path.basename(p) != "README.md"}


def card_truncated(path):
    """True for a card cut off before it was finished: a fragment that is not a card.

    A file in papers/digests counted as a digest merely by existing, so a card cut off mid-write
    counted as DONE: it was listed under "Card format problems" in STATUS.md on every run and never
    went back into the queue.  PMID_28811141.md (Strange 2017) sat like that from the unattended run
    of 2026-11-18 until 2026-11-30: eight lines, ending mid-field at "digest_by: ...," with no closing
    frontmatter and no body.

    The test is deliberately NARROW, because the queue's next step overwrites the card: a card is
    truncated only when its frontmatter is never closed AND it has none of the template's section
    headings.  A card with a template nit (a missing section) or a YAML quoting error in a hand edit
    still has its closing --- and its body, and is NOT re-queued; rewriting it would destroy work.
    It needs no PyYAML, unlike the format check below.  digest_run.py still rewrites only a card the
    unattended runner wrote (cards.card_author()), so a truncated hand-written card is listed for a
    person, never overwritten."""
    # errors="replace": a write interrupted MID-CHARACTER -- exactly the fault this test exists for --
    # leaves invalid UTF-8, and a strict decode would raise here, inside the per-PDF loop, aborting
    # the script before the manifest and STATUS.md are written (CodeRabbit, PR 1094).  Replaced, the
    # broken tail still leaves no closing --- and no headings, so the fragment is judged truncated.
    try:
        text = open(path, encoding="utf-8", errors="replace").read().replace("\r\n", "\n")
    except OSError:
        return False
    # re.match anchors at the START of the file: a "---" pair somewhere in the body is not frontmatter.
    closed = re.match(r"---\n.*?\n---\n", text, re.S) is not None
    headed = any(re.search(r"^## " + re.escape(h) + r"\b", text, re.M) for h in TRUNCATION_HEADINGS)
    return not closed and not headed


# The template's section headings, for card_truncated(); the format check further down keeps its own
# REQUIRED_HEADINGS, which must name the same sections.
TRUNCATION_HEADINGS = ["Study", "Model and parameters", "Pharmacodynamics and end points", "Covariates",
                       "Caveats", "Used by stanpumpR", "Verification against stanpumpR"]


def card_unfinished(path):
    """True for a card the unattended runner must not count as written: a fragment (card_truncated()),
    or a card whose frontmatter closed but whose body stops before its last section, "Verification against
    stanpumpR", which the runner's prompt requires of every card.

    Wider than card_truncated() on purpose, and used only for the runner's own cards: of the 121 cards of
    run 20261202-0404, four stopped in the frontmatter and three in the body (PMID_3094407 and
    PMID_30601144_aam after "Pharmacodynamics and end points", PMID_2135015 inside "Caveats"), every one with
    the CLI exiting 0.  digest_prep.py keeps the narrow test, because what it re-queues gets overwritten and
    a hand-written card may follow an older template."""
    if card_truncated(path):
        return True
    try:
        text = open(path, encoding="utf-8", errors="replace").read().replace("\r\n", "\n")
    except OSError:
        return False
    return re.search(r"^## Verification against stanpumpR\b", text, re.M) is None


def card_author(path):
    """(digest_by, protected): a card is protected from unattended rewriting unless the unattended
    runner wrote it and nobody has revised or reviewed it since."""
    # errors="replace": digest_prep.card_truncated() sends a card cut off mid-character back to the
    # queue, and digest_run.py asks this function about it; a strict decode raised UnicodeDecodeError
    # and stopped the runner building its queue (PR 1094).  The digest_by line survives the
    # replacement, so the card is still judged by who wrote it.  The WHOLE file is read, not the
    # first 4000 characters: frontmatter runs to 7000, and both whether the frontmatter is closed
    # and a `revised:` key past the cut must be seen.
    text = open(path, encoding="utf-8", errors="replace").read()
    head, closed, _ = text.partition("\n---")
    lines = head.splitlines()
    by = next((l.split(":", 1)[1].strip() for l in lines if l.startswith("digest_by:")), "")
    touched = any(l.startswith(("revised:", "reviewed:")) for l in lines)
    # A byte that would not decode cannot be told from a mangled `revised:` or `reviewed:` key, so it
    # keeps the card for a person (CodeRabbit, PR 1094) -- except on the LAST line of a fragment whose
    # frontmatter never closed, which is where a write cut off mid-character leaves one.
    if any("�" in l for l in (lines if closed else lines[:-1])):
        touched = True
    # The runner signs every card "(unattended digest_run.py...)" (digest_run.digest_by_at()).  Testing for the
    # bare word "unattended" took a hand-written card for the runner's own whenever its digest_by mentioned the
    # runner ("interactive scan review; the unattended batch skips OCR'd scans", "interactive; the unattended
    # run refused this paper"), and on 2026-12-11 a --scans run rewrote PMID_9915317, written by hand from page
    # images on 2026-12-08, because it also lacked the "Verification against stanpumpR" heading.
    return by, ("unattended digest_run.py" not in by) or touched


def _commit_on_master(paths, msg):
    """A commit whose parent is origin/master and whose tree is master's plus `paths` as HEAD has them.

    The run's commit is made on digests/working, which may also hold a session's unmerged commits (and
    merges of master); pushing that would put the session's cards in the run's PR.  So the pushed branch
    is this commit instead, built in a private index so neither the worktree nor its index is touched."""
    idx = os.path.join(HERE, "digest_runs", "push.index")
    env = dict(os.environ, GIT_INDEX_FILE=idx)

    def run(*a):
        return subprocess.run(["git", "-C", TREE] + list(a), capture_output=True, text=True, env=env)
    try:
        if run("read-tree", "origin/master").returncode:
            return None
        for p in paths:
            blob = git("rev-parse", "HEAD:" + p).stdout.strip()
            if not blob or run("update-index", "--add", "--cacheinfo", "100644,%s,%s" % (blob, p)).returncode:
                return None
        tree = run("write-tree").stdout.strip()
        if not tree:
            return None
        return git("commit-tree", tree, "-p", "origin/master", "-F", msg).stdout.strip() or None
    finally:
        if os.path.exists(idx):
            os.remove(idx)


def _run_message(stamp, stems, sha):
    """Write the commit message for this run and return its path."""
    named = ", ".join(stems[:12]) + (", ..." if len(stems) > 12 else "")
    body = ("Paper digests from the unattended run %s\n\n"
            "Written by _build/digest_run.py against stanpumpR master %s.\n"
            "Cards in this run: %s\n\n"
            "Every card states what its source says and then verifies the repository against it; "
            "anything the paper and the code could not settle is in the card's own "
            "`open_questions:` rather than guessed at.\n\n"
            "Co-Authored-By: Claude Opus 5 <noreply@anthropic.com>\n" % (stamp, sha, named))
    msg = os.path.join(HERE, "digest_runs", stamp + "-commit.txt")
    with open(msg, "w", encoding="utf-8") as f:
        f.write(body)
    return msg


def commit_cards(stamp, stems, sha, say=print):
    """Commit the run's pending cards on BRANCH.  Returns the paths committed, or [].

    Split out of commit_and_push() on 2026-12-22 so digest_run.py can commit after every batch.
    Until then the only commit was the one at the end of a run, so a run that died committed
    NOTHING -- not the batch it was on, but everything it had ever written.  Two runs died that way
    and stranded 832 cards as untracked files in the worktree, where they sat for five days until a
    session happened to look.  _commit_on_master() takes each card's blob from HEAD, so it does not
    care how many commits the cards arrived in, and the pushed branch is identical either way.

    Only the cards this run wrote, plus uncommitted cards the unattended runner wrote in a run that
    did not finish, are committed.  Anything else uncommitted in the worktree is a session's work in
    progress and is left alone (2026-10-29: `git add papers/digests` would have swept two such cards
    into a run's PR)."""
    pending = [l[3:].strip().strip('"') for l in
               git("status", "--porcelain", "-uall", "--", "papers/digests").stdout.splitlines()]
    mine, left = [], []
    for p in pending:
        full = os.path.join(TREE, p)
        ours = stem_of(p) in stems or (os.path.exists(full) and not card_author(full)[1])
        if ours and os.path.exists(full) and card_unfinished(full):
            ours = False       # a card cut off mid-write is never committed (PR #1173)
        (mine if ours and p.endswith(".md") and os.path.basename(p) != "README.md" else left).append(p)
    if left:
        say("cards: leaving %d uncommitted file(s) this run did not write: %s" % (len(left), ", ".join(left[:8])))
    if not mine:
        return []
    git("add", "--", *mine)
    msg = _run_message(stamp, stems, sha)
    # `-- paths`: commit these cards only, even if a session has something else staged in this worktree
    if git("commit", "-q", "-F", msg, "--", *mine).returncode:
        say("cards: COMMIT FAILED -- the cards are in %s and are not pushed" % CARDS)
        return []
    say("cards: committed %d card(s) on %s" % (len(mine), BRANCH))
    _remember_unpushed(stamp, mine)
    return mine


def _read_unpushed():
    try:
        rec = json.load(open(UNPUSHED, encoding="utf-8"))
        return rec if isinstance(rec, dict) else {}
    except (ValueError, OSError):
        return {}                      # unreadable is the same as nothing owed


def _remember_unpushed(stamp, paths):
    """Record `paths` as committed and not yet pushed, so a later run can publish them."""
    rec = _read_unpushed()
    rec[stamp] = sorted(set(rec.get(stamp, [])) | set(paths))
    try:
        # Written to a temporary file and moved into place.  open(..., "w") truncates first, so a
        # write that stopped halfway left an unreadable record and LOST every earlier batch -- in a
        # file whose whole purpose is to survive a run that dies (CodeRabbit, PR #1459).
        os.makedirs(os.path.dirname(UNPUSHED), exist_ok=True)
        tmp = UNPUSHED + ".new"
        with open(tmp, "w", encoding="utf-8") as fh:
            json.dump(rec, fh, indent=1)
        os.replace(tmp, UNPUSHED)
    except OSError:
        pass                           # the run must not fail because the note could not be written


def stranded_cards(stamp, say=print):
    """Cards earlier runs committed and never pushed, still in HEAD.

    A path that has since been renamed or retired is DROPPED, not carried: _commit_on_master() takes
    each blob from HEAD and returns None for a missing one, which would fail the whole push for every
    card in it.  Cards were renamed and retired on 2026-12-26, so this is not hypothetical."""
    out = []
    for old, paths in sorted(_read_unpushed().items()):
        # The current stamp is NOT skipped.  The stamp has minute resolution, so a run that restarts
        # within the same minute shares it, and skipping the entry dropped the dead predecessor's
        # cards while publishing only this run's.  push_cards() unions these with its own paths, so
        # an uninterrupted run sees no duplicate either way (CodeRabbit, PR #1459).
        # cat-file -e, not rev-parse: `git rev-parse HEAD:<missing>` ECHOES the expression to
        # stdout and exits 128, so a stdout test keeps the very paths it means to drop and then
        # _commit_on_master() fails the whole push for them (Devin, PR #1459; measured).
        in_head = [p for p in paths if git("cat-file", "-e", "HEAD:" + p).returncode == 0]
        gone = [p for p in paths if p not in in_head]
        # A card already in HEAD is published by recovery without passing the digest queue again,
        # so the two ways it may since have become unpublishable are checked here.  A paper under
        # peer review must never reach the repository, and the card is the public artefact.
        here, held = [], []
        for p in in_head:
            if not os.path.exists(os.path.join(TREE, p)):
                held.append((p, "withdrawn from the worktree"))   # a person removed it; respect that
                continue
            # in_review_reason(), not card_refusal(): the latter refuses a paper with no readable
            # text, which is what a RENAMED paper looks like -- the six renamed on 2026-12-26 would
            # every one have been held back.  Missing text is not a changed decision, and the card
            # was screened by the run that wrote it; a positive peer-review reading IS one.
            stem = stem_of(p)
            txt = extracted_text(os.path.join(HERE, "text", stem + ".txt"))
            why = in_review_reason(os.path.join(ARCH, stem + ".pdf"), text=txt) if txt.strip() else None
            if why:
                held.append((p, "looks like a manuscript under peer review: %s" % why))
                continue
            here.append(p)
        for p, reason in held:
            say("cards: NOT publishing %s from run %s -- %s" % (os.path.basename(p), old, reason))
        if gone:
            say("cards: %d card(s) from run %s are no longer in %s and are left out: %s"
                % (len(gone), old, BRANCH, ", ".join(os.path.basename(g) for g in gone[:6])))
        if here:
            say("cards: %d card(s) from run %s were committed and never pushed; publishing them here"
                % (len(here), old))
            out.extend(here)
    return out


def push_cards(stamp, paths, stems, sha, say=print):
    """Push `paths` as the run's own branch and open its pull request.  Returns the branch, or None.

    `paths` is every card the run committed, across however many commits commit_cards() made."""
    # The stranded cards are folded in BEFORE the empty test: a run with nothing new to do is
    # exactly when an earlier run's cards are waiting, and returning early skipped them entirely
    # (Devin, PR #1459).  The batch of 2026-12-26 committed nothing, so this was not hypothetical.
    paths = sorted(set(paths) | set(stranded_cards(stamp, say=say)))
    if not paths:
        say("cards: no card committed, nothing to push")
        return None
    msg = _run_message(stamp, stems, sha)
    body = open(msg, encoding="utf-8").read()
    branch = PUSH_PREFIX + stamp
    head = _commit_on_master(paths, msg)
    if not head:
        say("cards: COULD NOT BUILD the branch commit on origin/master -- the cards are committed on %s in %s "
            "and are not pushed" % (BRANCH, TREE))
        return None
    r = git("push", "-q", "origin", head + ":refs/heads/" + branch)
    if r.returncode:
        say("cards: PUSH FAILED (%s) -- the commit is on %s in %s" % (r.stderr.strip()[:200], BRANCH, TREE))
        return None
    say("cards: pushed %s" % branch)
    try:
        if os.path.exists(UNPUSHED):
            os.remove(UNPUSHED)        # cleared only after the push itself succeeded
    except OSError:
        say("cards: could not clear %s; a later run may offer these cards again" % UNPUSHED)
    # Shafer, 2026-10-29: the unattended runs open their own pull request, one per run ("Yes, fully automatic").
    # A failure here must be loud and name the branch, and must NOT fail the run: the cards are already
    # committed and pushed, so a gh outage degrades to the compare link a person can open by hand.
    compare = "https://github.com/StevenLShafer/stanpumpR/compare/%s?expand=1" % branch
    pr_body = os.path.join(HERE, "digest_runs", stamp + "-pr.md")
    with open(pr_body, "w", encoding="utf-8") as f:
        f.write(body.split("Co-Authored-By:")[0].rstrip() + "\n\n"
                "\U0001F916 Generated with [Claude Code](https://claude.com/claude-code)\n")
    try:
        r = subprocess.run(["gh", "pr", "create", "--repo", "StevenLShafer/stanpumpR", "--base", "master",
                            "--head", branch, "--title", "Paper digests: unattended run %s" % stamp,
                            "--body-file", pr_body], capture_output=True, text=True, timeout=180)
        failed = r.returncode != 0
        detail = (r.stderr or r.stdout).strip()[:300]
    except (OSError, subprocess.TimeoutExpired) as e:
        failed, detail, r = True, str(e)[:300], None
    if failed:
        say("cards: PULL REQUEST NOT OPENED (%s) -- the cards ARE committed and pushed on %s; open the PR by "
            "hand: %s" % (detail, branch, compare))
    else:
        # gh prints the PR url on stdout, but do not let an empty or unexpected stdout raise IndexError
        # here: the cards are pushed and the PR is open by this point, and a traceback would end the run
        # as a failure after it had in fact succeeded.
        url = next((l for l in (r.stdout or "").strip().splitlines()[::-1] if l.strip()), compare)
        say("cards: opened %s" % url)
    return branch


def commit_and_push(stamp, stems, sha, say=print):
    """Commit this run's cards and push them on their own branch.  Returns the branch, or None.

    Kept so a caller that commits once at the end still works; digest_run.py now calls
    commit_cards() per batch and push_cards() once."""
    # No early return on an empty commit: push_cards() decides, because a run with nothing new to
    # do is exactly when an earlier run's unpushed cards are waiting.  A wrapper that quietly
    # behaves differently from the pair it wraps is a trap for its next caller, and this one is
    # kept FOR a future caller (CodeRabbit, PR #1459).  Nothing calls it today.
    return push_cards(stamp, commit_cards(stamp, stems, sha, say=say), stems, sha, say=say)
