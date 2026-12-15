"""Re-read papers whose cards already exist, and complete two parts of each card: its Variability and its
Interactions subsections.  An unattended companion to digest_run.py, which writes only MISSING cards.

Steven L. Shafer, 2026-12-13, on the nlmixr2lib review's handoff (docs/nlmixr2lib/paper-management-handoff.csv,
PR #1302): 288 cards whose papers print between-subject and residual variability, or drug interactions, that the
card never recorded.  "Yes, build the reread mode and start the batches."

    python reread_run.py <list.csv> [--cap N] [--dry] [--retry]

<list.csv> has the columns stem, focus and leads:
  stem   the card's stem (PMID_12345678), so the card is papers/digests/<stem>.md and the paper <stem>.pdf;
  focus  variability, interactions, qt, time, or several joined with "+" (variability+qt); "both" is
         variability+interactions and "all" is all four.  "time" is the "### Time-dependent clearance" subsection
         under "## Model and parameters": autoinduction and any other change of clearance with time (Shafer,
         2026-12-15).  "interactions" also covers the
         genetic factors and the non-drug perpetrators (supplements, herbal products, foods) the README asks for,
         which go under "## Covariates"; "qt" is the "### QT and hERG" subsection (Shafer, 2026-12-14).
  leads  optional: names of what another library's transcription suggests the paper holds, separated by " | ".
         NAMES ONLY.  Whoever writes the list strips every number from them: a value enters a card only from the
         paper itself (AGENTS.md, *Other libraries' transcriptions ... are leads*).

WHAT IT MAY CHANGE.  The model is told to change only the "### Variability" subsection (end of "## Model and
parameters"), the "### Interactions" and "### QT and hERG" subsections (under "## Covariates"), lines ADDED to
"## Covariates" (a genotype the card lacked), and three frontmatter keys: source_read (appended to), revised (added or appended to)
and open_questions (appended to).  check_reread() verifies exactly that after every card, and a card that changed
anywhere else is put back as it was and logged: an unattended run must never be able to rewrite a card it was
only asked to complete.  Adding `revised:` also protects the card from digest_run.py's rewriting (cards.card_author),
which is right: a card that has been re-read against its PDF is no longer a first draft.

IT NEVER TOUCHES THE SHARED CARDS WORKTREE (Devin's review of PR #1306).  That worktree may hold a session's
uncommitted draft, or commits master has not seen, and a card copied from it onto master would carry changes no check
compared.  So each card is taken from origin/master itself (`git show`), the model edits a private copy beside a copy
of master's cards README, check_reread() compares the result with master's text, and the accepted text is published
as a commit built directly on origin/master (blobs written with `git hash-object`, a private index), never through
the worktree or its index.

NOTHING IS DONE UNTIL IT IS PUSHED.  An accepted card is saved in reread_pending/<stem>.md with the blob of master's
card it was checked against, and logged `written`; it becomes done (`published`) only when the push of its branch
succeeds.  A run that stops, or whose push fails, leaves it pending, and the next run publishes it before reading
anything.  If master's card changed after the re-read, the pending text is not published (it would undo that change):
it is dropped, and the card is read again.

THE LOCK is digest_run.py's own file, so the two runners never run at the same time, and it honours digest_run.hold.
Progress is kept in reread_log.json, so a list can be run in pieces (--cap); a card already tried is not tried again
unless --retry.  Each run opens its own pull request, under a stamp that begins "reread-".
"""
import csv
import datetime
import hashlib
import json
import os
import re
import shutil
import socket
import subprocess
import sys
import time

import yaml

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))   # cards.py beside this file, never another 'cards'
import cards  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
ARCH = os.path.dirname(HERE)
CARDS = cards.CARDS
LOCK = os.path.join(HERE, "digest_run.lock")
HOLD = os.path.join(HERE, "digest_run.hold")
LOG = os.path.join(HERE, "reread_log.json")
RUNS = os.path.join(HERE, "digest_runs")
LOCAL = os.path.join(os.environ.get("LOCALAPPDATA", HERE), "stanpumpRPapers")
HOST = socket.gethostname()
CLAUDE = shutil.which("claude") or os.path.expanduser(r"~\.local\bin\claude.exe")
# The headless runs authenticate with Shafer's long-lived token, a Windows USER variable; the registry's value wins
# over an inherited one, exactly as in digest_run.py (a process started before it was set, or holding a revoked
# token, would otherwise fail with "OAuth session expired").  Never printed.
try:
    import winreg
    with winreg.OpenKey(winreg.HKEY_CURRENT_USER, "Environment") as k:
        os.environ["CLAUDE_CODE_OAUTH_TOKEN"] = winreg.QueryValueEx(k, "CLAUDE_CODE_OAUTH_TOKEN")[0]
except (ImportError, OSError):
    pass
MODEL_CHAIN = ["claude-opus-5-5", "claude-opus-5", "claude-sonnet-5"]
TIMEOUT = 60 * 60          # seconds for one card
PARTS = ("variability", "interactions", "qt", "time")   # what a re-read may complete
FOCUS_ALIASES = {"both": ("variability", "interactions"), "all": PARTS}
# each part's ### heading (lower case, as section_name() gives it), its yaml key, and the ## section it lives under
PART_HEADING = {"variability": "variability", "interactions": "interactions", "qt": "qt and herg",
                "time": "time-dependent clearance"}
PART_TITLE = {"variability": "Variability", "interactions": "Interactions", "qt": "QT and hERG",
              "time": "Time-dependent clearance"}
PART_HOME = {"variability": "model and parameters", "interactions": "covariates", "qt": "covariates",
             "time": "model and parameters"}
PART_KEY = {"variability": "variability", "interactions": "interactions", "qt": "qt", "time": "time_dependence"}
PART_WORDS = {"variability": "variability",
              "interactions": "interactions (drugs, supplements, herbal products, foods) and genetic factors",
              "qt": "QT and hERG",
              "time": "autoinduction and other time-dependent clearance"}


def focus_parts(focus):
    """The parts a focus names, in PARTS order; ValueError for a focus that names none or an unknown one."""
    focus = (focus or "").strip()
    if focus in FOCUS_ALIASES:
        return tuple(FOCUS_ALIASES[focus])
    got = [x.strip() for x in focus.split("+")]
    if not focus or any(x not in PARTS for x in got):
        raise ValueError("focus %r: use %s, joined with '+', or %s" % (focus, ", ".join(PARTS), ", ".join(FOCUS_ALIASES)))
    return tuple(x for x in PARTS if x in got)

args = sys.argv[1:]
if not args or args[0].startswith("--"):
    raise SystemExit(__doc__)
LIST = args[0]
cap = int(args[args.index("--cap") + 1]) if "--cap" in args else 10 ** 9
dry = "--dry" in args
stamp = "reread-" + datetime.datetime.now().strftime("%Y%m%d-%H%M")
today = datetime.date.today().isoformat()
os.makedirs(RUNS, exist_ok=True)
REPORT = os.path.join(RUNS, stamp + ".md")


def say(msg):
    print(msg, flush=True)
    if not dry:
        with open(REPORT, "a", encoding="utf-8") as f:
            f.write(msg + "\n")


# ------------------------------------------------------------------ the check
def split_card(text):
    """(frontmatter dict, body text).  Raises ValueError when the frontmatter does not parse."""
    text = text.replace("\r\n", "\n")
    if not text.startswith("---\n"):
        raise ValueError("no frontmatter")
    head, sep, body = text[4:].partition("\n---\n")
    if not sep:
        raise ValueError("frontmatter not closed")
    try:
        fm = yaml.safe_load(head)
    except yaml.YAMLError as e:          # malformed frontmatter must reach the caller as a rejection (Devin, #1306)
        raise ValueError(str(e).splitlines()[0]) from e
    if not isinstance(fm, dict):
        raise ValueError("frontmatter is not a mapping")
    return fm, body


def sections(body):
    """[(heading line or '', [lines])] in order: the body cut at every '## ' and '### ' heading."""
    out, cur, lines = [], "", []
    for line in body.split("\n"):
        if re.match(r"^#{2,3} ", line):
            out.append((cur, lines))
            cur, lines = line.rstrip(), []
        else:
            lines.append(line)
    out.append((cur, lines))
    return out


def section_name(h):
    return re.sub(r"^#{2,3} ", "", h).strip().lower()


def is_subsequence(old, new):
    it = iter(new)
    return all(any(o == n for n in it) for o in old)


def check_reread(before, after, focus):
    """'' when the re-read changed only what it may; otherwise why not."""
    try:
        fm0, b0 = split_card(before)
    except ValueError as e:
        return "the card did not parse BEFORE the re-read (%s)" % e
    try:
        fm1, b1 = split_card(after)
    except ValueError as e:
        return "the frontmatter no longer parses (%s)" % e
    for k in set(fm0) | set(fm1):
        if k in ("source_read", "revised", "open_questions"):
            continue
        if fm0.get(k) != fm1.get(k):
            return "frontmatter key %r changed" % k
    q0, q1 = fm0.get("open_questions") or [], fm1.get("open_questions") or []
    if not is_subsequence([str(q) for q in q0], [str(q) for q in q1]):
        return "an existing open question was removed or reworded"
    if str(fm0.get("source_read") or "").strip() not in str(fm1.get("source_read") or ""):
        return "source_read was rewritten rather than appended to"
    if fm0.get("revised") and str(fm0["revised"]).strip() not in str(fm1.get("revised") or ""):
        return "revised was rewritten rather than appended to"
    if not fm1.get("revised"):
        return "no revised: line was added"
    if not any(l.startswith("revised:") for l in after.replace("\r\n", "\n")[4:].partition("\n---\n")[0].split("\n")):
        return "revised is not a line beginning `revised:`, so cards.card_author() would not see it"
    for blk in re.findall(r"```yaml\n(.*?)```", b1, re.S):
        try:
            yaml.safe_load(blk)
        except yaml.YAMLError as e:
            return "a yaml block no longer parses (%s)" % str(e).splitlines()[0]
    s0, s1 = sections(b0), sections(b1)
    try:
        want = focus_parts(focus)
    except ValueError as e:
        return str(e)
    part_of = {PART_HEADING[w]: w for w in want}
    # Only an in-focus subsection may change, and only as a `### ` heading under its own `## ` section (Variability
    # under Model and parameters, Interactions and QT and hERG under Covariates); every other heading, a same-named
    # one elsewhere included, is compared like any other (CodeRabbit, #1306).

    def free_of(secs):
        out, parent = set(), ""
        for i, (h, _) in enumerate(secs):
            if h.startswith("## "):
                parent = section_name(h)
            elif h.startswith("### ") and section_name(h) in part_of and parent == PART_HOME[part_of[section_name(h)]]:
                out.add(i)
        return out
    f0, f1 = free_of(s0), free_of(s1)
    for w in want:
        if sum(1 for i in f1 if section_name(s1[i][0]) == PART_HEADING[w]) > 1:
            return "more than one ### %s subsection" % PART_TITLE[w]
    keep0 = [(h, l) for i, (h, l) in enumerate(s0) if i not in f0]
    keep1 = [(h, l) for i, (h, l) in enumerate(s1) if i not in f1]
    if [h for h, _ in keep0] != [h for h, _ in keep1]:
        return "a heading was added, removed or renamed outside %s" % " and ".join(PART_TITLE[w] for w in want)
    for (h, l0), (_, l1) in zip(keep0, keep1):
        strip0 = [x for x in l0]
        strip1 = [x for x in l1]
        if section_name(h) == "covariates":
            if not is_subsequence([x for x in strip0 if x.strip()], [x for x in strip1 if x.strip()]):
                return "a line of Covariates was changed or removed (lines may only be added)"
        else:
            while strip0 and not strip0[-1].strip():
                strip0.pop()
            while strip1 and not strip1[-1].strip():
                strip1.pop()
            if strip0 != strip1:
                return "section %r changed" % (h or "(before the first heading)")
    for w in want:
        mine = [l for i, (h, l) in enumerate(s1) if i in f1 and section_name(h) == PART_HEADING[w]]
        if not mine:
            return "no ### %s subsection under ## %s" % (PART_TITLE[w], PART_HOME[w].capitalize())
        blk = "\n".join(mine[0])
        m = re.search(r"```yaml\n(.*?)```", blk, re.S)
        key = PART_KEY[w]
        if not m or not isinstance(yaml.safe_load(m.group(1)), dict) or key not in yaml.safe_load(m.group(1)):
            return "the ### %s subsection has no yaml block starting `%s:`" % (PART_TITLE[w], key)
        val = yaml.safe_load(m.group(1))[key]
        if w in ("interactions", "qt", "time"):
            if not isinstance(val, list):
                return "`%s:` is not a list (an empty finding is `%s: []` with a comment saying where you looked)" % (key, key)
            if not val and "#" not in m.group(1):
                return "`%s: []` has no comment saying where in the paper and supplements you looked" % key
        elif not isinstance(val, dict):
            return "`variability:` is not a mapping of iiv, correlation, iov, residual and shrinkage"
    return ""


# ------------------------------------------------------------------ the lock
def pid_alive(pid):
    """Is that process still running?  As digest_run.py asks it: tasklist on Windows; elsewhere signal 0, which asks
    the kernel without sending anything (PermissionError is someone else's process, still alive).  A check that cannot
    run answers ALIVE, never dead: calling a live owner dead would let a second runner replace its lock (CodeRabbit,
    PR #1306)."""
    try:
        pid = int(pid)
    except (TypeError, ValueError):
        return False
    if os.name == "nt":
        try:
            r = subprocess.run(["tasklist", "/FI", "PID eq %d" % pid, "/NH"], capture_output=True, text=True)
        except OSError:
            return True
        if r.returncode != 0:
            return True                   # tasklist failed: no answer is not "dead"
        return str(pid) in r.stdout
    try:
        os.kill(pid, 0)
    except PermissionError:
        return True
    except OSError:
        return False
    return True


def take_lock():
    """Take digest_run.lock ATOMICALLY (cards.take_run_lock): of two runners starting together exactly one creates it, and
    the other stops without replacing it (CodeRabbit, #1306).  A stale lock (a dead run's on this host, or another
    host's older than 12 hours) is removed first, as digest_run.py removes one."""
    if os.path.exists(HOLD):
        raise SystemExit("reread_run: on hold (%s)" % HOLD)
    if os.path.exists(LOCK):
        try:
            judged = open(LOCK, encoding="utf-8", errors="replace").read()
            held = json.loads(judged)
        except Exception:
            judged, held = None, {}
        other = held.get("host", HOST) != HOST
        age_h = (time.time() - os.path.getmtime(LOCK)) / 3600
        if (other and age_h < 12) or (not other and held.get("pid") and pid_alive(held["pid"])):
            raise SystemExit("reread_run: a run (%s, pid %s, started %s) holds %s; nothing to do"
                             % (held.get("host"), held.get("pid"), held.get("started"), LOCK))
    else:
        judged = None
    # cleared and taken as one step inside cards.take_run_lock()'s gate, shared with digest_run.py: the lock is
    # replaced only if it is still exactly the text judged stale, and created whole (CodeRabbit, PR #1306)
    if not cards.take_run_lock(LOCK, {"pid": os.getpid(), "host": HOST, "started": stamp}, judged):
        raise SystemExit("reread_run: another run holds %s; nothing to do" % LOCK)


def own_lock():
    try:
        held = json.load(open(LOCK, encoding="utf-8"))
    except Exception:
        return False
    return held.get("pid") == os.getpid() and held.get("host") == HOST


def touch_lock():
    """Refresh the lock, but only our own: a run that has lost it (another runner judged it stale and took over) stops
    before it saves or publishes anything more."""
    if not own_lock():
        raise SystemExit("reread_run: %s is no longer this run's; stopping before saving or publishing" % LOCK)
    try:
        os.utime(LOCK, None)
    except OSError:
        pass


# ------------------------------------------------------------------ the run
PENDING = os.path.join(HERE, "reread_pending")
CARD_DIR = "papers/digests"


def load_log():
    try:
        return json.load(open(LOG, encoding="utf-8")) if os.path.exists(LOG) else []
    except (ValueError, OSError):
        return []


def save_log(entries):
    tmp = LOG + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(entries, f, indent=1)
    os.replace(tmp, LOG)


def resolve_master(fetch=True):
    """Fetch, then resolve origin/master ONCE to a commit id.  Every read of master in one step (the base check, the
    private index and the commit's parent) uses that id, so a fetch by another process cannot mix revisions
    (CodeRabbit, #1306)."""
    if fetch and cards.git("fetch", "origin", "--prune", "-q").returncode:
        raise SystemExit("reread_run: cannot fetch origin")
    rev = cards.git("rev-parse", "--verify", "-q", "origin/master^{commit}").stdout.strip()
    if not re.fullmatch(r"[0-9a-f]{40}", rev):
        raise SystemExit("reread_run: cannot resolve origin/master")
    return rev


def master_card(stem, rev):
    """(text, blob) of the card at commit `rev`, or ("", "") when that commit has none."""
    path = "%s/%s.md" % (CARD_DIR, stem)
    r = cards.git("rev-parse", "--verify", "-q", "%s:%s" % (rev, path))
    blob = r.stdout.strip() if r.returncode == 0 else ""
    if not re.fullmatch(r"[0-9a-f]{40}", blob):
        return "", ""
    r = subprocess.run(["git", "-C", cards.TREE, "cat-file", "blob", blob], capture_output=True)
    return r.stdout.decode("utf-8"), blob


def run_one(model, prompt, scratch, work):
    """(output, exit code or 'timeout')."""
    cmd = [CLAUDE, "-p", "--model", model, "--output-format", "text", "--permission-mode", "acceptEdits",
           "--no-session-persistence", "--add-dir", ARCH, "--add-dir", scratch, "--add-dir", work,
           "--allowedTools", "Read", "Write", "Edit", "Glob", "Grep",
           "Bash(C:\\Python314\\python.exe:*)", "Bash(C:/Python314/python.exe:*)", "Bash(/c/Python314/python.exe:*)",
           "Bash(\"C:/Program Files/Git/mingw64/bin/pdftotext.exe\":*)", "Bash(pdftotext:*)", "Bash(ls:*)", "Bash(mkdir:*)"]
    op, pp = os.path.join(scratch, "claude-stdout.txt"), os.path.join(scratch, "claude-prompt.txt")
    with open(pp, "w", encoding="utf-8") as f:
        f.write(prompt)
    with open(pp, encoding="utf-8") as fin, open(op, "w", encoding="utf-8") as fout:
        p = subprocess.Popen(cmd, stdin=fin, stdout=fout, stderr=subprocess.STDOUT, cwd=scratch)
        try:
            code = p.wait(timeout=TIMEOUT)
        except subprocess.TimeoutExpired:
            p.kill()
            code = "timeout"
    return open(op, encoding="utf-8", errors="replace").read(), code




def sha256(text):
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def save_pending(stem, text, blob, focus):
    """The accepted text, with what it was checked against: master's blob, the text's own sha256, and the focus."""
    os.makedirs(PENDING, exist_ok=True)
    with open(os.path.join(PENDING, stem + ".md"), "w", encoding="utf-8", newline="") as f:
        f.write(text)
    with open(os.path.join(PENDING, stem + ".json"), "w", encoding="utf-8") as f:
        json.dump({"base": blob, "sha256": sha256(text), "focus": focus}, f)


def pending_cards():
    """{stem: meta} for every accepted card not yet published."""
    out = {}
    if os.path.isdir(PENDING):
        for f in os.listdir(PENDING):
            meta = os.path.join(PENDING, f[:-3] + ".json")
            if f.endswith(".md") and os.path.exists(meta):
                try:
                    out[f[:-3]] = json.load(open(meta, encoding="utf-8"))
                except ValueError:
                    pass
    return out


def drop_pending(stem):
    for ext in (".md", ".json"):
        p = os.path.join(PENDING, stem + ext)
        if os.path.exists(p):
            os.remove(p)


def mark(log, stem, **kw):
    for e in log:
        if e.get("stem") == stem and e.get("result") == "written" and not e.get("published"):
            e.update(kw)


def open_pr(branch, body_file):
    """The PR's url, '' when gh failed.  An already open PR for the branch counts as opened."""
    try:
        r = subprocess.run(["gh", "pr", "create", "--repo", "StevenLShafer/stanpumpR", "--base", "master", "--head", branch,
                            "--title", "Paper digests: variability and interactions re-read %s" % branch.split("digests-")[-1],
                            "--body-file", body_file], capture_output=True, text=True, timeout=180)
    except (OSError, subprocess.TimeoutExpired) as e:
        say("cards: PULL REQUEST NOT OPENED for %s (%s); a later run tries again" % (branch, str(e)[:200]))
        return ""
    if r.returncode == 0:
        return (r.stdout.strip().splitlines() or [branch])[-1]
    if re.search(r"already exists", (r.stderr or "") + (r.stdout or ""), re.I):
        return "(already open)"
    say("cards: PULL REQUEST NOT OPENED for %s (%s); a later run tries again" % (branch, (r.stderr or r.stdout).strip()[:200]))
    return ""


def retry_prs(log):
    """Open the PR of any branch this runner pushed whose PR was not opened: a push proves the branch, not the PR."""
    for branch in sorted({e["published"] for e in log if e.get("published") and not e.get("pr")}):
        body = os.path.join(RUNS, branch.split("digests-")[-1] + "-pr.md")
        if not os.path.exists(body):
            with open(body, "w", encoding="utf-8") as f:
                f.write("Paper digests: variability and interactions re-read by _build/reread_run.py.\n\n"
                        "🤖 Generated with [Claude Code](https://claude.com/claude-code)\n")
        url = open_pr(branch, body)
        if url:
            for e in log:
                if e.get("published") == branch:
                    e["pr"] = url
            save_log(log)
            say("cards: opened %s for %s" % (url, branch))


publications = 0


def publish(stems, log):
    """Push the pending cards in `stems` as one commit on origin/master and open its PR.  Returns the branch or None.

    Built from the saved texts alone, in a private index, at ONE resolved master commit.  Each text is verified to be
    the exact bytes that passed (its sha256) and is checked again against master's card at that commit; a card whose
    master blob is no longer the one it was checked against is dropped, to be read again.  The log records the push
    before the pending files are removed, so an interruption cannot publish the same card twice."""
    rev = resolve_master()
    keep = []
    for s in stems:
        meta = json.load(open(os.path.join(PENDING, s + ".json"), encoding="utf-8"))
        text = open(os.path.join(PENDING, s + ".md"), encoding="utf-8").read()
        master_text, now = master_card(s, rev)
        why = ""
        if sha256(text) != meta.get("sha256"):
            why = "the pending text is not the text that passed the check"
        elif now != meta.get("base"):
            why = "master's card changed after the re-read"
        else:
            try:
                why = check_reread(master_text, text, meta.get("focus", "both"))
            except Exception as e:
                why = "the check could not read the card (%s)" % e
        if why:
            say("     %s: not published (%s); to be read again" % (s, why))
            drop_pending(s)
            mark(log, s, result="superseded: " + why)
            save_log(log)
            continue
        keep.append(s)
    if not keep:
        say("cards: nothing to publish")
        return None
    idx = os.path.join(RUNS, "reread.index")
    env = dict(os.environ, GIT_INDEX_FILE=idx)

    def g(*a):
        return subprocess.run(["git", "-C", cards.TREE] + list(a), capture_output=True, text=True, env=env)
    named = ", ".join(keep[:12]) + (", ..." if len(keep) > 12 else "")
    body = ("Paper digests: variability, interactions, genetics, QT and time-dependent clearance re-read (%s)\n\n"
            "Written by _build/reread_run.py on stanpumpR master %s. Each card's ### Variability, ### Time-dependent\n"
            "clearance, ### Interactions and ### QT and hERG subsections (as its focus asked) were completed from its\n"
            "PDF and supplements, and\n"
            "lines were added to ## Covariates; nothing else in a card\n"
            "changed (checked against master's text at that commit). Cards: %s\n\n"
            "Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>\n" % (stamp, rev[:9], named))
    msg = os.path.join(RUNS, stamp + "-commit.txt")
    with open(msg, "w", encoding="utf-8") as f:
        f.write(body)
    try:
        if g("read-tree", rev).returncode:
            say("cards: could not read master's tree; nothing published")
            return None
        for s in keep:
            blob = g("hash-object", "-w", os.path.join(PENDING, s + ".md")).stdout.strip()
            if not blob or g("update-index", "--add", "--cacheinfo", "100644,%s,%s/%s.md" % (blob, CARD_DIR, s)).returncode:
                say("cards: could not stage %s; nothing published" % s)
                return None
        tree = g("write-tree").stdout.strip()
        head = g("commit-tree", tree, "-p", rev, "-F", msg).stdout.strip() if tree else ""
        if not head:
            say("cards: could not build the commit; nothing published")
            return None
    finally:
        if os.path.exists(idx):
            os.remove(idx)
    touch_lock()                               # still ours, or stop before pushing
    # One branch per PUBLICATION, not per run: a run publishes what an earlier run left pending and then its own
    # cards, and the second commit, built on master, would be refused as a non-fast-forward on the first's branch.
    global publications
    publications += 1
    branch = cards.PUSH_PREFIX + stamp + ("" if publications == 1 else "-%d" % publications)
    r = cards.git("push", "-q", "origin", head + ":refs/heads/" + branch)
    if r.returncode:
        say("cards: PUSH FAILED (%s); the cards stay pending in %s for the next run" % (r.stderr.strip()[:200], PENDING))
        return None
    for s in keep:
        mark(log, s, published=branch)
    save_log(log)                              # recorded BEFORE the pending files go
    for s in keep:
        drop_pending(s)
    say("cards: pushed %s (%d card(s))" % (branch, len(keep)))
    pr_body = os.path.join(RUNS, stamp + "-pr.md")
    with open(pr_body, "w", encoding="utf-8") as f:
        f.write(body.split("Co-Authored-By:")[0].rstrip() + "\n\n🤖 Generated with [Claude Code](https://claude.com/claude-code)\n")
    url = open_pr(branch, pr_body)
    if url:
        for e in log:
            if e.get("published") == branch:
                e["pr"] = url
        save_log(log)
        say("cards: opened %s" % url)
    return branch


# The rules a re-read was made under.  "interactions" widened on 2026-12-14 to every genetic factor and to supplements,
# herbal products and foods as perpetrators, so an entry made before then (no `rules`) does not cover it (CodeRabbit,
# PR #1325); its variability still counts.
RULES = "2026-12-14"    # an entry's `rules`; "time" is new on 2026-12-15, so no earlier entry can claim it
TRANSIENT = ("no card on master", "card waiting in ")     # skips that read nothing, so cover nothing


def entry_parts(entry):
    """The parts a log entry's focus covered under the current rules; () for a focus this version cannot read."""
    try:
        parts = focus_parts(entry.get("focus"))
    except ValueError:
        return ()
    if (entry.get("rules") or "") < RULES:
        parts = tuple(w for w in parts if w == "variability")
    return parts


def choose(rows, log, pend, retry=None):
    """(done, todo).  A row is read only for the parts of its focus that no published re-read of its card covered
    and (without --retry) that no earlier attempt tried and failed; its focus is narrowed to those parts.  A card
    with a re-read pending publication waits for it.  `done` is the stems with nothing left to read.  A published
    re-read covers only the parts its own focus named, so a card published for `both` is still read for `qt`
    (Devin, PR #1325)."""
    retry = ("--retry" in args) if retry is None else retry
    covered = {}
    for e in log:
        failed = (e.get("result") and e.get("result") != "written" and not e["result"].startswith("superseded")
                  and not e["result"].startswith(TRANSIENT))
        if e.get("published") or (failed and not retry):
            covered.setdefault(e["stem"], set()).update(entry_parts(e))
    done, todo = set(), []
    for r in rows:
        left = [w for w in focus_parts(r["focus"]) if w not in covered.get(r["stem"], set())]
        if not left:
            done.add(r["stem"])
        elif r["stem"] not in pend:
            todo.append(dict(r, focus="+".join(left)))
    return done, todo[:cap]


def main():
    rows = list(csv.DictReader(open(LIST, encoding="utf-8")))
    for r in rows:
        try:
            focus_parts(r.get("focus"))
        except ValueError as e:
            raise SystemExit("reread_run: %s: %s" % (r.get("stem"), e))
    stems = [r.get("stem") for r in rows]
    twice = sorted({s for s in stems if stems.count(s) > 1})
    if twice:
        # two reads of one card both start from master's text, and the second would replace the first's pending
        # file while both were marked published (CodeRabbit, PR #1325)
        raise SystemExit("reread_run: listed more than once: %s; join each card's focus parts into one row (a+b)"
                         % ", ".join(twice))
    log = load_log()
    pend = pending_cards()
    done, todo = choose(rows, log, pend)
    print("reread_run: %d in the list, %d done, %d pending publication, %d to read this run"
          % (len(rows), len(done & {r["stem"] for r in rows}), len(pend), len(todo)))
    if dry or not (todo or pend or any(e.get("published") and not e.get("pr") for e in log)):
        for r in todo:
            print("  %s  %s" % (r["stem"], r["focus"]))
        return
    take_lock()
    written = []
    try:
        say("# Unattended re-read run %s\n" % stamp)
        # Publication needs no model: what an earlier run left pending goes first, so an authentication failure below
        # cannot strand it, and a card dropped as superseded can be read again in this same run (CodeRabbit, #1306).
        retry_prs(log)
        if pend:
            say("publishing %d card(s) left pending by an earlier run: %s" % (len(pend), ", ".join(sorted(pend))))
            publish(sorted(pend), log)
            pend = pending_cards()
            done, todo = choose(rows, log, pend)
        rev = resolve_master()
        readme = cards.git("show", "%s:%s/README.md" % (rev, CARD_DIR)).stdout
        waiting = cards.unmerged_cards()
        base_prompt = open(os.path.join(HERE, "reread_agent_prompt.md"), encoding="utf-8").read()
        say("master %s, %d card(s) to read, models %s\n" % (rev[:9], len(todo), " -> ".join(MODEL_CHAIN)))
        for n, r in enumerate(todo, 1):
            stem, focus = r["stem"], r["focus"]
            entry = {"stem": stem, "focus": focus, "run": stamp, "master": rev[:9], "rules": RULES}
            before, blob = master_card(stem, rev)
            if not before:
                entry["result"] = "no card on master"
            elif stem in waiting:
                entry["result"] = "card waiting in %s" % waiting[stem]
            if entry.get("result"):
                say("%3d. %s: skipped (%s)" % (n, stem, entry["result"]))
                log.append(entry)
                save_log(log)
                continue
            leads = [x.strip() for x in (r.get("leads") or "").split("|") if x.strip()]
            lead_text = "\n".join("   - " + x for x in leads) if leads else "   (none given)"
            focus_words = " and ".join(PART_WORDS[w] for w in focus_parts(focus))
            result, model, mins, after = "", "", 0.0, ""
            for model in MODEL_CHAIN:
                scratch = os.path.join(LOCAL, "reread_scratch", "%s-%s-%s" % (stamp, stem, model))
                work = os.path.join(scratch, "card")
                os.makedirs(work, exist_ok=True)
                with open(os.path.join(work, "README.md"), "w", encoding="utf-8", newline="") as f:
                    f.write(readme)
                path = os.path.join(work, stem + ".md")
                with open(path, "w", encoding="utf-8", newline="") as f:
                    f.write(before)
                prompt = (base_prompt.replace("{CARDS}", work).replace("{STEM}", stem).replace("{FOCUS}", focus_words)
                          .replace("{LEADS}", lead_text).replace("{TODAY}", today).replace("{SCRATCH}", scratch))
                t0 = time.time()
                out, code = run_one(model, prompt, scratch, work)
                mins = round((time.time() - t0) / 60, 1)
                touch_lock()
                if re.search(r"Failed to authenticate|not logged in|Please run /login", out, re.I):
                    say("STOPPED: the Claude CLI could not authenticate.")
                    raise SystemExit(1)
                after = open(path, encoding="utf-8").read() if os.path.exists(path) else ""
                refused = code not in (0, "timeout") and re.search(r"safeguards flagged", out, re.I)
                if after == before:
                    result = "unchanged (exit %s)" % code
                else:
                    try:
                        why = check_reread(before, after, focus)
                    except Exception as e:      # anything the check cannot read is a rejection, never a crash
                        why = "the check could not read the card (%s: %s)" % (type(e).__name__, e)
                    result = ("REJECTED: " + why) if why else "written"
                if result == "written" or not refused:
                    break
                say("     %s: refused on %s; trying the next model" % (stem, model))
            if result == "written":
                save_pending(stem, after, blob, focus)
                written.append(stem)
            entry.update(result=result, model=model, minutes=mins)
            log.append(entry)
            save_log(log)
            say("%3d. %s (%s, %s, %.1f min): %s" % (n, stem, focus, model, mins, result))
        say("")
        branch = publish(sorted(pending_cards()), log)
        say("re-read run done: %d of %d written this run%s" % (len(written), len(todo),
                                                            (", pushed as " + branch) if branch else ""))
    finally:
        try:
            if own_lock():
                os.remove(LOCK)
        except Exception:
            pass


if __name__ == "__main__":
    main()
