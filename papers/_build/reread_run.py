"""Re-read papers whose cards already exist, and complete two parts of each card: its Variability and its
Interactions subsections.  An unattended companion to digest_run.py, which writes only MISSING cards.

Steven L. Shafer, 2026-12-13, on the nlmixr2lib review's handoff (docs/nlmixr2lib/paper-management-handoff.csv,
PR #1302): 288 cards whose papers print between-subject and residual variability, or drug interactions, that the
card never recorded.  "Yes, build the reread mode and start the batches."

    python reread_run.py <list.csv> [--cap N] [--dry] [--retry]

<list.csv> has the columns stem, focus and leads:
  stem   the card's stem (PMID_12345678), so the card is papers/digests/<stem>.md and the paper <stem>.pdf;
  focus  variability, interactions or both;
  leads  optional: names of what another library's transcription suggests the paper holds, separated by " | ".
         NAMES ONLY.  Whoever writes the list strips every number from them: a value enters a card only from the
         paper itself (AGENTS.md, *Other libraries' transcriptions ... are leads*).

WHAT IT MAY CHANGE.  The model is told to change only the "### Variability" subsection (end of "## Model and
parameters"), the "### Interactions" subsection (end of "## Covariates"), lines ADDED to "## Covariates" (a
genotype the card lacked), and three frontmatter keys: source_read (appended to), revised (added or appended to)
and open_questions (appended to).  check_reread() verifies exactly that after every card, and a card that changed
anywhere else is put back as it was and logged: an unattended run must never be able to rewrite a card it was
only asked to complete.  Adding `revised:` also protects the card from digest_run.py's rewriting (cards.card_author),
which is right: a card that has been re-read against its PDF is no longer a first draft.

THE LOCK is digest_run.py's own file, so the two runners never write cards at the same time, and it honours
digest_run.hold.  Progress is kept in reread_log.json, so a list can be run in pieces (--cap) and a card already
completed is never re-read.  The cards go to the repository as their own branch and pull request, through
cards.commit_and_push(), with a stamp that begins "reread-".
"""
import csv
import datetime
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
FOCI = ("variability", "interactions", "both")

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
    fm = yaml.safe_load(head)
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
    for blk in re.findall(r"```yaml\n(.*?)```", b1, re.S):
        try:
            yaml.safe_load(blk)
        except yaml.YAMLError as e:
            return "a yaml block no longer parses (%s)" % str(e).splitlines()[0]
    s0, s1 = sections(b0), sections(b1)
    free = {"variability", "interactions"}
    keep0 = [(h, l) for h, l in s0 if section_name(h) not in free]
    keep1 = [(h, l) for h, l in s1 if section_name(h) not in free]
    if [h for h, _ in keep0] != [h for h, _ in keep1]:
        return "a heading was added, removed or renamed outside Variability and Interactions"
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
    want = {"variability": ["variability"], "interactions": ["interactions"],
            "both": ["variability", "interactions"]}[focus]
    names = [section_name(h) for h, _ in s1]
    for w in want:
        if w not in names:
            return "no ### %s subsection" % w.capitalize()
        blk = "\n".join(next(l for h, l in s1 if section_name(h) == w))
        m = re.search(r"```yaml\n(.*?)```", blk, re.S)
        if not m or not isinstance(yaml.safe_load(m.group(1)), dict) or w not in yaml.safe_load(m.group(1)):
            return "the ### %s subsection has no yaml block starting `%s:`" % (w.capitalize(), w)
    return ""


# ------------------------------------------------------------------ the lock
def pid_alive(pid):
    try:
        out = subprocess.run(["tasklist", "/FI", "PID eq %d" % int(pid), "/NH"], capture_output=True, text=True).stdout
        return str(pid) in out
    except Exception:
        return False


def take_lock():
    if os.path.exists(HOLD):
        raise SystemExit("reread_run: on hold (%s)" % HOLD)
    if os.path.exists(LOCK):
        try:
            held = json.load(open(LOCK, encoding="utf-8"))
        except Exception:
            held = {}
        other = held.get("host", HOST) != HOST
        age_h = (time.time() - os.path.getmtime(LOCK)) / 3600
        if (other and age_h < 12) or (not other and held.get("pid") and pid_alive(held["pid"])):
            raise SystemExit("reread_run: a run (%s, pid %s, started %s) holds %s; nothing to do"
                             % (held.get("host"), held.get("pid"), held.get("started"), LOCK))
        os.remove(LOCK)
    with open(LOCK, "w", encoding="utf-8") as f:
        json.dump({"pid": os.getpid(), "host": HOST, "started": stamp}, f)


def touch_lock():
    try:
        os.utime(LOCK, None)
    except OSError:
        pass


# ------------------------------------------------------------------ the run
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


def run_one(model, prompt, scratch):
    """(output, exit code or 'timeout')."""
    cmd = [CLAUDE, "-p", "--model", model, "--output-format", "text", "--permission-mode", "acceptEdits",
           "--no-session-persistence", "--add-dir", ARCH, "--add-dir", scratch, "--add-dir", CARDS,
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


def main():
    rows = list(csv.DictReader(open(LIST, encoding="utf-8")))
    for r in rows:
        if r.get("focus") not in FOCI:
            raise SystemExit("reread_run: %s has focus %r; it must be one of %s" % (r.get("stem"), r.get("focus"), FOCI))
    log = load_log()
    # A card already tried is not tried again, whatever came of it, so that a card whose re-read is rejected or
    # leaves it unchanged cannot hold the front of every later run.  --retry tries again the ones not written.
    retry = "--retry" in args
    done = {e["stem"] for e in log if e.get("result") == "written" or (e.get("result") and not retry)}
    todo = [r for r in rows if r["stem"] not in done][:cap]
    print("reread_run: %d in the list, %d already done, %d this run" % (len(rows), len(done & {r["stem"] for r in rows}), len(todo)))
    if dry or not todo:
        for r in todo:
            print("  %s  %s" % (r["stem"], r["focus"]))
        return
    take_lock()
    written = []
    try:
        say("# Unattended re-read run %s\n" % stamp)
        sha = cards.sync(say=say)
        waiting = cards.unmerged_cards()
        base = open(os.path.join(HERE, "reread_agent_prompt.md"), encoding="utf-8").read()
        say("master %s, %d card(s), models %s\n" % (sha, len(todo), " -> ".join(MODEL_CHAIN)))
        for n, r in enumerate(todo, 1):
            stem, focus = r["stem"], r["focus"]
            path = os.path.join(CARDS, stem + ".md")
            entry = {"stem": stem, "focus": focus, "run": stamp, "master": sha}
            if not os.path.exists(path):
                entry["result"] = "no card"
            elif stem in waiting:
                entry["result"] = "card waiting in %s" % waiting[stem]
            elif cards.card_unfinished(path):
                entry["result"] = "card unfinished"
            if entry.get("result"):
                say("%3d. %s: skipped (%s)" % (n, stem, entry["result"]))
                log.append(entry)
                save_log(log)
                continue
            before = open(path, encoding="utf-8").read()
            leads = [x.strip() for x in (r.get("leads") or "").split("|") if x.strip()]
            lead_text = "\n".join("   - " + x for x in leads) if leads else "   (none given)"
            focus_words = {"variability": "variability", "interactions": "interactions",
                           "both": "variability and interactions"}[focus]
            result, model, mins = "", "", 0.0
            for model in MODEL_CHAIN:
                scratch = os.path.join(LOCAL, "reread_scratch", "%s-%s-%s" % (stamp, stem, model))
                os.makedirs(scratch, exist_ok=True)
                prompt = (base.replace("{CARDS}", CARDS).replace("{STEM}", stem).replace("{FOCUS}", focus_words)
                          .replace("{LEADS}", lead_text).replace("{TODAY}", today).replace("{SCRATCH}", scratch))
                t0 = time.time()
                out, code = run_one(model, prompt, scratch)
                mins = round((time.time() - t0) / 60, 1)
                touch_lock()
                after = open(path, encoding="utf-8").read() if os.path.exists(path) else ""
                refused = code not in (0, "timeout") and re.search(r"safeguards flagged", out, re.I)
                if re.search(r"Failed to authenticate|not logged in|Please run /login", out, re.I):
                    with open(path, "w", encoding="utf-8", newline="") as f:
                        f.write(before)
                    say("STOPPED: the Claude CLI could not authenticate.")
                    raise SystemExit(1)
                if after == before:
                    result = "unchanged (exit %s)" % code
                else:
                    why = check_reread(before, after, focus)
                    if why:
                        with open(path, "w", encoding="utf-8", newline="") as f:
                            f.write(before)
                        result = "REJECTED and restored: " + why
                    else:
                        result = "written"
                if result == "written" or not refused:
                    break
                say("     %s: refused on %s; trying the next model" % (stem, model))
            entry.update(result=result, model=model, minutes=mins)
            log.append(entry)
            save_log(log)
            say("%3d. %s (%s, %s, %.1f min): %s" % (n, stem, focus, model, mins, result))
            if result == "written":
                written.append(stem)
        say("")
        branch = cards.commit_and_push(stamp, written, sha, say=say)
        say("re-read run done: %d of %d written%s" % (len(written), len(todo), (", pushed as " + branch) if branch else ""))
    finally:
        try:
            held = json.load(open(LOCK, encoding="utf-8"))
            if held.get("pid") == os.getpid():
                os.remove(LOCK)
        except Exception:
            pass


if __name__ == "__main__":
    main()
