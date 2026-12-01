r"""Which no-card batches are NOT a try on the fallback model (CodeRabbit, PR #1141).

Only a CLI that failed at startup -- the model unavailable, or logged out -- is "untried": it exits on its own,
non-zero, within seconds.  A timeout, a clean exit, or a long run whose output merely contains one of the
phrases is a try, so it counts against FALLBACK_TRIES.  The expression is taken by TEXT from the shipped
digest_run.py (between "untried = (" and its closing line), so this tests the file as it stands.

    C:\Python314\python.exe -E test_untried.py
"""
import io, os, re, sys

SRC = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "digest_run.py")
text = io.open(SRC, encoding="utf-8").read()
start = text.index("        untried = (")
end = text.index(", out, re.I)))\n", start) + len(", out, re.I)))\n")
expr = "if True:\n" + text[start:end]
fails = []
CASES = [
    # (what, code, minutes, output, untried?)
    ("model unavailable at startup", 1, 0.1, "There's an issue with the selected model (claude-opus-5).", True),
    ("logged out at startup", 1, 0.05, "Failed to authenticate: OAuth session expired", True),
    ("timeout whose partial output says 'not logged in'", "timeout", 75.0, "... not logged in ...", False),
    ("long run that exited 1 and quotes the phrase", 1, 12.0, "the paper says Please run /login", False),
    ("clean exit that mentions it", 0, 0.1, "Failed to authenticate", False),
    ("startup failure for another reason", 1, 0.1, "some other error", False),
]
for what, code, mins, out, want in CASES:
    ns = {"re": re, "code": code, "mins": mins, "out": out, "UNTRIED_MAX_MINUTES": 1}
    exec(compile(expr, SRC, "exec"), ns)
    ok = ns["untried"] is want
    print(("  PASS  " if ok else "  FAIL  ") + "%s -> untried %s" % (what, ns["untried"]))
    if not ok:
        fails.append(what)
print("\n%s" % ("ALL PASS" if not fails else "FAILURES: " + "; ".join(fails)))
sys.exit(1 if fails else 0)
