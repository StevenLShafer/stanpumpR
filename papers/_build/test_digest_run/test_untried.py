r"""Which no-card calls are NOT a try on the model they were made on (CodeRabbit, PR #1141).

Only a CLI that failed at startup -- the model unavailable, or logged out -- is "untried": it exits on its own,
non-zero, within seconds.  A timeout, a clean exit, or a long run whose output merely contains one of the
phrases is a try, so it counts against MODEL_TRIES.  The expression is taken by TEXT from the shipped
digest_run.py (STARTUP_FAILURE, and the lines from "untried = (" to its close) and dedented, so this tests the
file as it stands wherever in the chain loop the expression sits.

    C:\Python314\python.exe -E test_untried.py
"""
import io, os, re, sys, textwrap

SRC = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "digest_run.py")
text = io.open(SRC, encoding="utf-8").read()
pat_start = text.index("STARTUP_FAILURE = re.compile(")
pat_end = text.index("re.I)\n", pat_start) + len("re.I)\n")
start = text.rindex("\n", 0, text.index("untried = (")) + 1   # the start of the line, whatever its indent
end = text.index("[:2]))\n", start) + len("[:2]))\n")
expr = text[pat_start:pat_end] + "if True:\n" + textwrap.indent(textwrap.dedent(text[start:end]), "    ")
fails = []
CASES = [
    # (what, code, minutes, output, untried?)
    ("model unavailable at startup", 1, 0.1, "There's an issue with the selected model (claude-opus-5).", True),
    ("logged out at startup", 1, 0.05, "Failed to authenticate: OAuth session expired", True),
    ("timeout whose partial output says 'not logged in'", "timeout", 75.0, "... not logged in ...", False),
    ("long run that exited 1 and quotes the phrase", 1, 12.0, "the paper says Please run /login", False),
    ("clean exit that mentions it", 0, 0.1, "Failed to authenticate", False),
    ("startup failure for another reason", 1, 0.1, "some other error", False),
    ("logged out, diagnostic on stderr", 1, 0.05, "\n[stderr] Not logged in \u00b7 Please run /login", True),
    # a short failed run whose own output QUOTES a diagnostic is a try (CodeRabbit, PR #1141)
    ("short run quoting the phrase", 1, 0.2, "The paper's appendix says: Please run /login first.", False),
    ("short run quoting it mid-line", 1, 0.2, "Note: Failed to authenticate appears in Table 2", False),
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
