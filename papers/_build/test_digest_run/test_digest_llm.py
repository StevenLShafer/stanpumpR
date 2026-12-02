r"""The workbook's "Digest LLM" column: which model wrote each archived paper's card (Shafer, 2026-12-02).

build.py fills it from the card's own `digest_by:` frontmatter, so that the less capable models' cards can be
found and handed to outside auditors first.  digest_by_at() in digest_run.py writes that line, so both halves
are taken by TEXT from the shipped files here and run against each other: a card the runner would write on
each model of MODEL_CHAIN must read back as that model's name.

    C:\Python314\python.exe -E test_digest_llm.py

Nothing here reads the archive, the repository or the real cards: the cards are written into a temp directory.
"""
import io, os, re, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
BUILD = os.path.dirname(HERE)
RUN_SRC = io.open(os.path.join(BUILD, "digest_run.py"), encoding="utf-8").read()
BUILD_SRC = io.open(os.path.join(BUILD, "build.py"), encoding="utf-8").read()
WORK = tempfile.mkdtemp(prefix="digest_llm_test_")

# build.py's reader, verbatim: DIGEST_LLMS and both functions, with DIGEST_CARDS pointed at the temp
# directory.  Taken by text because importing build.py rebuilds the whole workbook against the live archive.
# It is found by the "DIGEST_LLMS = [" and "FILED = {" lines, so moving either needs the bounds updated.
part = BUILD_SRC[BUILD_SRC.index("DIGEST_LLMS = ["):BUILD_SRC.index("\nFILED = {")]
ns = {"os": os, "DIGEST_CARDS": WORK}
exec(compile(part, "build.py", "exec"), ns)
digest_llm, digest_llm_label = ns["digest_llm"], ns["digest_llm_label"]

# digest_run.py's writer, verbatim, so the two are tested against each other rather than against a literal
run_ns = {"re": re, "sys": sys,
          "MODEL_CHAIN": eval(re.search(r"^MODEL_CHAIN = (\[[^\]]*\])$", RUN_SRC, re.M).group(1))}
exec(compile(RUN_SRC[RUN_SRC.index("MODEL_NAMES = {"):RUN_SRC.index("\nargs = sys.argv[1:]")],
             "digest_run.py", "exec"), run_ns)
digest_by_at, CHAIN = run_ns["digest_by_at"], run_ns["MODEL_CHAIN"]

fails = []


def check(ok, msg):
    print(("  PASS  " if ok else "  FAIL  ") + msg)
    if not ok:
        fails.append(msg)


def card(stem, body):
    io.open(os.path.join(WORK, stem + ".md"), "w", encoding="utf-8").write(body)
    return stem


print("\n1. a card the runner itself would write, on every model of the chain")
for step, model in enumerate(CHAIN):
    stem = card("PMID_90%d" % step, "---\npaper: x\ndigest_by: %s, 2026-12-02\n---\n\nbody\n"
                % digest_by_at(step))
    want = run_ns["MODEL_NAMES"][model]
    got = digest_llm(stem)
    check(got == want, "a card written on %s reads back as %r (got %r)" % (model, want, got))

print("\n2. the other readings")
check(digest_llm(card("PMID_9100", "---\ndigest_by: Claude (unattended digest_run.py), 2026-11-30\n---\n")) == "NA",
      "a card that names no model -- every card written before 2026-12-02 -- is NA")
check(digest_llm(card("PMID_9101", "---\ndigest_by: ChatGPT 5, 2026-11-20\n---\n")) == "ChatGPT",
      "ChatGPT is recognised when a card names it")
check(digest_llm(card("PMID_9102", "---\ndigest_by: Gemini 3 Pro, 2026-11-20\n---\n")) == "Gemini",
      "Gemini is recognised when a card names it")
check(digest_llm("PMID_9999") == "", "a paper with no card at all is empty, not NA")
check(digest_llm("") == "", "a row with no archived file is empty")
check(digest_llm(card("PMID_9103", "---\nno frontmatter key at all\n---\n")) == "NA",
      "a card with no digest_by is NA")
check(digest_llm(card("PMID_9104", "not a card")) == "NA", "an unparseable card is NA, and does not raise")
check(digest_llm(card("PMID_9105", "---\ndigest_by: claude OPUS 5, 2026-12-02\n---\n")) == "Claude Opus 5",
      "the match ignores case, as a hand-written card's spelling may")
# the trap: "Claude Opus 5.5" contains "Claude Opus 5", so the longer name must be tested first
check(digest_llm_label("---\ndigest_by: Claude Opus 5.5 (unattended digest_run.py)\n---\n") == "Claude Opus 5.5",
      "Opus 5.5 is not read as Opus 5, of whose name it is an extension")
# the second trap: a fallback card's digest_by names the model that REFUSED the paper as well as its own
check(digest_llm_label("---\ndigest_by: Claude Sonnet 5 (unattended digest_run.py, retried on claude-sonnet-5 "
                       "after Claude Opus 5's safeguards refused it), 2026-12-02\n---\n") == "Claude Sonnet 5",
      "only the LEADING name counts, not the model named in the retry clause")
check(digest_llm_label("---\ndigest_by: Claude Code (interactive session), 2026-11-28\n---\n") == "NA",
      "a hand card that names no model is NA, though its author's name begins with Claude")
# the cards already in the repository: a hand card's own name for the model, with no run note at all
check(digest_llm_label("---\ndigest_by: Claude Opus 5.5, 2026-10-12\n---\n") == "Claude Opus 5.5"
      and digest_llm_label("---\ndigest_by: Claude Opus 5, 2026-11-26\n---\n") == "Claude Opus 5",
      "an interactive card that names its model is read by it, as most of the cards on master do")
# only the frontmatter's own line counts: a card that QUOTES a model in its body is not a card by it
check(digest_llm(card("PMID_9106", "---\ndigest_by: Claude (unattended digest_run.py)\n---\n\n"
                      "The run's notes say digest_by: Claude Sonnet 5 wrote the earlier card.\n")) == "NA",
      "a model named in the body, past the frontmatter, is not read as the card's author")
# a card cut off mid-character still has to be read (as cards.card_author() does, PR 1094)
io.open(os.path.join(WORK, "PMID_9107.md"), "wb").write(
    b"---\ndigest_by: Claude Sonnet 5 (unattended digest_run.py)\nnotes: \xe2\x80\n")
check(digest_llm("PMID_9107") == "Claude Sonnet 5",
      "a card whose write was cut off mid-character is still read by its digest_by")

print("\n3. the column is on the References sheet")
check('"Digest LLM",' in BUILD_SRC[BUILD_SRC.index("ref_hdr = ["):BUILD_SRC.index("for r in rows:")],
      "the References header carries Digest LLM")
hdr = {}
exec(compile(BUILD_SRC[BUILD_SRC.index("ref_hdr = ["):BUILD_SRC.index("\nfor r in rows:")], "build.py", "exec"), hdr)
widths = eval(re.search(r"sheet\(ws, ref_hdr, rows,\s*(\[[^\]]*\])", BUILD_SRC).group(1))
check(len(hdr["ref_hdr"]) == len(widths),
      "every column still has a width (%d headers, %d widths)" % (len(hdr["ref_hdr"]), len(widths)))
check([hdr["ref_hdr"][i] for i in (13, 14, 15)] == ["PubMed", "DOI link", "Lane proxy"],
      "the three link columns the sheet rewrites by NUMBER (14, 15, 16) have not moved")

print("\n%s" % ("ALL PASS" if not fails else "FAILURES:\n  " + "\n  ".join(fails)))
sys.exit(1 if fails else 0)
