# Round 1: what the three reports found, and what was done

**Not yet written.** Round 1 has not run. This file is here so that a later
session, which will not have seen the conversation that set the audit up,
knows where the assessment goes and what shape it takes. Fill it in when all
three reports are in — not as each lands, because the shape of a round is
partly in the overlap between them.

Record, in this order:

- Which build was audited (the soak build, and the commit `README.md` maps it
  to), and which auditor read it when.
- How many findings each report held, and how many were distinct between them.
  Two auditors reaching the same finding independently is evidence; say so
  explicitly, and say which.
- **That every claim was reproduced before anything was changed**, and in what
  harness. This is the standing rule in AGENTS.md, *Adversarial review by
  another LLM*; the sentence is not a formality, it is the thing that makes
  the rest of the file trustworthy.
- What was wrong, most reachable first: the ones an ordinary user would hit
  before the ones needing a forged link or a value near a limit.
- What did not reproduce, and what was quoted that does not exist in the code.
  Previous rounds found a meaningful fraction of invented evidence in
  otherwise sound reports; recording it keeps the next round from raising it
  again and calibrates how much weight that auditor's next report carries.
- What was left deliberately, with the reasoning, so an audit does not reopen
  it.
- **The shape of the round**: how many findings were in code written to answer
  an earlier round, and how many were reachable by an ordinary user. Those two
  numbers, across rounds, are what decides whether this is converging.

Each confirmed finding gets a row in `findings.csv` and a test that is red on
the commit the auditors read.
