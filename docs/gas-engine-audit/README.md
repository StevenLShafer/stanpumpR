# External audit of the inhaled-gas engine

Six rounds. **Round 1** (2026-11-23, stanpumpR `c90c33e`) asked what newer science should change the model; both reports were validated, fixed and decided. **Round 2** (prompt written 2026-11-26, stanpumpR `8c1ea1b`) is a verification audit before James Philip, GasMan's author, is asked to review the engine: whether what was built since round 1 is right, and whether the code, help pages, validation record and statements about GasMan are ready for him to read. **Round 3** (prompt written 2026-11-30) audits the gas engine expansion: the oxygen and carbon dioxide physiology, the volume conversions and the circle system, none of which GasMan has. **Round 4** (2026-12-02, stanpumpR `7259ecd`) read the engine, the physiology controls, the Visualizer and the documents as one piece. **Round 5** (prompt written 2026-12-03) audits the Visualizer in every view, the mathematics, the events and the teaching scenarios. **Round 6** (prompt written 2026-12-04, stanpumpR `7ff1944`) audits the deployed app's user interface, the Visualizer's three windows first. Rounds 2 to 5 are described at the end of this page. **A human review**: Richard Epstein, who ran GasMan for the validation, reviewed the engine and its mathematics on 2026-12-07; each of his points and what was done is in [`epstein-2026-12-07-review.md`](epstein-2026-12-07-review.md).

## Round 1

Steven L. Shafer asked on 2026-11-23 for two independent external audits of the gas engine, one by Gemini and one by ChatGPT, covering six areas:

- whether stanpumpR's GasMan restatement matches GasMan's released code
- patient covariates
- the physiology sliders, and temperature's effect on MAC in particular
- endobronchial intubation
- how opioids, hypnotics, ketamine and benzodiazepines change MAC
- what newer data should change a model that began with James Philip's GasMan about 30 years ago

Ted Eger's chapter 8, "The Evolution of Pharmacokinetics" (2017 draft, edited by Dr Shafer), is the reference for the phenomena the model must capture or consciously leave out.

The reports come back as Markdown files and are uploaded to Claude. Claude validates them before anything changes: under the AGENTS.md rule on adversarial review by another LLM, their findings are leads, not findings.

### Files

| File | What it is |
|---|---|
| `PROMPT.md` | The round-1 prompt. Paste it unchanged into each auditor. |
| `PROMPT-2.md` | The round-2 prompt. Paste it unchanged into each auditor. |
| `PROMPT-3.md` | The round-3 prompt. Paste it unchanged into each auditor. |
| `PROMPT-4.md` | The round-4 prompt. Paste it unchanged into each auditor. |
| `PROMPT-5.md` | The round-5 prompt. Paste it unchanged into each auditor, once its placeholders for the pinned commit and the scenario list are filled in. |
| `PROMPT-6.md` | The round-6 prompt (2026-12-04): an audit of the deployed app as a user meets it, the three-window Visualizer of the gas engine first, then the physiology controls and events, then the rest of the user interface. It needs no attachment (the deployed app and the public repository at the pinned commit); the round-5 bundle at that commit can be attached for an auditor that cannot reach GitHub. Check the Source link's commit before sending. |
| `PROMPT-7.md` | The round-7 prompt (2026-12-09): a comprehensive audit of GasEngineR, the real-time gas simulator (gasenginer.io): the machine's controls, time and rewind, the physiology panel, fidelity to stanpumpR's own scenarios, reload, links and sharing, the four windows and Tile, the server's limits, a code reading and the help page. It needs no attachment. Confirm in Actions that the pinned commit is the one deployed before sending: GasEngineR has no Source link. |
| `make-bundle.sh` | Builds the attachment from pinned commits: for round 1 (`ROUND=1`) stanpumpR `c90c33e`, for round 2 (`ROUND=2`) stanpumpR `8c1ea1b`, for round 3 (the default) stanpumpR `964b6fe`; for rounds 4 and 5 (`ROUND=4`, `ROUND=5`) the commit given as `STANPUMPR_COMMIT`; GasMan `d3a2dd3` for all. `MAX_FILES=100` also writes the bundle in parts of at most 100 files. |
| `chatgpt-2026-11-23-assessment.md` | The validation of ChatGPT's report of 2026-11-23, and what PR #858 changed. |
| `gemini-2026-11-23-assessment.md` | The validation of Gemini's report of 2026-11-23, and what the PR after it changed, with Dr Shafer's ten decisions of 2026-11-25. |
| `chatgpt-2026-11-26-round2-assessment.md` | The validation of ChatGPT's round-2 report of 2026-11-26, and what changed. |
| `devin-2026-11-30-round3-assessment.md`, `round3-synthesis.md` | The validation of the round-3 reports, and what changed. |
| `round4-assessment.md` | What each round-4 report found and what was done. |

### Running it

1. **Build the attachment** (or use the copy Claude sent with this pull request). The chapter is a manuscript on Dr Shafer's Drive. It is not in the repository, so pass its PDF to the script to include it:

   ```bash
   ROUND=1 docs/gas-engine-audit/make-bundle.sh ~/gas-audit ~/Downloads/Eger-Chapter-8-Evolution-of-Pharmacokinetics-2017-07-29.pdf
   ```

   This writes `~/gas-audit/stanpumpR-gas-audit-c90c33e.zip`. The script reads stanpumpR from git at the pinned commit, whatever is checked out. It fetches GasMan from GitHub unless `GASMAN_REPO` points to a local clone.

2. **Gemini.** Start a new conversation, using the model with the longest context and with code execution if offered. Connect Google Workspace so that it can open stanpumpRPapers. Attach the zip. If the zip is refused, attach `CORE-NUMBERED.txt`, `INDEX.md` and the chapter PDF from the unzipped folder instead. Paste `PROMPT.md`.

3. **ChatGPT.** Start a new conversation with code execution, which it needs to unzip the attachment and run `grep -n`, and the Google Drive connector. Attach the zip and paste `PROMPT.md`.

4. **Keep the two independent.** Do not show either one the other's report. Agreement between independent readers is the useful signal.

5. **Save each reply** under the name the prompt asks for: `gas-engine-audit-gemini-<date>.md` and `gas-engine-audit-chatgpt-<date>.md`. If an auditor ran out of room part way, ask it to continue in the same conversation and join the parts into one file.

6. **Papers.** Add to stanpumpRPapers the papers each report lists under *Papers to add*. Section 9 of `PROMPT.md` lists those already known to be missing.

### Validating the reports

Upload both reports to a Claude Code session on this repository and ask Claude to validate the gas-engine audits. Claude will then:

1. **Check every finding at the pinned commit.** Confirm that each finding's quoted line exists at `c90c33e` and says what the auditor says it does. Discard those that do not, and say so.
2. **Re-run every numerical claim** with the package, and read every cited paper on its PDF in stanpumpRPapers.
3. **Classify each finding** as confirmed, partly confirmed, or not reproduced. Note where the two auditors agree. Look beside each confirmed finding for a larger defect, as earlier audits found there.
4. **Write up the outcome.** List the confirmed defects for fixing, the evidence-based changes as proposals, and every REOPENS DECISION item as a question for Dr Shafer, recorded where the answer will live before it is asked. Nothing that departs from GasMan, or from a recorded decision, is implemented without his decision.
5. **Put changes in their own pull requests**, each with its tests. Record a paper that is still to come in `papers/pending-work.csv`.

## Round 2

Before Dr Shafer asks James Philip to review the gas engine, he wants it checked again. Round 2 (`PROMPT-2.md`) is a verification audit of stanpumpR at `8c1ea1b`, the master after the six pull requests that carried out his decisions of 2026-11-25 (#907, #931, #938, #939, #940, #941). It asks whether the fixes of round 1 and the features since are right, whether each gas is conserved when they are combined, whether every number and claim on the help pages is borne out by the code, whether everything stanpumpR says about GasMan is true at GasMan's pinned commit (including the two GasMan defects `inst/validation/VALIDATION.md` describes, which are to be sent to its maintainers), and what GasMan's author would object to. It is not a literature review, and it ends with a verdict: ready for Dr Philip, ready after named blocking items, or not ready.

### Running it

1. **Check retention first.** The bundle holds only code and the repository's own text, but an auditor connected to stanpumpRPapers can open the archive's papers, which are copyrighted. Before connecting the Drive or attaching anything from the archive, confirm on the account in use that the provider does not retain uploads or train on them (Dr Shafer, 2026-11-21). The prompt reminds the auditor; that is not the control.
2. **The attachment.** Use the copy Claude sent with the pull request that added `PROMPT-2.md` (`stanpumpR-gas-audit-r2-8c1ea1b.zip`, about 2 MB), or build it:

   ```bash
   ROUND=2 docs/gas-engine-audit/make-bundle.sh ~/gas-audit
   ```

   This writes `~/gas-audit/stanpumpR-gas-audit-r2-8c1ea1b.zip`. The Eger chapter is not needed this round.
3. **ChatGPT.** A new conversation with code execution (to unzip and run `grep -n`). Attach the zip and paste `PROMPT-2.md`. The Drive connector is optional this round; the papers it might need are Weber 2021, the Al-Sallami fat-free mass paper and Mapleson 1996.
4. **Gemini.** A new conversation with the longest-context model, code execution if offered. Attach the zip, or, if it is refused, `CORE-NUMBERED.txt`, `SUPPLEMENT-NUMBERED.txt`, `CHANGES-SINCE-ROUND-1.diff` and `INDEX.md` from the unzipped folder (the supplement holds `AGENTS.md`, `R/app_server.R`, `R/viewerRun.R` and the round-1 assessments, which the prompt needs; CodeRabbit on #942). Paste `PROMPT-2.md`.
5. **Keep the two independent**, as in round 1.
6. **Save each reply** as `gas-engine-audit-round2-<auditor>-<date>.md`. If an auditor stops for room, ask it to continue in the same conversation and join the parts.

### Validating the reports

Start a **new** Claude Code session on this repository (not the session that wrote the prompt: a fresh session has its whole context free, and everything it needs is in the repository), upload the reports, and ask it to validate the round-2 gas-engine audits following this page. It will do what round 1's validation did, at `8c1ea1b`: confirm each quoted line, re-run each number, classify each finding, look beside each for a larger defect, write `docs/gas-engine-audit/<auditor>-<date>-round2-assessment.md`, put each fix in its own pull request with its tests, and record every question for Dr Shafer where its answer will live before asking it. It also gives its own answer to the prompt's question "Ready for James Philip?" once the fixes are in.

Already known when the prompt was written, and fixed in the pull request that added it: `gas-differences.md` said its table listed eleven differences after #941 had added a twelfth row.

## Round 3

Dr Shafer asked on 2026-11-30 for an external audit of the gas engine before anything is written to James Philip: "We'll write the document for Jim Philip after the engine has been thoroughly audited." Since round 2 the engine has grown from GasMan's model into a model of the ventilated patient on a circle system (#1013, #1022, #1028, #1029, #1039, #1047, #1058, #1074, #1088, #1095, with the help read-through of #1081). Round 3 (`PROMPT-3.md`) audits stanpumpR at `964b6fe`. GasMan cannot validate any of the new physiology, so the prompt asks for it to be checked against the cited sources, conservation of every gas (oxygen, nitrogen and carbon dioxide included) and internal consistency: the volume conversions and the delivered ventilation; solubility and the shunt; the oxygen balance, the dissociation curve and the arterial oxygen; the carbon dioxide system, its stores, temperature and pH; `docs/gas-engine-mathematics.tex` equation by equation against the code; the physiology review `docs/gas-engine-physiology.tex`; every help page; `gas-differences.md` as the list of departures the letter to Dr Philip will rest on; and what reaches the plot and the Visualizer. It adds a finding type, WRONG PHYSIOLOGY, for code that does what it says where what it says is not what the source supports. `cube()` is out of scope.

### Running it

1. **Check retention first, before anything is uploaded.** A prompt and its attachments are sent together, so this is the sender's check and cannot be left to the prompt: confirm on the account in use that the provider does not retain uploads or train on them (Dr Shafer, 2026-11-21). The bundle holds code and the repository's own text. The papers are a second, separate decision: connect an auditor to stanpumpRPapers only after the same check, since the archive's papers are copyrighted. The prompt reminds the auditor; that is not the control.
2. **The attachment.** Build it:

   ```bash
   git fetch origin master
   ```

   ```bash
   docs/gas-engine-audit/make-bundle.sh ~/gas-audit
   ```

   This writes `~/gas-audit/stanpumpR-gas-audit-r3-964b6fe.zip`. The pinned commit is master after #1088 and #1095 (the air rule from the ventilation's start, and the ventilated patient's controls), so the bundle holds `docs/gas-engine-physiology.tex` and the air rule as it now stands; the bundle does not hold `PROMPT-3.md` (only the earlier rounds' prompts, for reference), so paste the prompt from the repository's current master. To audit a later commit, set `STANPUMPR_COMMIT` to its full SHA and change the commit named in sections 2 and 6 of `PROMPT-3.md` to match before pasting it: every line number an auditor cites is read against that commit.
3. **ChatGPT, if it is one of the auditors.** A new conversation with code execution (to unzip, run `grep -n`, and compute). Attach the zip and paste `PROMPT-3.md`.
4. **Gemini, or any other model.** The prompt names no auditor (Steven L. Shafer, 2026-12-01: it "should be generic so I can ask several LLMs"), so the same prompt and bundle go to each. A new conversation with the longest-context model, code execution if offered. Attach the zip, or, if it is refused, `CORE-NUMBERED.txt`, `SUPPLEMENT-NUMBERED.txt`, `CHANGES-SINCE-ROUND-2.diff` and `INDEX.md` from the unzipped folder. Paste `PROMPT-3.md`.
5. **Papers.** This round's physiology rests on about twenty sources (the table in section 2 of the prompt). An auditor that cannot read them marks its literature claims *not read*, and those claims are leads only. If the retention check allows it, connect the Drive; otherwise leave the literature to the validation, which reads each cited paper on its PDF.
6. **Keep the auditors independent**, as before: none sees another's report.
7. **Save each reply** as `gas-engine-audit-round3-<auditor>-<date>.md`. If an auditor stops for room, ask it to continue in the same conversation and join the parts.

### Validating the reports

Start a **new** Claude Code session on this repository, upload the reports, and ask it to validate the round-3 gas-engine audits following this page. It does what the earlier validations did, at the pinned commit: confirm each quoted line, re-run each number, read each cited paper on its PDF, classify each finding as confirmed, partly confirmed or not reproduced, look beside each for a larger defect, write `docs/gas-engine-audit/<auditor>-<date>-round3-assessment.md`, put each fix in its own pull request with its tests, and record every question for Dr Shafer where its answer will live before asking it. A WRONG PHYSIOLOGY finding that touches a recorded decision is a question for him, never a change. It also gives its own answer to "Ready for James Philip?" once the fixes are in. The letter to Dr Philip is written after that.

## Round 4

Round 4 (`PROMPT-4.md`, 2026-12-02) audited stanpumpR at `7259ecd`, the master after #1171: an integration audit of the engine, the physiology controls that drive it, the dose-table rules, what reaches the plot, the Visualizer and every document, as one piece, after about a dozen quick changes since round 3. Its bundle is `ROUND=4 STANPUMPR_COMMIT=7259ecd68a85ca325a96a78da98e1622b32c9888 docs/gas-engine-audit/make-bundle.sh OUTDIR`. Codex, Devin and Gemini (in Antigravity) reported; what each found and what was done is `round4-assessment.md` (#1174, #1176).

## Round 5

Dr Shafer asked on 2026-12-03 for "one last round of adversarial reviews": "I want the visualizer reviewed, the mathematics reviewed, and the EVENTS reviewed. Several days ago I recorded physiological events that were not at time 0, and the event record did not appear." And: "The teaching scenarios should be included in the audits." Round 5 (`PROMPT-5.md`) has four parts:

- **Part E, the events.** His report was not reproduced; the prompt says what was tried, the two defects found beside it and fixed (a dose-size drug's `PK$physiology` matched partially, which replaced the plot with an error; the hover answered only on a label's first pixels), and the leads left, and asks each auditor to find the sequence of ordinary actions that loses an event, to check what an event does to the intravenous drugs and the gases, and to look for partial matching in the event path.
- **Part V, the Visualizer**: every number in the 2D view, the 3D view, the machine screen and the plot at the same time; conservation; the windows that play in step; layout.
- **Part M, the mathematics**: both LaTeX documents against the code equation by equation, and the derivations re-derived on their own.
- **Part S, the teaching scenarios**: every number on every ventilated scenario's page, its teaching, its end-tidal carbon dioxide (35 mmHg or above) and its pictures.

The prompt is generic: the same text for an auditor that can run R and a browser and for one that can only read.

### Running it

1. **Check retention first, before anything is uploaded**, as for round 3. The bundle now also holds the help's pictures; it holds no paper.
2. **Fill in the prompt's placeholders.** `STANPUMPR_COMMIT_PLACEHOLDER` is the full SHA of the commit audited, `SHORT_PLACEHOLDER` its first seven characters (the table of scenarios in Part S is already filled in). Every line number an auditor cites is read against that commit.
3. **The attachment.** Round 5 has no default commit:

   ```bash
   ROUND=5 STANPUMPR_COMMIT=<full SHA> docs/gas-engine-audit/make-bundle.sh ~/gas-audit
   ```

   This writes `~/gas-audit/stanpumpR-gas-audit-r5-<short SHA>.zip` (about 310 files and 6 MB at the commit the script was written on; `CORE-NUMBERED.txt` 1.9 MB, as round 4's 1.8 MB). For an auditor that takes at most 100 files (Antigravity), add `MAX_FILES=100`: the same folder is also written as `-part1.zip` to `-part4.zip`, part 1 holding the numbered text, the index and the diff. Beyond round 4's files the bundle holds the whole of `tools/viewer/src` and `tools/viewer/tests`, the code an event passes through for the intravenous drugs, the bookmark and the workbook, every scenario's page, `inst/www/help/*.png` (in the zip and the index only: a picture is never in the numbered text), every `tests/testthat/test-gas-*.R` the commit has, `PROMPT-4.md`, `round4-assessment.md` and `CHANGES-SINCE-ROUND-4.diff`; `R/gasMachine.R`, `tools/viewer/src/machine.js` and `tests/testthat/test-gas-machine.R` are in it where the commit has them. The files only the GasMan comparison reads, GasMan's source and the pages of the scenarios with no inhaled agent or ventilator are in `SUPPLEMENT-NUMBERED.txt`.
4. **Each auditor**: a new conversation, the longest-context model, code execution and a browser if offered. Attach the zip (or the parts; or `CORE-NUMBERED.txt`, `SUPPLEMENT-NUMBERED.txt`, `CHANGES-SINCE-ROUND-4.diff` and `INDEX.md` if a zip is refused) and paste `PROMPT-5.md`. An auditor that drives the deployed app must report the commit its Source link shows.
5. **Keep the auditors independent**, and **save each reply** as `gas-engine-audit-round5-<auditor>-<date>.md`.

### Validating the reports

As for round 3, at the pinned commit, with one addition: a sequence of steps an auditor says loses an event is run in a browser exactly as written before anything else is done with it, and the outcome recorded in `round5-assessment.md` whether or not it reproduces.
