# Fifth audit of stanpumpR's inhaled-gas model: the Visualizer, the mathematics, the events and the teaching scenarios

> **For the sender, before this is uploaded (delete this box from the copy you send).**
> 1. Confirm, on the account you are using, that the provider does not retain uploads or train on them. That check is yours and it comes before the upload.
> 2. Attach `stanpumpR-gas-audit-r5-SHORT_PLACEHOLDER.zip`, built by `ROUND=5 STANPUMPR_COMMIT=STANPUMPR_COMMIT_PLACEHOLDER docs/gas-engine-audit/make-bundle.sh OUTDIR`. For an auditor that takes at most 100 files (Antigravity), add `MAX_FILES=100` and attach the parts.

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours. Steven L. Shafer, who maintains stanpumpR, will ask **James H. Philip**, who built GasMan®, to review stanpumpR's gas engine. Dr Shafer asked on 2026-12-03 for "one last round of adversarial reviews": "I want the visualizer reviewed, the mathematics reviewed, and the EVENTS reviewed. Several days ago I recorded physiological events that were not at time 0, and the event record did not appear." And: "The teaching scenarios should be included in the audits."

This prompt is the same for every auditor. Some of you can run R, JavaScript and a browser; some can only read. Do what your environment allows, and say in your report what it did not allow (section 6).

Your report will be uploaded to Claude, which wrote most of stanpumpR. Claude will check every claim you make against the code and the sources before anything is changed. A claim it cannot check costs time and is set aside, so the rules on evidence in section 3 matter more than the number of findings.

**Before you read anything attached: retention.** The person who sent you this prompt has confirmed, on the account in use, that the provider does not retain uploads or train on them. That check is theirs and was made before the upload; this paragraph is a reminder, not the control. Do not store, summarise for later use or train on the attached files or on any paper you open.

Rounds 1 and 2 (2026-11-23, 2026-11-26) checked the uptake and distribution of the anesthetic gases against GasMan. Round 3 (2026-11-30) checked the new physiology piece by piece. Round 4 (2026-12-02) read the engine, the controls, the Visualizer and the documents as one piece. This round has **four parts, each a thing a user sees or a reader will check**: the Visualizer in every view (Part V), the mathematics (Part M), the events (Part E, with emphasis: a user's report of a failure stands unexplained) and the teaching scenarios (Part S).

---

## 1. What stanpumpR is, and what changed since round 4

stanpumpR is an R package and Shiny app that simulates drug concentrations for clinical care, teaching and research. It is advisory: it does not control drug delivery. The inhaled agents (nitrous oxide, sevoflurane, isoflurane and desflurane, with oxygen, air, nitrogen and ventilation) have an engine of their own.

- `R/advanceClosedFormGas.R` is the production engine. Within each step it solves every gas by matrix exponential, with the uptake that couples the gases held at its value at the start of the step, in short graded steps (`gasSubSteps()`).
- **GasMan's mode** (`advanceClosedFormGas(volumeConversion = FALSE)`, or the semi-closed circuit; `body$volumesAsStated`) is what every GasMan comparison runs in. The app never does. This round has no GasMan part; GasMan's source is in the supplement for reference.
- **The Visualizer** is a pop-up that draws one drug's or one gas's compartments filling and emptying, from the plot's own numbers (`R/viewerRun.R` builds the run; `tools/viewer/src` draws it; no pharmacokinetics is solved while it plays). It has a 2D view, a 3D view and, where the pinned commit has it, an anesthesia machine screen, and its windows can play in step on several monitors.
- **A physiology event** records every setting of the Physiology panel at a time the user types (the panel's **Create event**). It is a row of the event table, `Event = "Physiology"`, whose `Settings` column holds an encoded string. With any such row, physiology is normal from time 0 and each event's from its time. Clinical events (cardiopulmonary bypass and the like) are rows of the same table.
- **A teaching scenario** is a dose table, patient and options defined in `R/help-scenarios.R`, with a page of its own in `inst/app-help/scenarios/` whose numbers are written by hand, not generated.

The engine's unit: a tension is in per cent of a sea-level atmosphere's dry alveolar gas, 7.13 mmHg per 1% (`GAS_ALVEOLAR_TORR`). Carbon dioxide alone is carried in mmHg.

These changes were made since round 4 (`CHANGES-SINCE-ROUND-4.diff` in the bundle has the diff):

| PR | What it changed |
|---|---|
| #1174, #1176 | The round-4 reports assessed and their findings fixed (`docs/gas-engine-audit/round4-assessment.md`): the reservoir takes the gas pushed out of the alveoli on emergence; a ventilation row with a rate and no time or units is completed; nitrous oxide's oxygen is taken in time order; the Visualizer is sent oxygen at a shunt of 0; both LaTeX documents given the reservoir. |
| #1180 | **The oxygen stored in venous blood**: one more state, a venous pool solved together with the lungs' oxygen (`sim$venousOxygen`, `gasOxygenWithStore()`, `gasVenousBloodVolume()`, `simulateGases(oxygenStore =)`). **Room air before the ventilator starts**: every state is held as the run starts it until the first ventilation row above 0. |
| #1183 | **The time until threshold does not hyperventilate the patient**: the washout ventilation is held to the alveolar ventilation that settles end-tidal carbon dioxide at 35 mmHg (`gasWashoutVentilation(current =)`, `gasWashoutVentilationLimit()`). The carbon dioxide band is 35 to 50 mmHg. The emergence scenarios follow a two-step recipe. |
| #1186 | **Fresh gas compensation is the default** unit of a ventilation row the rules add, `L/min (FGC)`, at 6.2 L/min for 70 kg (`defaultGasVentilation(compensated = TRUE)`); a row that carries a unit keeps it. |
| #1182 | **Visualizer windows that play in step** (`tools/viewer/src/companions.js`: `Views.register()`, `Companions`, a shared clock), with a browser test (`tools/viewer/tests/viewer-companions.test.mjs`), and the plan for the machine screen (`docs/visualizer-machine-screen/README.md`). |
| #1187 | **Every teaching scenario with a ventilator** is in `L/min (FGC)` and holds end-tidal carbon dioxide at 35 mmHg or above (`tests/testthat/test-help-scenarios.R`). |
| after #1187 | Two defects in the event path fixed (Part E says which). Where the pinned commit has them: **the anesthesia machine screen** (`R/gasMachine.R` with `gasMachineRun()` and `viewerMachine()`, `tools/viewer/src/machine.js`, `tests/testthat/test-gas-machine.R`) and **new gas-engine teaching scenarios** with pictures of all three views. `INDEX.md` lists what the bundle holds; a file this prompt names that is not in the index did not exist at the pinned commit, and its absence is not a finding. |

`AGENTS.md` (in the supplement) has a paragraph on each of these, with Dr Shafer's words where a choice was his. Read those paragraphs before the code they describe. Where two paragraphs of `AGENTS.md` disagree, the later one is in force; its earlier paragraphs are a dated record and many say where they are superseded.

---

## 2. Materials

### Pinned commits

Every line number you cite must refer to these commits:

- **stanpumpR** at `STANPUMPR_COMMIT_PLACEHOLDER`:
  https://github.com/StevenLShafer/stanpumpR/tree/STANPUMPR_COMMIT_PLACEHOLDER
- **GasMan** (GPL-3.0, public) at `d3a2dd36f6be4582cdb7c26ccb860164d9f9983a`, the same commit as every earlier round.
- **Round 4** audited stanpumpR at `7259ecd68a85ca325a96a78da98e1622b32c9888`.

### The attachment

The attachment is `stanpumpR-gas-audit-r5-SHORT_PLACEHOLDER.zip`. It contains:

- `stanpumpR/...`: the files, with their repository paths.
- `INDEX.md`: every file, with its line count and permalink, and every R function and constant, with its line.
- `CORE-NUMBERED.txt`: every file you must read, concatenated, each line numbered: the engine (`R/advanceClosedFormGas.R`, `R/gasProperties.R`, `R/gasCarbonDioxide.R`, `R/arterialOxygen.R`, `R/gasRecovery.R`, `R/altitude.R`, `R/endobronchial.R`, `R/gasDrugEntries.R`, `R/gasGreenhouse.R`, `R/gasMachine.R`), the events (`R/physiology.R`, `R/physiologyEvents.R`, `R/physiologyRibbon.R`, `R/advanceClosedForm1.R`, `R/convertState.R`, `R/bookmark-restore.R`, `R/input-tables.R`, `R/simulateDrugsWithCovariates.R`), the plot (`R/simulationPlot.R`), the Visualizer (`R/viewerRun.R`, everything in `tools/viewer/src` and `tools/viewer/tests`, `tools/viewer/README.md`, `docs/visualizer-machine-screen/README.md`), the scenarios (`R/help-scenarios.R` and the page of every scenario with an inhaled agent or a ventilator), the help pages and the two LaTeX documents.
- `SUPPLEMENT-NUMBERED.txt`: `AGENTS.md`, `R/app_server.R` (large; Part E names what to read in it), `R/getDrugPK.R`, `R/simCpCe.R`, `R/drug-pipeline.R`, `R/sendSlide.R`, `R/utils-time.R`, `R/help-server.R`, `R/deep-links.R`, `R/constants.R`, every test, the other scenario pages, the earlier prompts and assessments, the GasMan comparison's files and GasMan's source.
- `stanpumpR/inst/www/help/*.png`: the help's pictures, the scenarios' among them. They are in the zip and in `INDEX.md` only; a picture is never in the numbered text.
- `CHANGES-SINCE-ROUND-4.diff`: what changed in the bundled files from `7259ecd` to the pinned commit.

How to read the files:

- If you can run code, unzip the attachment and use `grep -n`; that is the most reliable way to get line numbers right.
- If you cannot, read `CORE-NUMBERED.txt`. The number before the colon on each line is the line in the file named by the nearest `===== FILE:` or `----- ... continues -----` header above it.

### Running stanpumpR

**In R.** Clone the repository at the pinned commit and run `devtools::load_all()` in it. The gases:

```r
dt <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation", "sevoflurane", "oxygen"),
                 Time = c(0, 0, 0, 60, 60),
                 Dose = c(2, 2, 6.2, 0, 6),
                 Units = c("L/min", "%", "L/min (FGC)", "%", "L/min"))
ET <- data.frame(Time = 30, Event = "Physiology",
                 Settings = physiologyEventEncode(c(cardiac = 0.7, shunt = 0.2)))
s <- simulateGases(applyGasTableRules(dt, weight = 70), weight = 70, age = 40,
                   maximum = 120, height = 170, sex = "male",
                   physiologyEvents = physiologyEventsFrom(ET))
head(s$results)          # Drug, Time, Site (Alveolar, Brain, MAC), Y
s$state$sevoflurane      # one row per time; a step's time is recorded twice
s$reservoir$sevoflurane  # the circle's reservoir
s$venousOxygen           # the venous oxygen pool
gasCarbonDioxide(s); gasArterialOxygen(s); gasHypoxiaStop(s)
```

This example is a test case, not a teaching scenario: after its event the end-tidal carbon dioxide falls to about 32 mmHg and ends near 34, which is the engine's answer to a lower cardiac output at an unchanged ventilation and is not a finding.

`physiologyEventEncode()` takes the settings off normal (`physiologyEventNormal()` names the fields; `cardiac`, `liver`, `renal` and `gi` are multiples of normal). What the app draws is `gasDrugEntries()`; what the Visualizer receives is `viewerGasRun()` (a drug: `viewerRun()`). For the intravenous drugs the Shiny-free entry is `simulateDrugsWithCovariates(..., events = ET)`, and a drug's PK across events is `physiologyEventPK()`. `tests/testthat/test-physiology-events.R`, `test-physiology-ribbon.R`, `test-viewer.R`, `test-help-scenarios.R` and the `test-gas-*.R` files show how the rest is called. The scenarios are `helpScenarios()`, a list whose elements each carry `id`, `patient`, `doses`, `events` and `options`.

**The app.** `run_app()` starts it locally (copy `config.yml.sample` to `config.yml` first); `?scenario=<id>` opens a scenario. The deployed app is https://stanpumpr.io. **If you use the deployed app, hover over its Source link and report the commit the tooltip shows**: it may not be the pinned commit, and a behaviour seen there is evidence about that commit only.

**The Visualizer's tests.** `tools/viewer/tests/*.test.mjs` run in Node with headless Chrome against `inst/www/stanpumpR-viewer.html`, which `tools/viewer/build/build.mjs` builds from `tools/viewer/src`.

If you cannot run R or a browser, say so, and give code or exact steps that Claude can run.

### Papers

The sources are cited in the header of the code that uses each, in the reference list of `docs/gas-engine-mathematics.tex` and on `inst/app-help/models/physiology.md`. They are in Dr Shafer's Google Drive folder **stanpumpRPapers**, named `PMID_<pmid>.pdf` or by author and year. Read a paper only if you have been connected to that folder. If you have not, mark the claim *not read*; do not substitute your memory of the paper.

---

## 3. Rules of evidence

Earlier external reviews of this code produced confident claims that were false: PMIDs called fabricated that were correct, factors called "exact match" that did not match the code, and quoted code that was not in the file (in round 4, 17 of the 23 identifiers one report quoted are not in the repository). Hence these rules.

1. **Anchor every code finding.** Give the file path and line number(s) at the pinned commit, for example `stanpumpR/R/physiologyEvents.R:307-330`, and **quote the exact line or lines** you are critiquing, copied, not retyped from memory. If you cannot find a line, say so; never describe code you have not seen.
2. **Anchor every document finding** the same way, for a help page, a scenario page, a LaTeX document, `AGENTS.md`, a README or a code comment: the file's path and line, the sentence or equation quoted, and the code line or the computed number that contradicts it.
3. **Anchor every behaviour you observed** in the app or the Visualizer: the commit, the exact steps from a fresh session (every click and every value typed, the window's size, the time unit and whether elapsed or clock time), what was on screen, and what you expected. "Sometimes the event is missing" is not a finding; a sequence Claude can repeat is.
4. **Anchor every literature claim.** First author, year, journal, PMID, page, table, equation or figure, and the number or a quotation of at most 25 words. Say how far you read it: *read in full (PDF)*, *abstract only*, *secondary source* (name it) or *not read*. A number from memory is *UNVERIFIED*, and a finding that rests only on one is at most a lead; label it so.
5. **Never write "exact match", "verified" or "identical"** unless you compared the two values digit by digit, and show both.
6. **Quantify.** Where something changes what a user sees, say by how much, for which patient and settings, and show the arithmetic or the code.
7. **Say whether a finding is in code changed since round 4** (it appears in `CHANGES-SINCE-ROUND-4.diff`, or the file is new) **or in older code.**
8. **Do not paste GasMan's code into a proposed change.** GasMan is GPL-3.0 and stanpumpR is MIT.
9. **Classify every finding** as one of:
   - **DEFECT**: the code does not do what its own comments, the mathematics document, its help page or its tests say, or it breaks conservation, units or a physical bound.
   - **REGRESSION**: a DEFECT introduced by a change since round 4, or a fix that undid an earlier one. Name the pull request if you can.
   - **MISSING ON SCREEN**: something the user recorded or the engine computed is absent from a place a user would look for it (the plot's Events panel, the Edit events dialog, the hover, the Visualizer, the workbook, a restored link).
   - **INCONSISTENCY**: two parts of the program give different answers to the same question (two views of the Visualizer, the plot and the Visualizer, the hover and the line, a scenario's page and its run).
   - **WRONG MATHEMATICS**: a derivation in a document is itself wrong (an algebra slip, a unit, a steady state that does not follow), whether or not the code agrees with it.
   - **WRONG PHYSIOLOGY** or **WRONG TEACHING**: the code or the page does what it says, and what it says is not what the cited source, established physiology or an anesthesiologist teaching residents would support. Give the source or the reasoning.
   - **WRONG STATEMENT**: a page, comment or document says something the code or the cited source does not bear out, or a number on it is stale.
   - **TEST GAP**: a test does not test what it says, or something claimed is not tested.
   - **REOPENS DECISION**: a challenge to a recorded decision (section 4), with the new evidence. Use it sparingly.
10. **Severity, with the patient and scenario named:**
    - **S1**: changes a number a clinician could act on by 10% or more for a plausible patient (for a blood gas: PaCO₂ or PaO₂ by 10%, pH by 0.05, SaO₂ by 3 points), breaks conservation of mass or units, loses or hides something the user recorded, stops or fails to stop a simulation wrongly, or teaches something an anesthesiologist would call wrong.
    - **S2**: smaller than that but visible on the plot, in the Visualizer or on a page, or only at legal but unusual inputs.
    - **S3**: not visible, wording, or clarity.
11. **Mark each finding Blocking or Not blocking** for Dr Philip's review. Blocking means he, or a physiologist or a teacher of anesthesia reading over his shoulder, would be right to object to it, or it is S1.
12. **Say what you did not check.**

---

## 4. Already settled: report only if the implementation is wrong

Read `stanpumpR/AGENTS.md` for the project's rules. These decisions are Dr Shafer's. Report against one only if the code does not do what was decided, or with new evidence marked REOPENS DECISION.

**From rounds 1 to 4:** everything section 4 of `PROMPT-2.md`, `PROMPT-3.md` and `PROMPT-4.md` lists, and everything marked fixed, declined or left in the assessments, `round3-synthesis.md` and `round4-assessment.md`. In brief: MAC at 40 from Mapleson 1996; thresholds defined at 37 °C; the cardiac-output slider's protected 16% and exponent 0.35; a single well-mixed lung; circle systems only, under controlled ventilation; fresh gas read dry at 20 °C and the display showing what the user set; the shunt 10% under anesthesia and 50% with the tube; Esper's blood:gas coefficients; fresh gas adding to the delivered ventilation of a row in `L/min`; Q10 of 2.0; water vapour at the patient's temperature; pK 6.1; alpha-stat the default display; the stop at an arterial saturation of 50% with the words "unsustainable hypoxia"; the starting rules; the oxygen panel in per cent of the dry gas with PaO2 on a panel of its own; every end-tidal line diluted by a tenth of inspired gas, for display only.

**Decided since, or confirmed, each recorded in `AGENTS.md` with its date:**

- **Fresh gas compensation is the default unit** of a ventilation row the rules add (in force since 2026-12-03, on his word of 2026-12-02), and **its limit stays**: a compensated ventilation is the larger of the ventilation set and the fresh gas arriving during inspiration, max(MVset, phi Q) (2026-12-02).
- **The time until threshold does not hyperventilate the patient**: its ventilation is held to the one that settles end-tidal carbon dioxide at 35 mmHg, a steady-state limit. **The carbon dioxide band is 35 to 50 mmHg** (2026-12-02).
- **Every teaching scenario with a ventilator holds end-tidal carbon dioxide at 35 mmHg or above** (2026-12-03; the test allows 34.9 for rounding).
- **The oxygen stored in venous blood**: one venous pool, no myoglobin, and the lung volume in apnoea the engine's end-expiratory one ("2.5L sounds about right") (2026-12-02).
- **The patient breathes room air until the ventilator starts**: before the first ventilation row above 0 every state is held as the run starts it (2026-12-02).
- **The circle's volume is 4 L, one well-mixed reservoir, and the dead space's gas mixes into it** (confirmed 2026-12-02).
- **The vaporizer adds its vapour to the carrier** (2026-12-02), so the agent delivered is slightly more than flow x setting.
- **Sea level is exactly 760 Torr** (2026-12-02).
- **The Visualizer's lungs stay labelled "end-tidal"** though they show the alveolar tension (2026-12-02: "The difference is real, but trivial"). Do not raise it again.
- **No scavenged-agent figure and no liquid-agent figure** is shown (2026-12-02).
- **A step in altitude within a run is a teaching device**, and the brief shortfall of the alveolar gases after a descent at low flow is left; **a step in temperature** leaves about 1.6% in nitrogen. Both declined (2026-12-01) and said in the help. Do not raise them again.
- **The default ventilation is per kilogram** (2026-11-29). Do not raise it again.
- **The physiology slider records 0.5012 for x0.50** (a log-scale step; 2026-11-19). Not a defect.
- **For events, both decided on 2026-11-19 ("Keep both")**: the Bayesian update fits at normal physiology and applies the events afterwards, and the TCI pump plans on the PK set in force at time 0 and does not re-plan at a later event.
- **The engine has no cerebral blood flow that follows carbon dioxide** (2026-12-02), and **spontaneous ventilation is not modelled** (2026-11-26).
- **"Ventilatory", not "respiratory"**, for gas moving in and out of the lungs (2026-11-27). A page that says "respiratory rate" for breathing is a WRONG STATEMENT, S3; the respiratory quotient is correctly named.
- **From round 4, declined or left**: the plot and the Visualizer reading opposite sides of a change of setting at its exact time (they agree 0.01 min later); the Visualizer's mL at altitude being each vaporizer's own reckoning; the slow deficit of a nearly closed circuit; the time until threshold drawn on the plot's 100 equispaced points.

**Out of scope:** `cube()` (settled; do not report on it), the closed-form intravenous engines other than how an event switches them, the search of the Bayesian update, the video encoder's internals (whether a video being saved keeps the windows in step is in scope), and the GasMan comparison.

**Open, and known to be open** (say in one line each if you have evidence that bears on them; do not report them as findings): the 2-minute grace before the hypoxia stop; whether the starting oxygen is a floor at sea level too; the blood volume of 75 mL/kg and the venous share of 0.8; the Ventilation panel's band of 10% about the default; whether an uptake term belongs in the washout ventilation; remimazolam's extraction ratio; flowmeter calibration at altitude; every decision `docs/visualizer-machine-screen/README.md` lists as open for the machine screen; and one "try next" item on a scenario page labelled as hyperventilation, which is under Dr Shafer's review (report it once if you meet it, not per page).

---

## 5. The audit

Four parts. Do Part E first if your time is short.

### Part E: The events

**The report.** Dr Shafer, 2026-12-03: "Several days ago I recorded physiological events that were not at time 0, and the event record did not appear."

**What we found, honestly: we did not reproduce it.** On the master of 2026-12-03 an event created at a time other than 0 appeared in the event table, on the plot's Events panel and in the Edit events dialog in every sequence tried:

- Through the server (`shiny::testServer(app_server)`): propofol in minutes with an event at 30, and at 200 with a Max time of 180 (the plot lengthened to 240); hours ("2", "1:30"), days, weeks; clock time ("08:30", a bare "30", and "07:30" before a Procedure start of 08:00, read as the next day); a Min time of 60 with the event at 30 (the row kept, its label outside the window not drawn, as for a clinical event); sevoflurane alone; propofol with sevoflurane; an event of all-normal settings; altitude 6,000 m; the tube with haemoglobin 5 and twice the metabolism at 30 (the simulation stopped for hypoxia at 31.2 min, the event drawn).
- In a browser (headless Chromium): the time typed and Enter pressed, or the Create button; a gas only, a drug only, both; an event beyond the plot's end; with an unapplied dose-grid edit; a bookmark round trip; `?scenario=emergence-sevoflurane` then an event at 60; moving an event's time in the Edit events dialog.
- In the engines: 11 settings at 7 times for the gases with no error; every dosable drug with events at 30 and 45 minutes.

**Two defects were found beside it, and fixed at the pinned commit:**

1. For the seven drugs whose every dose size is its own linear system (`insulinRegular`, `insulinRegularU500`, `insulinNPH`, `insulinHumanMix70`, `lixisenatide`, `maraviroc`, `maribavir`), a physiology event at any time **replaced the whole plot with an error**. `pkRebuildArgs()` in `R/getDrugPK.R` read `PK$physiology`, which R's `$` matched partially to `PK$physiologyStepsSkipped`. It now reads `PK[["physiology"]]`.
2. The hover over an event on the Events panel answered only within the first few pixels of its label. It now answers anywhere on the label, on the label's own row (`physiologyEventHover()`, `eventLabelY()`, `eventLabelShare()`).

Neither is known to explain his report (he may not have had one of those seven drugs in the table).

**Leads not settled:**

- With a gas in the table the plot is tall (about 1,650 px with propofol and sevoflurane), and the Events panel sits in the middle of it, possibly below the fold of his window.
- The Visualizer's physiology line shows the state in force at the time shown, so it reads normal until play reaches the event.
- A label near the plot's right edge runs over the legend.
- An event beyond the time unit's longest plot is recorded and warned about, not drawn.
- The commit deployed "several days ago" was not tested, and the pull requests since may have fixed it unknowingly.

**E1. Find it.** Find a sequence of **ordinary user actions** after which a physiology event created at a time other than 0 is missing from any place a user would look: the plot's Events panel, the Edit events dialog, the hover, the Physiology panel's own account of the events, the Visualizer, the workbook, a link copied and reopened. Give the exact steps, the commit, and what is on screen. If you have a browser, drive the real app: in each time unit (minutes, hours, days, weeks), in elapsed and in clock time, in a phone-sized window (390 x 844) and a desktop one, with gases only, intravenous drugs only and both, from the startup menu and from a scenario, with the sliders moved before and after the time is typed, with the plot's Max and Min time moved, with a dose-grid edit unapplied, after Undo, after a time-unit change, after the Procedure start is changed. Read the Create event observers (`R/app_server.R`, search `physiologyCreateEvent`), `eventTableClean()`, `plotInfo()`, `lengthenedPlot()`, `hypoxiaStop()`, and every `observe` that writes `eventTable()`: is there an order of reactive updates in which the new row is overwritten, filtered or drawn outside the window? If you cannot run a browser, reason from those and propose sequences for Claude to run, most likely first.

**E2. The mathematics of what an event does.**

- *Intravenous drugs* (`physiologyEventPK()`, `physiologyEventTimeline()`, `physiologyEventKey()`, `advanceClosedForm1()`, `convertState()`, `effectSiteExact()`): are the compartment amounts conserved across each step, and is the effect site exact? Check one drug against a piecewise matrix exponential of your own. Which drugs are `physiologyEventsBlocked()`, and is the user told for each (`physiologyStepsSkipped`, `physiologyEventsIgnored`, the panel's note)?
- *Gases* (`gasBodySteps()`, `gasStateAcrossBodies()`, `gasStateAcrossPressure()` in `R/advanceClosedFormGas.R`): is each agent conserved across a change of body, of pressure and of temperature, apart from the two declined shortfalls of section 4? Do the reservoir, the venous oxygen pool, the carbon dioxide stores and the shunt cross a step correctly? Do MAC and the threshold step with temperature (`thresholdSteps()`)? Does the time until threshold work through the segments (`gasRecoveryBySegment()`)?
- *Corners*: an event at exactly 0; two events at one time; an event at a dose's time; an event after the hypoxia stop; an event beyond the plot; events with Min time above 0; a clinical event (bypass) and a physiology event interleaved and at the same time; an event of all-normal settings after one off normal; ten events.
- *Decided, not findings*: the pump planning on the set in force at 0; the Bayesian fit at normal physiology.

**E3. Everything that reads the event table.** List every reader (the plot's Events panel in `R/simulationPlot.R`, `physiologyEventHover()`, `R/physiologyRibbon.R` and `nominalDrugs()`, `simCpCe()`, `simulateDrugsWithCovariates()`, `simulateGases()`, `viewerGasRun()` and `viewerRun()` with `physiologySteps`, the Visualizer's `physiologyAt()`, `restoredEventTable()` and `validateEventTableInput()`, `physiologyCovariateRows(events =)` in the workbook, `eventTimesForStart()`, the Edit events dialog) and say for each whether it reads a row at a time other than 0 correctly, in the right unit (events are stored in minutes; dose times are stored as typed).

**E4. Partial matching.** R's `$` and `attr()` match a name by its prefix. `AGENTS.md` already says to read `PK[["physiologyEvents"]]`, never `PK$physiologyEvents`, and defect 1 above was this. Find every `$` or `attr(x, "name")` in the event path whose name is a prefix of another element or attribute the same object can carry (`physiology`, `physiologyEvents`, `physiologyStepsSkipped`, `physiologyEventsIgnored`, `ke0`/`ke0Physiology`, `events`/`eventsPK`, and whatever else you find). Quote each line.

### Part V: The Visualizer, in every view

Files: `R/viewerRun.R`, `R/gasMachine.R`, `tools/viewer/src/*.js` (`player.js`, `flat.js`, `gas.js`, `gas3d.js`, `trends.js`, `companions.js`, `machine.js`, `video.js`, `scene.js`), `viewer.html`, `viewer.css`, `tools/viewer/tests/`, `tools/viewer/README.md`, `docs/visualizer-machine-screen/README.md`.

**V1. One number, every view.** For one gas run with everything on (a volatile agent with nitrous oxide at low flow, a physiology event at 30 minutes, the agent off at 60), list every number the 2D view, the 3D view, the machine screen and the main plot each show at 29, 31, 59.99, 60.01 and 90 minutes, and say whether they agree with each other and with the engine. Repeat at 3,000 m, and with the ventilation in `L/min` and in `L/min (FGC)`. An honest difference of basis (alveolar against diluted end-tidal; in vivo against as read at 37 °C) must be one the documents explain.

**V2. Conservation.** Agent delivered = held (tissues, blood, lungs, reservoir) + vented, at every time (the engine metabolises no agent, and uptake into the tissues is a transfer within what is held, not a term of its own), and the vented agent never runs backwards. Check across a physiology event that changes the body and one that pulls the tube back.

**V3. What the user set is what is shown.** Flows and vaporizer settings as entered, in every view; no flow or delivered amount multiplied by the fresh gas expansion; the ventilation set shown with "(FGC)" when compensated.

**V4. The machine screen** (where the commit has it): is every figure on it the engine's (`gasMachineRun()` against `gasDrugEntries()` and `gasCarbonDioxide()`)? Check the arithmetic of the gas loss (oxygen consumed + nitrous oxide and agent taken up + carbon dioxide absorbed: each in which conditions, and are they added in one?) and of the fresh gas use status (too much above 1 L/min over the loss; too little below it), at the start of a case, at low flow, in a closed circuit and on emergence when uptake is negative. Is the capnogram said to be schematic wherever it is drawn or described? What does the screen show for a run it cannot show (a drug; a run without `run.machine`; GasMan's mode)? Find every read of `run.machine` that does not check it exists.

**V5. Windows in step** (`companions.js`). Do the clocks of several windows stay in step through play, pause, stop, a change of speed, a seek, a window opened late, a window closed, a window reloaded, the hub reloaded by a new run, a covered or minimized window, and a video being saved? Is a message taken only from the window's own origin and the window it should come from, and is a message with a stale or missing token dropped? Can a companion be made to show a run the hub is not showing?

**V6. Layout.** At 800 x 600 and in a narrow window, in each view: do the cards overlap each other or the picture, does a physiology line wrapped to two rows run under anything, do the readout and amounts cards keep their size (`Cards.fit()`)? Anything that changes the 3D scene outside `View.draw()`, `showLit()`, `setLook()`, `setShape()` and `resize()` must call `invalidate()`: find any that does not.

**V7. The tests.** What do `viewer-injection.test.mjs` and `viewer-companions.test.mjs` claim to test that they do not?

### Part M: The mathematics

`docs/gas-engine-mathematics.tex` and `docs/gas-engine-physiology.tex`, against the code and on their own.

**M1. Equation by equation.** For every numbered equation of the mathematics document: the code that computes it (file and line), and a verdict, in a table. Then the reverse: every state the engine carries (each gas's circuit entry, alveolar, tissue groups and reservoir; the venous oxygen pool; carbon dioxide's alveolar tension and stores) and every term of its balance must be in the document. Check every constant's value and unit against `R/`.

**M2. The derivations themselves.** A document and its code written by the same author can share one mistake. Re-derive, without looking at the code first, and report an error in the document's own algebra or units as WRONG MATHEMATICS:

- three volumes in three conditions (BTPS, dry at 20 °C, STPD) and the factors 1.1277 and 1.2103;
- the vaporizer adding its vapour to the carrier, and the delivered ventilation: `L/min` (MVset + phi Q) and `L/min (FGC)` (max(MVset, phi Q));
- the ideal circle's blend, the reservoir's entry and state equations, and the limit as its volume goes to 0;
- total uptake, and carbon dioxide leaving in all the gas exhaled, E = VA + max(-u, 0);
- the venous oxygen pool solved together with the lungs, and its steady state (the consumption);
- the carbon dioxide system's steady state (the alveolar ventilation equation) and its temperature conversions;
- pH; Dash's dissociation curve and P50; arterial oxygen through the shunt (Fick);
- the washout ventilation and its limit at an end-tidal carbon dioxide of 35 mmHg;
- **the default ventilation for both units, 4.5 L/min (`L/min`) and 6.2 L/min (`L/min (FGC)`) at 70 kg**, from an arterial carbon dioxide of 40 mmHg: derive both numbers yourself.

**M3. Numerical checks**, if you can run code: the mass balance of every gas over a run (delivered = held + vented; for oxygen, also consumed; for carbon dioxide, produced = held + absorbed), with the largest imbalance; the sum of the alveolar partial pressures against the pressure available; the settled alveolar carbon dioxide against production over alveolar ventilation; the settled arterial oxygen against Fick; the settled venous pool against arterial content less consumption over cardiac output. Use one run with many settings off normal in preference to many runs with one.

**M4. The physiology review** (`docs/gas-engine-physiology.tex`): every number and every statement of what the engine does, against the code. Anything true of textbook physiology but not of this engine, without saying so? Anything that still describes the engine before #1180, #1183 or #1186?

### Part S: The teaching scenarios

Every scenario with a ventilator in `R/help-scenarios.R`, with its page in `inst/app-help/scenarios/` and its pictures in `inst/www/help/`:

| Scenario id | What it exercises | Ventilation set, L/min (FGC) | Physiology events | Three-view picture |
|---|---|---|---|---|
| `low-flow-anesthesia` | 6 L/min, then 1, then 0.5 L/min of fresh gas: the reservoir, the rebreathed share, the vaporizer adding its vapour, inspired against set | 6.2 | none | `inst/www/help/scenario-low-flow-anesthesia-visualizer.png` (60 min) |
| `diffusion-hypoxia` | desflurane with nitrous oxide, then air: the washout of nitrous oxide, negative uptake, carbon dioxide in all the gas exhaled | 6.0 | none | `scenario-diffusion-hypoxia-visualizer.png` (47 min, nitrous oxide) |
| `endobronchial-intubation` | the tube in a bronchus at 20 min and pulled back at 30: the shunt, the lungs' capacity stepping, arterial oxygen | 5.0 | 20 and 30 min | `scenario-endobronchial-intubation-visualizer.png` (25 min) |
| `low-cardiac-output` | cardiac output halved at 40 min, normal at 70: the protected brain and heart, the carbon dioxide stores | 5.2 | 40 and 70 min | `scenario-low-cardiac-output-visualizer.png` (45 min) |
| `desflurane-at-altitude` | 3,000 m: the desflurane vaporizer's volume per cent, the oxygen the dose-table rules add | 6.2 | at 0 | `scenario-desflurane-at-altitude-visualizer.png` (30 min) |
| `rising-metabolism` | metabolism doubled at 30 min, answered at 40 with oxygen and a ventilation of 12 L/min: production, pH, oxygen consumption | 6.2, then 12 | 30 min | `scenario-rising-metabolism-visualizer.png` (39 min) |

These six were written on 2026-12-03, the night before this audit, and nobody but their author has read them: read them hardest. The ten older ventilated scenarios are `opioid-mac-interaction`, `sevoflurane-washin`, `mac-and-age`, `second-gas-effect`, `emergence-sevoflurane`, `emergence-desflurane`, `visualizer-sevoflurane-washin`, `visualizer-sevoflurane-overpressure`, `visualizer-nitrous-oxide` and `visualizer-sevoflurane-emergence`, all at 6.2 L/min (FGC). Three of the new ones set the ventilator below 6.2 L/min from the start so that the fall in end-tidal carbon dioxide their event causes does not pass below 35 mmHg, at the cost of a PaCO2 up to 49 mmHg; whether that is the right way to keep the rule is an open decision of Dr Shafer's, and you may say what you would do. There is no hypothermia scenario, because a cooling step lowers the end-tidal carbon dioxide read in vivo by about a fifth at once and the Visualizer refuses a run whose temperature steps. Each picture is made by `data-raw/help-scenario-visualizers.R` and `.mjs`.

For each:

**S1. The numbers.** Load it (`?scenario=<id>`, or in R the element of `helpScenarios()` whose `id` it is: apply `applyGasTableRules()` to its doses, then `simulateGases()` with its patient and options, as `tests/testthat/test-help-scenarios.R` does) and re-derive **every number its page states**: concentrations, times, flows, volumes, percentages. The pages are written by hand, so a stale number is the likeliest finding. Give the page's number, yours, and the line.

**S2. The teaching.** Is the clinical point the page makes true of the run, true of patients, and what an anesthesiologist would teach a resident? Is anything a learner would conclude from it wrong? Are its "try next" suggestions sound (run them)?

**S3. Carbon dioxide.** Does end-tidal carbon dioxide stay at or above 35 mmHg throughout the run (Dr Shafer's rule of 2026-12-03), including after every change the scenario makes? Does a "try next" suggestion take it below?

**S4. The pictures.** Does each picture show what the page says, at the time it says? Where a page shows the 2D view, the 3D view and the machine screen, do the three agree with each other and with the page's numbers? If you cannot open images, say so.

**S5. The events.** Does a scenario with physiology events show them: on the plot's Events panel, in the Visualizer's physiology line as it plays past each, and in the page's text at the right times?

---

## 6. What to deliver

**One Markdown file**, named `gas-engine-audit-round5-<auditor>-<YYYY-MM-DD>.md`; name the model and version you are in the report's first line. If your environment can create files, attach it; if not, put the whole report in one fenced `markdown` block. If you run out of room, stop at a finding's end and say so; you will be asked to continue.

```markdown
# Gas engine audit, round 5: <auditor and model version>, <date>

## Scope and access
- Commits audited: stanpumpR SHORT_PLACEHOLDER (and, if the deployed app was used, the commit its Source link showed)
- Files read in full / skimmed / not read
- Could I run R? JavaScript? A browser (which, what window sizes)? Open images? Reach stanpumpRPapers?

## Ready for James Philip?
One of: Yes / Yes, after the blocking items below / No. Then the blocking
items, by ID, one line each.

## The missing event
Did I reproduce it? If yes: the steps, the commit, what was on screen. If no:
every sequence tried, and the three I would try next.

## Executive summary
(at most 12 bullets, most important first)

## Findings at a glance
| ID | Part | Type | Severity | Blocking | New since round 4? | Title |
|---|---|---|---|---|---|---|

## Findings
### E-01: <title>          (ids: E-nn, V-nn, M-nn, S-nn)
- **Type:** DEFECT | REGRESSION | MISSING ON SCREEN | INCONSISTENCY | WRONG MATHEMATICS | WRONG PHYSIOLOGY | WRONG TEACHING | WRONG STATEMENT | TEST GAP | REOPENS DECISION (which)
- **Severity:** S1/S2/S3, with the patient and scenario
- **Blocking:** yes/no
- **New since round 4:** yes (PR #) / no
- **Location:** `stanpumpR/<path>:<lines>` at SHORT_PLACEHOLDER
- **Quoted:**
  ```r
  <the exact lines>
  ```
- **Compared with:** the document's sentence or equation, the other view, the page or the source, quoted with its own path and line
- **Steps (for a behaviour):** from a fresh session, every action
- **Claim:** one or two sentences
- **Evidence:** arithmetic, or code Claude can run
- **Proposed change:** minimal; no GasMan code
- **Test that would show it fixed:**
- **Confidence:** high/medium/low, and what would change your mind

## Part E3: readers of the event table
| Reader (file:line) | Reads a row off time 0 correctly? | Unit | Notes |
|---|---|---|---|

## Part V1: one number, every view
| Quantity | Time | Engine | Plot | 2D | 3D | Machine | Agree? |
|---|---|---|---|---|---|---|---|

## Part M1: the mathematics document against the code
| Equation (number, line) | Code (file:line) | Verdict |
|---|---|---|

## Part M3: mass balance
| Scenario | Gas | Largest imbalance (mL, and % of delivered) | When | Notes |
|---|---|---|---|---|

## Part S: the scenarios
| Scenario | Numbers checked | Mismatches (page line: page says / I get) | Lowest end-tidal CO2 (mmHg, when) | Pictures agree? | Teaching sound? |
|---|---|---|---|---|---|

## What I did not check
```

---

## 7. Reminders

- **Look beside each finding for a larger defect.** In earlier audits of this code, the more serious problem often lay next to the one first noticed; the two event defects of Part E were found that way.
- **A fix is new code.** Read every change since round 4 as code you suspect, and check that each round-4 fix still holds.
- **A document and its code written by the same author can share one mistake**, and so can a scenario's page and its test. Agreement between them shows only that they are consistent.
- **The user's report outranks our failure to reproduce it.** Dr Shafer saw an event fail to appear. Assume he did, and look for how.
- **A finding Claude cannot reproduce from your report is set aside.** Twenty anchored findings are worth more than a hundred general ones, and a short report that says "checked, correct" with its evidence is a useful report.
