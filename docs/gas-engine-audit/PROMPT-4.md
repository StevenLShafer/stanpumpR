# Fourth audit of stanpumpR's inhaled-gas model: the engine, the physiology sliders, the Visualizer and the documents

> **For the sender, before this is uploaded (delete this box afterwards).**
> 1. Confirm, on the account you are using, that the provider does not retain uploads or train on them. That check is yours and it comes before the upload.
> 2. Replace `<STANPUMPR_COMMIT>` everywhere with the full SHA of the commit to be audited, and `<SHORT>` with its first seven characters.
> 3. Attach the bundle `docs/gas-engine-audit/make-bundle.sh` builds for that commit (`ROUND=4`).

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours. Steven L. Shafer, who maintains stanpumpR, will ask **James H. Philip**, who built GasMan®, to review stanpumpR's gas engine. This is the last audit before that request. Since the third audit the engine has had about a dozen changes, most of them small, made quickly and one on top of another. Dr Shafer wants the whole of it read once more as one piece: the engine, the physiology controls that drive it, the Visualizer that draws it, and every document that describes it.

Your report will be uploaded to Claude, which wrote most of stanpumpR. Claude will check every claim you make against the code and the sources before anything is changed. A claim it cannot check costs time and is set aside, so the rules on evidence in section 3 matter more than the number of findings.

**Before you read anything attached: retention.** The person who sent you this prompt has confirmed, on the account in use, that the provider does not retain uploads or train on them. That check is theirs and was made before the upload; this paragraph is a reminder, not the control. Do not store, summarise for later use or train on the attached files or on any paper you open.

This is an **integration** audit. Rounds 1 and 2 (2026-11-23, 2026-11-26) checked the uptake and distribution of the anesthetic gases against GasMan. Round 3 (2026-11-30) checked the new physiology (volumes, shunt, oxygen, carbon dioxide, pH) piece by piece. This round asks whether the pieces work **together**, whether the fixes made since round 3 introduced defects of their own, and whether what the user is shown and told agrees with what the engine computes.

---

## 1. What stanpumpR is, and what changed since round 3

stanpumpR is an R package and Shiny app that simulates drug concentrations for clinical care, teaching and research. It is advisory: it does not control drug delivery. The inhaled agents (nitrous oxide, sevoflurane, isoflurane and desflurane, with oxygen, air, nitrogen and ventilation) have an engine of their own.

- `R/advanceClosedFormGas.R` is the production engine. Within each step it solves every gas by matrix exponential, with the uptake that couples the gases held at its value at the start of the step, in short graded steps (`gasSubSteps()`).
- `R/advanceGasManBaseline.R` restates GasMan's own integration scheme in R. It is a validation reference the tests call, not what the app runs. It has not changed since round 1.
- **GasMan's mode.** `advanceClosedFormGas(volumeConversion = FALSE)`, or the semi-closed circuit, gives a body with `body$volumesAsStated`: every volume litre for litre, GasMan's blood:gas coefficients, 47 Torr of water vapour, no shunt, no fresh gas added to ventilation, no metabolism or respiratory quotient, no reservoir, no vapour added to the carrier, carbon dioxide at its steady production. Every GasMan comparison runs in this mode. The app never does.

The engine's unit: a tension is in per cent of a sea-level atmosphere's dry alveolar gas, 7.13 mmHg per 1% (`GAS_ALVEOLAR_TORR`). Carbon dioxide alone is carried in mmHg.

These pull requests changed the gas model since round 3 (`CHANGES-SINCE-ROUND-3.diff` in the bundle has the diff):

| PR | What it changed |
|---|---|
| #1114, #1121 | The round-3 reports assessed (`docs/gas-engine-audit/devin-2026-11-30-round3-assessment.md`, `round3-synthesis.md`). No engine change. |
| #1126 | **Carbon dioxide leaves in all the gas exhaled**: the carbon dioxide entering the alveolar gas is what is exhaled in E = VA + max(−u, 0), plus the change in what the alveolar gas holds (`coupledProp()`, `gasCoupledRecovery()`). **Unsustainable hypoxia stops the simulation** at an arterial saturation of 50% (`gasHypoxiaStop()`, `GAS_HYPOXIA_STOP_SATURATION`, a 2-minute grace at the start), for every drug and panel. |
| #1142 | **A ventilated patient starts oxygenated**: air is added when the fresh gas in force at the ventilation's start brings less oxygen than the patient consumes (`ensureGasAir()`, `gasOxygenAtFlowmeter()`); the earliest ventilation row is raised to a minimum of 50 mL/kg/min (`ensureGasVentilation()`, `minimumGasVentilation()`). |
| #1147 | **The starting rules at altitude**: oxygen is added with the air so that the inspired oxygen is sea-level air's (`gasStartOxygenFraction()`); flows below 1 L/min keep two significant figures (`gasFlowRound()`). **Fresh gas compensation** is the ventilation row's unit, "L/min (FGC)" (`GAS_VENTILATION_FGC_UNITS`, `gasSplitSettings()`, `GAS_COMPENSATED_SETTING`). |
| #1154 | **What the oxygen panel shows**: FiO2, EtO2 and SpO2 in per cent of the dry gas (`gasDryFraction()`, `gasInspiredOn()`, `sim$freshEntry`); PaO2 on a panel of its own in mmHg (`gasArterialOxygenEntry()`, band 75 to 100); every end-tidal line diluted by the alveolar dead space (`gasEndTidalShown()`), display only. The Visualizer counts a gas metered by volume in litres at the machine at altitude (`machineScale`). |
| #1160 | `gas-differences.md` re-run and completed; three small round-3 fixes. |
| #1161 | **The circle's volume**: a 4 L reservoir of exhaled gas less its carbon dioxide, one well-mixed state per gas (`gasCircleRows()`, `GAS_CIRCLE_VOLUME`, `sim$reservoir`, `simulateGases(circleVolume =)`); the fresh gas goes to the patient first. The Visualizer shows what the reservoir holds on the lungs' row. |
| #1167 | Sea level is exactly 760 Torr (`barometricPressure()`). The starting rules read the dose table's times as the simulation does, in minutes since the Procedure start (`gasTimeValue()`, `gasRuleReference()`), so a table that crosses midnight is ordered. One well-mixed reservoir compared with 2, 8 and 32 volumes in series (`gasCircleSeries()` in `tests/testthat/helpers.R`). |
| the last gas PR before `<SHORT>` | **The vaporizer adds its vapour to the carrier gas**: the total fresh gas is the flowmeters' flow over (1 − the vapour's fraction) (`gasSettingsAt(vapourAdds =)`, `gasVapourAdds()`), so the agent delivered is a little more than flow x setting. **Fresh gas compensation has a limit**: a compensated ventilation is the larger of the ventilation set and the fresh gas that arrives during inspiration. **The rebreathed gas** is a third line on the Ventilation panel (`sim$rebreathed`, `VENTILATION_SITES`). Tests `test-gas-vaporizer.R`. |

`AGENTS.md` (in the supplement) has a paragraph on each of these, with Dr Shafer's words where a choice was his. Read those paragraphs before the code they describe. Where two paragraphs of `AGENTS.md` disagree, the later one is in force, and a paragraph that still states a superseded rule without saying so is itself a finding (WRONG STATEMENT, S3).

---

## 2. Materials

### Pinned commits

Every line number you cite must refer to these commits:

- **stanpumpR** at `<STANPUMPR_COMMIT>`:
  https://github.com/StevenLShafer/stanpumpR/tree/<STANPUMPR_COMMIT>
- **GasMan** (GPL-3.0, public) at `d3a2dd36f6be4582cdb7c26ccb860164d9f9983a`, the same commit as every earlier round:
  https://github.com/rasman/gasmanonline/tree/d3a2dd36f6be4582cdb7c26ccb860164d9f9983a/gasman_api/gasmanAPI
- **Round 3** audited stanpumpR at `964b6feba251e86a814abd22f209cbc6ead3d2fb`.

### The attachment

The attachment is `stanpumpR-gas-audit-r4-<SHORT>.zip`. It contains:

- `stanpumpR/...`: the gas engine and the files around it, with their repository paths.
- `gasman/...`: GasMan's API source, for the statements stanpumpR makes about GasMan.
- `INDEX.md`: every file, with its line count and permalink, and every function and constant, with its line.
- `CORE-NUMBERED.txt`: every file you must read, concatenated, each line numbered: the engine (`R/advanceClosedFormGas.R`, `R/gasProperties.R`, `R/gasCarbonDioxide.R`, `R/arterialOxygen.R`, `R/gasRecovery.R`, `R/altitude.R`, `R/endobronchial.R`, `R/gasDrugEntries.R`, `R/gasGreenhouse.R`), the physiology controls (`R/physiology.R`, `R/physiologyEvents.R`, `R/physiologyRibbon.R`), the dose-table rules (`R/input-tables.R`), the Visualizer (`R/viewerRun.R`, `tools/viewer/src/gas.js`, `gas3d.js`, `trends.js`, `player.js`, `flat.js`), the help pages and the two LaTeX documents.
- `SUPPLEMENT-NUMBERED.txt`: `AGENTS.md`, `R/app_server.R`, `R/simulationPlot.R`, `R/constants.R`, `inst/extdata/physiologyParameters.csv`, the earlier prompts and assessments, and the tests.
- `CHANGES-SINCE-ROUND-3.diff`: what changed in the bundled files from `964b6fe` to the pinned commit.

How to read the files:

- If you can run code, unzip the attachment and use `grep -n`; that is the most reliable way to get line numbers right.
- If you cannot, read `CORE-NUMBERED.txt`. The number before the colon on each line is the line in the file named by the nearest `===== FILE:` or `----- ... continues -----` header above it.

### Running stanpumpR

If you can run R, clone the repository at the pinned commit and run `devtools::load_all()` in it. The exported entry point for the gases is `simulateGases()`:

```r
simulateGases(doseTable, weight = 70, age = 50, maximum = 60, cardiacOutput = NULL,
              uptakeEffect = TRUE, circuit = c("ideal", "semi-closed"),
              deadSpace = GAS_DEAD_SPACE_FRACTION, oxygenUptake = TRUE,
              physiology = NULL, temperature = NULL, altitude = NULL,
              endobronchial = FALSE, physiologyEvents = NULL, haemoglobin = NULL,
              shunt = NULL, height = NULL, sex = NULL, adjustToFFM = TRUE,
              volumeConversion = TRUE, ieRatio = NULL, metabolism = NULL,
              respiratoryQuotient = NULL, bicarbonate = NULL, circleVolume = NULL)
```

An example: 1 L/min of oxygen and 1 L/min of air with 2% sevoflurane at a ventilation of 4.5 L/min, the agent and air off and oxygen to 8 L/min at 60 minutes, in a 70 kg, 170 cm, 40-year-old man at 34 °C, haemoglobin 10 g/dL, a 20% shunt, metabolism 1.2 times normal, respiratory quotient 0.85 and bicarbonate 22 mEq/L:

```r
dt <- data.frame(Drug = c("oxygen", "air", "sevoflurane", "ventilation",
                          "sevoflurane", "air", "oxygen"),
                 Time = c(0, 0, 0, 0, 60, 60, 60),
                 Dose = c(1, 1, 2, 4.5, 0, 0, 8),
                 Units = c("L/min", "L/min", "%", "L/min", "%", "L/min", "L/min"))
s <- simulateGases(dt, weight = 70, age = 40, maximum = 120, height = 170, sex = "male",
                   temperature = 34, haemoglobin = 10, shunt = 0.2,
                   ieRatio = 2, metabolism = 1.2, respiratoryQuotient = 0.85,
                   bicarbonate = 22)
head(s$results)            # Drug, Time, Site (Alveolar, Brain, MAC), Y
dim(s$state$sevoflurane)   # one row per time; columns are the gas's states
s$reservoir$sevoflurane    # the circle's reservoir, per time
head(s$carbonDioxide)      # the carbon dioxide state (mmHg)
head(s$ventilation)        # the ventilation delivered at each time (L/min)
head(s$rebreathed)         # the rebreathed share of the inspired gas, 0 to 1
gasCarbonDioxide(s)        # PACO2, PETCO2, PaCO2, PaCO2inVivo, PvCO2, pH, pHinVivo
gasArterialOxygen(s)       # PAO2, PaO2, SaO2, PaO2at37, arterial
gasHypoxiaStop(s)          # NULL, or the time the run would be stopped
```

A ventilation row whose `Units` is `"L/min (FGC)"` is fresh gas compensated. The readers other than `simulateGases()` are internal: call them after `devtools::load_all()`. What the app adds before it calls the engine is `applyGasTableRules(DT, weight, altitude, reference)` in `R/input-tables.R`; what it draws is `gasDrugEntries()`; what the Visualizer receives is `viewerGasRun()`. For the intravenous drugs under the physiology sliders, the Shiny-free entry is `simulateDrugsWithCovariates()` and the PK is `getDrugPK(physiology =)`. The tests in `tests/testthat/` named `test-gas-*.R`, `test-physiology*.R`, `test-viewer.R`, `test-hypoxia-stop.R`, `test-altitude.R`, `test-endobronchial.R`, `test-arterial-oxygen.R`, `test-oxygen-dissociation.R` and `test-input-tables.R` show how the rest is called. The Visualizer's browser tests are `tools/viewer/tests/viewer-injection.test.mjs`.

If you cannot run R, say so, and give R code that Claude can run, or re-implement a small calculation in another language and give the code.

### Papers

The sources are those round 3 listed (section 2 of `PROMPT-3.md`, in the supplement), each cited in the header of the code that uses it, in the reference list of `docs/gas-engine-mathematics.tex` or on `inst/app-help/models/physiology.md`. For the intravenous sliders the sources are in the header of `R/physiology.R` and the `source` column of `inst/extdata/physiologyParameters.csv`. They are in Dr Shafer's Google Drive folder **stanpumpRPapers** (folder ID `1Hi6HmnULQsIlETZw4lo5rhxkfog33vRR`), named `PMID_<pmid>.pdf` or by author and year where there is no PMID; find a file by searching for its name, not by listing the folder. Read a paper only if you have been connected to that folder. If you have not, or cannot find a paper, mark the claim *not read*; do not substitute your memory of the paper.

---

## 3. Rules of evidence

Earlier external reviews of this code produced confident claims that were false: PMIDs called fabricated that were correct, factors called "exact match" that did not match the code, functions and workflow files that do not exist, and quoted lines that were not in the file. Hence these rules.

1. **Anchor every code finding.** Give the file path and line number(s) at the pinned commit, for example `stanpumpR/R/advanceClosedFormGas.R:210-224`, and **quote the exact line or lines** you are critiquing, copied, not retyped from memory. If you cannot find a line, say so; never describe code you have not seen.
2. **Anchor every document finding** the same way, for a help page, a LaTeX document, `AGENTS.md`, the Visualizer's README or a code comment: the file's path and line, the sentence or equation quoted, and the code line that contradicts it, quoted.
3. **Anchor every literature claim.** First author, year, journal, PMID, page, table, equation or figure, and the number or a quotation of at most 25 words. Say how far you read it: *read in full (PDF)*, *abstract only*, *secondary source* (name it) or *not read*. A number from memory is *UNVERIFIED*, and a finding that rests only on an unverified number is at most a lead; label it so.
4. **Never write "exact match", "verified" or "identical"** unless you compared the two values digit by digit, and show both.
5. **Quantify.** Where something changes what a user sees, say by how much, for which patient and settings, and show the arithmetic or the code.
6. **Say whether a finding is in code changed since round 3** (it appears in `CHANGES-SINCE-ROUND-3.diff`) **or in older code.**
7. **Do not paste GasMan's code into a proposed change.** GasMan is GPL-3.0 and stanpumpR is MIT.
8. **Classify every finding** as one of:
   - **DEFECT**: the code does not do what its own comments, the mathematics document, its help page or its tests say, or it breaks conservation, units or a physical bound.
   - **REGRESSION**: a DEFECT introduced by a change since round 3, or a fix that undid an earlier one. Name the pull request if you can.
   - **INCONSISTENCY**: two parts of the program give different answers to the same question (the plot and the Visualizer, the hover and the line, the engine and the time until threshold, the dose-table rule and the engine it protects).
   - **WRONG PHYSIOLOGY**: the code does what it says, and what it says is not what the cited source or established physiology supports. Give the source.
   - **WRONG STATEMENT**: a help page, comment or document says something the code or the cited source does not bear out, or still states a rule a later change superseded.
   - **UNDOCUMENTED DEVIATION**: the production engine differs from GasMan in a way `gas-differences.md` does not list.
   - **TEST GAP**: a test does not test what it says, or something claimed is not tested.
   - **REOPENS DECISION**: a challenge to a recorded decision (section 4), with the new evidence. Use it sparingly.
9. **Severity, with the patient and scenario named:**
   - **S1**: changes a number a clinician could act on by 10% or more for a plausible patient (for a blood gas: PaCO₂ or PaO₂ by 10%, pH by 0.05, SaO₂ by 3 points), breaks conservation of mass or units, stops or fails to stop a simulation wrongly, or says something untrue about GasMan or a cited source.
   - **S2**: smaller than that but visible on the plot or in the Visualizer, or only at legal but unusual inputs.
   - **S3**: not visible, wording, or clarity.
10. **Mark each finding Blocking or Not blocking** for Dr Philip's review. Blocking means he, or a respiratory physiologist reading over his shoulder, would be right to object to it, or it is S1.
11. **Say what you did not check.**

---

## 4. Already settled: report only if the implementation is wrong

Read `stanpumpR/AGENTS.md` for the project's rules. These decisions are Dr Shafer's. Report against one only if the code does not do what was decided, or with new evidence marked REOPENS DECISION.

**From rounds 1 to 3:** everything section 4 of `PROMPT-2.md` and of `PROMPT-3.md` lists, and everything marked fixed or declined in the assessments and in `round3-synthesis.md`. In brief: MAC at 40 from Mapleson 1996; thresholds defined at 37 °C; the cardiac-output slider's protected 16% and exponent 0.35; a single well-mixed lung; circle systems only, under controlled ventilation; fresh gas read dry at 20 °C and the display showing what the user set; the shunt 10% under anesthesia and 50% with the tube; Esper's blood:gas coefficients with the tissue:gas coefficients held; fresh gas adding to the delivered ventilation; Q10 of 2.0; water vapour at the patient's temperature; pK 6.1; bicarbonate a slider; alpha-stat the default display and pH-stat a display only; Hüfner's 1.34; the starting lung on humidified room air; the carbon dioxide band 34 to 50 mmHg; "ventilatory", not "respiratory", for gas moving in and out of the lungs.

**Since round 3:**

- **The stop at an arterial saturation of 50%**, for the whole simulation, with the words "unsustainable hypoxia". Its 2-minute grace at the start is Claude's choice and is open (below).
- **The starting rules**: air at the ventilation's rate when the fresh gas brings less oxygen than is consumed; an air flow of 0 at the start is replaced; oxygen added with the air at altitude, as a floor; a minimum starting ventilation of 50 mL/kg/min; flows below 1 L/min to two significant figures. The rules read the altitude and nothing else of the Physiology panel, so a large shunt or a low haemoglobin can still start a run hypoxic, and the help says so.
- **The default ventilation is per kilogram.** Do not raise this again.
- **A step in altitude within a run is a teaching device**, and the brief shortfall after a descent at low flow is left. **A step in temperature** leaves about 1.6% in nitrogen and a small artefact in the alveolar carbon dioxide (23 mL, 0.26% of the stores). Both were declined and are said in the help. Do not raise them again.
- **The oxygen panel is in per cent of the dry gas**; PaO2 has its own panel with a band of 75 to 100 mmHg; every end-tidal line is diluted by 10% of inspired gas, for display only.
- **The Visualizer counts a gas metered by volume in litres at the machine at altitude.**
- **The circle's volume is 4 L, one well-mixed reservoir, and the dead space's gas mixes into it** (confirmed by Dr Shafer on 2026-12-02). The absorber's kinetics are not modelled.
- **Sea level is 760 Torr.**
- **The vaporizer adds its vapour to the carrier**, so the agent delivered is slightly more than flow x setting. The liquid agent consumed is not shown. The scavenger is not modelled: whatever leaves the vaporizer reaches the atmosphere, and the greenhouse figure is on everything delivered.
- **Fresh gas compensation** is chosen by the ventilation row's unit, and the compensated ventilation cannot be less than the fresh gas arriving during inspiration.
- **The physiology slider records 0.5012 for x0.50** (a log-scale step). Not a defect.

**Out of scope:** `cube()` (settled; do not report on it), the intravenous engines themselves (how the physiology sliders change their parameters is in scope), the Bayesian update, Shiny robustness against forged input, and the Visualizer's video encoder.

**Open, and known to be open** (say in one line each if you have evidence that bears on them; do not report them as findings): the 2-minute grace before the hypoxia stop; the 20 mmHg floor on the starting end-capillary carbon dioxide; whether an uptake term belongs in the washout ventilation; the ventilated lung's 0.5 share of alveolar volume with the tube; flowmeter calibration at altitude; spontaneous ventilation.

---

## 5. The audit

Work through Parts A to H in order. A to C are the engine; D is the physiology controls; E is what reaches the user; F is the Visualizer; G is the documents; H is judgement.

### Part A: The engine as one piece

**A1. Every volume, once.** List every place a volume of gas enters or leaves the balance (flowmeter gas, the vapour the vaporizer adds, the ventilation set and delivered, the fresh gas that joins inspiration, uptake of each agent, oxygen consumed, carbon dioxide excreted and absorbed, gas into and out of the reservoir, gas vented, gas drawn in at a step in pressure or temperature). For each, say which condition it is in and where it is converted (`gasFreshGasExpansion()`, `gasStpdFactor()`, `gasMachineLitres()`, `gasHumidityRatio()`, `gasLungPressureRatio()`, `gasPressureRatio()`). Is anything converted twice, or not at all, **now that the vapour adds to the carrier and the reservoir exists**?

**A2. `gasSettingsAt()` after four changes.** It has taken, in turn, the expansion, the inspiratory fraction, fresh gas compensation and the added vapour. Write what it returns (`Q`, `flowmeters`, `MV`, `MVset`, `VA`, the fresh fractions, `compensated`) as equations, and check every caller (`advanceClosedFormGas()`, `gasWashout()`, `gasCoupledRecovery()`, `viewerGasRun()`, the dose-table rules) passes the same arguments for the same body. A caller that omits one is a defect. Check the limits: no vapour; 18% desflurane; two vapours at once; a vaporizer on with every flowmeter at 0; altitude with the desflurane vaporizer (volume per cent) and with a variable-bypass one; a compensated row with a fresh gas above the ventilation; a ventilation of 0.

**A3. The reservoir with everything else** (`gasCircleRows()`, `gasCircuitBlend(parts = TRUE)`, `entryOf()`). Conservation of every gas with the reservoir, at: closed circuit; 0.25, 1 and 10 L/min; negative uptake on emergence; a step in altitude and in temperature; physiology events that change the body; a compensated ventilation; the hypoxia stop. Does the reservoir's carbon dioxide-free gas sum with the fresh gas and the alveolar share to the inspired gas the engine uses? As `circleVolume` goes to 0, is the engine the ideal circuit exactly?

**A4. Carbon dioxide in the exhaled gas** (#1126). Do the alveolar partial pressures sum to the pressure available (within the step error the tests state) during: nitrous oxide wash-in and wash-out; apnoea on oxygen; a closed circuit; emergence at high flow? Is the same exhaled volume used for carbon dioxide's excretion, the other gases' losses, the reservoir's inflow and the vented gas?

**A5. The time until threshold** (`R/gasRecovery.R`). It runs at the flow that stops rebreathing, at the ventilation that flow delivers (or the ventilation set when compensated), with the body, shunt, solubility, metabolism, quotient and temperature in force, from the engine's state including the reservoir. Compare at least two cases (one with physiology events, one compensated) against an independent forward simulation.

**A6. Limits.** Find any legal setting (every slider's full range, both sexes, weights from 0.5 kg to 500 kg, altitude to 7,000 m, the tube, either ventilation unit, every I:E ratio, any combination of agents within the vaporizers' ranges) at which a state is negative, not finite, above the barometric limit, or discontinuous in time where nothing changed; or at which the run fails with an error a user of the app could reach.

### Part B: Oxygen, carbon dioxide and the stop

**B1.** Re-derive the steady alveolar oxygen and carbon dioxide for room air, 30%, 50% and 100% oxygen, at sea level and 3,000 m, at 37 and 32 °C, with and without fresh gas compensation, and compare with the engine after it settles. Explain every difference above 2 mmHg.

**B2. The hypoxia stop** (`gasHypoxiaStop()`, and in `R/app_server.R` `gasRunFull()`, `hypoxiaStop()`, `simulationMaximum()`). Is every simulation in `app_server()` cut at the stop (the gases, the intravenous drugs, the nominal drugs of the physiology ribbon, the Visualizer's run, the Bayesian update, the derived panels)? Name any that still runs to `plotMaximum()`. Is the stop time the first crossing, to the time line's resolution? Does the grace period ever hide a run that never recovers, or stop one that would?

**B3. The stop against the rules.** The starting rules exist so that an ordinary table does not start hypoxic. Find tables the rules pass that the engine stops within ten minutes at default physiology, and say which rule should have caught each. Then find tables the rules change that a clinician would not want changed.

### Part C: The dose-table rules (`R/input-tables.R`)

`applyGasTableRules()`, `ensureGasVentilation()`, `ensureGasOxygen()`, `ensureGasAir()`, `gasFlowsAtStart()`, `gasEarliestRow()`, `gasTimeValue()`, `gasStartOxygenFraction()`, `gasFlowRound()`, `minimumGasVentilation()`, `defaultGasVentilation()`.

**C1.** State each rule as the code implements it and compare with `AGENTS.md` and the help. **Is the rule's arithmetic the engine's?** In particular the oxygen the fresh gas supplies after the vapours' share (now that the vapour adds to the carrier instead of displacing it), the oxygen consumed at altitude and at the patient's weight, and the default and minimum ventilation in each unit.

**C2.** Are the rules idempotent (applying them twice changes nothing)? Do they ever fight the user: raise a value the user just lowered, re-add a row the user deleted, or change a row at a time other than the ventilation's start? What do they do with rows at the same time, rows out of order, times typed as offsets beside clock times, a table crossing midnight, a Procedure start that changes?

**C3.** Units: a ventilation row changed between "L/min" and "L/min (FGC)"; an infant (flows below 1 L/min); 500 kg.

### Part D: The physiology controls

**D1. The ventilated patient's controls** (`R/physiology.R`, `R/endobronchial.R`, `R/altitude.R`, and their inputs in `R/app_server.R`): shunt, haemoglobin, altitude, the endobronchial box, metabolism, respiratory quotient, bicarbonate, I:E ratio, body temperature, and the cardiac-output slider's effect on the gases (`gasBodyPhysiology()`). For each: the range and default in the UI, the function that reads the input (`shuntFromInput()` and the like), the argument of `simulateGases()` it reaches, and every place the engine reads it. A control that reaches the engine but not the time until threshold, the Visualizer, the workbook, the bookmark or a physiology event is a finding. Is each shown exactly when it does something?

**D2. Physiology events** (`R/physiologyEvents.R`; `gasBodySteps()`, `gasStateAcrossBodies()`, `gasStateAcrossPressure()`). At each step, is every agent conserved, and are oxygen, nitrogen and carbon dioxide handled as the help says? Do the reservoir, the carbon dioxide stores and the shunt cross a step correctly? Which settings are per event and which are one value for the run (the I:E ratio, the circle's volume), and do the documents say so?

**D3. The intravenous sliders** (liver, kidney, cardiac output, gut, temperature; `hepaticClearanceFactor()`, `physiologyTemperatureFactor()`, `computedExtractionRatio()`, `inst/extdata/physiologyParameters.csv`). Check the well-stirred algebra and its limits (function to 0.1 and 10; extraction ratio near 0 and near 1; first pass capped at 1), that each factor is applied once, and that the table's rows marked verified carry a source. Check ten rows of the table against their sources if you can read them, or for internal consistency if you cannot (a hepatic and a renal share that sum above 1, an extraction ratio above 1).

**D4. The physiology ribbon** (`R/physiologyRibbon.R`): is the nominal curve computed at truly normal physiology for every control in D1 and D3, cut at the hypoxia stop, and drawn against the right line?

### Part E: What reaches the user (`R/gasDrugEntries.R`, `R/simulationPlot.R`)

**E1. Every line and every hover.** For each panel a gas run draws (each agent, MAC, oxygen, arterial oxygen, carbon dioxide, pH, SaO2, Ventilation with its three lines, the compartments), say which engine quantity each line is, on which basis (alveolar or diluted end-tidal; dry fraction or tension; in vivo or as read at 37 °C), and whether the hover gives the same numbers. The rebreathed line is new: is it share x delivered ventilation, is it 0 where the documents say rebreathing stops, and what is it for a compensated row, at the first time point, and in GasMan's mode?

**E2. Display against engine.** The end-tidal dilution and the dry-fraction conversion are display only. Confirm that nothing downstream of the display (the time until threshold, the stop, the Visualizer, the workbook's results) reads a displayed value, and nothing shown as "end-tidal" is undiluted by mistake.

**E3. The export.** What do the workbook and the Simulation API carry for a gas run and for the physiology settings? Does the workbook's dose table show what the user set?

### Part F: The Visualizer (`R/viewerRun.R`, `tools/viewer/src/`)

Its JavaScript is in scope this round.

**F1. The run sent** (`viewerGasRun()`). For every field (capacities, `lungsCapacity`, flows, `freshFlow`, the setting, `amountScale`, `machineScale`, `reservoirHeld`, the vented agent, `arterial`, `saturation`, `paO2`, `alveolarO2`, `etCO2`, `paCO2`, `pH`, `cardiacOutput`, `physiology`, `physiologySteps`): the engine quantity it is, its unit, and its basis. The agent delivered must be what the vaporizer adds to the flowmeters' flow at the machine's conditions; delivered less held (tissues, lungs, reservoir) must be what was vented and must never run backwards. Check both at sea level and 3,000 m, for sevoflurane and desflurane, with a step in the tube.

**F2. The drawing** (`gas.js`, `gas3d.js`, `trends.js`, `player.js`). Is every height a partial pressure and every width or floor area a capacity, as the README says? Do the amounts card, the readout, the arrows and the trend graphs show the same quantity at the same time as the plot does? Is anything computed in the viewer that should have come from R (a second copy of a constant, a conversion repeated)? Does the greenhouse figure (`R/gasGreenhouse.R`) use the agent delivered, including the added vapour, and the right density at altitude?

**F3. Plot against Visualizer.** For one run with everything on (a volatile agent with nitrous oxide, low flow, 34 °C, 2,000 m, a 20% shunt, the agent turned off at 60 minutes), list each number the plot and the Visualizer both show at 30 and at 90 minutes and say whether they agree. An honest difference of basis (alveolar against diluted end-tidal) must be one the documents explain.

### Part G: The documents against the code

**G1. The mathematics document** (`docs/gas-engine-mathematics.tex`). For every numbered equation, the code that implements it and a verdict, in a table. Report every equation with no code, every piece of the engine with no equation (the reservoir, the added vapour, the compensated ventilation's limit, the exhaled carbon dioxide, the stop), and every constant whose value differs from `R/`. Check its worked numbers by running the engine.

**G2. The physiology review** (`docs/gas-engine-physiology.tex`). Every number and every statement of what the engine does, against the code. Anything true of textbook physiology but not of this engine, without saying so?

**G3. The help pages.** Dr Philip will read these. For every number, equation and claim in:

- `inst/app-help/models/gas-engine.md`, `gas-differences.md`, `physiology.md` (in full), `physiology-and-pharmacokinetics.md`, `recovery.md` (the gas parts), `compartments.md` (the gas parts)
- `inst/app-help/inhaled-agents.md`, `graph-options.md`, `patient-profile.md` (what bears on the gases and the sliders)
- `inst/app-help/drugs/sevoflurane.md`, `isoflurane.md`, `desflurane.md`, `nitrousOxide.md`, `oxygen.md`, `air.md`, `ventilation.md`
- the gas and physiology scenario pages under `inst/app-help/scenarios/` (their figures are not generated)
- `tools/viewer/README.md`

say whether the code bears it out, and recompute the numbers you can. **Stale numbers are the likeliest finding of this audit**: every pinned figure with a vaporizer on moved by about the vapour's fraction with the last change, every figure with rebreathing moved with the reservoir, and every pressure at altitude moved with the 760 Torr anchor. Give a table of what you checked, including what was right, so that the coverage is visible.

**G4. `gas-differences.md` as the list for Dr Philip.** For each row, the code that implements it, quoted. Then every way the production engine at its defaults differs from GasMan that is not a row. Is each difference described fairly to GasMan?

**G5. Documents against each other.** Where `AGENTS.md`, the help, the two LaTeX documents and the code comments describe the same thing, do they give the same numbers and the same rule? List each disagreement once, with both lines quoted, and say which the code follows.

### Part H: Through a reader's eyes

**H1.** If you were James Philip reading these files and using the app for an hour, what would you object to, find unclear, or find unfair to GasMan? At most ten items, most important first.

**H2.** If you were an anesthesiologist teaching residents with the app (low-flow anesthesia, the second gas effect, emergence, one-lung ventilation, altitude, hypothermia on bypass), where would the program mislead a learner, and what would you expect to see that is missing? At most ten items.

**H3.** Name the three places where the last weeks' changes most look like patches on patches: code that would be simpler, or more plainly right, if written again as one piece. This is advice, not a finding.

---

## 6. What to deliver

**One Markdown file**, named `gas-engine-audit-round4-<auditor>-<YYYY-MM-DD>.md`; name the model and version you are in the report's first line. If your environment can create files, attach it; if not, put the whole report in one fenced `markdown` block so that it can be saved as it is. If you run out of room, stop at a finding's end and say so; you will be asked to continue.

```markdown
# Gas engine audit, round 4: <auditor and model version>, <date>

## Scope and access
- Commits audited: stanpumpR <SHORT>, GasMan d3a2dd3
- Files read in full / skimmed / not read
- Could I run R? JavaScript? Reach stanpumpRPapers? Which papers did I open?

## Ready for James Philip?
One of: Yes / Yes, after the blocking items below / No. Then the blocking
items, by ID, one line each.

## Executive summary
(at most 12 bullets, most important first)

## Findings at a glance
| ID | Part | Type | Severity | Blocking | New since round 3? | Title |
|---|---|---|---|---|---|---|

## Findings
### A-01: <title>
- **Type:** DEFECT | REGRESSION | INCONSISTENCY | WRONG PHYSIOLOGY | WRONG STATEMENT | UNDOCUMENTED DEVIATION | TEST GAP | REOPENS DECISION (which)
- **Severity:** S1/S2/S3, with the patient and scenario
- **Blocking:** yes/no
- **New since round 3:** yes (PR #) / no
- **Location:** `stanpumpR/<path>:<lines>` at <SHORT>
- **Quoted:**
  ```r
  <the exact lines>
  ```
- **Compared with:** the document's sentence or equation, the other code path, or the source, quoted with its own path and line
- **Claim:** one or two sentences
- **Evidence:** arithmetic, or code Claude can run
- **Proposed change:** minimal; no GasMan code
- **Test that would show it fixed:**
- **Confidence:** high/medium/low, and what would change your mind

## Part A: mass balance
| Scenario | Gas | Largest imbalance (mL, and % of delivered) | When | Notes |
|---|---|---|---|---|

## Part D1: the controls
| Control | UI range and default | Reaches engine | Recovery | Visualizer | Event | Workbook | Bookmark |
|---|---|---|---|---|---|---|---|

## Part F3: plot against Visualizer
| Quantity | Time | Plot | Visualizer | Agree? |
|---|---|---|---|---|

## Part G1: the mathematics document against the code
| Equation (number, line) | Code (file:line) | Verdict |
|---|---|---|

## Part G3: documents checked
| Page:line | Statement (short) | Code (file:line) | Verdict |
|---|---|---|---|

## Part H: through a reader's eyes
(three lists)

## What I did not check
```

---

## 7. Reminders

- **Look beside each finding for a larger defect.** In earlier audits of this code, the more serious problem often lay next to the one first noticed.
- **A fix is new code.** Several defects found in this project were introduced by the fix for an earlier finding. Read every change since round 3 as code you suspect, and check that each earlier fix still holds.
- **A document and its code written by the same author can share one mistake.** Agreement between them shows only that they are consistent. Where you can, derive the relation yourself or check it against the source.
- **Interactions are where this round's defects will be.** Each piece was tested as it was built; few tests exercise three of them at once. Prefer one run with many settings off normal to many runs with one.
- **A finding Claude cannot reproduce from your report is set aside.** Twenty anchored findings are worth more than a hundred general ones, and a short report that says "checked, correct" with its evidence is a useful report.
