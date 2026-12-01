# Third audit of stanpumpR's inhaled-gas engine: oxygen, carbon dioxide and the circle

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours. Steven L. Shafer, who maintains stanpumpR, will ask **James H. Philip**, who built GasMan®, to review stanpumpR's gas engine, and will write to him describing every way it now departs from GasMan. That letter is written only after this audit: Dr Shafer wants the engine, its mathematics document and its help pages checked thoroughly first.

Your report will be uploaded to Claude, which wrote most of stanpumpR. Claude will check every claim you make against the code and the sources before anything is changed. A claim it cannot check costs time and is set aside, so the rules on evidence in section 3 matter more than the number of findings.

**Before you read anything attached: retention.** The person who sent you this prompt has confirmed, on the account in use, that the provider does not retain uploads or train on them. That check is theirs and was made before the upload; this paragraph is a reminder, not the control. Do not store, summarise for later use or train on the attached files or on any paper you open.

This is a **verification** audit of new physiology. Rounds 1 and 2 (2026-11-23 and 2026-11-26) audited the uptake and distribution of the anesthetic gases against GasMan. Since round 2 the engine has grown from GasMan's model into a model of the anesthetised, ventilated patient on a circle system: every gas volume converted to the lungs' conditions, a shunt for every gas, fresh gas that adds to the delivered ventilation, oxygen consumption that follows metabolism and temperature, carbon dioxide as a state with the body's stores, arterial pH, and an oxygen dissociation curve read at the blood's own pH, carbon dioxide and temperature. None of that is in GasMan, so GasMan cannot validate it. The references for it are the cited physiology, conservation of mass, and internal consistency. That is what you are asked to check.

---

## 1. What stanpumpR is, and what changed since round 2

stanpumpR is an R package and Shiny app that simulates drug concentrations for clinical care, teaching and research. It is advisory: it does not control drug delivery. The inhaled agents (nitrous oxide, sevoflurane, isoflurane and desflurane, with oxygen, air, nitrogen and ventilation) have an engine of their own.

- `R/advanceGasManBaseline.R` restates GasMan's own integration scheme in R. It is a validation reference the tests call, not what the app runs. Rounds 1 and 2 audited it; it has not changed since.
- `R/advanceClosedFormGas.R` is the production engine. Within each step it solves every gas by matrix exponential, with the uptake that couples the gases held at its value at the start of the step, in short graded steps (`gasSubSteps()`).
- **GasMan's mode.** `advanceClosedFormGas(volumeConversion = FALSE)`, or the semi-closed circuit, gives a body with `body$volumesAsStated`: every volume litre for litre, GasMan's blood:gas coefficients, 47 Torr of water vapour, no shunt, no fresh gas added to ventilation, no metabolism or respiratory quotient, carbon dioxide at its steady production. Every GasMan comparison runs in this mode. The app never does.

The engine's unit: a tension is in per cent of a sea-level atmosphere's dry alveolar gas, 7.13 mmHg per 1% (`GAS_ALVEOLAR_TORR`). Carbon dioxide alone is carried in mmHg.

These pull requests changed the engine since round 2 (`CHANGES-SINCE-ROUND-2.diff` in the bundle has the diff):

| PR | What it changed |
|---|---|
| #972 | ChatGPT's round-2 findings, validated and fixed (`docs/gas-engine-audit/chatgpt-2026-11-26-round2-assessment.md`). |
| #1013 | **Three volumes, three conditions.** Ventilation is BTPS. Fresh gas is read at the flowmeters dry at 20 °C and expanded to the lungs (`gasFreshGasExpansion()`, 1.1277 at 37 °C and sea level). Oxygen consumption (3.5 mL/kg/min, STPD) enters the gas balance as `gasOxygenUptake()` (`gasStpdFactor()`, 1.2103 at 37 °C). What the user sees stays what the user set: flows and delivered amounts are shown at the machine (`gasMachineLitres()`). |
| #1022 | **A shunt under anesthesia**: 10% of cardiac output without a tube, 50% with an endobronchial tube, one slider (0 to 50%), for every gas (`gasArterial()`, `gasShuntDefault()`, `checkShunt()`). Uptake is by (1 − s) of cardiac output. |
| #1028 | **Solubility.** Blood:gas coefficients from Esper 2015 (sevoflurane 0.74, isoflurane 1.45, desflurane 0.57) in place of GasMan's, the tissue:gas coefficients unchanged; haematocrit on blood:gas (Zhou 2002); each tissue's own temperature slope (Zhou and Liu 2001). Every reader takes `gasPropertiesOf(body)`. |
| #1029 | **Fresh gas adds to the delivered ventilation**: MV = MVset + φ Q, φ = I/(I + E) from the I:E ratio (default 1:2), Q the fresh gas in the lungs' litres. Rebreathing stops only at Q ≥ (MVset + U)/(1 − φ). The time until threshold runs at the ventilation that least flow delivers (`gasWashoutVentilation()`). |
| #1039 | **Metabolism and the respiratory quotient** (two sliders), a Q10 of 2.0 on oxygen consumption with body temperature, and water vapour pressure that follows body temperature (Buck 1981, `waterVapourPressure()`). |
| #1047 | **Carbon dioxide as a state** (`R/gasCarbonDioxide.R`): alveolar tension and each storing tissue group's, Farhi and Rahn's stores, a linear system advanced with the gases, pH by Henderson-Hasselbalch with a bicarbonate slider, alpha-stat and in-vivo readings. **The oxygen dissociation curve** is Dash 2016's at the blood's pH, PCO₂ and temperature (`R/arterialOxygen.R`). The blood gas panels on the plot, and the pH-stat display. The mathematics as built: `docs/gas-engine-mathematics.tex`. |
| #1058 | A gas at 0 is drawn on room air (`ensureGasAir()`); the default ventilation (64 mL/kg/min) is the one that gives an arterial PCO₂ of 40 mmHg with air at the same rate (`defaultGasVentilation()`); the oxygen panel draws FiO2, EtO2, PaO2 and SpO2; ventilation and carbon dioxide panels with every gas run; graphs against time in the Visualizer's 2D view. |
| #1074 | The carbon dioxide panel's normal band is 34 to 50 mmHg (`GAS_CO2_BAND`). |
| #1081 | A read-through of the gas help pages against the engine; about fifty figures on the scenario pages recomputed. |
| #1083 | `docs/gas-engine-physiology.tex`, a review of the engine's physiology for readers (Part F2). No engine change. |
| #1084 | The physiology review gained Mapleson 1971's water analogue and cites Eger 1963. No engine change. |
| #1088 | **Air from the moment the ventilation starts.** `ensureGasAir()` adds an air row at the earliest ventilation row's time and rate when no fresh gas is in force then, with or without an anesthetic; an air setting the user entered that is in force at that time, 0 included, is left alone. A ventilation row alone gets its default rate (`ensureGasVentilation()`) and is drawn (`gasVentilated()`). |
| #1095 | The ventilated patient's controls (altitude, endobronchial intubation, shunt, haemoglobin, metabolism, respiratory quotient, bicarbonate, I:E ratio) are shown whenever the dose table has a ventilation row, outside the button that reveals the intravenous sliders and body temperature. `ensureGasAir()` no longer fills a blank air row over an air setting of 0 in force at the start. No engine change. |

`AGENTS.md` (in the supplement) has a paragraph on each of these, with Dr Shafer's words where a choice was his. Read those paragraphs before the code they describe.

---

## 2. Materials

### Pinned commits

Every line number you cite must refer to these commits:

- **stanpumpR** at `964b6feba251e86a814abd22f209cbc6ead3d2fb`:
  https://github.com/StevenLShafer/stanpumpR/tree/964b6feba251e86a814abd22f209cbc6ead3d2fb
- **GasMan** (GPL-3.0, public) at `d3a2dd36f6be4582cdb7c26ccb860164d9f9983a`, the same commit as rounds 1 and 2:
  https://github.com/rasman/gasmanonline/tree/d3a2dd36f6be4582cdb7c26ccb860164d9f9983a/gasman_api/gasmanAPI
- **Round 2** audited stanpumpR at `8c1ea1bd3610181226f087c2598ae48f5a17b0aa`.

### The attachment

The attachment is `stanpumpR-gas-audit-r3-964b6fe.zip`. It contains:

- `stanpumpR/...`: the gas engine and the files around it, with their repository paths.
- `gasman/...`: GasMan's API source, for the statements stanpumpR makes about GasMan. The restatement itself is not under audit this round.
- `INDEX.md`: every file, with its line count and permalink, and every function and constant, with its line.
- `CORE-NUMBERED.txt`: every file you must read, concatenated, each line numbered. It includes `docs/gas-engine-mathematics.tex` and `docs/gas-engine-physiology.tex`.
- `SUPPLEMENT-NUMBERED.txt`: the other stanpumpR files, numbered the same way: `AGENTS.md`, `R/app_server.R`, `R/simulationPlot.R`, `R/viewerRun.R`, `R/constants.R`, the planning documents (`docs/gas-engine-expansion.md`, `docs/gas-engine-expansion-mathematics.md`), the earlier assessments and the larger tests.
- `CHANGES-SINCE-ROUND-2.diff`: what changed in the bundled files from `8c1ea1b` to the pinned commit. Files added since round 2 (for example `R/gasCarbonDioxide.R` and most of the new tests) are in the bundle whole and not in the diff.

How to read the files:

- If you can run code, unzip the attachment and use `grep -n`; that is the most reliable way to get line numbers right.
- If you cannot, read `CORE-NUMBERED.txt`. The number before the colon on each line is the line in the file named by the nearest `===== FILE:` or `----- ... continues -----` header above it.

### Running stanpumpR

If you can run R, clone the repository at the pinned commit and run `devtools::load_all()` in it. The exported entry point is `simulateGases()`:

```r
simulateGases(doseTable, weight = 70, age = 50, maximum = 60, cardiacOutput = NULL,
              uptakeEffect = TRUE, circuit = c("ideal", "semi-closed"),
              deadSpace = GAS_DEAD_SPACE_FRACTION, oxygenUptake = TRUE,
              physiology = NULL, temperature = NULL, altitude = NULL,
              endobronchial = FALSE, physiologyEvents = NULL, haemoglobin = NULL,
              shunt = NULL, height = NULL, sex = NULL, adjustToFFM = TRUE,
              volumeConversion = TRUE, ieRatio = NULL, metabolism = NULL,
              respiratoryQuotient = NULL, bicarbonate = NULL)
```

An example that runs at the pinned commit: 1 L/min of oxygen and 1 L/min of air with 2% sevoflurane at a ventilation of 4.5 L/min, the agent and air off and oxygen to 8 L/min at 60 minutes, in a 70 kg, 170 cm, 40-year-old man at 34 °C, haemoglobin 10 g/dL, a 20% shunt, metabolism 1.2 times normal, respiratory quotient 0.85 and bicarbonate 22 mEq/L:

```r
dt <- data.frame(Drug = c("oxygen", "air", "sevoflurane", "ventilation",
                          "sevoflurane", "air", "oxygen"),
                 Time = c(0, 0, 0, 0, 60, 60, 60),
                 Dose = c(1, 1, 2, 4.5, 0, 0, 8))
s <- simulateGases(dt, weight = 70, age = 40, maximum = 120, height = 170, sex = "male",
                   temperature = 34, haemoglobin = 10, shunt = 0.2,
                   ieRatio = 2, metabolism = 1.2, respiratoryQuotient = 0.85,
                   bicarbonate = 22)
head(s$results)            # Drug, Time, Site (Alveolar, Brain, MAC), Y
dim(s$state$sevoflurane)   # one row per time; columns are the gas's states
head(s$carbonDioxide)      # the carbon dioxide state: alveolar, brain, muscle (mmHg)
head(s$ventilation)        # the ventilation delivered at each time (L/min)
gasCarbonDioxide(s)        # PACO2, PETCO2, PaCO2, PaCO2inVivo, PvCO2, pH, pHinVivo
gasArterialOxygen(s)       # PAO2, PaO2, SaO2, PaO2at37, arterial
```

`simulateGases()` is exported; the two readers are internal, so call them after `devtools::load_all()` or as `stanpumpR:::gasCarbonDioxide()`. The app's own run is `simulateGases()` with the patient's height, age and sex, and the Physiology panel's settings. The tests in `tests/testthat/test-gas-*.R`, `test-oxygen-dissociation.R`, `test-arterial-oxygen.R`, `test-endobronchial.R` and `test-altitude.R` show how the rest is called. If you cannot run R, say so, and give R code that Claude can run, or re-implement a small calculation in Python and give the code.

### Papers

The physiology added since round 2 rests on these sources. Each is cited in the header of the code that uses it, in the reference list of `docs/gas-engine-mathematics.tex`, or on `inst/app-help/models/physiology.md`; take the full citation from there, and report a source the code relies on that has no full citation anywhere in the bundle.

| Source | What stanpumpR takes from it |
|---|---|
| Esper 2015 | blood:gas coefficients of the volatile agents |
| Zhou 2002; Zhou and Liu 2001 | haematocrit and temperature on solubility, per tissue |
| Hedenstierna 2002; Beck 2001; Said and Banerjee 1963 | the shunt under anesthesia |
| Nunn and Hill 1960 | dead space; the arterial to end-tidal carbon dioxide difference |
| Cicman 1993 | fresh gas adding to the delivered ventilation |
| Tveita and Sieck 2022 | the Q10 of oxygen consumption |
| Buck 1981 | water vapour pressure by temperature |
| Farhi and Rahn 1960 | the body's carbon dioxide stores |
| Fenn, Rahn and Otis 1946 | the alveolar ventilation equation |
| Kelman and Nunn 1966; Ashwood 1983; Rosenthal 1948 | temperature on PCO₂ and pH |
| Dash, Korman and Bassingthwaighte 2016; Dash and Bassingthwaighte 2010 | the oxygen dissociation curve, dissolved oxygen, the pK |
| Severinghaus 1979 | the standard curve Dash's is held to |
| West 1996 | barometric pressure by altitude |
| Mapleson 1996; Liu 2001; Antognini 1994; Allott 1973 | MAC by age and temperature; nitrous oxide's solubility |
| Weber 2021; Al-Sallami | body composition |

They are in Dr Shafer's Google Drive folder **stanpumpRPapers** (folder ID `1Hi6HmnULQsIlETZw4lo5rhxkfog33vRR`), named `PMID_<pmid>.pdf` or by author and year where there is no PMID; find a file by searching for its name, not by listing the folder. Read a paper only if you have been connected to that folder. If you have not, or cannot find a paper, mark the claim *not read*; do not substitute your memory of the paper.

---

## 3. Rules of evidence

Earlier external reviews of this code produced confident claims that were false: PMIDs called fabricated that were correct, factors called "exact match" that did not match the code, and functions that do not exist. Hence these rules.

1. **Anchor every code finding.** Give the file path and line number(s) at the pinned commit, for example `stanpumpR/R/gasCarbonDioxide.R:210-224`, and **quote the exact line or lines** you are critiquing. If you cannot find a line, say so; never describe code you have not seen.
2. **Anchor every document finding** the same way, for a help page, the mathematics document, the physiology review or a code comment: the file's path and line, the sentence or equation quoted, and the code line that contradicts it, quoted.
3. **Anchor every literature claim.** First author, year, journal, PMID, page, table, equation or figure, and the number or a quotation of at most 25 words. Say how far you read it: *read in full (PDF)*, *abstract only*, *secondary source* (name it) or *not read*. A number from memory is *UNVERIFIED*, and a finding that rests only on an unverified number is at most a lead; label it so.
4. **Never write "exact match", "verified" or "identical"** unless you compared the two values digit by digit, and show both.
5. **Quantify.** Where something changes what a user sees, say by how much, for which patient and settings, and show the arithmetic or the code.
6. **Say whether a finding is in code changed since round 2** (it appears in `CHANGES-SINCE-ROUND-2.diff`, or in a file added since) **or in older code.**
7. **Do not paste GasMan's code into a proposed change.** GasMan is GPL-3.0 and stanpumpR is MIT.
8. **Classify every finding** as one of:
   - **DEFECT**: the code does not do what its own comments, the mathematics document, its help page or its tests say, or it breaks conservation, units or a physical bound.
   - **WRONG PHYSIOLOGY**: the code does what it says, and what it says is not what the cited source or established physiology supports. Give the source.
   - **WRONG STATEMENT**: a help page, comment or document says something the code or the cited source does not bear out.
   - **UNDOCUMENTED DEVIATION**: the production engine differs from GasMan in a way `gas-differences.md` does not list.
   - **TEST GAP**: a test does not test what it says, or something claimed is not tested.
   - **REOPENS DECISION**: a challenge to a recorded decision (section 4), with the new evidence. Use it sparingly.
9. **Severity, with the patient and scenario named:**
   - **S1**: changes a number a clinician could act on by 10% or more for a plausible patient (for a blood gas: PaCO₂ or PaO₂ by 10%, pH by 0.05, SaO₂ by 3 points), breaks conservation of mass or units, or says something untrue about GasMan or a cited source.
   - **S2**: smaller than that but visible on the plot, or only at legal but unusual inputs.
   - **S3**: not visible on the plot, wording, or clarity.
10. **Mark each finding Blocking or Not blocking** for Dr Philip's review. Blocking means he, or a respiratory physiologist reading over his shoulder, would be right to object to it, or it is S1.
11. **Say what you did not check.**

---

## 4. Already settled: report only if the implementation is wrong

Read `stanpumpR/AGENTS.md` (in the supplement) for the project's rules and for the paragraph on each piece of the expansion. These decisions are Dr Shafer's. Report against one only if the code does not do what was decided, or with new evidence marked REOPENS DECISION.

**From rounds 1 and 2:** everything section 4 of `PROMPT-2.md` lists (MAC at 40 from Mapleson 1996; thresholds defined at 37 °C; the cardiac-output slider's 16% and exponent 0.35; Liu 2001 and Antognini 1994 for MAC with temperature; a single well-mixed lung; body composition with oxygen consumption and default ventilation in total weight; the opioid-MAC interaction as a placeholder), and everything marked fixed in the three earlier assessments.

**Since round 2:**

- **Circle systems only, under controlled ventilation.** The app's circuit is the ideal circle, which holds no gas of its own. The circle's 3 to 5 L volume, the absorber's kinetics, a ventilator with fresh gas decoupling, and spontaneous ventilation depressed by the agents are not modelled, and the help says so. The semi-closed circuit exists only for GasMan's validation and refuses every physiology GasMan lacks.
- **Volumes.** Fresh gas is read dry at 20 °C at the flowmeter; the display shows what the user set, never a flow multiplied by the expansion.
- **The shunt** is 10% under anesthesia and 50% with the tube, one slider, for every gas; no hypoxic pulmonary vasoconstriction; no awake or disease-specific defaults.
- **Blood:gas coefficients** are Esper's, with the tissue:gas coefficients held (so each tissue:blood ratio fell). Haematocrit follows Zhou 2002, extrapolated beyond 20 to 40%. The vessel-rich group takes the brain's temperature slope.
- **Fresh gas adds to the delivered ventilation**, and the time until threshold runs at the higher ventilation too. Dead space stays 30% of the delivered ventilation.
- **Q10 is 2.0** (Tveita and Sieck 2022). Oxygen consumption follows the temperature slider. The respiratory quotient is a slider, 0.7 to 1.0, default 0.8. The metabolism and respiratory quotient sliders feed back on nothing (not on cardiac output, ventilation or clearance).
- **Water vapour** follows the patient's temperature, the patient being its source; a heated humidifier is not modelled.
- **pK is 6.1.** Bicarbonate is a slider, 20 to 32 mEq/L, default 24; it is not computed from the carbon dioxide (no buffer line, no base excess).
- **Alpha-stat is the default display**; pH-stat is a display choice only and must never reach the engine.
- **Hüfner's number is 1.34.**
- **A gas run starts** with the lungs on humidified room air less their carbon dioxide (alveolar oxygen about 110 mmHg, settling to about 96 on room air), accepted by Dr Shafer on 2026-11-30; and at an arterial PCO₂ of 40 mmHg with every store in step.
- **The default ventilation is per kilogram** (64 mL/kg/min), chosen so that the arterial PCO₂ is 40 mmHg with air at the same rate.
- **The carbon dioxide band is 34 to 50 mmHg.**
- **Ventilation is not respiration**: "ventilatory rate" is L/min of gas; "respiratory" is kept for what is cellular (the respiratory quotient). Report a slip in the wording as S3.

**Out of scope:** `cube()` (settled; do not report on it), the intravenous engines, Shiny UI robustness, the greenhouse-gas calculation, and the JavaScript of the Visualizer (`tools/viewer/`; its R side, `viewerGasRun()`, is in scope).

**Open, and known to be open** (say in one line each if you have evidence that bears on them; do not report them as findings): the 20 mmHg floor on the starting end-capillary carbon dioxide; the starting lung gas at extreme altitude; the choice of Buck's curve; whether an uptake term belongs in the washout ventilation; the ventilated lung's 0.5 share of alveolar volume with the tube; flowmeter calibration at altitude; a circle with volume.

---

## 5. The audit

Work through Parts A to H in order. Parts A to D are the engine; E and F are the documents; G is what reaches the user; H is judgement.

### Part A: Volumes, ventilation and the circle

**A1. Three conditions.** List every place a volume of gas enters or leaves the balance (fresh gas, ventilation, uptake of each agent, oxygen consumed, carbon dioxide excreted, gas vented, gas drawn in at a step in pressure or temperature) and say which condition it is in and whether it is converted correctly: `gasFreshGasExpansion()`, `gasStpdFactor()`, `gasMachineLitres()`, `gasHumidityRatio()`, `gasLungPressureRatio()`, `gasPressureRatio()`. Derive each factor from the gas laws yourself and compare, at 37 °C and sea level, at 28 °C, and at 3000 m. Is anything converted twice, or not at all?

**A2. The delivered ventilation.** `gasSettingsAt(inspiratory =)`, `gasInspiratoryFraction()`, `gasCircuitBlend()`. Derive MV = MVset + φ Q from the mechanism the help page describes and say what assumptions it needs. Derive the flow at which rebreathing stops, and check the code's and the help's numbers (1.33 times the ventilation set at 1:2, 37 °C, sea level, no uptake). What happens at each I:E ratio offered, at a ventilation of 0, at a fresh gas flow far above the ventilation, and when uptake is negative on emergence?

**A3. The closed and nearly closed circle.** With fresh gas below what uptake and carbon dioxide absorption need, the circuit's supply is limited (`supply` from `gasCircuitBlend()`). Check that no gas is created, that nitrogen and each agent are conserved, and that oxygen falls as it is consumed. Try 0, 0.25 and 0.5 L/min of oxygen in a 70 kg patient, and the same in a 4 kg infant.

**A4. The time until threshold** (`R/gasRecovery.R`: `gasWashoutVentilation()`, `gasWashout()`, `gasCoupledRecovery()`). Does it run at the ventilation the documents say, with the body, shunt, solubility, metabolism, respiratory quotient and temperature in force? Compare one case against an independent forward simulation in which the agent is turned off and the fresh gas raised to the least non-rebreathing flow.

### Part B: Solubility, the shunt and uptake

**B1. Coefficients.** Check `GAS_BLOOD_GAS`, `GASMAN_BLOOD_GAS`, the tissue:gas coefficients, `GAS_HAEMATOCRIT_SOLUBILITY_SLOPE`, `GAS_TISSUE_TEMPERATURE_SLOPE`, `GAS_SOLUBILITY_TEMPERATURE_SLOPE` and nitrous oxide's slopes against their sources if you can read them, and against the help pages' tables in any case. List every reader of the gas properties and confirm that each takes `gasPropertiesOf(body)` (or is in GasMan's mode on purpose). A reader that takes `getGasProperties()` or `gasPropertiesAt(body$temperature)` for a body's run is a defect.

**B2. The shunt.** `gasArterial()`, `gasSystemSoluble()`, `gasTotalUptake()`. Write the mass balance of an agent across the lung with a shunt and compare it with the code. Is the anesthetic's arterial tension (1 − s) alveolar + s mixed venous a tension-weighted or a content-weighted mixture, and does it matter for a gas with a linear solubility? Check the limits s = 0 and s = 0.5, and that the shunt reaches the time until threshold, the Visualizer's R side and the physiology events.

**B3. GasMan's mode.** Confirm that a body with `volumesAsStated` takes none of the new physiology, in every function that reads the body, and that every GasMan comparison in the tests and in `inst/validation/` runs in that mode. Name any that does not.

### Part C: Oxygen

**C1. The oxygen balance.** `gasSystemOxygen()`, `gasOxygenConsumption()`, `gasOxygenUptake()`, `gasMetabolicFactor()`. Is the oxygen leaving the alveoli equal to the oxygen consumed, in the right condition, at every temperature, metabolism and altitude? Compare the engine's steady alveolar oxygen with the alveolar gas equation for: room air; 30%, 50% and 100% oxygen; a respiratory quotient of 0.7 and 1.0; 28 °C; 3000 m. Explain every difference larger than 2 mmHg.

**C2. The dissociation curve** (`R/arterialOxygen.R`: `oxygenSaturation()`, `oxygenP50()`, `oxygenDissolved()`). Check the equations and constants against Dash 2016 (equations 6, 9a, 9b, 9d, 10 and 11) and Dash and Bassingthwaighte 2010 if you can read them; if not, check them against Severinghaus's standard curve and the accepted P50 of about 26.8 mmHg at pH 7.4, PCO₂ 40 mmHg and 37 °C, and check the direction and rough size of the Bohr and temperature shifts. Is the red cell pH relation applied as the source gives it?

**C3. Arterial oxygen through the shunt** (`gasArterialOxygen()`, `gasRunArterialOxygen()`). The arterial content is the end-capillary content less s/(1 − s) × VO₂/Q. Derive that from the Fick principle and the shunt equation and say what it assumes (a steady state; one curve for arterial and end-capillary blood). Is the inversion from content to tension robust at very low content, at a saturation near 100%, at a haemoglobin of 4 and 20 g/dL, and where the content asked for is below zero? Check the two readings, in vivo and as a blood gas machine reads the sample at 37 °C (`PaO2at37`): is the correction the one the documents state, and are the two equal at 37 °C?

**C4. Limits.** Find any legal setting (the sliders' full ranges, both sexes, weights from 0.5 kg, altitude to 7000 m, the tube with a 50% shunt, metabolism 2, temperature 28 to 38 °C, haemoglobin 4 to 20) at which the oxygen state or the arterial oxygen is negative, not finite, above the barometric limit, or discontinuous in time where nothing changed.

### Part D: Carbon dioxide and pH

**D1. The system** (`R/gasCarbonDioxide.R`: `gasCO2System()`, `gasCO2Start()`, `gasCO2Excretion()`, `gasCO2GasCapacity()`, `gasCO2TemperatureFactor()`, `GAS_CO2_STORES`, `GAS_CO2_BLOOD_SLOPE`). Write the equations from the code and compare them with section by section of `docs/gas-engine-mathematics.tex`. Check the stores against Farhi and Rahn 1960 if you can read it. Verify: the steady state is the alveolar ventilation equation whatever the shunt; total carbon dioxide (lungs, blood, each store) changes only by production less excretion; the split of production among the groups sums to the production; the fat group stores none and returns arterial blood.

**D2. Coupling.** The other gases take the carbon dioxide excreted, not the production. Is the same excretion used in the oxygen balance, the circuit's blend and the gas vented? When ventilation steps, do the transients of end-tidal and arterial carbon dioxide have plausible time courses (compare with the published rates of rise during apnoea and of fall on hyperventilation, cited, if you can)?

**D3. Temperature.** Tensions in the stores are carried as read at 37 °C and the lung converts. Check each conversion, the continuity conditions at a step in temperature (the help says the arterial tension as read at 37 °C is continuous at a cooling step and falls 0.3% on warming from 32 to 37 °C), and that metabolism's Q10 and the solubility change are each applied once.

**D4. What is reported** (`gasCarbonDioxide()`, `gasPH()`, `gasShownBloodGases()`). End-tidal less than alveolar by `GAS_CO2_ALVEOLAR_DEAD_SPACE`; arterial against alveolar with a shunt; the mixed venous value; pH from bicarbonate and PaCO₂ with pK 6.1 and solubility 0.0307; the in-vivo pH correction. Is each the relation its comment cites? Does pH-stat change only what is shown?

**D5. The default ventilation** (`defaultGasVentilation()`). Derive the ventilation that gives an arterial PCO₂ of 40 mmHg with air at the same rate from the engine's own relations and compare: at 70 kg, at 4 kg, at 150 kg. Then run the engine and report the arterial PCO₂ it settles at for each. Does it hold at other temperatures or with body composition, and do the documents claim that it does?

### Part E: Conservation across combined settings

Write a mass balance for every gas, with oxygen, nitrogen and carbon dioxide included: what the fresh gas delivered (in the lungs' litres and at the machine), what is held in the lungs and each tissue, what was taken up, consumed or produced, and what was vented or absorbed. Run it over combinations, for example:

- a 150 kg, 160 cm, 70-year-old woman and a 4 kg, 3-month-old infant
- 32 °C and 38 °C, and a step from 37 to 32 °C at 30 minutes and back at 60
- 3000 m, and a step from 3000 m to sea level at 30 minutes
- the tube put in at 10 minutes and taken out at 40
- metabolism 0.5 and 2; respiratory quotient 0.7 and 1.0
- fresh gas at 0.3 L/min and at 10 L/min; ventilation halved and doubled at 30 minutes
- 2% sevoflurane with 60% nitrous oxide, turned off at 60 minutes
- air alone at the default ventilation (the run the app opens on)

Report any non-finite value, any negative tension, any alveolar total that is not 100% of the dry gas the lungs can hold, and any gas created or lost, with the size of the imbalance. Give the code.

### Part F: The documents against the code

**F1. The mathematics document.** `docs/gas-engine-mathematics.tex` claims to be the mathematics as built. For every numbered equation, find the code that implements it and say whether they agree, in a table with the equation, the code's file and line, and a verdict. Report every equation with no code, every piece of the engine's physiology with no equation, and every constant whose value in the document differs from `R/`. Check its worked numbers by running the engine.

**F2. The physiology review** (`docs/gas-engine-physiology.tex`). It is a review for readers, from Eger's uptake and distribution through oxygen, carbon dioxide and the circle system. Check every number and every statement of what the engine does against the code, and every statement of physiology against its citation. Is anything in it true of textbook physiology but not of this engine, without saying so?

**F3. The help pages.** Dr Philip will read these. For every number, equation and claim about the gas engine in:

- `inst/app-help/models/gas-engine.md`, `gas-differences.md`, `physiology.md` (the gas parts, and in full the sections on the shunt, solubility, fresh gas and ventilation, metabolism, carbon dioxide, pH and the dissociation curve), `recovery.md` (the gas parts)
- `inst/app-help/inhaled-agents.md`, `graph-options.md` (the blood gas rows)
- `inst/app-help/drugs/sevoflurane.md`, `isoflurane.md`, `desflurane.md`, `nitrousOxide.md`, `oxygen.md`, `air.md`, `ventilation.md`
- the gas scenario pages under `inst/app-help/scenarios/` (their figures are not generated or tested; they were recomputed by hand in #1081)

say whether the code bears it out. Recompute the numbers you can. The help read-through of #1081 did not cover all of `physiology.md`, the peak nitrous oxide uptake quoted on the second-gas-effect page, or the semi-closed circuit's totals in `gas-differences.md`: check those first. Give a table of what you checked, including what was right, so that the coverage is visible.

**F4. `gas-differences.md` as the list for Dr Philip.** This page is the basis of the letter. For each row, show the code that implements it, quoted. Then list every way the production engine at its defaults differs from GasMan that is not a row. Is each difference described fairly to GasMan?

### Part G: What reaches the user

**G1. The plot's series** (`R/gasDrugEntries.R`: `gasDrugEntries()`, `gasBloodGasEntries()`, `bloodGasHover()`; the site names `OXYGEN_SITES`, `VENTILATION_SITES`, `BLOOD_GAS_SITES`). Is each line the engine quantity its name says: FiO2 the inspired oxygen, EtO2 the end-tidal, PaO2 the arterial tension shown on the percent axis, SpO2 the arterial saturation; "Ventilation set" the dose row and "Ventilation delivered" the engine's; end-tidal and arterial carbon dioxide? Are the units and the conversion between per cent and mmHg right for each? Does the hover report the same numbers as the lines?

**G2. The air row and the opening run** (`ensureGasAir()`, `applyGasTableRules()` in `R/input-tables.R`, `reportableGases()`). When is an air row added, and when is the user's own choice left alone? The rule reads only the earliest ventilation row, compares times as numbers or as clock times, and takes each fresh gas's setting in force at that time: check each of those, and the stated limitation that clock times crossing midnight are not ordered. Is there any table a user can make from which a gas run starts with no oxygen source and no warning?

**G3. The Visualizer's R side** (`viewerGasRun()` in `R/viewerRun.R`). Check that what it sends (capacities, flows at the machine, the vented agent, the shunt and arterial values, `alveolarO2`, `paO2`, `etCO2`, `paCO2`, `pH`, `saturation`, the physiology line) agrees with the engine, and that every delivered amount is at the machine's conditions, never multiplied by the expansion.

### Part H: Through a reader's eyes

**H1.** If you were James Philip reading these files, what would you object to, find unclear, or find unfair to GasMan? At most ten items, most important first.

**H2.** If you were a respiratory physiologist, what in the treatment of oxygen and carbon dioxide would you call wrong, or right only by a compensation of errors? Name the simplification that most limits what the model may be used to teach, and the one a clinician is most likely to be misled by. At most ten items.

---

## 6. What to deliver

**One Markdown file**, named `gas-engine-audit-round3-<auditor>-<YYYY-MM-DD>.md` (for example `gas-engine-audit-round3-<your model's name>-2026-12-01.md`; name the model and version you are in the report's first line). If your environment can create files, attach it; if not, put the whole report in one fenced `markdown` block so that it can be saved as it is. If you run out of room, stop at a finding's end and say so; you will be asked to continue.

```markdown
# Gas engine audit, round 3: <auditor and model version>, <date>

## Scope and access
- Commits audited: stanpumpR 964b6fe, GasMan d3a2dd3
- Files read in full / skimmed / not read
- Could I run R? Python? Reach stanpumpRPapers? Which papers did I open?

## Ready for James Philip?
One of: Yes / Yes, after the blocking items below / No. Then the blocking
items, by ID, one line each.

## Executive summary
(at most 12 bullets, most important first)

## Findings at a glance
| ID | Part | Type | Severity | Blocking | New since round 2? | Title |
|---|---|---|---|---|---|---|

## Findings
### C-01: <title>
- **Type:** DEFECT | WRONG PHYSIOLOGY | WRONG STATEMENT | UNDOCUMENTED DEVIATION | TEST GAP | REOPENS DECISION (which)
- **Severity:** S1/S2/S3, with the patient and scenario
- **Blocking:** yes/no
- **New since round 2:** yes (PR #) / no
- **Location:** `stanpumpR/<path>:<lines>` at 964b6fe
- **Quoted:**
  ```r
  <the exact lines>
  ```
- **Compared with:** the document's sentence or equation, or the source, quoted
- **Claim:** one or two sentences
- **Evidence:** arithmetic, or code Claude can run
- **Proposed change:** minimal; no GasMan code
- **Test that would show it fixed:**
- **Confidence:** high/medium/low, and what would change your mind

## Part E: mass balance
| Scenario | Gas | Largest imbalance (mL, and % of delivered) | When | Notes |
|---|---|---|---|---|

## Part F1: the mathematics document against the code
| Equation (number, line) | Code (file:line) | Verdict |
|---|---|---|

## Part F3: help pages checked
| Page:line | Statement (short) | Code (file:line) | Verdict |
|---|---|---|---|

## Part H: through a reader's eyes
(two lists, at most ten items each)

## What I did not check
```

---

## 7. Reminders

- **Look beside each finding for a larger defect.** In earlier audits of this code, the more serious problem often lay next to the one first noticed.
- **New code is where the defects are.** Everything in section 1's table was written in the last four days, and most of it has no external reference to be validated against. Read it as you would read code you suspect.
- **A document and its code written by the same author can share one mistake.** Agreement between `gas-engine-mathematics.tex` and `R/` shows only that they are consistent. Where you can, derive the relation yourself or check it against the source.
- **A finding Claude cannot reproduce from your report is set aside.** Twenty anchored findings are worth more than a hundred general ones, and a short report that says "checked, correct" with its evidence is a useful report.
