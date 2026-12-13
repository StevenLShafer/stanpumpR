# Devin's audit for Charles Minto, 9 December 2026: the gas engine

Charles Minto had Devin review stanpumpR at commit c4f33b5 (8 December
2026), with 48 agents working in parallel, and sent the report to Steven
Shafer on 9 December. The report itself stays out of the repository, as the
other audit reports do.

This page triages its gas-engine sections only: Areas 01 to 10, the
24 choices, and the gas rows of the findings table and of the questions.
The mu-opioid receptor panel (Area 14) is at the end. The IV, oral and
drug-library sections (Areas 11 to 17) are a separate task.

Each finding was reproduced on master 627d942b before anything changed, as
AGENTS.md requires of an external review. The tests are in
`tests/testthat/test-devin-minto-audit.R`, and each fails on 627d942b.

The gas engine's mathematics stood up: an independent solver reproduced it
to 0.005%, the oxygen curve to 0.3 saturation points, and the closed-form IV
engine to 3e-12. Most of what is left is pharmacology and labelling, which is
Shafer's to decide.

## Fixed

- **Apnoea in the dose table.** Shafer, 9 December 2026: "0 ventilation
  means apnea here". A 0 on a later ventilation row is kept as apnoea, so
  the Ventilation panel's Stop now works; until then its 0 was turned back
  into the default. The earliest row is still given its start
  (`ensureGasVentilation()`).
- **The engine's exported entry point checks what it is given.**
  `simulateGases()` used to accept and run inputs the app never sends:
  - a negative ventilation, setting or cardiac output (tensions of 1e8%);
  - a dead space outside 0 to 1;
  - a negative height, which was read as positive.

  It also stopped with "missing value where TRUE/FALSE needed" on a weight of
  0, Inf or NA. Each is now refused by name (`gasCheckRun()`).
- **`physiology = c(temperature = 32)` is honoured.** It was silently ignored
  unless the temperature argument was used instead. Two different
  temperatures given at once are refused.
- **The batch API** gave "argument is of length zero" for a table with no gas
  rows: the null check came after the assignment. It now says the table has
  no gas rows. It also refuses an argument given both as a column and in
  `...`. It no longer offers `MAC40.nitrogen`, which nothing reads.
- **`expmPade()`** names a matrix that is not finite, rather than failing in
  `seq_len(Inf)`.
- **The nominal (physiology ribbon) run** now passes the MAC-awake rule's
  hypnotic argument, as the plotted run does.
- **The MAC panel's unit** says "age- and temperature-adjusted" when any part
  of the run is away from 37 °C.
- **Stale text**:
  - `R/arterialOxygen.R` still said blood's oxygen store was not followed;
  - `R/gasProperties.R` still described Weber's unchanged lean volumes;
  - `R/advanceClosedFormGas.R` still said carbon dioxide was not a gas;
  - the mathematics document gave a fixed alveolar dead space of 0.10 in two
    places;
  - "Kirlin", in Shafer's quoted words, is marked [Kirklin];
  - Lang 1996's remifentanil is labelled arterial whole blood (the card says
    so);
  - the gas rows of `therapeuticRanges.csv` called the 0.1 MAC washout
    threshold an "awakening concentration";
  - the dead-space help implied the engine adds dead space when cardiac output
    falls; it does not, and the slider does.

## Already fixed after c4f33b5

- "2D view" left GasEngineR's frame with no way back to the machine. Fixed by
  the round-7 audit (#1249): the embedded machine has no 2D/3D switch.

## Not reproduced

- `recovery.md` contradicting the washout's ventilation cap. It already
  states the cap and the "ventilation being delivered, where that is more"
  rule.

## For Shafer (decisions; nothing changed)

- **The opioid-MAC model** (C-1, M-1, M-2, M-3 of 6 December, still open):
  - MEAC normalisation gives alfentanil's 50% reduction at 85.8 ng/mL
    against 28.8 measured, and remifentanil's at 2.20 against 1.37;
  - the provisional sigmoid's RMSE is 12 points;
  - nitrous oxide takes the volatile agents' synergy;
  - recovery holds the reduction where the drug was stopped.

  Devin recommends a response surface with per-opioid C50 values. This was
  already expected to be replaced (`opioid-mac.md`).
- **The MAC-awake warning:**
  - Any intravenous hypnotic dose silences it for the whole run, including a
    propofol induction bolus at time 0. This was the rule as decided on
    7 December. Devin proposes reading the hypnotic's effect-site
    concentration over time, which needs a threshold per drug.
  - The warning counts nitrous oxide at full MAC weight, though its MAC-awake
    is about 0.6 MAC against the volatile agents' 0.33. With 60% nitrous
    oxide and an opioid, no warning is given.
- **The endobronchial shunt at 50%** with no hypoxic vasoconstriction
  (PaO2 about 50 mmHg on oxygen). Devin proposes 25 to 30%, or a decay over
  10 to 15 minutes. Kept on Shafer's decision of 19 November.
- **The Visualizer's lungs labelled "end-tidal"** (declined 2 December). New
  evidence: the dead-space slider of 7 December widens the difference from
  the machine screen's end-tidal to 36 to 61% at high dead space (0.67
  against 0.80 MAC at 60%).
- **Body size:**
  - Lung volume (FRC) scales up with fat-free mass, so obesity does not
    shorten safe apnoea: 429 to 446 s to 90% at 150 to 250 kg, against
    Jense 1991's 163 s.
  - Infants desaturate about 2.2 times too slowly.
  - A neonate's vessel-rich group is 0.32 L.
- **Carbon dioxide in apnoea** rises 30 to 40% more slowly than Stock 1989
  (12 mmHg in the first minute, then 3.4 mmHg/min). There is no Haldane
  effect and no acute bicarbonate buffer line.
- **The haematocrit anchor** for Esper's blood:gas coefficients is 45;
  Esper's cohort mean was 41.
- **MAC below one year**: Mapleson's relation is extrapolated without a
  warning. The infant papers are digested; `gas-engine.md` still says the
  question waits for them.
- **Labels:**
  - "pH-stat display" and its "Are you sure" question; the box changes only
    what is shown;
  - the 35 to 50 mmHg band as "normal" (an intraoperative target, not for
    raised intracranial pressure or pulmonary hypertension);
  - the hypoxia stop's "aerobic metabolism stops" rationale.
- **Cardiac output and oxygen consumption**: the 5.5 L/L slope is taken from
  awake exercise, and it does not apply in hypothermia.
- **The machine screen:**
  - the Primus econometer rule calls 2 L/min of sevoflurane "Too much",
    against the US label's minimum of 1 to 2 L/min, and it says "Too much"
    during emergence, when a high flow is right;
  - prolonged apnoea on oxygen shows SpO2 99% with no alarm, while PaCO2
    reaches 141 mmHg and pH 6.84;
  - the ▲▼ buttons are 7.8 by 6.3 CSS px on a phone (WCAG asks 24).
- **`L/min (FGC)`** models electronic compensation, `max(MVset, phi Q)`. The
  Primus's mechanical decoupling would be `MVset`.
- **GasEngineR runs from 0 at each change once a physiology event exists**
  (left on 9 December).
- **Performance**: data-frame indexing is 22% of the engine's time, and a
  100,000-run batch takes about 5.5 hours. A C kernel would make it 10 to 40
  times faster, but the package has no compiled code.

## The mu-opioid receptor panel (`R/opioidReceptorInteraction.R`)

Fixed. Each fix has a test in `test-opioid-receptor-interaction.R`, failing on
627d942b.

- **Tolerance was counted twice.** A drug entry's MEAC already carries the
  Opioid tolerance factor (`opioidToleranceDefaults()`), and
  `orLigandParams()` multiplied the full agonist's K_D by 3^theta, the same
  factor, again. Tolerance shifted the agonist by 2.25, 4 and 9 times where
  the levels mean 1.5, 2 and 3. At high tolerance, fentanyl at 1.28 times its
  MEAC read 0.48 MEAC-equivalents of analgesia; it now reads 1.21.
  `opioidReceptorSeries()` passes the naive MEAC.
- **The available drive did not see a blocker.** The orange line on the
  analgesia panel was `rhoAgonist / rho0`, in which the free pool cancels
  both buprenorphine's and naloxone's blockade, leaving Ce / K_D, a quarter of
  Ce/MEAC. It is now the agonists' occupancy odds (`orAvailableDrive()`, the
  function written for it and never called) times 4. Alone it reads Ce/MEAC
  exactly, and naloxone or buprenorphine lowers it.
- **The sensitivity offset could exceed a full agonist.** At the slider's
  most sensitive end, buprenorphine's analgesic efficacy extrapolated to
  1.195. It is held to 1.
- **The units.** Buprenorphine's and naloxone's K_D are in ng/mL, so their
  concentrations are converted to ng/mL whatever unit the Drug Library shows.

For Shafer:

- **A full agonist cannot cause apnoea.** Ventilatory depression is
  Theta/(1 + Theta) with tau_V = 4.53, so a full agonist at full occupancy
  depresses ventilation by at most 81.9%, against naive buprenorphine's 81.0%.
  Olofsen 2022 has a full agonist's ceiling at 1 (alpha_F = 1). Changing it
  changes the panel's calibration, which is a model decision.
- **Naloxone's K_D against buprenorphine's.** The table takes naloxone's
  1.87 ng/mL from Yassen 2007 and buprenorphine's 0.40 ng/mL from Olofsen
  2022, a ratio of 4.7. Yassen's own pair is 1.87 and 0.0847 ng/mL, a ratio
  of 22, so naloxone displaces buprenorphine 4.7 times too easily for
  Yassen's model.
- **The opioid-MAC interaction reads none of this.** Naloxone does not lower
  the opioid-adjusted MAC (`totalOpioidMEAC()`, finding C-m-1 of 6 December).

