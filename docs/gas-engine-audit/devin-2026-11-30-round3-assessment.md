# Devin's round-3 audit of the gas engine, 2026-11-30: assessment (first pass)

Devin (Cognition AI) audited stanpumpR at `964b6fe` with `PROMPT-3.md`. Its
report came back as `gas-engine-audit-round3-devin-2026-11-30.md` and is kept
out of the repository, like the earlier rounds'. It was a partial audit: it
did not read `docs/gas-engine-physiology.tex`, `R/gasRecovery.R`, most help
pages, the GasMan source or any paper, and Steven L. Shafer has asked it to
finish. The other auditors' reports had not come back when this was written.

Under the AGENTS.md rule on adversarial review, every finding is a lead. Each
was checked by Claude Code on 2026-12-01 on a worktree at `964b6fe` (R 4.3.3):
the quoted lines read, the numbers re-run with the package.

**Nothing has been changed.** Shafer, 2026-12-01: "I think we wait for the
other auditors." The decisions below are his, made the same day, and are built
when the remaining reports are in.

**The pattern.** A careful report. It ran the engine rather than reasoning
about it, every number re-run here reproduced to the printed digits (716.20
mmHg at 60.80 min, 31.90, 14.79%, 759.51, 0.8634 and 0.1425, 1.0956, 1.2494,
1.7387 and 1.7432, 4.24), and its tables of what it checked and found correct
are as useful as its findings. Its one error of reach is half of D-09: it read
`ensureGasAir()` alone and concluded that nitrous oxide by itself reaches the
engine with no oxygen, where `applyGasTableRules()` adds oxygen at 21 per cent
(`ensureGasOxygen()`).

## Findings

| ID | Finding | Checked here | Verdict | Decision |
|---|---|---|---|---|
| D-01 | On emergence from nitrous oxide the alveolar gases add up to more than the pressure available: the carbon dioxide state excretes in the alveolar ventilation, where every other gas leaves in that plus the gas the blood gives back | 2% sevoflurane with 60% nitrous oxide at 4.5 L/min, nitrous oxide off and oxygen to 9 L/min at 60 min: alveolar total 716.20 mmHg at 60.80 min against 712.51 dry; alveolar carbon dioxide 31.92 before and 31.90 at the peak, where the other gases leave room for 28.9; the end-tidal value does not dip | Confirmed | Fix as proposed. Shafer: "Devin is correct. CO2 adds to the volume of expired gas. Devin is also right that nitrous oxide pours into the lungs. Years ago, when patients were ventilated by mask routinely, occasionally a patient on 80% nitrous oxide would simply have the mask removed, returning them to room air. They frequently turned blue from just this effect. It was transient, of course, but demonstrates the point." He allows the quotation in the help, and that case (80% nitrous oxide, then room air) is the test |
| D-02 | The oxygen panel's "FiO2" is a dry partial pressure in per cent of a sea-level atmosphere | On air at 3000 m the circuit's oxygen state is 14.79 | Confirmed | Shafer: "The FiO2 shows %, which is independent of altitude. EtCO2 appears on mmHg." FiO2 and EtO2 become the fractions a monitor shows. With it: "PaO2 needs its own axis", in mmHg, off the percentage axis (a panel of its own under the oxygen panel) |
| D-03 | West's fit gives 759.51 mmHg at 0 m, mixed with 760 elsewhere | `barometricPressure(0)` is 759.5149; `SEA_LEVEL_PRESSURE` 760 | Confirmed, half a mmHg | Use one sea-level pressure |
| D-04 | "About 90 per cent fresh gas and 10 per cent alveolar gas" at 6 L/min of each (`gas-differences.md`) | `gasCircuitBlend()` gives 0.8634 and 0.1425 | Confirmed | Reword |
| D-05 | 1.0956 quoted as 1.09, 1.2494 as 1.24 | Same values | Confirmed | Round correctly |
| D-06 | "GasMan's coefficients give a brain of 1.75 per cent and an end-tidal of 1.793" beside `volumeConversion = FALSE`, which gives other numbers | That run gives 1.7387 and 1.7432 | Confirmed (the sentence joins two different runs) | Say which run gives which |
| D-07 | The default ventilation holds the arterial carbon dioxide at 40 only at 70 kg | 39.3 at 20 kg, 40.36 at 120 kg after two hours (Claude, 2026-11-30, before the report); Devin's 39.03 at 4 kg and 40.87 at 150 kg | Confirmed | Shafer, 2026-11-30: "Leave it per kg." The help says it varies a little with size |
| D-08 | The alveolar dead space dilutes end-tidal carbon dioxide but not end-tidal oxygen or agent | As the mathematics document says | Confirmed | Shafer: the dead space "basically matches the inhaled gas", and "Apply it to all three. Include it in the documentation." End-tidal is 90% alveolar and 10% inspired gas for every gas; display only, the engine's alveolar values unchanged |
| D-09 | A ventilated run can start with no oxygen source and no warning | Air entered as 0: true, the user's choice by the rule of 2026-11-30. Nitrous oxide alone: not reproduced, the table gains oxygen at 21 per cent | Partly confirmed | Shafer: "Yes, warn when there is no oxygen source." Claude's plan, put to him: a notice above the plot from the time the fresh gas in force supplies less oxygen than the patient consumes, which covers no fresh gas and a flow too low to keep up; the run and the setting are not changed |
| D-10 | "Delivered = flow times setting" is not exact for desflurane and the flowmeter gases at altitude | Desflurane at a dial of 6% at 3000 m enters as 4.24 | Confirmed | Reword the help |

## Checked and found correct by Devin (not re-run here)

The three volume conversions against the gas laws at 37 and 28 °C and at 3000 m;
the steady alveolar oxygen against the alveolar gas equation within 0.37 mmHg in
nine cases; the carbon dioxide system's conservation and its steady state at any
shunt; the shunt formula, the content inversion and the dissociation curve's
constants; an inventory of every gas over 25 scenarios with no gas created (the
documented oxygen floor apart); 64 combinations of the limits with nothing
non-finite or negative; 47 of 52 help numbers.

## The circle, from the same conversation

Shafer, 2026-12-01, on where the gas goes: "zero CO2 is ever inhaled again. It is
either vented from the circuit, or removed by the CO2 canister. It never gets to
the patient. The canister is downstream of the popoff valve (also called the APL
valve), the reservoir bag (not part of the circuit when the ventilator is on, and
the ventilator branch point. It is upstream of the inspiratory one-way valve and
the fresh gas entry point." So, from the patient: the expiratory limb; the pop-off
valve, the bag and the ventilator's branch; the canister; the inspiratory valve;
the fresh gas; the patient. The excess is vented at the pop-off, before the
canister, as exhaled gas with its carbon dioxide. This settles the vent's place
for the 4 L circle (`papers/pending-work.csv`).

## Other decisions of 2026-11-30 and 2026-12-01, to record with the fixes

- Body temperature stays behind the Physiology panel's button: "Leave temperature
  hidden. Patients should be kept at 37 degrees."
- "Breathing room air" means the alveolar ventilation that gives an arterial
  carbon dioxide of 40, which is the setting whenever the ventilator is turned on:
  "It allows turning on the ventilator and nothing else happening. The CO2 doesn't
  increase or decrease over time."
- Fresh gas adding to the delivered ventilation: "Our approach is correct with the
  ventilators in the United States. However, we should make a note in the
  documentation about this."

## Second report, received 2026-12-01 (three further passes, the same commit)

Shafer asked Devin to finish. Its second file repeats the first report and adds
three addenda: the time until threshold (A4), the physiology review (F2), the
drug and scenario pages (F3), the code behind each row of `gas-differences.md`
(F4), the coefficient slopes and their readers (B1), and a run of 22 gas test
files at `964b6fe` (210 tests, none failing). Still not read: any paper, the
GasMan source, the fat-free-mass branch of the body, recovery's per-segment
body, three Visualizer scenario pages. Checked by Claude Code on 2026-12-01 on
the same worktree. Nothing changed; the fixes wait with the others.

| ID | Finding | Checked here | Verdict | Fix |
|---|---|---|---|---|
| D-11 | The physiology review gives nitrous oxide's uptake at one minute as 0.86 L/min | 70% in 8 L/min at 4.5 L/min set, 70 kg: 0.896 at one minute, then 0.413, 0.221, 0.133 | Confirmed | 0.90, 0.41, 0.22, 0.13 |
| D-12 | The review's "the excess is pushed out and dilutes what remains" is not true of carbon dioxide | Follows from D-01; Devin's diffusion-hypoxia case shows end-tidal carbon dioxide 28.62, 28.59, 28.52, 28.43 mmHg across the switch, no dip | Confirmed with D-01 | True once D-01 is fixed; recompute the review's numbers then |
| D-13 | The blood-gas hover reads the series as steps (`seriesStepAt()`), the plot draws straight lines | `bloodGasHover()` does use `seriesStepAt()`, which interpolates between distinct times (`R/physiologyEvents.R`) | Refuted: between points the hover matches the drawn line, and it steps only at a repeated time, by design. First recorded here as confirmed, by reading the function's name and not its body; CodeRabbit's review of the pull request caught it (2026-12-01) | None |
| D-14 | `sevoflurane-washin.md`: "about two-thirds of each breath is rebreathed" at 1 L/min | Fresh share 0.2349 at a delivered 6.376 L/min, so 76.5% rebreathed | Confirmed | "about three-quarters" |
| D-15 | `mac-and-age.md`: 1.4532 and 1.4534 at 4 minutes, 1.78 per cent called alveolar, 0.87 MAC; `emergence-desflurane.md`: sevoflurane "about 0.96" | Alveolar 1.5186 and 1.5188 at 4 minutes (brain 1.0527); at 60 minutes alveolar 1.808, brain 1.771; 0.888 MAC alveolar at 20 | Confirmed: stale since the Esper coefficients, and missed by the read-through of #1081 | Rerun and say which line is meant |
| D-16 | `gas-differences.md` has no row for altitude, body temperature, arterial oxygen and the dissociation curve, or pH and the alpha-stat and pH-stat readings | The table's rows are as listed | Confirmed | Add the rows; the letter to Dr Philip rests on this table |
| D-17 | Desflurane's time until threshold at 119.9 min is 6.92 against a forward crossing of 7.20 | Not re-run; Devin's confidence is medium and it proposes no change | Open | Compare at exactly 120.0 when the fixes are built |

**Also from the second report.** The gas time until threshold agrees with a
forward simulation within 2.1% for sevoflurane (6.129 against 6.263 min), and the
coupled recovery takes the same carbon dioxide excretion as the engine, so the
D-01 fix belongs there too. 34 of 35 numbers in the physiology review reproduce
(D-11 the exception). Every numerical reader of the gas properties goes through
`gasPropertiesOf(body)`. One point left for the paper: whether Esper's patients'
mean haematocrit was near the 45% the haematocrit slope is anchored at.
