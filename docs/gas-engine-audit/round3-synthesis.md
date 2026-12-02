# Round 3: what the three auditors found, taken together

Devin (two reports, `devin-2026-11-30-round3-assessment.md`), ChatGPT (GPT-6,
Codex; `gas-engine-audit-round3-codex-2026-11-30.md`) and Gemini
(`gas-engine-audit-round3-gemini-2026-12-01.md`) audited stanpumpR at `964b6fe`
with `PROMPT-3.md`. The reports are kept out of the repository. ChatGPT and
Gemini read the cited papers on their PDFs and found the constants as coded;
Devin read none. Every claim is a lead (AGENTS.md, *Adversarial review by
another LLM*); those marked *re-run* were reproduced by Claude Code on
2026-12-01 on a worktree at `964b6fe` (R 4.3.3).

**Status, 2026-12-02: closed.** Every finding below is fixed, decided by
Steven L. Shafer, declined with his reason, or refuted on re-running; each
section ends with what was done and the pull request. The tables keep the
findings and the numbers as they were re-run at `964b6fe`, before any fix, so
they do not describe the engine now. A later audit should not raise again
what a section records as declined.

The three largely agree, which is the strong signal: no auditor found a wrong
constant or a misread source, and all three found the same four weaknesses.

## 1. Carbon dioxide and the volume of gas in the lungs (blocking, all three)

One fault seen from three sides: the carbon dioxide state is not tied to the
gas volume the other gases share, so the alveolar gases can add up to more than
the pressure available.

| Auditor | Case | Re-run here |
|---|---|---|
| Devin D-01, D-12 | nitrous oxide off after 60 min | total 716.2 mmHg against 712.5; end-tidal carbon dioxide does not dip |
| ChatGPT E-01 | oxygen 10 L/min, ventilation 4.5 lowered to 0.05 at 5 min | 715.46 mmHg at 5.83 min |
| Gemini D-01 | oxygen 10 L/min, ventilation to 0 at 10 min (apnoeic oxygenation) | 760 mmHg at 30 min, 797 at 60 (Gemini: 807) |

Gemini's statement is the general one: the volume coupling takes the carbon
dioxide *exhaled*, where it should take the carbon dioxide *entering the
alveolar gas* (the exhaled amount plus the change in what the alveolar gas
holds); and Devin's is its other half, that carbon dioxide leaves in the volume
actually exhaled. Shafer agreed the physics on 2026-12-01 (the Devin
assessment, D-01). The coupled recovery (`R/gasRecovery.R`) has the same term.

Fixed (PR 1126): carbon dioxide leaves in all the gas exhaled, E = VA +
max(-u, 0), plus the change in what the alveolar gas holds, in `coupledProp()`
and in `gasCoupledRecovery()`. The alveolar partial pressures now hold the
pressure available within the coupling's step error, 2 mmHg, which
`test-gas-audit-round3.R` checks (Devin's and Gemini's T-01, that no test
did).

## 2. When the oxygen runs out (blocking, all three)

| Auditor | Finding | Re-run here |
|---|---|---|
| ChatGPT A-01 | oxygen 0.25 L/min, 70 kg: alveolar oxygen reaches 0 at 26.5 min; from then the lung's balance and the circuit's disagree about the oxygen consumed | 26.50 min; alveolar nitrogen 78.07 falls to 4.32 by 60 min; the alveolar total is 79.7 mmHg; arterial carbon dioxide 49.8 |
| ChatGPT C-01 | one lung, 50% shunt, haemoglobin 4, pure oxygen: a positive arterial oxygen is shown where the mixed venous content it implies is negative | PaO2 24.3 mmHg, SaO2 44.6% shown; the demand needs 9.8 mL/dL of end-capillary content where the blood can carry about 7.4 |
| Gemini G-01 | nitrous oxide at 0.1 L/min: the oxygen row added is 0 (21% rounds to 0) and no air is added, nitrous oxide counting as a fresh gas | the table comes back as nitrous oxide 0.1, oxygen 0, ventilation 4.5 |
| ChatGPT G-04, Gemini G-01, Devin D-09 | nitrous oxide with oxygen entered as 0, or air entered as 0: no warning | as stated; Devin's "nitrous oxide alone" was wrong, the others' "oxygen entered as 0" is right |
| Gemini G-01 | an agent at 0 with the ventilation starting at 10: no ventilation for ten minutes | the air row is added at 10 |

Shafer, 2026-12-01: "Yes, warn when there is no oxygen source."

Decided and built. What the engine shows once the oxygen is exhausted is
nothing: the simulation stops at an arterial saturation of 50%, "unsustainable
hypoxia" (PR 1126, `gasHypoxiaStop()`), so the states of ChatGPT's A-01 and
C-01 are past the stop. A ventilated patient starts oxygenated (PRs 1142 and
1147): air is added when the fresh gas at the start brings less oxygen than is
consumed, a 0 included; oxygen with it at altitude; nitrous oxide's oxygen at
that fraction; and the earliest ventilation is held to a minimum.

## 3. Steps in temperature and altitude (blocking for ChatGPT and Gemini)

| Auditor | Finding | Re-run here |
|---|---|---|
| Gemini E-01 | a descent from 3000 m to sea level at 2 L/min leaves the lungs short of gas | alveolar total 605.5 mmHg against 712.5 at the step, 659 a minute later, full by about 5 min |
| ChatGPT A-02 | cooling a closed circle keeps the nitrogen tension, so its molecules rise 1.64% | nitrogen 78.07 on both rows of the step |
| ChatGPT D-01, Gemini E-01 | at a cooling step the alveolar gas's share of the carbon dioxide store is not conserved (about 17 mL); in long apnoea at 7000 m the alveolar carbon dioxide alone passes the pressure available | re-run 2026-12-02 on the engine as fixed, below |

Declined, with the reason recorded (Steven L. Shafer, 2026-12-01: "the
anesthesia machine is not on an airplane. One can change the altitude for
teaching purposes, but it doesn't change in real life"). A change of altitude
within a run exists only because a physiology event records the altitude; the
shortfall after a descent lasts about five minutes and corrects itself, and
the engine keeps its rule that gas the fresh gas flow cannot supply does not
exist. The step in temperature is left the same way and is not to be fixed:
it is about 1.6% of the lungs' nitrogen at a step from 37 to 32 °C, an
instantaneous step standing in for a cooling that takes many minutes. (The
body temperature control is among those the Physiology panel shows after its
statement's button, and a physiology event records it, so the step can be
made from the app.) `inst/app-help/models/physiology.md` (*Physiology events*) says so. A
later audit should not raise either again.

The two leads of the table's last row, re-run on 2026-12-02 (after the fixes;
70 kg, 40 years):

- **The cooling step.** Oxygen at 2 L/min, ventilation 4.5 L/min, 37 to 32 °C
  at 30 minutes: the alveolar tension steps from 43.4 to 34.9 mmHg and the
  carbon dioxide in the alveolar gas from 126 to 103 mL STPD, 23 mL less (25 at
  0.3 L/min of oxygen), as reported. The arterial blood's content and every
  tissue store are continuous, and so is the arterial tension as read at
  37 °C (44.29 on both rows). The 23 mL are 0.26% of the body's 8,900 mL
  store, seven seconds of production. It is the temperature step's artefact
  for carbon dioxide, and is left with it.
- **Apnoea at 7,000 m.** Oxygen at 10 L/min, ventilation 4.5 L/min stopped at
  10 minutes. The simulation stops for unsustainable hypoxia at 98.6 minutes,
  with the alveolar carbon dioxide at 161 mmHg of the 277 available; run on in
  R, it reaches 276 mmHg at four hours and has not passed the pressure
  available, and the alveolar gases sum to 276 to 277 mmHg throughout. The
  finding does not occur in a run the app shows.

## 4. What the oxygen panel and the Visualizer show

| Auditor | Finding | Status |
|---|---|---|
| Devin D-02, ChatGPT G-01, Gemini A-01 | FiO2 is a partial pressure on mixed references | Re-run: 14.8 at 3000 m, 42.68 at 7000 m; decided 2026-12-01, FiO2 and EtO2 as fractions, PaO2 on its own axis in mmHg |
| ChatGPT G-01 | the first plotted FiO2 is the air the run starts from, not the setting | Re-run: 8.14 then 42.68 at 7000 m |
| Gemini F-01 | the altitude table in the help multiplies the inspired value by the humidity ratio again | refuted 2026-12-01: the circuit's entry is counted dry (air there over the pressure ratio is 20.93% at every altitude), so the table's one multiplication is the humidification |
| Devin D-10, ChatGPT G-02 | the Visualizer's delivered desflurane at altitude is a sea-level equivalent (848 mL for 1200 mL at the machine, 3000 m) | Re-run (4.24 for a dial of 6); his decision: local litres or a labelled equivalent |
| ChatGPT F-03 | the help says the in-vivo PaO2 is plotted; the default is the value at 37 °C | by reading |
| Devin D-13, ChatGPT G-03, Gemini G-02 | the blood-gas hover: steps where the plot draws lines; "end-tidal 0 mmHg" during apnoea; "oxygen Ce" with PaO2 twice | D-13 refuted (the hover interpolates; recorded as confirmed until CodeRabbit's review of the pull request, 2026-12-01); the others not re-run |
| Gemini G-03 | the Visualizer's physiology line omits haemoglobin, bicarbonate and the I:E ratio | `R/viewerRun.R` names none of the three |
| Devin D-08 | end-tidal dilution by the alveolar dead space | decided: all three gases |

Done (PR 1154, and PR 1126 for the end-tidal dilution's decision): the oxygen
panel is in per cent of the dry gas (FiO2, EtO2, SpO2), each part of the
inspired gas converted on its own basis; PaO2 has a panel of its own in mmHg;
the first inspired point is shown as the second; every end-tidal line is
diluted by the alveolar dead space; the hovers say what the lines are; the
help says the reading at 37 °C is plotted, the in-vivo value with pH-stat; the
Visualizer counts a gas metered by volume in litres at the machine at
altitude, and its physiology line says the haemoglobin, the bicarbonate and
the I:E ratio away from normal.

## 5. The dose table for small patients (Gemini D-02)

Re-run: for a 4 kg infant the default ventilation is 0.26 L/min, the air row
added is 0.3, and a second pass of the rules rounds the ventilation itself to
0.3 (the rules are not idempotent); a 0.5 kg patient gets 0.1 L/min of air
against 0.032 of ventilation. Flows under 1 L/min need two significant figures,
as `defaultGasVentilation()` already gives.

Done (PR 1147): a flow below 1 L/min keeps two significant figures
(`gasFlowRound()`), and the rules are idempotent for the small patients.

## 6. `gas-differences.md`, the page the letter rests on (blocking for ChatGPT and Gemini)

Stale numbers (Devin D-04, D-05, D-06; ChatGPT F-02 and Gemini F-02: the
semi-closed total is 86.0, not 88, and that mode has no carbon dioxide state to
make it 93; Gemini: 0.21 L/min of oxygen consumed where the engine has 0.263, so
8%/92% vented is about 3.6%/96.4%); the claim that the two integrations always
converge (ChatGPT F-01: at a fresh gas flow equal to the ventilation stanpumpR
rebreathes to cover the uptake and GasMan's ideal circuit does not, a
difference no step size removes; the tests already say so); the opening
sentence that the parameters and defaults are GasMan's; and missing rows
(Devin D-16, ChatGPT F4, Gemini F-02: altitude, temperature, arterial oxygen and
the dissociation curve, pH, the cardiac split, the default ventilation with its
air, the 7.13 mmHg unit, the starting alveolar oxygen).

Done, 2026-12-02: every number on the page re-run (the semi-closed total 86 per
cent at the default ventilation; 96 and 4 per cent vented; 86 per cent fresh gas
at a fresh gas flow equal to the ventilation set; 1.25 for 1.2492; the
`volumeConversion = FALSE` run's own 1.74 and 1.743), the opening sentence and
the convergence claim reworded, and ten rows added (the default ventilation and
its air, the starting alveolar oxygen, the unit of tension, altitude, body
temperature, the cardiac split, arterial oxygen, pH, unsustainable hypoxia,
end-tidal). The stale figures of section 7 are corrected with it.

## 7. Smaller things

Done, 2026-12-02: the one-field physiology event (it runs), the semi-closed
circuit's bicarbonate (refused), `simulateGases()`'s haemoglobin
documentation, and the stale figures (`sevoflurane-washin.md`,
`mac-and-age.md`, `emergence-desflurane.md`, the physiology review's nitrous
oxide uptake, with its PDF rebuilt). West's 759.51 against 760: sea level
is 760 since 2026-12-02 (Shafer: "Use 760 for sea level pressure"),
`barometricPressure()` keeping West's fall with altitude.


Also from this section: the default ventilation holds an arterial carbon
dioxide of 40 only at 70 kg (all three auditors), which stays, the default
being per kg by his decision ("Physicians set up default ventilation per
kg"); and the test of the alveolar total against the pressure available
(Devin, Gemini T-01) is in `test-gas-audit-round3.R` since PR 1126.

From PR 1142's review and settled on 2026-12-02 (PR 1167): the gas rules
order clock times from the Procedure start, so a gas entered before midnight
is flowing when a ventilation entered after it starts.

## What the auditors confirmed

The volume conversions; the steady alveolar oxygen against the alveolar gas
equation (within 0.4 mmHg, Devin; 1.3, ChatGPT); the carbon dioxide system's
conservation and steady state within a fixed physiology; the dissociation
curve's constants against Dash 2016; the stores against Farhi and Rahn's Table
2; every blood:gas coefficient and slope against Esper, Zhou and Allott; the time
until threshold against a forward run (2.1%, Devin; 13.297 against 13.303 min at
34 °C, ChatGPT); conservation of every gas to 0.001 mL over constant physiology
(Gemini); every GasMan comparison run in GasMan's mode.
