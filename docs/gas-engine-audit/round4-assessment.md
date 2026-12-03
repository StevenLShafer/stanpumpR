# Round 4 of the gas engine audit: what each report found and what was done

The fourth external audit (`PROMPT-4.md`) audited stanpumpR at `7259ecd`:
the engine, the physiology controls, the Visualizer and the documents, as
one piece. Every claim below was reproduced against the code before it was
acted on. This file is added to as reports arrive.

## Codex (GPT-6), 2026-12-02

Ten findings. Its numbers reproduced exactly where they were re-run (B-01,
C-01, F-03), its quotes matched the code, and it invented nothing. A careful
report; its severities run high for wording.

| ID | Claim | Verdict | What was done |
|---|---|---|---|
| B-01 | A table with 0.4 L/min of air and no oxygen passes the starting rules and stops for hypoxia at 3.3 min; 0.27 L/min of oxygen with 3 L/min of nitrous oxide passes and stops at 2.2 min | Reproduced (3.33 and 2.19 min). Both follow recorded decisions: an air flow above 0 the user set is left alone, and an oxygen dose the user entered beside nitrous oxide is never overwritten | **A decision for Steven L. Shafer**, not changed here: whether the starting oxygen should be a floor at sea level as it is at altitude |
| A-01 | After a step in altitude and temperature at low flow the alveolar gases sum to far less than the pressure available | Reproduced in kind. It is the shortfall after a descent at low flow, declined on 2026-12-01 (a step in altitude within a run is a teaching device) | None |
| E-01 | At the exact time of a change of setting the plot's delivered ventilation is the old interval's and the Visualizer's the new one's | True: the engine records each interval's last point at the interval's own settings, the Visualizer reads the settings in force from that time. They agree 0.01 min later | None. Recorded |
| F-01 | The Visualizer's mL are the vapour's own volume for desflurane and nitrous oxide at altitude, and a sea-level equivalent for a variable-bypass vaporizer (41 against 58 mL/min for 2 L/min at 2% at 3,000 m) | True, and as decided ("show liters at the machine, as at sea level": the flow leaving the vaporizer times the setting) | `gas-engine.md` now says which each is |
| F-02 | The Visualizer labels the lungs "end-tidal" and shows the alveolar tension, where the plot's end-tidal line is diluted by a tenth of inspired gas | True | The README and two help pages now say so. Decided by Shafer, 2026-12-02: the label stays "end-tidal" ("The difference is real, but trivial. Clinically 'end-tidal' is considered a direct measurement of alveolar") |
| G-01 | Help pages say `L/min (FGC)` delivers the setting, and the physiology review says a compensating ventilator is not modelled; the code has the limit of compensation | True: stale since #1171 | `inhaled-agents.md`, `gas-differences.md` and the review corrected |
| G-02 | "0.25 L/min at 70 kg" for the oxygen consumed is given without its conditions on a line that compares it with a flow in the lungs' litres | True | `gas-engine.md` gives 0.245 (STPD), 0.26 (flowmeter) and 0.30 (lungs) |
| C-01 | The oxygen added for nitrous oxide depends on the order of the rows | Reproduced | `ensureGasOxygen()` takes the first flow in time, read as the simulation reads it; test |
| G-03 | The nitrous oxide Visualizer page's early figures (39, 52, 60%) match no series | Reproduced: 35, 47 and 57% (alveolar, as the Visualizer shows). Stale since the reservoir (#1161) | The page recomputed: also 5.1 min, 441 mL/min, 4.0 L, and the 2.4 L in the reservoir |
| F-03 | At a shunt of 0 the Visualizer is sent no arterial or alveolar oxygen, though the plot draws them | Reproduced | `gasRunArterialOxygen()` no longer needs a shunt; tests |

Also from its tables: the physiology review said the end-tidal dilution was
applied to carbon dioxide only (corrected), and "per cent of a sea-level
atmosphere" for a unit of 7.13 mmHg is loose wording (left: the documents
define the unit where they introduce it).

## Devin, 2026-12-02

One finding and two leads; no defect found in the engine. Its checks of the
reservoir's limit, the rules' idempotence (42 cases), the Visualizer's
vented agent and the hypoxia stop's reach all passed.

| ID | Claim | Verdict | What was done |
|---|---|---|---|
| G-01 | Both LaTeX documents say the circle has no volume, the mathematics has no reservoir equations, and the review calls the reservoir a proposal awaiting a decision | True. #1161 changed neither file, and #1167 and #1171 edited both without catching it | The mathematics document has a section for the reservoir with its entry and state equations; the review describes it; both "not modelled" lists corrected; PDFs rebuilt |
| L-01 | With oxygen 0.3 and nitrous oxide 0.2 L/min, the nitrous oxide off at 30 min, the alveolar gases sum 19 mmHg short of the pressure available at 90 min, where round 3 read 7 | Not re-run. The mechanism is the documented one (a fixed alveolar volume, so gas the circuit cannot replace shows as a deficit), and a deficit decays only as fast as the fresh gas washes the lungs and the reservoir, which at 0.3 L/min is slow | None. Recorded as a known limitation of the closed and nearly closed circuit |
| L-02 | Apnoea on air reaches a saturation of 50% in 1.03 min | Not checked against the literature. The engine carries oxygen in the lungs' gas only: the oxygen in blood and tissue is not a store, so desaturation in apnoea is faster than in a patient | **For Shafer**: recorded here; an oxygen store in blood would be a piece of work of its own |

## Gemini (Antigravity), 2026-12-02

Twenty findings. Its numbers mostly reproduced; its quoted code mostly did
not exist (of 23 identifiers it quoted, 17 are not in the repository, among
them `gasAltitudeCarrier()`, `gasMetabolicO2Flow()`, `simulateGasDrugs()` and
the bodies it printed for `gasCircleRows()` and `ensureGasVentilation()`), so
each claim was re-run on master after #1174 rather than read against its
quotation.

| ID | Claim | Verdict | What was done |
|---|---|---|---|
| A-01 | While the summed uptake is negative (nitrous oxide washing out) the reservoir's gases sum to 100.42% of the pressure available | Reproduced (100.42% at 8 L/min of oxygen, 100.11% at 1). The gas pushed out of the alveoli passed the reservoir by while its carbon dioxide was still taken from what left it | `gasCircleRows()` sends the pushed-out gas through the reservoir: 100.12%, the alveolar gas's own excess, and back to 100.00% at the end; test |
| A-02 | The time until threshold washes out at the least flow that stops rebreathing, so with 15 L/min already running it is longer than turning the vaporizer off at that flow | Reproduced: 18.5 against 12.0 min with `L/min (FGC)` at 1:1, 13.6 against 11.0 min uncompensated at 1:2 | **A decision for Shafer**: whether the washout's ventilation is the greater of the rule's and the one being delivered |
| A-03 | Vaporizers set above the ambient pressure at altitude stop the engine and the gas panels vanish with no message | Not reproduced: `gasVaporiserProblems()` says so and the gases are not simulated (since #1171) | None |
| B-01 | The physiology ribbon's reference run is not stopped for hypoxia: on 0.18 L/min of oxygen a patient at 28 °C lives and the 37 °C reference does not | Reproduced (reference stops at 8.4 min) | `nominalDrugs()` draws no gas ribbon against a reference that stops |
| B-02 | Past the hypoxia stop the hover still reads values, the workbook's Max time is the plot's, events are drawn and Suggest Dosing is not capped | The hover: true. The rest: true and left (the results sheets end at the stop; an event after it is the user's own row) | The hover reads nothing past the stop |
| C-01 | A ventilation row with a rate and no time or units is dropped, leaving the patient apnoeic | Reproduced (stop at 0.94 min) | `ensureGasVentilation()` completes such a row when no complete one stands beside it; test |
| C-02a, C-02b | Nitrous oxide 8 L/min with oxygen 0.3, and air 0.1 L/min alone, pass the starting rules and stop within minutes | Reproduced (0.54 and 2.6 min). Codex's B-01 again | **With Shafer**: the starting oxygen as a floor at sea level |
| C-02c | The oxygen for nitrous oxide follows the order of the rows | Fixed in #1174 before this report | None |
| C-02d | A ventilation that starts after time 0 leaves the patient apnoeic before it, and the simulation stops at 0.94 min | Reproduced, with or without an agent: any table whose ventilation row is later than 0 stops within the minute, the intravenous drugs with it | **A decision for Shafer**: what the patient is before the ventilation's first row |
| C-03 | At sea level 18% desflurane on air starts at 17% inspired oxygen; at 100 m oxygen is added | Reproduced: the rule enriches only above `GAS_START_OXYGEN_MIN_SHARE` | **With Shafer**, with the floor above |
| D-01 | The Physiology note ignores the I:E ratio and names the agents as changed by the bicarbonate | True | The note counts the I:E ratio and not the bicarbonate; its sentence lists the I:E ratio |
| D-02 | Remimazolam's extraction ratio, 0.80, is labelled measured and is its clearance over a hepatic blood flow of 1.4 L/min, where the computed rows use 1.675 (0.67) | True as to the label. The 0.80 is Shafer's chapter's | **For Shafer**: recorded, not changed |
| E-01 | At a change of the ventilation the plot shows the new setting beside the old interval's delivered ventilation | Reproduced (8 set, 6.2 delivered) | The setting beside a row is the one that row ran at; test |
| E-02 | The time until threshold is drawn on the plot's 100 equispaced points | True of every drug's, by design (`PLOT_EQUISPACE_N`) | None |
| E-03 | `gasInspiredOn()`'s first point is 19.8% at 5,000 m | True of the value, which nothing shows: the first inspired point is drawn as the second, and the end-tidal line takes no inspired gas while nothing is breathed | None |
| E-04 | The workbook's results leave out an agent's end-tidal rows with the plasma line blank | True of every drug: the sheet is what the plot draws | None |
| F-01 | The greenhouse table in the help counts 2 L/min as the total flow: 127.7 kg for desflurane against the Visualizer's 135.9 | Reproduced | The table adds the vapour: 135.9 kg, 234 car-hours; test |
| F-02 | In a cooled patient the Visualizer's arterial oxygen trend lies above its alveolar; the 3D circuit says "holds no agent"; the lungs are labelled end-tidal | The first two true (228 against 202 mmHg at 28 °C: the arterial is the reading at 37 °C). The third is Codex's F-02 | The trend's line says "Arterial at 37 °C" when it is; the 3D circuit says it is a reservoir and what it holds. The label stays "end-tidal" (Shafer, 2026-12-02) |
| F-03 | No oxygen at a shunt of 0; a saturation band of 90 to 100; the patient without height or sex; stale example files | The first fixed in #1174. The band: true, now 95 to 100 as the plot's. The examples are GasMan-mode fixtures of the format | The band |
| G-01 | The LaTeX documents, the equations on `gas-engine.md` and `drugs/air.md` state superseded rules | Mostly fixed in #1174. Still true: the end-tidal dilution "for carbon dioxide only", compensation "not modelled", the oxygen panel's four lines, air "0 included" | Each corrected; the equations page gives the reservoir's equation; PDFs rebuilt |
| G-02 | Stale figures on six pages | The sevoflurane wash-in page's 1.18% is right (not 1.13). True: the inspired to end-tidal oxygen difference as displayed is 5.9 points, not 6.6; "while the tube is in"; ketamine's extraction ratio is 0.60; tissue:blood "unchanged" by cooling | Each corrected. `AGENTS.md`'s earlier paragraphs are a dated record and say where they are superseded |
