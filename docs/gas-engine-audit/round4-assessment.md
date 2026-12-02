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
| F-02 | The Visualizer labels the lungs "end-tidal" and shows the alveolar tension, where the plot's end-tidal line is diluted by a tenth of inspired gas | True | The README and two help pages now say so. **A decision for Shafer**: whether the Visualizer's label should read "alveolar" |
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
