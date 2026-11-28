---
file: NJ_perioperativecpd-circle-system_2022.pdf
pmid: none
doi: none
citation: "perioperativeCPD team. Understanding the circle system (continuing professional development module). perioperativeCPD.com, 2022; CC BY-NC-SA 4.0."
kind: other
drugs: []
source_read: "text layer, all 12 pages; page 10 (fresh-gas-flow table and re-breathing figure) rendered and read as an image"
digest_by: Claude (unattended digest_run.py), 2026-11-27
checked_against: stanpumpR master e484ebda
verification: not-applicable
---

# perioperativeCPD 2022: understanding the circle system

## Study
Not a study: an educational module (12 pages) describing anaesthesia circle breathing systems: components, spontaneous and mechanical ventilation, soda lime, practical low-flow use, vaporiser position. Cites textbooks and Herbert and Magee, BJA Education 2017;17:301-305. Author states it is not a policy or guideline. No PK of any drug.

## Model and parameters
No pharmacokinetic model. Numbers stated (facts, typical, not measured here):
- Circle system internal volume 3-5 L (reservoir bag/bellows and absorber most of it); 22 mm adult tubing 400-500 mL per metre, over 1.5 L in a circuit.
- Resting adult O2 consumption about 250-300 mL/min (about 25 mL per breath at 12 breaths/min); less than 5% of volatile agent taken up per breath.
- Lowering FGF from 3 to 1 L/min saves about 50% of volatile agent.
- Wash-in: FGF 4-6 L/min for the first 10-15 min; equilibrium after 5-10 min; below 1000 mL/min inspired O2 and agent can drift below the FGF setting.
- Table (page 10, rendered; the text layer scrambles the rows): FGF 5 L/min gives 2000 mL/min O2 at 40% O2; 1 L/min gives 400; 500 mL/min gives 200 mL/min O2, needing more than 50% O2; 400 mL/min gives 160, more than 65%; 300 mL/min gives 120, more than 85% (to replace 250 mL/min consumed; no leaks).
- Figure page 10: re-breathing falls as FGF rises (read approximately: about 75% at the left-most point, about 55% at 5.5-6 L/min, about 35% at 5, about 18% at 3, about 5% at 1 L/min; graph values, not a table).
- Absorber life can be 4-5 h at low flow; APL opening pressure 1 cm H2O, safety limit 60-70 cm H2O.

```yaml
parameters: []   # educational text; no drug PK parameters
```

## Pharmacodynamics and end points
None. No ke0, MEAC, potency ratios; no drug concentration data. Not an opioid paper.

## Covariates
None.

## Caveats
Secondary educational material, no citations in-line for the numbers, approximate values ("approx."), not peer reviewed.

## Used by stanpumpR
Nothing: the context file records no locations and the file is not cited in the repo.

## Verification against stanpumpR
Not applicable: no repo location cites it. For a future reader, the repo's gas engine (`R/gasProperties.R`, `R/advanceClosedFormGas.R`, `inst/app-help/models/gas-engine.md`) deals with the same physics (circuit volume, fresh gas flow, rebreathing); I did not compare its circuit volume or O2-consumption values with this module's, so no claim is made either way.
