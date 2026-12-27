## What to look for

A 45-year-old, 80 kg man with a severe head injury is given **mannitol 1 g/kg over 30 minutes every 6 hours**, eight doses over two days. It is the patient and the regimen of [Mannitol: accumulation seen in the osmolar gap](help:scenarios/mannitol-osmolar-gap), with a different result. His chemistry is drawn before the first dose and then every 12 hours, each time just before a dose:

| Sample | Sodium, mmol/L | Glucose, mg/dL | BUN, mg/dL | Calculated osmolarity | Measured osmolality | Osmolar gap |
|---|---|---|---|---|---|---|
| Before the first dose | 140 | 108 | 14 | 291 | 295 | 4 |
| 12 hours | 142 | 126 | 14 | 296 | 308 | 12 |
| 24 hours | 145 | 126 | 14 | 302 | 317 | 15 |
| 36 hours | 147 | 108 | 14 | 305 | 315 | 10 |
| 48 hours | 148 | 108 | 14 | 307 | 322 | 15 |

The calculated osmolarity is 2 × sodium + glucose/18 + BUN/2.8, and the gap is the measured osmolality less that. The scenario puts the five **gaps** into the **Therapeutic Drug Monitoring** panel in the left sidebar, and the first measured osmolality, 295, into the **Baseline serum osmolality** of the Patient Profile.

- **The measured osmolality has risen 27 mOsm/kg and passed 320**, the conventional ceiling. Read alone, it says mannitol should be held.
- **The gap has not followed it.** The four troughs are 12, 15, 10 and 15, with no trend. On the lower panel, *mannitol osmolar gap*, the points lie along a line that levels off within a day.
- The [Bayesian update](help:models/bayesian) reads the gaps as a clearance **1.05 times** the model's and a volume 0.98 times, with this patient's own gap without mannitol about **7** mOsm/kg. The patient's line and the model's lighter line nearly coincide: troughs of 13.6 and 14.3. A day after the last dose the gap is back at his own.
- **Where the 27 went.** His sodium rose by 8 mmol/L, which is 16 mOsm/kg of calculated osmolarity (291 to 307). The gap rose by 11. The fit puts about 7 of that on mannitol, a trough concentration of 6.7 mmol/L, and the rest on the scatter of single gaps: the first, 4, was below his own 7, and the last, 15, is above the line.
- On the upper panel, the osmolality **mannitol alone** produces is 298.7 mOsm/kg at the 48-hour trough, 3.7 above his baseline. The other 23 of the measured 322 are not on this plot. The model does not predict the sodium.
- So mannitol is being cleared between doses. What has changed is his water and sodium, which is a different problem with a different treatment.

## Try next

- **Load the other patient**: [Mannitol: accumulation seen in the osmolar gap](scenario:mannitol-osmolar-gap). The doses are the same. His trough gaps climb from 20 to 49, and the fit reads a clearance 0.41 times the model's.
- **Make these gaps climb.** Change the last three to **22**, **28** and **35**. The fitted clearance falls to 0.60 times the model's and the half-life is 8.0 hours where the model's is 4.2. The patient's line parts from the model's, reaching a trough of 25.6 at 48 hours where the model has 16.1.
- **Change only the last gap** to 35, leaving 15 and 10 before it. The clearance moves to 0.84 times the model's. One high gap is weak evidence; a run of them is not.
- **Type the osmolality instead of the gap**: 322 in place of the last 15. It is not used and not drawn, and a note under the table says a level of mannitol is its osmolar gap. The fit is made on the other four.
- **Clear the first row**, the gap of 4 from before any mannitol. The fit has to find his own gap from the troughs alone: it moves to 7.8, and the clearance to 1.10 times the model's.

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda 2010). [Mannitol: monitoring by the osmolar gap](help:models/osmolar-gap) has the method: the formula, the patient's own gap, the error of one measurement, and the solutes other than mannitol that raise the gap.
- This is what the measurements in neurological intensive care show. In ten patients given about 1 g/kg every 2 to 8 hours, the trough osmolality was 313 mOsm/kg against 298 before mannitol, while the trough gap was 13 against 11 (García-Morales and colleagues, *Crit Care Med* 2004;32:986-991). The 2020 Neurocritical Care Society guideline suggests the osmolar gap in preference to an osmolality threshold (Cook and colleagues, *Neurocrit Care* 2020;32:647-666).
- The numbers here were made up for teaching. The gaps were generated from this model at 1.1 times its clearance, with a patient's own gap of 8 mOsm/kg and an error of 4, and rounded. The sodium, glucose and urea nitrogen were then written so that each measured osmolality less the calculated one is the gap.
- stanpumpR draws no threshold on the gap, because none has been validated.
- A steady gap says that mannitol is being cleared. It says nothing about the intracranial pressure, which is measured and is what mannitol is titrated to, and nothing about whether a sodium of 148 mmol/L is wanted.
- This is a research and teaching model, and so is its update: a predicted gap is **not** a dose recommendation.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
