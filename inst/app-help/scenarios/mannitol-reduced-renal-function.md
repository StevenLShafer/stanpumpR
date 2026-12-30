## What to look for

A 72-year-old, 60 kg woman with raised intracranial pressure and a **serum creatinine of 2.0 mg/dL** is given **mannitol 0.5 g/kg over 30 minutes every 6 hours**, 30 g a dose. The dose table holds it as one row, 0.5 in **g/kg over 30 min qid**. The creatinine is entered in the **Serum creatinine** field of the Patient Profile, and her osmolality before mannitol, 290 mOsm/kg, as the **Baseline serum osmolality**. The *Time units* are days and the plot runs for three.

- With her creatinine entered, the model clears mannitol at **15 mL/min**, with a terminal half-life of **14 hours**. Six hours is less than half of one half-life, so each dose arrives with most of the last one still there.
- **The first peak hardly notices.** After the first dose the osmolality peaks at 299.1 with her creatinine and at 298.7 with a normal one. Renal function shows in what is left afterwards: just before the second dose she is 3.7 above her baseline where normal kidneys would leave 2.2.
- **The troughs climb.** The osmolality mannitol leaves just before each dose is 3.7 mOsm/kg above her baseline at 6 hours, 6.4 at 12, **9.9 at 24 hours**, 12.8 at 48 and **13.7 at 72**, and it is still rising slowly. The plasma mannitol at that last trough is 25 mmol/L (about 450 mg/dL).
- **The peaks climb with them**: 299 mOsm/kg after the first dose, 309 after the dose at 24 hours and 312 by the third day. Each dose adds the same 9 mOsm/kg. What grows is what the earlier doses left behind.
- **Clear the Serum creatinine field** to see the same patient with a creatinine normal for her age and sex. The model then clears mannitol at 38 mL/min, with a half-life of 5.8 hours. The troughs level off within a day at **4.3** above her baseline and the peaks at 303. The regimen that settles with normal kidneys accumulates with hers. Enter 2.0 again.

## Try next

Change the row and read the trough before the dose at 72 hours, and the last peak before it.

| Regimen | Units, dose | g/kg a day | Trough at 72 hours, above baseline | Last peak |
|---|---|---|---|---|
| 0.5 g/kg every 6 hours (as loaded) | g/kg over 30 min qid, 0.5 | 2.0 | 13.7 | 312.3 |
| 0.5 g/kg every 8 hours | g/kg over 30 min tid, 0.5 | 1.5 | 9.8 | 308.4 |
| 0.25 g/kg every 6 hours | g/kg over 30 min qid, 0.25 | 1.0 | 6.9 | 301.2 |
| 0.25 g/kg every 8 hours | g/kg over 30 min tid, 0.25 | 0.75 | 4.9 | 299.2 |

- **What accumulates follows the grams per day.** In all four rows the trough is between 6.5 and 6.9 mOsm/kg for each gram per kilogram a day. With a half-life of 14 hours, an interval of 6 or 8 hours only divides the daily dose into smaller or larger steps. Her clearance and the daily dose set the level.
- **Change the regimen after a day.** Put 0.5 in g/kg over 30 min qid back, and add a second row at 1 day: **0.25** in **g/kg over 30 min tid**. The new schedule replaces the first from its own time. The trough is 9.9 above her baseline before the dose at 24 hours, 6.5 at 48 hours and 5.4 at 72.
- **Change the creatinine.** At 1.5 mg/dL the trough at 72 hours on the loaded regimen is 9.9 above her baseline, and at 3.0 mg/dL it is 20.5.
- The model predicts her clearance from the creatinine. A measured **osmolar gap** shows what it actually is: [Mannitol: accumulation seen in the osmolar gap](help:scenarios/mannitol-osmolar-gap).

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda and colleagues, *J Clin Pharmacol* 2010;50:536-543), three compartments.
- **The renal scaling is stanpumpR's assumption, not Kaneda's finding.** Kaneda's patients had a normal serum creatinine, and the published model has no renal covariate. Mannitol is cleared by glomerular filtration, so stanpumpR scales its clearance in proportion to the Cockcroft-Gault creatinine clearance, here 20 mL/min computed on the fat-free-mass weight. One check is the US label's half-life of about 36 hours in renal failure: the model gives 33 hours at a tenth of normal renal function.
- A creatinine clearance calculated from one serum creatinine assumes the creatinine is **steady**. While renal function is changing it lags behind. For that case see [Mannitol when the kidneys fail during the course](help:scenarios/mannitol-kidney-injury).
- The label's dose for raised intracranial pressure is 0.25 g/kg over 30 minutes, "which may be repeated every six to eight hours", the last two rows of the table. It warns that mannitol accumulates when renal excretion is insufficient, and that mannitol should be stopped if renal function worsens.
- **The hazard here is an osmolality that stays high, not the peak.** The label warns of confusion, lethargy and coma with high serum mannitol concentrations and hyperosmolarity, "in particular in the presence of impaired renal function", and of fluid and electrolyte imbalances that "may be severe and potentially fatal": hyponatremia or hypernatremia, and a low or a high potassium. It asks for the serum osmolarity, the electrolytes and the renal function to be monitored during and after mannitol.
- The model predicts neither the sodium nor the intracranial pressure. The osmolality a laboratory measures in such a patient also moves with her sodium, which this curve leaves out.
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation, and mannitol is titrated to the intracranial pressure, which is measured.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
