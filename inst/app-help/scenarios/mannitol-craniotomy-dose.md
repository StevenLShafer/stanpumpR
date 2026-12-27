## What to look for

A 50-year-old, 70 kg man having a craniotomy is given **mannitol 1 g/kg over 30 minutes**: 70 g, 350 mL of the 20% solution. The dose table holds it as one row, 1 in **g/kg over 30 min** at time 0. His serum osmolality before mannitol was 290 mOsm/kg, which is entered as the **Baseline serum osmolality** in the Patient Profile. The *Time units* are hours and the plot runs for eight.

- The curve is **the serum osmolality mannitol alone is predicted to produce**, not a drug concentration. It rises through the infusion to **304 mOsm/kg** at 30 minutes, **14 above the baseline**. The plasma mannitol under that peak is 26 mmol/L (about 470 mg/dL).
- **The peak is brief.** Half of the rise is gone by 79 minutes, 49 minutes after the infusion ends. Two hours after the start the osmolality is 5.5 mOsm/kg above the baseline, at four hours 3.7, and at eight hours 2.0.
- The fall has **two parts**. The fast early part is mannitol leaving the plasma for the rest of the extracellular fluid. The slow part is the kidney, with a half-life of 4.4 hours in this patient. The first sets how brief the peak is, and the second how long the tail lasts.
- The shaded band, 300 to 320 mOsm/kg, is the range usually quoted for sustained osmotherapy. It is not a target for a single dose. This dose is inside it only from 19 to 46 minutes.
- There is **no effect-site line**. The model predicts the osmolality of plasma. How much water leaves the brain for a given gradient, and how soon, is not modelled.

## Try next

- **Change the dose.** With **0.5** g/kg the peak is 297 mOsm/kg, 7.1 above the baseline. With **0.25**, the dose in the US label, it is 293.6, 3.6 above. The model is linear, so at every time the rise is in proportion to the dose. With **1.5** it is 311, 21 above.
- **Give it faster.** Clear the row and enter the dose as a rate: **4** in g/kg/hr at time 0 and **0** in g/kg/hr at 0.25 hours. That is the same 1 g/kg over 15 minutes. The peak is higher and earlier, **307.5** at 15 minutes, 17.5 above the baseline. By 30 minutes it has fallen to 301.0, below the 304.2 the 30-minute infusion has just reached, and from one hour on the two curves are within 1 mOsm/kg of each other (297.8 and 298.5).
- **Give it slower.** Enter **1** in g/kg/hr at time 0 and **0** at 1 hour: 1 g/kg over an hour. The peak is 301.4 at 60 minutes, 11.4 above the baseline. The rate of infusion moves the height and the time of the peak. After the first hour or two only the dose matters.
- **Add a second dose.** Add a row with **0.5** in g/kg over 30 min at 3 hours. It starts from 294.4, not from 290, and peaks at 301.1: 11.1 above the baseline, where 0.5 g/kg alone gave 7.1. What is left of the first dose and the second add.
- **Change the Baseline serum osmolality** to 280. The whole curve moves down by 10 (the peak is 294.2) and nothing else changes. Enter the patient's own measured value.
- A patient whose kidneys clear mannitol slowly keeps the tail of each dose much longer. That is [Mannitol with reduced renal function](help:scenarios/mannitol-reduced-renal-function).

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol): the three-compartment model of Kaneda and colleagues (*J Clin Pharmacol* 2010;50:536-543), fitted in 22 adults having elective craniotomy who were given 0.5 or 1.0 g/kg over 15 minutes.
- **A measured comparison.** Rudehill and colleagues (*J Neurosurg Anesthesiol* 1993;5:4-12) gave this dose, 1 g/kg over 30 minutes, to fifteen patients having a tumor removed, and measured a rise in osmolality from 292 to 310 mOsm/kg at the end of the infusion, 18. The model gives 14 for this 70 kg man and more for a smaller patient (16.5 for a 60 kg woman). Rudehill's paper does not report the patients' weights.
- **What Rudehill measured beside it.** The osmolality of the cerebrospinal fluid hardly changed, so the gradient between blood and cerebrospinal fluid was about 10 mOsm/kg and lasted about 30 minutes. In the five patients with a pressure measurement the intracranial pressure fell from 11 to 4 mm Hg at 45 minutes. None of that is predicted here; it is what the brief peak on this plot stood for in those patients.
- **The osmolality is 0.555 times the plasma mannitol**, not equal to it. Mannitol draws water out of cells, and that water dilutes the sodium: in Rudehill's patients it fell from 138 to 129 mmol/L at the end of the infusion. The factor comes from those patients and fits the first hour best.
- **Clearance was dose-dependent in Kaneda's patients**: lower after 0.5 g/kg than after 1.0. The library uses the 1.0 g/kg group's clearance for every dose, because it is the one that reproduces Rudehill's eight-hour concentration. For a dose of 0.5 g/kg or less, the tail of the curve may therefore be a little too low.
- The model predicts neither intracranial pressure nor brain bulk. Mannitol is titrated to those, which are observed, not to a predicted osmolality.
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
