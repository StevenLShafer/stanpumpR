### The model

Mannitol's kinetics are from Kaneda and colleagues (*J Clin Pharmacol* 2010;50:536-543). They gave 0.5 or 1.0 g/kg over 15 minutes to 22 adults having elective craniotomy, and fitted a **three-compartment** model, the only population model of therapeutic intravenous mannitol in adults. Clearance in that study depended on the dose: 0.04 L/min in the 0.5 g/kg group and 0.07 L/min in the 1.0 g/kg group. The library uses the 1.0 g/kg group's, because it is the one that reproduces the eight-hour concentration of an independent 1 g/kg study (Rudehill and colleagues, *J Neurosurg Anesthesiol* 1993;5:4-12). With 0.04 the predicted eight-hour level is twice the one observed. That clearance belongs to Kaneda's own patients, who were older and mostly women, so a 70 kg, 35-year-old man's is higher: 0.086 L/min (see *Covariates*).

### What is plotted: serum osmolality

Mannitol is not shown as a drug concentration. The plot shows the **serum osmolality** it is predicted to produce:

osmolality = baseline + 0.555 × plasma mannitol (mOsm/L)

The baseline is the **Baseline serum osmolality** field in the Patient Profile, 280 mOsm/kg by default. Enter the patient's measured value. One gram of mannitol is 5.49 mOsm.

Hovering over the curve reads the osmolality at that time to a tenth of a mOsm/kg, so a peak of 316 reads 316 and not 320. Other drugs' panels read two significant figures, which for an osmolality would be the nearest 10 mOsm/kg.

The factor 0.555 is less than 1 because mannitol stays in the extracellular fluid and draws water out of cells. That water dilutes sodium, so the measured osmolality rises by only about half the mannitol concentration. The osmolal gap still equals the mannitol concentration. Rudehill measured both in the same patients: plasma mannitol peaked at 32.4 mOsm/L while osmolality rose from 292 to 310 mOsm/kg. Treating mannitol as an ideal solute (factor 1) would overpredict the peak rise by about 80%.

### Measured levels: the osmolar gap

In the [Therapeutic Drug Monitoring](help:models/bayesian) panel a level of mannitol is its **osmolar gap**, not the osmolality this panel plots:

gap = measured osmolality − (2 × sodium + glucose/18 + BUN/2.8)

Most of the rise in osmolality during osmotherapy is sodium, not mannitol: in neuro-intensive-care patients on about 1 g/kg every 2 to 8 hours the trough osmolality was 15 mOsm/kg above its baseline and the trough gap 2 above its own (García-Morales and colleagues, *Crit Care Med* 2004;32:986-991). The gap is drawn on a panel of its own under this one, with the measured gaps as points, and the update estimates the patient's own gap without mannitol beside the clearance and the volume. Enter a gap measured before the first dose when there is one. [Mannitol: monitoring by the osmolar gap](help:models/osmolar-gap) has the method, its limits and the solutes that raise the gap besides mannitol. The same patients are an independent check of the 0.555 factor above: from trough to peak their osmolality rose 11 mOsm/kg and their gap 20, a ratio of 0.55.

### Dosing

Mannitol is given only by infusion, as it is in practice: a 20% solution is run in over 15 to 60 minutes, never pushed. The library offers no instantaneous bolus. A dose is entered in one of these ways.

- **As a dose over 30 or 15 minutes**: **g over 30 min** or **g/kg over 30 min**, and the same **over 15 min**. One row is one dose: for 1 g/kg over 30 minutes, enter 1 in g/kg over 30 min at the time it starts. Thirty minutes is the label's own figure (0.25 g/kg "as an intravenous infusion over 30 minutes which may be repeated every six to eight hours") and the length Rudehill's study used. Fifteen minutes is the length the patients of Kaneda's study, the source of the model, were given. [Mannitol over 15 minutes](help:scenarios/mannitol-fifteen-minutes) compares the two.
- **Repeated**: either of those units followed by **tid** (every 8 hours), **qid** (every 6 hours) or **q4h**. One row then gives the dose at its time and repeats it to the end of the plot. To stop it, enter a dose of 0 in the same unit at the time it should stop. Eight doses of 1 g/kg every 6 hours are two rows: 1 in g/kg over 30 min qid at time 0, and 0 in g/kg over 30 min qid at 48 hours. A 0 placed while a dose is being given stops that dose there as well, so that only the part given by then is delivered: at 15 minutes into a 30-minute dose of 1 g/kg, half of it. The **Stop** button of the plot's dose dialog writes that same 0 at the time clicked, and says when it will end the dose being given. To let a dose finish and cancel only the later ones, put the 0 at any time after the dose has ended.
- **As a dose over 5 minutes**: **g over 5 min** or **g/kg over 5 min**, one dose, with no repeated form. This is a bolus. It is in the library to show what giving mannitol fast does, not as a way to give it: [Mannitol as a bolus](help:scenarios/mannitol-bolus). The model was fitted to 15-minute infusions, so the first minutes of a 5-minute curve are its extrapolation. Five minutes is the fastest dose offered.
- **As a rate**: **g/hr** or **g/kg/hr**, for a dose over any other length or a continuous infusion. The rate runs until the next rate row, so it is stopped with a rate of zero: for 1 g/kg over 20 minutes, enter 3 g/kg/hr at the start time and 0 g/kg/hr 20 minutes later.

A dose over 30, 15 or 5 minutes is drawn exactly as the rate and its zero would be. Do not run a continuous rate beside such doses: one rate is in force at a time, so the end of a dose also ends the continuous rate.

### Covariates

The published means describe Kaneda's patients (two dose groups of 79 and 93 kg, mostly women), so with *Adjust weight to fat-free mass* on a patient like them receives them and everyone else is scaled from there; the 70 kg reference man's volumes come out about 4% above the published ones. The second volume has its own anchor: Kaneda's 8.86 L belongs to his typical 87 kg patient, whose fat-free mass (52.7 kg) was a little below the reference man's (54.5 kg), so it is 9.16 L for the reference man before scaling. The volumes and distribution clearances are scaled to fat-free mass; elimination clearance follows creatinine clearance instead (see *Where to be careful*), and is anchored at Kaneda's patients in the same way. His 1.0 g/kg group (93 kg, 168 cm, 56 years, creatinine 0.8 mg/dL, nine of the twelve women) cleared mannitol at 0.068 L/min. A patient with their creatinine clearance, which stanpumpR computes on the fat-free-mass weight as 90 mL/min, receives that, and the 70 kg, 35-year-old reference man, at 113 mL/min, receives 0.086 L/min. Until 26 December 2026 Kaneda's 0.07 was given to the reference man instead, which gave Kaneda's own patients 81% of the clearance measured in them. With *Adjust weight to fat-free mass* off the volumes and distribution clearances are used unscaled, creatinine clearance is computed from total body weight, and the clearance is the published 0.07 L/min at the reference man's creatinine clearance, as before. Kaneda found that weight-based dosing gave higher than expected concentrations in obese patients, which is consistent with this scaling. The baseline osmolality affects nothing but the starting point of the curve; the lower baseline of late pregnancy (about 10 mOsm/kg) is set through this field, not by **Pregnant**.

### Effect site

There is none. The reduction in brain water follows the gradient between plasma and brain osmolality, not an effect-site concentration, and no ke0 has been published. Only the plasma line is drawn.

### Typical concentrations

The shaded band is 300 to 320 mOsm/kg, the usual target range during osmotherapy, with 320 the conventional ceiling. The y-axis of this panel starts just below the baseline instead of at zero.

### Where to be careful

Mannitol is cleared by glomerular filtration, so clearance is scaled by the patient's Cockcroft-Gault creatinine clearance, relative to that of Kaneda's own patients (see *Covariates*). Enter the **Serum creatinine** in the Patient Profile: left blank, it is assumed normal for the patient's age and sex (a child's is read on the adult scale; see [Renal function](help:models/covariates)), and in renal impairment the predicted osmolality would then fall far too fast. This renal scaling is stanpumpR's assumption; Kaneda's model has no renal covariate. The **Renal function** slider of the [Physiology](help:models/physiology) panel moves all of the clearance too, as the creatinine does (80% of it until 26 December 2026, which was the label's urinary recovery in three hours and not a route): at a tenth of normal renal function the terminal half-life is 33 hours, where the label reports about 36 in renal failure. The model's terminal half-life with normal kidneys (3.8 hours in the reference man) is longer than the 1.2 to 2.4 hours other studies report. The reference man's clearance, 86 mL/min, is beside Rudehill's 87 and the label's 87 to 109 in subjects with normal renal function; an older or smaller patient's is lower. Against concentrations measured in intensive care: for about 1 g/kg every 8, 6 or 4 hours the model predicts steady-state troughs of 3.6, 6.0 and 11 mmol/L in the reference man, where the 19 lowest of García-Morales' 57 measured concentrations averaged about 4; the paper reports neither weights nor each patient's interval, so that is a range and not a check of a value. The 0.555 factor comes from one study and fits the first hour best: as cells equilibrate the rise shrinks, and the osmotic diuresis concentrates the plasma. Neither intracranial pressure nor serum sodium is predicted. Infants mature their GFR over the first years of life, which is not modelled. The full validation is in `docs/mannitol.md`.
