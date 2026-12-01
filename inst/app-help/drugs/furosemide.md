### What is plotted

The curve is the **plasma concentration** of furosemide, in mcg/mL, after an intravenous or an oral dose. There is no diuresis, sodium excretion or blood pressure: a loop diuretic acts from inside the renal tubule, so its effect follows the rate at which it reaches the urine, not its plasma concentration, and no drug in this library plots a pressure (see [the antihypertensives page](help:models/antihypertensives)).

### The model

The model is the population meta-analysis of Scott Van Wart, Susan Shoaf, Suresh Mallikaarjun and Donald Mager (*Biopharm Drug Dispos* 2014;35:119-133, doi [10.1002/bdd.1874](https://doi.org/10.1002/bdd.1874)). It pooled the individual data of six healthy men given 80 mg of Lasix with individual and mean curves digitised from the literature, intravenous and oral, 10 to 500 mg, in healthy subjects and in patients with heart failure, cirrhosis and renal impairment: 45 individuals or "meta-individuals" (a mean curve entered as one), 624 plasma concentrations and 779 urinary amounts.

It has three compartments, and because it was fitted to intravenous as well as oral data its parameters are absolute:

| | |
|---|---|
| Renal clearance | 3.97 L/h × CL<sub>CR</sub> / 102 mL/min |
| Non-renal clearance | 2.02 L/h |
| Central volume | 5.97 L |
| Peripheral volumes | 18.1 L and 3.01 L |
| Distribution clearances | 1.10 L/h and 2.55 L/h |
| Oral bioavailability | 0.591 |

At a normal creatinine clearance (102 mL/min, the study's mean) the half-lives are 0.36, 1.33 and 13.7 hours. The slow phase carries little of the area: the Lasix label's "approximately 2 hours" is the phase that dominates after a dose.

For the reference man after 40 mg orally the peak is 1.0 mcg/mL at about 1.6 hours; after 40 mg intravenously the concentration starts near 6.7 mcg/mL.

### Renal function

Renal clearance is in proportion to the Cockcroft-Gault creatinine clearance from the Patient Profile's **Serum creatinine** (the paper estimated a power of 0.977 and simplified it to 1). From the paper's abstract: 4.67, 3.11, 1.95 and 1.17 L/h at 120, 80, 50 and 30 mL/min. The non-renal 2.02 L/h, mostly glucuronidation, does not move, so total clearance falls from 6.7 to 3.2 L/h across that range and never below 2.02 L/h. **A blank creatinine field is an assumed normal value** for the patient's age and sex, so it models a patient with normal kidneys.

Age, weight, heart failure and cirrhosis were tested and none was retained. In patients with renal impairment the amount of furosemide reaching the urine, where it acts, falls with the renal clearance; the plasma curve rises.

### Why an oral dose is drawn in pulses

The source's oral input is a **Weibull** function: the gut empties as dA/dt = −(1 − e<sup>−(1.28 t)<sup>1.56</sup></sup>) A, with t in hours, a rate constant that rises from zero toward 1 per hour. This package's oral route has a constant rate constant, so each oral dose is given as 88 fractions released over the first two and a half hours, each absorbed at 1 per hour, the Weibull's own limit. Against a numerical solution of the exact published system, the plotted curve is within 0.42% of the peak at every point and within 0.01% at the peak itself, at creatinine clearances from 10 to 200 mL/min. The pulses stand in for a published curve; they describe nothing about the tablet.

Furosemide needs more pulses than hydrochlorothiazide's eight because its central volume is 6 L rather than 97, so the plasma curve follows the input closely.

### Bioavailability

The model's 0.591 is close to the label's 64% for Lasix tablets in fasted men. Furosemide's absorption is notoriously variable, between products, between patients and from day to day in one patient (one study the paper cites found a between-subject variability of 20 to 84%): the oral curve is a typical one.

### Body size

No size covariate was fitted. With [the scaling switch](help:models/fat-free-mass) on, the volumes and the non-renal and distribution clearances are scaled by fat-free mass from the 70 kg reference man, and the Cockcroft-Gault clearance is evaluated at the pharmacokinetic weight; with it off the published values stand and weight reaches the model only through Cockcroft-Gault. The source is a meta-analysis of means (mean 73.3 kg, 37.6 years, mostly men), so the parameters are not anchored at its cohort.

### Dose

Furosemide is labelled and dosed as furosemide, which is what the source dosed. Intravenous doses may be given as boluses or infusions, and oral doses once or twice daily.

### What to keep in mind

- **Premature infants** clear furosemide far more slowly than the model, which was fitted in adults: the injection label reports a median 8.9 mL/h/kg in the first month and 25.3 mL/h/kg after it, against the model's 96 mL/h/kg for the reference man. The model is not meant for them.
- **Older patients** have a lower renal clearance (label); the model carries this only through the Cockcroft-Gault creatinine clearance.
- **Protein binding** is 91-99% (label), lower in hypoalbuminaemia and the nephrotic syndrome, which the model does not represent.
- **Adherence.** The oral curve assumes every dose was taken; a patient taking furosemide at home may miss doses and reach less than it shows ([cautions](help:cautions)).
- **No band** is drawn: there is no therapeutic plasma range, and the dose is titrated to the diuresis.
