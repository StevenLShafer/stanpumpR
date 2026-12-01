### The model

Oseltamivir (Tamiflu) is a prodrug. Esterases, mostly in the liver, convert it to [oseltamivir carboxylate](help:drugs/oseltamivirCarboxylate), the active neuraminidase inhibitor, which is drawn on its own panel. Less than 5% of a dose reaches the circulation as oseltamivir.

The model comes from Kamal and colleagues (*Antimicrob Agents Chemother* 2013, doi 10.1128/AAC.02438-12). They pooled 13 Roche studies: 390 subjects, healthy or with influenza, aged 1 to 78 years (median 21) and weighing 8 to 115 kg. The model has two compartments for oseltamivir and one for the carboxylate, and every parameter is apparent (oral data only):

- **Oseltamivir:** clearance 519 L/h at 70 kg, all of it forming the carboxylate. Central volume 421 L, peripheral volume 2800 L, intercompartmental clearance 120 L/h, absorption 0.775 per hour.
- **Oseltamivir carboxylate:** clearance 20.7 L/h, volume 238 L, at 70 kg, 21 years and a creatinine clearance of 95 mL/min/1.73 m² (see its page).

The model was fitted in mass: each mg of oseltamivir cleared becomes one mg of carboxylate. The difference in molecular weight, and the fraction converted, are inside the carboxylate's apparent parameters.

The curves are plasma oseltamivir and oseltamivir carboxylate, in ng/mL.

### Covariates

- **Weight:** oseltamivir's clearance goes as (weight/70)^0.838.
- **Other parameters:** the carboxylate's covariates (weight, renal function and age) are on [its page](help:drugs/oseltamivirCarboxylate).

When [the scaling switch](help:models/fat-free-mass) is on, weight is read with the patient's fat-free mass. Oseltamivir's volumes and intercompartmental clearance have no size term in the source, so they scale by fat-free mass. They are anchored at the reference man, because Kamal's cohort mixed children and adults and printed no heights.

The model has no subjects under 1 year. The label doses Tamiflu from 2 weeks of age, so in infants the curve is an extrapolation.

### Checks

These checks are for a 70-kg, 21-year-old man with a serum creatinine of 0.9 mg/dL, taking 75 mg twice daily, with [the scaling switch](help:models/fat-free-mass) off:

| Steady state | This model | Tamiflu label |
|---|---|---|
| Carboxylate peak (ng/mL) | about 340 | 348 (Table 6, 20 healthy adults) |
| Carboxylate AUC over 12 h (ng·h/mL) | about 3300 | 2719 (Table 6); 2806 simulated at a creatinine clearance of 90-140 (Table 7) |
| Oseltamivir peak (ng/mL) | about 47 | 65 |
| Oseltamivir AUC over 12 h (ng·h/mL) | about 144 | 112 |

The carboxylate's exposure runs about a fifth above the label's. The label says at least 75% of a dose reaches the circulation as carboxylate, and that its renal clearance is 18.8 L/h. Together these allow an apparent clearance of up to about 25 L/h, which is above Kamal's 20.7.

### Dose

The label's treatment dose for adults and for children of 13 years or more is 75 mg twice daily for 5 days. Children from 1 to 12 years are dosed by weight (30 to 75 mg), and infants from 2 weeks at 3 mg/kg. The dose is reduced when the creatinine clearance is 60 mL/min or less.

Enter a course as `75 mg PO bid` at time 0 and `0 mg PO bid` at 120 hours; without the 0 the schedule continues to the end of the plot.

The curve assumes every dose was taken. A patient at home who misses doses will have lower concentrations than the plot shows ([cautions](help:cautions)).

### What is not plotted

No band is drawn: no plasma concentration target is established for oseltamivir carboxylate.
