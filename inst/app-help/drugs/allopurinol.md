### What is plotted

The curve is the plasma concentration of **oxypurinol**, the active metabolite of allopurinol, in mcg/mL (the same number in mg/L). Allopurinol itself is gone within a few hours: its half-life is 1 to 2 hours (Zyloprim label). The xanthine oxidase inhibition that lowers urate over the day comes mostly from oxypurinol. There is no urate curve.

### The model

The model is the population model of Hailemichael Hishe, Sophie Stocker, Lisa Stamp, Daniel Wright and colleagues (*Clin Transl Sci* 2023;16:422-428, doi [10.1111/cts.13460](https://doi.org/10.1111/cts.13460)). It was fitted to 2841 oxypurinol concentrations from 300 adults with gout in New Zealand taking allopurinol 50 to 900 mg daily: median age 61 years, weight 102 kg, creatinine clearance 63 mL/min (4.1 to 167), nearly all men.

It is one compartment of oxypurinol, filled from the allopurinol dose at 0.993 per hour:

| | |
|---|---|
| Apparent clearance | 0.97 L/h × (creatinine clearance / 100 mL/min)<sup>0.58</sup> × (weight / 70 kg)<sup>0.34</sup> |
| Apparent volume | 49 L × weight / 70 kg |

Creatinine clearance is Cockcroft-Gault, from the Patient Profile's **Serum creatinine**, held within the range studied. A blank creatinine is an assumed normal value for the patient's age and sex, so it models normal kidneys.

For the reference man (70 kg, 35 years), 300 mg gives a peak of 5.7 mcg/mL at about 4 hours and a half-life of about 33 hours. The Zyloprim label gives about 6.5 mcg/mL at 4.5 hours and a half-life of about 15 hours in volunteers. The model's patients were older, with lower renal function, and their oxypurinol stayed longer.

### Renal function is the main covariate

Oxypurinol is cleared by the kidney, filtered and then largely reabsorbed like urate, so clearance falls with renal function. At a creatinine clearance of 30 mL/min it is half what it is at 100 mL/min. On the same dose the concentration at steady state is then about twice as high.

### How the dose becomes oxypurinol

The paper modelled oxypurinol in µmol/L and converted the allopurinol dose with a factor of 0.9, but did not print how milligrams became micromoles. stanpumpR takes the molar reading, on Steven Shafer's decision of 2026-12-01: 90% of the allopurinol molecules become oxypurinol, so each mg of allopurinol gives 0.9 × 152.11/136.11 = 1.006 mg of oxypurinol. The other reading would put the curve 12% lower. The label's peak, above, sits nearer the molar reading.

### What is not represented

- **Diuretics** lowered clearance by 21% in the source, and **Pacific Island** ancestry raised it by 25%. Neither is applied: the Patient Profile has no field for a concomitant drug, and its Race field has no Pacific Islander category. For a patient taking a diuretic, the true concentration is about a quarter higher than the curve.
- **Uricosuric drugs** such as probenecid raise oxypurinol clearance (label).
- **Allopurinol itself** is not drawn; no source read for stanpumpR fits the parent and its metabolite together.
- **Children** were not studied.
- **Adherence.** The curve assumes every dose was taken; a patient at home may take less ([cautions](help:cautions)).

### The band

No band is drawn: allopurinol is dosed to a serum urate below 6 mg/dL, not to a concentration. Lisa Stamp and colleagues found that the urate target was reached in 75% of samples when plasma oxypurinol, measured 6 to 9 hours after the dose, exceeded 100 µmol/L (15.2 mg/L) (*Clin Pharmacol Ther* 2011;90:392-398, doi [10.1038/clpt.2011.113](https://doi.org/10.1038/clpt.2011.113); abstract). That is a minimum, not a range.

### Body size

The source fitted weight on both parameters, and the model uses it as fitted. With [the scaling switch](help:models/fat-free-mass) on, weight and the Cockcroft-Gault clearance are evaluated at the pharmacokinetic weight; with it off, at total weight.
