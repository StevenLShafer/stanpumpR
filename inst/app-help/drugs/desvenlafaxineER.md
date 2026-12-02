### The model

Desvenlafaxine (Pristiq) is O-desmethylvenlafaxine, the active metabolite of venlafaxine, given as a drug of its own in extended-release tablets. This page is for the tablet. [Desvenlafaxine formed from venlafaxine](help:drugs/desvenlafaxine) has its own model, on venlafaxine's scale, and cannot be dosed.

Nichols and colleagues (2018, *Clin Pharmacol Drug Dev* 7:441-450, doi [10.1002/cpdd.419](https://doi.org/10.1002/cpdd.419)) fitted rich profiles from healthy adults and sparse samples from patients with major depressive disorder, US and Korean, 50 to 200 mg. The model has one compartment, on the apparent scale:

- apparent clearance (7.23 L/h × creatinine clearance/110 + 12.3 L/h) × (weight/70)^0.219, 16.9% lower in women;
- apparent volume 282 L × (weight/70)^0.872;
- 72.7% of each tablet absorbed at 0.486 per hour after an 11-minute lag, and the other 27.3% released at a constant rate over 25.6 hours.

Creatinine clearance is Cockcroft-Gault from the entered serum creatinine, or an assumed normal value for age and sex when the field is blank. For a 70 kg man with a creatinine clearance of 110 mL/min the clearance is 19.5 L/h at 100 mg and the half-life 10 hours (the paper's introduction gives about 11).

### What to keep in mind

- **Healthy volunteers' values.** The model also fitted patients with depression, whose apparent volume was 2.28 times larger and clearance 9% higher. Those patients gave sparse samples, and their volume would double the half-life to about 21 hours, against about 11 in the paper's introduction. Steven Shafer chose the healthy volunteers' values on 2026-12-01.
- **Dose.** The fit's small dose term (clearance × (dose/100)^0.063) is held at 50 mg, the label's usual dose; at 400 mg clearance would be 14% higher.
- **Liver.** Hepatic impairment and the liver tests the fit read are held at normal. The label caps the dose at 100 mg a day in moderate to severe impairment (Child-Pugh 7 to 15).
- **Kidneys.** About two fifths of the clearance is renal, so the curve rises as creatinine clearance falls. The label limits the dose to 50 mg a day below 50 mL/min and to 25 mg a day or 50 mg every other day below 30.
- **Adherence.** The curve assumes every dose was taken as entered; a patient at home may take less ([cautions](help:cautions)).

### Band

The shaded band is the AGNP consensus range for desvenlafaxine, 85 to 380 ng/mL in serum 24 hours after a dose (Hart 2026, Table 5, doi [10.1055/a-2860-7861](https://doi.org/10.1055/a-2860-7861)), the same range drawn on the metabolite. It comes from O-desmethylvenlafaxine measured in patients taking venlafaxine (Lense 2024, doi [10.1007/s00213-023-06484-7](https://doi.org/10.1007/s00213-023-06484-7)), not from patients taking the tablet. With the healthy volunteers' values, `50 mg PO qd` in a 70 kg man settles at a trough of about 67 ng/mL, below the band's floor, and 100 mg at about 134 ng/mL, within it.

### Product and doses

Pristiq and generic extended-release tablets, 25, 50 and 100 mg of desvenlafaxine (as the succinate), `mg PO` and `mg PO qd`. The usual dose is `50 mg PO qd`.
