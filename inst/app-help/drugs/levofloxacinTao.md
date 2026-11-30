### The model

Tao and colleagues (2026, *Antimicrob Agents Chemother* 70:e01853-25) studied 191 Chinese children aged 0.16 to 16 years (mean 7 years, 24 kg) treated with intravenous levofloxacin for severe refractory *Mycoplasma pneumoniae* pneumonia, using 293 samples left over from routine care. The model has two compartments:

- CL = 6.85 L/h × (weight/24.05)^1.11 × (serum creatinine/31.77 µmol/L)^−0.20
- V1 = 25.04 L × (weight/24.05)^1.83
- Q = 1.20 L/h and V2 = 5.28 L

The creatinine is the child's own. A blank serum creatinine is taken as normal for the child's age and sex. Age did not enter the model beyond weight, and only seven of the children were under 2.

### When stanpumpR uses it

This is one of [two levofloxacin models](help:drugs/levofloxacin). stanpumpR uses it for children up to 16 years.

### Choices stanpumpR made

The paper gives Q and V2 no size term. stanpumpR scales them by fat-free mass about the study's typical child (24 kg, 7 years, taking the heights of Chinese 7-year-olds, 125 to 127 cm, since the paper prints none), so a child like the study's gets the published values. With **Adjust weight to fat-free mass** unticked, they are the published values for every child.

### Target exposure

Children whose daily area under the curve reached 30.74 mg·h/L at steady state finished treatment sooner. The authors found the guideline's 8 to 10 mg/kg once a day too little for children of 5 and over, and suggest 11 mg/kg once a day.
