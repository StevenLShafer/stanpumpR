### The model

The model comes from Valade and colleagues (*Br J Clin Pharmacol* 2014;78:1378-1386, doi 10.1111/bcp.12457). They studied 179 women with HIV, 103 not pregnant and 83 pregnant: 148 from therapeutic drug monitoring in Paris on 200 mg once daily, and 31 given one 400 mg dose at the start of labour. The women were 16 to 72 years old (median 35) and weighed 37 to 130 kg (median 69).

The model has two compartments and first-order absorption, with apparent (oral) parameters:

- **Absorption:** ka 0.616 /h.
- **Central volume:** Vc/F 100 L.
- **Distribution:** Q/F 5.89 L/h to a peripheral Vp/F of 76.1 L.
- **Clearance:** CL/F 22.3 L/h × (creatinine clearance / 135 mL/min)<sup>0.33</sup>, with Cockcroft-Gault creatinine clearance.

The curve is total emtricitabine in plasma; less than 4% is bound to protein.

### Renal function: the label below 140 mL/min

Few of Valade's women had impaired renal function, and her power of 0.33 is much shallower than the clearances the Emtriva label measured in renal impairment (Table 7, adults given one 200 mg capsule):

| Creatinine clearance (mL/min) | 107 | 60 | 41 | 23 |
|---|---|---|---|---|
| Label CL/F (L/h) | 18.1 | 10.1 | 8.3 | 5.9 |
| Valade's term (L/h) | 20.7 | 17.0 | 15.0 | 12.4 |

Below 60 mL/min Valade's term gives 1.7 to 2.1 times the measured clearance, and a patient given the label's reduced doses would look underdosed. Emtricitabine is cleared by filtration and by tubular secretion, so its clearance falls faster than the power term allows.

So stanpumpR uses a straight line through the label's four groups below 140 mL/min: CL/F = 2.228 + 0.1453 × creatinine clearance, in L/h. The line is within 8% of every group. Above 140 mL/min, where the line meets Valade's curve, the model uses Valade's term, which describes the high clearances of pregnancy. Steven L. Shafer chose this on 29 November 2026, with both curves in front of him.

The serum creatinine is the Patient Profile's. If it is blank, a normal value for age and sex is assumed (0.9 mg/dL for men, 0.8 mg/dL for women, from 18 years).

### Body size

The clearance carries the patient's weight through Cockcroft-Gault, at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. The volumes and Q have no size term in the source, so they are scaled by fat-free mass from Valade's typical woman (69 kg, 35 years). The paper prints no height, so the woman's height is the mean French adult height for women born in 1979 (NCD Risk Factor Collaboration, *eLife* 2016), less the small loss with age: 164.0 cm. A patient like her receives the published volumes and intercompartmental clearance; her clearance still comes from Cockcroft-Gault at her pharmacokinetic weight.

### Checks

Valade reports a geometric-mean AUC over 24 hours after 200 mg of 9.77 mg·h/L in non-pregnant women (median creatinine clearance 106 mL/min) and 8.30 in pregnant women (160). At those clearances this model gives 11.3 and 8.5. The first is 16% above because the label's line lies below Valade's curve there.

The label reports an AUC over 24 hours of 10.0 mcg·h/mL at steady state in 20 adults on 200 mg capsules. This model gives 10.7 for a 70 kg, 35-year-old man and 13.1 for a woman of the same size.

### Dose

The adult dose is one 200 mg capsule, or 240 mg of the oral solution, once daily. The solution's bioavailability is about 80% of the capsule's, which is why its dose is larger. The model is the capsule's, so enter a dose of solution as the capsule dose it equals (240 mg of solution as 192 mg). In renal impairment the label lengthens the capsule's interval: 200 mg every 48 hours at a creatinine clearance of 30 to 49 mL/min, every 72 hours at 15 to 29, and every 96 hours below 15 or on dialysis. The oral solution is still given daily, at a smaller dose: 120 mg, 80 mg and 60 mg.

### A curve assumes every dose was taken

Emtricitabine is taken at home every day, and patients miss doses: see [A curve assumes the drug was taken](help:cautions).

### Children

The model is an adult one, and it reads high in children. The label gives an AUC of 9.0 mcg·h/mL in children of 2 to 6 years on 6 mg/kg, and 12.6 in children of 7 to 12 years on about 5.6 mg/kg. This model gives a 4-year-old of 16 kg about 13.0, and a 10-year-old of 32 kg about 15.3. There is no children's model in the library.

### What is not plotted

The drug acts as emtricitabine triphosphate inside cells, which is not plotted. There is no therapeutic range for plasma emtricitabine. Valade compares troughs with the 50% inhibitory concentration in cell culture, 0.004 mg/L, which is a floor rather than a target, so no band is drawn.

### Pregnancy

Pregnancy raises emtricitabine's clearance by raising filtration. Valade found that the creatinine clearance explained it fully: the median rose from 106 to 160 mL/min, and CL/F rose 18%. With **Pregnant** ticked and the creatinine left blank, the creatinine clearance is multiplied by 1.5. A measured creatinine already carries the rise.
