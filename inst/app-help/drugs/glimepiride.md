### The model

Hyun-Deok Yoo and colleagues' population analysis of 177 healthy Korean men aged 19 to 30, each given one 2 mg Amaryl tablet fasting in one of seven bioequivalence studies, with serum sampled for 12 hours (*Eur J Clin Pharmacol* 2011;67:889-898, doi [10.1007/s00228-011-1035-2](https://doi.org/10.1007/s00228-011-1035-2)). Two compartments: apparent central volume 2.34 L, intercompartmental clearance 0.434 L/h, peripheral volume 4.15 L, and apparent clearance

CL/F = (1.84 − 0.694 for CYP2C9 \*1/\*3) × (creatinine clearance / 105.3)^0.371 L/h,

1.84 L/h in a man with the commonest genotype and 1.15 L/h in a \*1/\*3 heterozygote. The parameters are apparent (divided by the unknown bioavailability), and the curve is glimepiride in serum, in ng/mL.

### The absorption

Yoo's absorption is a Weibull-type input whose rate constant rises from zero after the dose to 1 per hour (its scale 0.434 per hour, its shape 1.47). stanpumpR's oral engine takes a constant absorption rate, so each dose is given as a set of small lagged doses absorbed at 1 per hour, the Weibull's own limiting rate. There are 43 of them, the last about 4.7 hours after the dose. Their sizes and delays were fitted to an exact solution of Yoo's equations, over both genotypes, the creatinine clearances Yoo studied and a range of body sizes. The curve stays within 0.53% of the peak of the exact one, and its peak within 0.01%. They are a numerical stand-in for the published input and describe nothing about the tablet. Yoo wrote the input the way Van Wart wrote hydrochlorothiazide's and furosemide's, with a cumulative fraction used as a rate; it is implemented as printed, because the parameters were estimated that way (Steven Shafer's decision, 2026-12-12).

### The kidneys

Yoo found clearance rising a little with creatinine clearance, in healthy men from 70 to 197 mL/min. Below that range the label's renal study points the other way: after single 3 mg doses in patients from mild to severe impairment, "glimepiride serum concentrations decreased with decreasing renal function" and its half-life did not change. The label gives no reason. Glimepiride is more than 99.5% bound to plasma proteins, and less binding would raise its clearance, which is one possible explanation. So the model takes the Patient Profile's serum creatinine (or a normal value for age and sex when blank), computes Cockcroft-Gault, and holds it to Yoo's 70 to 197 mL/min: renal impairment does not raise the curve. The metabolites M1 and M2, which accumulate in renal failure, are not modelled.

### CYP2C9

The **CYP 2C9** field matters only for \*1/\*3, the one variant Yoo's subjects carried (14 of 177). Every other genotype is drawn as \*1/\*1, so for \*2/\*3 and \*3/\*3, which lose more CYP2C9 activity, the curve is too low.

### Checks

The label's intravenous clearance in healthy subjects is 47.8 mL/min (2.9 L/h), with a volume of 8.8 L. If the tablet were completely absorbed, Yoo's apparent clearance in young Korean men would be about a third lower than that; Yoo quotes apparent clearances of 4.31 L/h in Finns and 3.65 L/h in Japanese patients with diabetes from other studies. The label gives a peak 2 to 3 hours after a dose and no accumulation with once-daily dosing, and puts the between-subject variability at 24% to 29% and the within-subject variability at 15% to 23%. Yoo's own between-subject variability was 29% on clearance, 32% on intercompartmental clearance and 54% on the absorption scale, with a residual error of 25.8% plus 4.87 ng/mL.

### What is not plotted

Glucose, insulin and the metabolites. No therapeutic range is established for glimepiride, so there is no band. See [Antidiabetic models and their limits](help:models/antidiabetics).
