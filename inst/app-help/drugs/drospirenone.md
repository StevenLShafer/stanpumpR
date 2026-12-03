### The model

Drospirenone is drawn as a component of [Yaz](help:drugs/Yaz) and [Yasmin](help:drugs/Yasmin), which are dosed in tablets.

Reif and colleagues (2013, *J Fam Plann Reprod Health Care* 39:e1, doi [10.1136/jfprhc-2012-100397](https://doi.org/10.1136/jfprhc-2012-100397)) fitted 4042 serum concentrations from 1096 healthy women aged about 19 to 34 years, measured by radioimmunoassay. The women took 3 mg of drospirenone with 20 mcg of ethinyl estradiol once a day. The model has two compartments and first-order absorption after a lag. The parameters are apparent, divided by the oral bioavailability, which the label gives as about 76%:

- CL/F = 3.52 L/h × (1 + 0.00672 (weight − 62 kg))
- central volume 51.6 L, peripheral volume 204 L, intercompartmental clearance 17.5 L/h
- absorption rate 2.18 per hour after a lag of 0.372 h

For a woman of 62 kg the steady-state AUC over a day is 852 ng·h/mL. The terminal half-life is about 57 hours.

### What to keep in mind

- **The label agrees.** At day 21 of the first cycle the Yaz label gives an AUC over a day of 763 ng·h/mL and a peak of 70 ng/mL, and the model gives 852 and 67. The label gives a terminal half-life of about 30 hours, shorter than the model's.
- **Week 3, not week 27.** The source found clearance 6.6% lower at week 27 than at week 3. The curve is week 3's, the source's reference.
- **Body size.** Weight is on clearance in the source and is kept as fitted. The volumes have no size term, so they are scaled by fat-free mass from the source's typical woman (62 kg) with the switch on.
- **Kidneys.** The source has no renal term. The Yaz label gives drospirenone 37% higher at a creatinine clearance of 30 to 49 mL/min, unchanged at 50 to 79, and contraindicates Yaz in renal impairment.
- **Interactions are not modelled.** The label gives a 2.7-fold rise in drospirenone with ketoconazole.
- **Total drug.** The label gives about 97% bound to serum proteins.
