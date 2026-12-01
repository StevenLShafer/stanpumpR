### The model

Dexmethylphenidate (Focalin) is d-methylphenidate, the active half of racemic methylphenidate (Ritalin), and the curve is plasma d-methylphenidate. stanpumpR draws it with the same model as [methylphenidate](help:drugs/methylphenidate): Lyauk and colleagues' population model in 122 healthy Danish adults (2016, *Clin Transl Sci* 9:337-345, doi [10.1111/cts.12423](https://doi.org/10.1111/cts.12423)), two compartments with the absorption reduced to a lag and first-order absorption, female sex slowing the absorption.

The only difference is the dose. A racemic tablet is half d-methylphenidate, so the methylphenidate model takes half of each dose. A Focalin tablet is all d-methylphenidate, so the whole dose enters. The Focalin label supports this: single doses of racemic methylphenidate "in twice the total mg amount" gave "comparable plasma dexmethylphenidate levels", and the two enantiomers do not interconvert in the body. This model is derived, not fitted: no population model of dexmethylphenidate itself was found.

The label gives a peak at 1 to 1.5 hours when fasting (2.9 hours after a high-fat breakfast) and a half-life of about 2.2 hours. Lyauk's model has a terminal half-life of 3.3 hours for the reference man, so its curve falls more slowly than the label's figure gives.

### What to keep in mind

- **Immediate release only.** Focalin XR's extended-release capsules have a release of their own, which is not modelled, and they are not offered.
- **Women.** In the label's adult study, women had 25 to 35% higher exposure per kilogram (6 women, 9 men). The model's sex term acts only on the absorption.
- **Children.** The model was fitted in adults. The label says children's peaks were similar to adults' and their exposure somewhat lower.
- **Adherence.** The curve assumes every dose was taken as entered; a patient at home may take less ([cautions](help:cautions)).
- **No band.** No therapeutic range is established, and no effect site is modelled.

### Product and doses

Focalin tablets (2.5, 5 and 10 mg), `mg PO` and `mg PO bid`. The label gives it twice daily, at least 4 hours apart, to at most 10 mg twice daily; enter doses closer together than 12 hours as separate `mg PO` rows. A patient switching from racemic methylphenidate starts at half the racemic dose.
