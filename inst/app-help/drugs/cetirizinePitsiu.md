### The model

Pitsiu and colleagues (2004, *Br J Clin Pharmacol* 57:402-411) pooled six trials of oral cetirizine: 112 children aged 6 months to 12 years (79 boys and 33 girls, 7.3 to 53 kg), 652 plasma concentrations. One compartment with first-order absorption, apparent oral parameters:

- CL/F = 0.120 L/h × age in years + 0.771 L/h (boys) or 0.592 L/h (girls)
- V/F = 4.00 L + 1.42 L × age in years
- ka = 2.14 /h + CL/V

A 7-year-old boy has a clearance of 1.61 L/h, a volume of 13.9 L and a half-life of 6.0 hours; a 6-month-old boy 0.83 L/h, 4.7 L and 3.9 hours.

### When stanpumpR uses it

This is one of [two cetirizine models](help:drugs/cetirizine). stanpumpR uses it for children to 15 years.

### Choices stanpumpR made

- **Age stands in for body size.** Pitsiu tested weight and body surface area. Each mattered on its own, and each dropped out once age was in the model, since in children all three rise together. stanpumpR therefore adds no scaling for weight: a child heavier or lighter than others of the same age gets the same curve.
- **Intravenous doses.** The children were given cetirizine by mouth only, so their bioavailability is unknown. In adults the tablet's exposure is 97% of the intravenous one, so stanpumpR takes these parameters as absolute for an intravenous dose. A one-compartment model has no distribution phase, so after an intravenous injection the first half hour is drawn lower and falling more slowly than it would be.
- **Against the label.** The label's mean peaks after a single dose are 275 ng/mL (5 mg at 7-12 years), 660 ng/mL (5 mg at 2-5 years) and 390 ng/mL (0.25 mg/kg at 6-23 months). This model's typical child reaches about 245, 470 and 330 ng/mL. A mean of individual peaks runs above the peak of a typical curve.
