### The model

Chotsiri and colleagues (2022, *Clin Pharmacol Ther* 112:824-835, doi [10.1002/cpt.2665](https://doi.org/10.1002/cpt.2665)) analysed a Pfizer study of healthy men and women aged 18 to 55. They were given Zithromax 500, 1,000 or 1,500 mg daily for three days, with chloroquine, fasted, and sampled for five days. Chloroquine did not change azithromycin's pharmacokinetics. The model has three compartments and first-order absorption with no lag. Every parameter is scaled to body weight about the study's median of 80.8 kg, with an exponent of 0.75 on the clearances:

- CL/F = 101 L/h; central V/F = 451 L
- peripheral V/F = 2,510 L (clearance 80.6 L/h) and 824 L (clearance 343 L/h)
- absorption 1.59 per hour

For the reference man (70 kg) CL/F is 90.7 L/h, and the half-lives are 0.5, 5.2 and 42 hours.

Zhao 2014 (*Malar J* 13:36), a three-compartment model with a similar clearance, was fitted mostly to African children with malaria taking a combination tablet. stanpumpR uses Chotsiri's model because its volunteers are healthy adults taking the marketed tablet.

### Choices stanpumpR made

- **Fasted.** Food raises the peak by about a quarter and does not change the area under the curve (label). It is not applied.
- **No renal term.** About 6% of a dose is excreted unchanged in urine (label).
- **Body size** is the model's own covariate, weight, at stanpumpR's pharmacokinetic weight with **Adjust weight to fat-free mass** ticked and at total weight unticked.
- **Adherence.** The volunteers took every dose under supervision. A patient at home may miss doses, and the curve assumes every dose entered was taken (see [Cautions](help:cautions)).

### Checks

The Zithromax label (sec. 12.3):

- **500 mg** to 36 fasted men: peak 0.5 mcg/mL at 2.2 hours and an area under the curve over 72 hours of 4.3 mcg·h/mL. The model gives 0.56 mcg/mL, earlier, at 0.8 hours, and 4.6 mcg·h/mL.
- **The three-day course** (1,500 mg in all) to 12 volunteers: a total area under the curve of 17.4 mcg·h/mL. The model gives 16.5.
- **The terminal half-life** is 68 hours on the label and 42 hours in the model, whose data ran for five days.

### The MIC line

The line is free azithromycin at 0.25 mg/L, EUCAST's breakpoint for *Streptococcus pneumoniae*. Binding falls as the concentration rises, from 51% at 0.02 mcg/mL to 7% at 2 mcg/mL (label). One binding site through those two points puts the line at 0.35 mg/L of total azithromycin. Azithromycin concentrates in tissues and cells at many times its serum level, so a line on the serum curve is a weak guide to its effect, and there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
