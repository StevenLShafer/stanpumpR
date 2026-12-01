### The model

Ashley Hopkins and colleagues (2017, *Antimicrob Agents Chemother* 61:e02401-16, doi [10.1128/AAC.02401-16](https://doi.org/10.1128/AAC.02401-16)) pooled eight phase 1 studies of Doryx products: 178 healthy volunteers (120 men and 58 women, mean age 28) given oral doxycycline, fed or fasted, as conventional capsules, Doryx delayed-release tablets or Doryx MPC tablets. The model has two compartments. Absorption runs through a chain of three compartments at one rate, 2 per hour (the dose's own compartment and two transit compartments), after a lag. Every parameter is scaled to fat-free mass about 70 kg, with an exponent of 0.75 on the clearances:

- CL/F = 4.63 L/h, 14.4% higher in women
- V/F = 55.2 L; peripheral V/F = 49.8 L; intercompartmental clearance 11.3 L/h

For the reference man (54.5 kg of fat-free mass) CL/F is 3.84 L/h and the half-lives are 1.4 and 16.3 hours.

### Choices stanpumpR made

- **The product is the conventional capsule.** The generic doxycycline hyclate capsules are conventional release. Its bioavailability is 0.978 of the Doryx tablet's, after a lag of 0.115 hours. The delayed-release tablets are not offered separately.
- **Fasted.** Food delays absorption a further 0.2 hours, slows it by a fifth and lowers the amount absorbed by 10.5%. The Patient Profile has no field for food, so it is not applied.
- **The reference study's values.** The source also estimated differences between its eight studies, as large as 52% on bioavailability and 24% on clearance. stanpumpR uses the reference study's values as printed, which the Doryx MPC label confirms (below).
- **No renal term.** Every volunteer had normal renal function. The labels say the half-life does not change in severe renal impairment, the kidney excreting about 40% of a dose in 72 hours.
- **Body size** is the model's own covariate, fat-free mass: stanpumpR's Al-Sallami equation with **Adjust weight to fat-free mass** ticked, the source's Janmahasatian equation unticked. The two agree in men and differ by 1 to 3% in women.
- **Adherence.** The volunteers took every dose under supervision. A patient at home may miss doses, and the curve assumes every dose entered was taken (see [Cautions](help:cautions)).

### Checks

- **The Doryx MPC label** (120 mg, fasted): peak 1.6 mcg/mL at 2.8 hours, area under the curve 26.7 mcg·h/mL. With the source's MPC bioavailability, at the volunteers' mean fat-free mass, the model gives 1.49 mcg/mL at 2.7 hours and 26.3 mcg·h/mL.
- **The terminal half-life** is 16 hours, a little below the labels' 18 to 22 hours.
- **The older labels' 200 mg figure** (2.6 mcg/mL at 2 hours, 1.45 mcg/mL at 24 hours) falls more slowly than this model, which peaks at 2.9 mcg/mL (2.65 at 2 hours) and gives 0.75 mcg/mL at 24 hours. The label does not say which study or assay it comes from.

### The MIC line

The line is free doxycycline at 1 mg/L, EUCAST's breakpoint for *Streptococcus pneumoniae* and staphylococci. Doxycycline is about 90% bound to plasma proteins, so the line sits at 10 mg/L of total doxycycline, above the whole curve at the usual doses. In mice more doxycycline is free at low concentrations, and other tetracyclines bind the same way in people (reviewed by Portugal 2023, *J Vet Pharmacol Ther* 46:112-118), so the free fraction in a patient may be higher and the line is uncertain. The target is an exposure (the area under the curve over the MIC), so there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
