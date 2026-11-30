### What is plotted

The curve is the plasma concentration of amlodipine, in ng/mL. Amlodipine is a calcium channel blocker taken once a day for high blood pressure and angina. Its effect on blood pressure is not plotted; [the antihypertensives page](help:models/antihypertensives) explains why no drug in stanpumpR plots a pressure.

### The model

The model is Perrine Courlet and colleagues' population model (*Eur J Clin Pharmacol* 2021;77:979-987, doi [10.1007/s00228-020-03060-2](https://doi.org/10.1007/s00228-020-03060-2)), from the Swiss HIV Cohort Study in Lausanne and Basel. They measured 163 concentrations in 55 people living with HIV who took amlodipine 2.5 to 10 mg a day for high blood pressure, up to 28 hours after a dose. The median age was 61 years and the median weight 79 kg; 41 were men.

It has one compartment. Absorption starts after a lag of 0.87 hours and then proceeds at 0.69 /h. The apparent clearance (CL/F) is 17.0 L/h and the apparent volume (V/F) 1000 L, so the half-life is 40.8 hours. These are apparent oral parameters, divided by a bioavailability the study could not measure (the label gives 64 to 90%), so only oral doses are offered.

Age, sex, weight, the liver tests and creatinine clearance were tested and none was kept. The only covariates kept were two kinds of interacting HIV drugs: a boosted CYP3A4 inhibitor halved the clearance and efavirenz more than doubled it. The curve is for a patient taking neither.

### Why this model

It is the only complete population model of amlodipine stanpumpR has found whose patients took the drug at home, at the age most people taking amlodipine are. Two others were considered. SaeHeum Song and colleagues' model of 1927 subjects (*Clin Pharmacol Drug Dev* 2013), healthy volunteers and adults with high blood pressure, is the largest and has an age term; its parameters, in a supplementary table, have now been read, though the table leaves out the reference weight its central volume is scaled to, and whether it should replace this model is a decision still to be made. Young-A Heo and colleagues' model (*Br J Clin Pharmacol* 2016) is complete, but was fitted in 48 healthy young Korean men given one dose.

### What to keep in mind

- **The curve describes a patient of about 60.** Clearance falls with age, and this model has no age term. The label reports a 40 to 60% larger area under the curve in older patients; by Song's model a 61-year-old clears amlodipine at 77% of the rate of a 29-year-old; Heo's young men cleared 39.4 L/h; and Sun and colleagues' healthy volunteers (*Eur J Clin Pharmacol* 1994) had about 40% of this model's exposure after 5 mg. So for a young adult this curve is likely high, perhaps twofold.
- **It takes about a week to reach steady state.** At 5 mg a day the model peaks at 14.0 ng/mL and is 10.3 ng/mL 24 hours after a dose, matching the medians of the paper's own simulation (13.6 and 10.2). It falls a little further, to 10.2 ng/mL, in the 0.87 hours before the next dose starts to be absorbed. A single 5 mg dose peaks at 4.6 ng/mL after 6.4 hours, within the label's 6 to 12 hours.
- **The terminal phase.** Courlet sampled to 28 hours, too short to see the slower final phase that longer studies find. The half-life, 40.8 hours, is within the label's 30 to 50 hours.
- **Liver disease and heart failure** raise exposure by 40 to 60% (label). Neither is represented.
- **Interacting drugs** are not represented: the source's own HIV drugs, diltiazem (60% more exposure, label) and strong CYP3A inhibitors.
- **Kidney disease** does not change the concentrations (label), and the model has no renal term.

### Body size

The published parameters have no size covariate. With [the scaling switch](help:models/fat-free-mass) on they scale by fat-free mass from Courlet's patients (41 men and 14 women, median 61 years and 79 kg), so a patient like the cohort's receives the published values; with it off they are the published values for everyone. The paper prints no height, so each sex's height is the mean Swiss adult height for people born in 1957 (NCD Risk Factor Collaboration, *eLife* 2016), less the small loss of height with age: 174.6 cm for men and 162.2 cm for women, each at the cohort's median weight.

### Dose

Norvasc tablets are labelled as amlodipine (a 5 mg tablet contains amlodipine besylate equivalent to 5 mg of amlodipine), and Courlet's doses are the prescribed doses. Doses are entered as labelled.

### The band

No band is drawn. Amlodipine is dosed to the blood pressure, not to a concentration, and no therapeutic range is established; the Norvasc label states none.

### Pregnancy

No study has compared amlodipine's pharmacokinetics in late pregnancy with those after it, so nothing is applied. The two studies around delivery measured it at the birth and after it: Morgan and colleagues the mother's and the cord blood concentrations at delivery and the half-life two days later, Naito and colleagues the concentrations early after the birth. Neither gives a change in clearance during the third trimester.
