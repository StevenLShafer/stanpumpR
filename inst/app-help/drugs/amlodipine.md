### What is plotted

The curve is the plasma concentration of amlodipine, in ng/mL. Amlodipine is a calcium channel blocker taken once a day for high blood pressure and angina. Its effect on blood pressure is not plotted; [the antihypertensives page](help:models/antihypertensives) explains why no drug in stanpumpR plots a pressure.

### The model

The model is SaeHeum Song and colleagues' population model (*Clin Pharmacol Drug Dev* 2013;2:103-112, doi [10.1002/cpdd.17](https://doi.org/10.1002/cpdd.17)), from the development of the fixed-dose combinations of olmesartan, amlodipine and hydrochlorothiazide. It was fitted to 1927 people given amlodipine 5 or 10 mg: 415 healthy volunteers sampled richly in ten phase I studies, and 1512 adults with high blood pressure sampled sparsely in two phase III trials, who took the tablets at home. The volunteers averaged 32 years and 78 kg, the patients 55 years and 95 kg.

It has two compartments. Absorption starts after a lag of 0.315 hours and then proceeds at 0.215 /h. These are apparent oral parameters, divided by a bioavailability the studies could not measure (the label gives 64 to 90%), so only oral doses are offered:

- **Clearance (CL/F)** is 23.4 L/h at 50.9 years and falls with age, as (age/50.9)^−0.349: 28.5 L/h at 29, 22.0 L/h at 61. The age term is held at 18 for younger patients.
- **Central volume (Vc/F)** is 1060 L, rising with weight as (weight/91.47 kg)^0.285.
- **Peripheral volume (Vp/F)** is 465 L and the **intercompartmental clearance (Q/F)** 26.6 L/h.

The paper's supplementary table gives every parameter but one: the reference weight for the central volume's weight term. stanpumpR takes the average weight of the 1927 subjects, 91.47 kg. A 10% error there would move the central volume by under 3%.

### Why this model

Three complete population models of amlodipine were compared, and this one fits the independent evidence best. After a single 5 mg dose, a young adult in this model reaches 3.25 ng/mL and an area under the curve of 160 ng·h/mL over six days. Sun and colleagues' healthy volunteers (*Eur J Clin Pharmacol* 1994), fitted by none of the models, reached 2.3 ng/mL and 114 ng·h/mL, so this model is still about 40% high. The other two models:

- **Perrine Courlet and colleagues' model** (*Eur J Clin Pharmacol* 2021), fitted to 55 people living with HIV sampled to 28 hours, gives 4.55 ng/mL and 268 ng·h/mL and has no effect of age. It was stanpumpR's model for a few hours on 30 November 2026, until the comparison here.
- **Young-A Heo and colleagues' model** (*Br J Clin Pharmacol* 2016) was fitted to 48 healthy young Korean men given one dose.

Song's model is also the largest, most of its subjects took amlodipine at home as most patients do, and it carries the effect of age the label describes.

### What to keep in mind

- **Age matters.** A 75-year-old clears amlodipine at 71% of the rate of a 28-year-old, so the exposure is 41% larger, matching the label's 40 to 60% larger area under the curve in older patients. The terminal half-life is 39.7 hours at 28 and 51.3 hours at 61.
- **The peak is late and steady state takes a week or more.** With the scaling switch on (the default), a single 5 mg dose in a 70 kg, 170 cm, 35-year-old man peaks at 3.3 ng/mL after 9.8 hours, within the label's 6 to 12 hours, and at 5 mg a day the steady-state peak is 9.1 ng/mL. With the switch off the same man's curve peaks at 3.3 ng/mL after 9.6 hours and 8.8 ng/mL at steady state.
- **Liver disease and heart failure** raise exposure by 40 to 60% (label). Neither is represented.
- **Interacting drugs** are not represented: diltiazem (60% more exposure, label), strong CYP3A inhibitors, and the HIV drugs Courlet measured (a boosted CYP3A4 inhibitor halved clearance; efavirenz more than doubled it).
- **Kidney disease** does not change the concentrations (label), and the model has no renal term.

### Body size

The central volume carries the source's own weight term. With [the scaling switch](help:models/fat-free-mass) on, that term is evaluated at the weight that matches the patient's fat-free mass; with it off, at the patient's actual weight. The other parameters have no size term in the source. With the switch on they scale by fat-free mass from Song's subjects, so that a patient like them receives the published values; with it off they are the published values for everyone. The paper prints no height, so each sex's height is the mean United States adult height for the subjects' birth years, about 1976 for the volunteers and 1953 for the patients (NCD Risk Factor Collaboration, *eLife* 2016), less the small loss of height with age.

### Dose

Norvasc tablets are labelled as amlodipine (a 5 mg tablet contains amlodipine besylate equivalent to 5 mg of amlodipine), and Song's doses are the labelled strengths of the combination tablets. Doses are entered as labelled.

### The band

No band is drawn. Amlodipine is dosed to the blood pressure, not to a concentration, and no therapeutic range is established; the Norvasc label states none.

### Pregnancy

No study has compared amlodipine's pharmacokinetics in late pregnancy with those after it, so nothing is applied. The two studies around delivery measured it at the birth and after it: Morgan and colleagues the mother's and the cord blood concentrations at delivery and the half-life two days later, Naito and colleagues the concentrations early after the birth. Neither gives a change in clearance during the third trimester.
