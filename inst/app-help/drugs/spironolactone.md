### What is plotted

Two curves: plasma **spironolactone** and the **canrenone** it forms, both in ng/mL. There is no blood pressure, potassium or urine output (see [the antihypertensives page](help:models/antihypertensives)). Spironolactone has other active metabolites, 7-α-thiomethylspironolactone (TMS) and its 6-β-hydroxy derivative, which are not carried, so the curves do not show all of the drug's activity.

### The model

The model is the population model of Manasa Tatipalli, Valvanera Vozmediano and colleagues (*Pharmaceutics* 2021;13:849, doi [10.3390/pharmaceutics13060849](https://doi.org/10.3390/pharmaceutics13060849)). They fitted spironolactone and canrenone together in 92 healthy men of South Asian descent (mean 64 kg, 30 years) given single fasting doses of 25 or 100 mg of the CaroSpir oral suspension.

Spironolactone is absorbed at 5.22 per hour after a lag of 9 minutes, into two compartments (517 L and 777 L, joined by 89.9 L/h). It leaves by two routes: 30% of a clearance of 629 L/h by other routes, and 70% of 217 L/h into canrenone, a total apparent clearance of 341 L/h. Canrenone has two compartments of its own (189 L and 448 L, joined by 60 L/h) and a clearance of 17 L/h. Every value is apparent: the oral bioavailability is unknown.

After 100 mg, for a man like those studied, spironolactone peaks at 137 ng/mL at 34 minutes and canrenone at 98 ng/mL at 2.3 hours. The CaroSpir label gives 0.5 to 1.5 hours and 2.5 to 5 hours.

### How canrenone is counted

The paper does not say whether canrenone was formed by mass or by molecules, which differ by 18% (canrenone 340.46, spironolactone 416.57 g/mol), and its code could not be read. On Steven Shafer's decision of 2026-12-01 the model takes the fit as entered: each mg of spironolactone converted forms 1 mg of canrenone.

### What to keep in mind

- **The suspension, not the tablet.** The CaroSpir label says the suspension gives 15 to 37% higher serum concentrations than Aldactone tablets at the same dose; Tatipalli gives the same range for the area under the curve, larger at 100 mg. For a tablet the curves are high by about that much.
- **Food** roughly doubles the suspension's exposure (label); the volunteers fasted.
- **One population.** Healthy young men of a single ancestry, single doses. The study retained no covariate, so renal and hepatic function do not change the curve; weight, height, age and sex act only through stanpumpR's fat-free mass scaling (below), with the switch on. Hepatic cirrhosis lengthens spironolactone's half-life (label).
- **Half-lives.** In the model spironolactone has half-lives of 0.8 and 7.8 hours and canrenone of 1.3 and 30 hours. The labels give about 1.4 hours for spironolactone and 10 to 35 hours for its metabolites.
- **Adherence.** The curve assumes every dose was taken; a patient at home may take less ([cautions](help:cautions)).

### Body size

The source fitted no size covariate. With [the scaling switch](help:models/fat-free-mass) on, the volumes and clearances of both moieties are scaled by fat-free mass from the cohort's typical man (64.1 kg, 167.2 cm, 30 years), so a patient like those studied receives the published values; with it off they are the published values for everyone.

### Dose

Doses are entered as spironolactone, as labelled.

### The band

No band is drawn: spironolactone is dosed to blood pressure, potassium and the clinical response, and no therapeutic range is established.
