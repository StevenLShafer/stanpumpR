## What to look for

A 35-year-old woman of 99.2 kg and 170 cm is given [midazolam](help:drugs/midazolam) 5 mg and [sufentanil](help:drugs/sufentanil) 10 mcg. Her weight was chosen so that her fat-free mass, 54.5 kg, is that of stanpumpR's reference patient, a man of 70 kg, 170 cm and 35 years. She weighs 42% more than he does, and the difference is fat: fat is 45% of her weight and 22% of his.

- **The two patients get the same curves.** Neither model has a term for size or sex: midazolam's is from five men and sufentanil's from 18 patients, 12 men and 6 women, and each was published as one set of values. With **Adjust weight to fat-free mass** on, as it is by default, stanpumpR scales the volumes in proportion to fat-free mass and the clearances to its three-quarter power. Equal fat-free mass gives equal factors, so midazolam's effect-site concentration peaks at 0.155 mcg/mL and sufentanil's at 0.23 ng/mL in her and in him.
- **Sex enters only through fat-free mass.** A woman of 70 kg, of the same height and age, has a fat-free mass of 44.9 kg, 18% less than the man's, so her volumes are 0.82 of his and her clearances 0.86. The same two doses peak at 0.178 mcg/mL and 0.26 ng/mL in her, 15% and 16% higher. Nothing else in the scaling knows her sex.
- **A dose per kilogram separates the two patients that the models treat alike.** Given per kilogram, the 99.2 kg woman receives 42% more of each drug than the 70 kg man, into the same volumes, so her concentrations are 42% higher at every time.

## Try next

- **Change the sex to male and the weight to 70 kg.** The curves do not move: peaks of 0.155 mcg/mL and 0.23 ng/mL.
- **Change the sex back to female, at 70 kg.** Both curves rise, to peaks of 0.178 mcg/mL and 0.26 ng/mL.
- **Dose per kilogram.** Change midazolam to 0.07 mg/kg and sufentanil to 0.15 mcg/kg, and change the sex to male, at 70 kg. He receives 4.9 mg and 10.5 mcg, and his midazolam peaks at 0.15 mcg/mL. Now change the sex to female and the weight to 99.2 kg. She receives 6.9 mg and 14.9 mcg, and her midazolam peaks at 0.22 mcg/mL.
- **Untick *Adjust weight to fat-free mass*.** First put the doses back to midazolam 5 mg and sufentanil 10 mcg. With the box unticked each model goes back to its published form, which has no size term at all, so all three patients get one curve: peaks of 0.146 mcg/mL and 0.25 ng/mL. Tick the box again.

## Background

- **Fat-free mass** is computed from weight, height and sex with the equations of Janmahasatian and colleagues (*Clin Pharmacokinet* 2005;44:1051-1065), which differ for men and women, multiplied by the maturation function of Al-Sallami and colleagues (*Clin Pharmacokinet* 2015;54:1169-1178). For a woman of 35 that function is 1.016, so her fat-free mass here is 1.6% above the adult equation's.
- **The reference patient is a man, deliberately.** He is the one patient every other is compared with, and not a claim about the typical patient. With one reference, two patients with the same fat-free mass get the same pharmacokinetics, whatever their weight and sex. [Scaling to fat-free mass](help:models/fat-free-mass) gives the rule and its limits.
- **The published values belong to the source's own patients.** Midazolam's five men averaged 77.6 kg. Their heights were not published, and at the 176.7 cm stanpumpR takes for them that is a fat-free mass of 59.7 kg. A patient with that fat-free mass gets the published values, a central volume of 3.3 L, and everyone else is scaled from there. The reference man and this woman, at 54.5 kg, get 0.91 of the published volumes: 3.0 L.
- **This is stanpumpR's scaling, not the sources'.** Neither published model has a term for size or sex. That a woman's clearance is lower than a man's in proportion to fat-free mass is an assumption for most drugs, and stanpumpR has not checked it for these two against concentrations measured in women.
- **A model with a sex or size term of its own keeps it.** Such a model is not scaled this way, so two patients with one fat-free mass can differ there. [Dexmedetomidine in obesity: normal fat mass](help:scenarios/dexmedetomidine-obesity) shows a model that estimated how much of the fat counts.
- Related scenarios: [Obesity: dosing by weight against fat-free mass](help:scenarios/obesity-fat-free-mass), [A five-year-old: adult models scaled to fat-free mass](help:scenarios/child-fat-free-mass) and [Busulfan in an infant: size, then maturation](help:scenarios/busulfan-size-and-maturation).
- A predicted concentration is not a dose recommendation. See [Cautions](help:cautions).
