### What is plotted

The curve is the plasma concentration of atorvastatin acid, in ng/mL. Atorvastatin lowers LDL cholesterol by inhibiting HMG-CoA reductase in the liver; the cholesterol response, which the label says to assess as early as four weeks after starting, is not plotted. About 70% of the circulating inhibitory activity comes from atorvastatin's two hydroxy metabolites, which are not plotted either.

### The model

The model is Gabriel Stillemans and colleagues' population model (*Clin Transl Sci* 2022;15:667-679, doi [10.1111/cts.13185](https://doi.org/10.1111/cts.13185)), from the Cliniques Universitaires Saint-Luc in Brussels. They sampled 70 outpatients with high cholesterol taking atorvastatin 5 to 80 mg once daily at their routine visits, 2 to 40 hours after a dose the patients reported themselves, and pooled them with two richly sampled earlier studies to build the structural model. The median age was 54 years and the median BMI 26; half the patients were women.

It has two compartments, with first-order absorption at 2.5 /h (a value from the literature, fixed because sparse samples cannot estimate it). The apparent clearance (CL/F) is 535 L/h, the central volume 1960 L, the peripheral volume 3900 L and the intercompartmental clearance 1690 L/h. These are apparent oral parameters, divided by a bioavailability the study could not measure (the label gives about 14%), so only oral doses are offered.

The only covariate kept was the *SLCO1B1* c.521T>C genotype, which codes for the liver's uptake transporter OATP1B1. The patient profile has no field for it, so the curve is for the commonest genotype, 521TT (68% of the patients genotyped). By this model a TC heterozygote clears the drug 40% more slowly. Sex, age, BMI, race, dose and the interacting drugs were tested and not kept.

### Why this model

Its patients took the drug at home, as most people prescribed atorvastatin do, which is the population stanpumpR prefers for a drug taken that way. The richly sampled support studies cleared it more slowly in the same fit (400 L/h), and their dosing was supervised. Clearance, the one parameter that can be compared across studies, agrees with the other population models the paper cites: 652 L/h in Knebel's children, 504 L/h in Narwal's volunteers and patients, and 596 L/h at 70 kg in Schwartz's older patients.

### What to keep in mind

- **The peak comes early.** After a single 20 mg dose this model peaks at 0.6 hours with 5.5 ng/mL; the label says within 1 to 2 hours. The absorption rate was fixed, not estimated. The daily exposure is the most reliable output: 37.4 ng·h/mL for 20 mg.
- **High concentrations are under-predicted.** The paper reports that its population predictions were biased above 10 ng/mL: its Figure 2 shows them levelling off near 12 ng/mL while the observed concentrations, mostly from one richly sampled earlier study, reached 20 to 60 ng/mL. This model's peaks reach that range at the higher doses (11 ng/mL after 40 mg, 22 ng/mL after 80 mg), so there the curve is likely low.
- **The terminal half-life is 8.7 hours**, against the label's 14 hours. The longer half-life of the drug's inhibitory activity, 20 to 30 hours, includes the active metabolites.
- **Liver disease** raises exposure greatly: the label reports four times the area under the curve in Child-Pugh A and eleven times in Child-Pugh B. It is not represented.
- **Interacting drugs** are not represented. Cyclosporine raises the area almost ninefold (label), and the boosted HIV protease inhibitors, clarithromycin and itraconazole raise it too.
- **Older patients and women.** The label reports a 30% larger area at 65 and over, and a 10% smaller area in women. Neither is in the model; the scaling by body size below gives a woman a little less clearance than a man of the same size.
- **Kidney disease** does not change the concentrations (label), and the model has no renal term.

### Body size

The published parameters have no size covariate. With [the scaling switch](help:models/fat-free-mass) on they scale by fat-free mass from Stillemans' outpatients (35 men and 35 women, median 54 years and BMI 26), so a patient like the cohort's receives the published values; with it off they are the published values for everyone. The paper prints no weight or height, so each sex's height is the mean Belgian adult height for people born in 1964 (NCD Risk Factor Collaboration, *eLife* 2016), less the small loss of height with age, 176.7 cm for men and 163.2 cm for women, and each sex's weight is the cohort's BMI at that height, 81.2 kg and 69.2 kg.

### Dose

Lipitor tablets are labelled as atorvastatin (a 10 mg tablet contains 10.36 mg of atorvastatin calcium). Doses are entered as labelled, and the curve is atorvastatin acid.

### The band

No band is drawn. Statins are dosed to the cholesterol response, not to a concentration, and no therapeutic range for atorvastatin is established; the Lipitor label states none.

### Pregnancy

No study has measured atorvastatin's pharmacokinetics in pregnancy, so nothing is applied. The label advises stopping atorvastatin when pregnancy is recognised.
