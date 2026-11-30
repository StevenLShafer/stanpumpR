### The model

The model comes from Thoueille and colleagues (*J Antimicrob Chemother* 2023;78:1433-1443, doi 10.1093/jac/dkad103). It is their joint model of tenofovir alafenamide (TAF) and tenofovir, printed in Table S3 of the supplement. They studied 486 people with HIV in the Swiss HIV Cohort Study during routine drug monitoring: 339 men and 147 women, aged 19 to 79 years (median 51), weighing 42 to 142 kg (median 74). Their creatinine clearances ran from 33 to 203 mL/min. TAF itself was measured in 54 of them.

TAF is a prodrug. The model has one compartment for TAF, which converts completely into one compartment of tenofovir. All parameters are apparent (oral):

- **Absorption:** 2 /h, fixed by the authors.
- **TAF:** V/F 49.8 L, converted to tenofovir at CL/F 211 L/h.
- **Tenofovir:** V/F 2380 L, and CL/F 42.2 L/h × (1 + 0.707 × (creatinine clearance − 100)/100) × (1 − 0.250 × (age − 51)/51), × 1.122 in Black or Hispanic American patients.

The plot shows two curves: plasma TAF, which is gone within a few hours, and plasma tenofovir, which builds up over several days. The drug acts as tenofovir diphosphate inside cells, which is not plotted.

Tenofovir's very large volume does not describe a tissue. The authors read the slow phase as TAF entering cells, being converted there, and tenofovir returning to plasma.

### Doses

The model is for 25 mg of TAF taken without cobicistat. Products with that dose are Vemlidy, Descovy, Odefsey and Biktarvy. Doses are entered as labelled, in mg of TAF.

Genvoya and Symtuza contain 10 mg of TAF boosted by cobicistat. Thoueille found that cobicistat raises TAF's bioavailability 2.15-fold. Enter one of these tablets as 21.5 mg.

### Renal function

The creatinine clearance is Cockcroft-Gault, from the Patient Profile's serum creatinine. If that is blank, a normal value for age and sex is assumed (0.9 mg/dL for men, 0.8 mg/dL for women, from 18 years).

Thoueille's term is linear, and the model uses it at every creatinine clearance (Steven L. Shafer, 30 November 2026). It underreads severe impairment. In the Vemlidy label's single-dose study (Table 8), tenofovir exposure was 6.1 times higher at a creatinine clearance of 15 to 29 mL/min than at 90 or more. This model gives about 2.5 times. Thoueille's patients went no lower than 33 mL/min. Below about 30 mL/min, expect the measured tenofovir to be higher than the curve.

### Other covariates

- **Age:** a negative term, held at 18 years in younger patients.
- **Race and ethnicity:** the Patient Profile's **Race** "Black" or **Hispanic or Latino** ethnicity raises tenofovir's clearance by 12%. Any other entry, including "Not entered", gives the reference curve.
- **Not applied:** potent P-glycoprotein inhibitors (amiodarone, carvedilol, clarithromycin, fluoxetine, itraconazole, methadone, quetiapine, rilpivirine, risperidone, ritonavir and sertraline) lowered tenofovir's clearance by 12%. The Patient Profile has no co-medication field.

### Body size

Tenofovir's clearance carries the patient's weight through Cockcroft-Gault, at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. The other parameters have no size term in the source, so they are scaled by fat-free mass. TAF's parameters are scaled from the 54 patients whose TAF was measured (75 kg, 172 cm, 62 years, 45 of them men). Tenofovir's volume is scaled from the whole cohort (74 kg, 173 cm, 51 years).

### Checks

| Vemlidy label, 25 mg | Label | This model |
|---|---|---|
| Tenofovir AUC over 24 h at steady state, hepatitis B (n = 8) | 0.40 mcg·h/mL | 0.30 (70 kg man, 35 years) |
| Tenofovir AUC to infinity, single dose, creatinine clearance 90 or more (n = 13) | 0.34 mcg·h/mL | 0.30 (clearance 115 mL/min) |
| TAF AUC over 24 h | 0.27 mcg·h/mL | 0.12 |
| Tenofovir terminal half-life | about 32 h | 39 h (creatinine clearance 100, age 51) |

The model's TAF exposure is less than half the label's. Thoueille's TAF rests on sparse samples taken within 6 hours of a dose. The label's study gave Vemlidy with food, which raises TAF's exposure 1.65-fold. The low TAF exposure comes from TAF's clearance, and the model's tenofovir does not depend on it, because all of TAF becomes tenofovir. Food would also change how much TAF is absorbed, and so how much tenofovir forms. The model does not show that, being fitted to patients taking their usual doses.

### A curve assumes every dose was taken

TAF is taken at home every day, and patients miss doses: see [A curve assumes the drug was taken](help:cautions).

### Children

The model is an adult one. The label gives children of 6 to 18 years weighing at least 25 kg the adult dose, and reports tenofovir exposures of 0.24 to 0.27 mcg·h/mL. There is no children's model in the library.

### What is not plotted

No therapeutic range is established for plasma TAF or tenofovir, so no band is drawn.

### Pregnancy

Yu and colleagues (*Clin Pharmacokinet* 2026, PMID 41222898) found that in the third trimester TAF's bioavailability was 5.1% lower than in non-pregnant women, and that tenofovir's clearance was 13.1% higher. The clearance was measured after tenofovir disoproxil fumarate. With **Pregnant** ticked, the model applies both, the clearance change only while the serum creatinine is left blank: a creatinine measured in pregnancy already carries the rise in filtration. It does not instead raise the creatinine clearance for pregnancy, which would raise tenofovir's clearance about 35%.
