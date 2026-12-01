### The model

Nirmatrelvir is given only as [Paxlovid](help:drugs/Paxlovid), with ritonavir, and is entered in the dose table as Paxlovid.

The model comes from Chan and colleagues (*CPT Pharmacometrics Syst Pharmacol* 2023, doi 10.1002/psp4.13039). They pooled eight Pfizer studies: 1237 adults, 1087 of them with COVID-19, aged 18 to 86 years (median 45) and weighing 42 to 158 kg (median 79). Doses ranged from 75 to 750 mg, every one taken with ritonavir.

The model has two compartments and first-order absorption. Its parameters are apparent values (divided by the bioavailability):

- **Clearance:** 9.09 L/h at 70 kg, 34% lower in patients with COVID-19.
- **Central volume:** 56.9 L at 70 kg and 45 years.
- **Peripheral:** volume 12.8 L, intercompartmental clearance 1.28 L/h.
- **Absorption:** rate constant 0.873 per hour.

With COVID-19 the terminal half-life is about 11 hours. The label gives 6 hours, measured in healthy volunteers after one dose.

The curve is plasma nirmatrelvir in ng/mL. It is drawn for a patient with COVID-19 taking the marketed 150-mg tablets, as Paxlovid is given.

### Covariates

- **Weight:** clearances scale with (weight/70)^0.75 and volumes with weight/70. When [the scaling switch](help:models/fat-free-mass) is on, the weight used is the one with the patient's fat-free mass.
- **Age:** the central volume falls with age, (age/45)^−0.425. Age is held at 18 years below that, the youngest patient studied. The label is for adults: it says the optimal dose in children has not been established (section 8.4). Use from 12 years and 40 kg has been under a separate Emergency Use Authorization (see the Paxlovid page).
- **Renal function:** clearance does not change above a creatinine clearance of 70.1 mL/min/1.73 m². Below that it falls in proportion, to the power 1.05. The creatinine clearance is Cockcroft-Gault, normalised to 1.73 m² of body surface area, from the Patient Profile's serum creatinine. When the creatinine is blank, an assumed normal value for the patient's age and sex is used.
- **Dose size:** a smaller dose is relatively better absorbed: bioavailability goes as (dose/300 mg)^−0.409, so 150 mg is absorbed 1.33 times as well as 300 mg. The dose is held between 75 and 750 mg, the range studied.

The source found that carbamazepine raises clearance by 74% and itraconazole lowers it by 31%. Neither is applied.

### The two effects that offset

The 150-mg tablet lowers bioavailability by 38%, and COVID-19 lowers clearance by 34%. The tablet's effect was estimated only in healthy volunteers given one dose, so the authors suggest the two may partly reflect the same thing. Together they change the exposure by 6%.

### Checks

These checks are for a 70-kg, 45-year-old man with a serum creatinine of 0.9 mg/dL, taking 300 mg twice daily, with [the scaling switch](help:models/fat-free-mass) off:

| Day 5 | This model | Paxlovid label, Table 4 (geometric mean, 1017 patients) |
|---|---|---|
| Peak (ng/mL) | about 3580 | 3290 |
| AUC over 12 h (µg·h/mL) | about 31 | 28.3 |
| Trough (ng/mL) | about 1510 | 1400 |

Chan's own simulation (Table 4) gives a median trough of 827 ng/mL after the first dose and 1417 on day 5. This model gives about 950 and 1510.

### What is not plotted

No band is drawn. Chan chose doses so that at least 90% of patients keep a trough at or above 292 ng/mL, the in vitro EC90. That is a target for choosing a dose, not an established therapeutic range.
