### The model

The model comes from Vaddady and colleagues (*Antimicrob Agents Chemother* 2020;64:e00590-20, doi 10.1128/AAC.00590-20). They re-estimated Yee's 2019 model with the patients who switched to doravirine in DRIVE-SHIFT added. That gave 1743 participants: 341 healthy volunteers, 959 adults with HIV-1 starting treatment and 443 adults switching from a suppressive regimen. The parameters are in the paper's Supplemental Table 1.

The model has one compartment with first-order absorption. Its parameters are apparent (divided by the bioavailability):

- **Absorption:** ka 1.42 /h.
- **Clearance:** CL/F 6.21 L/h at 34 years, falling 0.54% per year of age: CL/F × (1 &minus; 0.0054 × (age &minus; 34)). Below 18 years the age term is held at its value for 18, because the source studied adults; the label reports that children of at least 35 kg have adult exposures.
- **Volume:** V/F 159 L at 75 kg, rising 0.79% per kg: V/F × (1 + 0.00788 × (weight &minus; 75)).
- **Relative bioavailability by dose:** 1.20 below 30 mg, 1 from 30 to 120 mg, and 0.882 above 120 mg.

The curve is total doravirine in plasma; 76% is bound to protein. The half-life is 17.7 hours at the reference patient; the label gives about 15 hours.

### People with HIV, not volunteers

The model's volume is 20.5% smaller in healthy volunteers than in people with HIV, or the reverse: the supplement does not print the equation that says which group is the reference. stanpumpR draws a person with HIV at the volume of 159 L. That matches the Pifeltro label's steady state in people with HIV better than the smaller volume does (see *Checks*), and the label says doravirine's pharmacokinetics are similar in the two groups. Yee's 2019 paper, which prints the model's equations, has been requested to confirm it.

### Body size

Weight is the source's own covariate on the volume, so it is kept as fitted and evaluated at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. The clearance has no size term in the source, so it is scaled by fat-free mass, as every such parameter in the library is. Neither paper available here prints the cohort's sex split or height, so the clearance is anchored at the library's reference man rather than at the cohort.

### Checks

At the source's reference patient (34 years, 75 kg), on 100 mg once daily at steady state, with [the scaling switch](help:models/fat-free-mass) off so that the source's parameters are used as printed:

| | This model | Pifeltro label (Table 7) |
|---|---|---|
| AUC over 24 h (mcg·h/mL) | 16.1 | 16.1 |
| Peak (mcg/mL) | 0.947 | 0.962 |
| Concentration at 24 h (mcg/mL) | 0.416 | 0.396 |

The label's values are geometric means in people with HIV. Vaddady's own simulated exposures in the treatment-naive phase 3 patients (AUC 16.2 mcg·h/mL, peak 0.975, concentration at 24 h 0.397) agree as well.

### Dose

Pifeltro is one 100 mg tablet once daily, with or without food, for adults and for children who weigh at least 35 kg, and one tablet twice daily, about 12 hours apart, while the patient takes rifabutin. Delstrigo combines the same 100 mg with lamivudine and tenofovir disoproxil fumarate; enter its doravirine as 100 mg here.

### What is not modelled

Doravirine is cleared by CYP3A. Strong inducers (rifampin, carbamazepine, phenytoin) are contraindicated, and the label doubles the dose with rifabutin, which lowers doravirine's concentrations; inhibitors raise them. stanpumpR does not model these interactions, so the curve is for a patient taking none of them. Renal function, sex, race and BMI were tested and not kept.

### A curve assumes every dose was taken

See [A curve assumes the drug was taken](help:cautions).

### What is not plotted

There is no therapeutic range for plasma doravirine. Vaddady found the response flat over the concentrations that 100 mg gives, so no band is drawn.

### Pregnancy

No study read here establishes a change in clearance in late pregnancy. A single-dose study gave doravirine to five women in the second and third trimesters and after delivery (Poliseno 2026), but its results have not yet been read, and a PBPK study (Bukkems 2022) is a prediction. Whether pregnancy changes doravirine's pharmacokinetics is unknown, and nothing is changed when **Pregnant** is ticked.
