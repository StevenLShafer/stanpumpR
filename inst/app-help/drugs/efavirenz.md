Efavirenz (Sustiva and generics) is a non-nucleoside reverse transcriptase inhibitor of HIV-1, taken by mouth once a day at bedtime on an empty stomach.

### The model

The model comes from Csajka and colleagues (*Clin Pharmacol Ther* 2003;73:20-30, doi 10.1067/mcp.2003.22). They studied 235 outpatients with HIV in Lausanne, 170 men and 65 women, aged 18 to 75 years (median 38) and weighing 41 to 114 kg (median 66), all at steady state on 600 mg once daily.

The model has one compartment with first-order absorption. Its parameters are apparent (divided by the unknown bioavailability):

- **Absorption:** ka 0.30 /h, no lag.
- **Clearance:** CL/F 9.4 L/h.
- **Volume:** V/F 252 L.

Csajka tested weight, height, age, sex, ethnicity and co-medication, and kept none of them. Black patients had about 17% lower clearance, which the authors judged too small to keep, so it is not applied. The curve is total efavirenz in plasma; over 99% is bound to protein.

### CYP2B6

Efavirenz is cleared mainly by CYP2B6, whose 516G>T variant (the \*6 allele) slows it. Csajka did not study CYP2B6, so the **CYP 2B6** field in the Patient Profile (CPIC's phenotypes, which also count other alleles such as \*18) takes its effect from Vucicevic 2025 (*Cureus* 17:e88533, doi 10.7759/cureus.88533). In 89 adults, Vucicevic found clearance 36.4% lower in 516G>T heterozygotes:

- **Intermediate** (516GT, \*1/\*6): clearance × 0.636.
- **Poor** (516TT, \*6/\*6): clearance × 0.636² = 0.404. Vucicevic had no homozygotes, so this is extrapolated, one step per allele. The label's QT study found the steady-state peak 2.25-fold higher in \*6/\*6 than in \*1/\*1; the model gives 2.2-fold.
- **Normal, rapid and ultrarapid** are unchanged.

When the field is left at normal, the curve is Csajka's. His patients were not genotyped, so his clearance is that of a mix of genotypes, slightly lower than a true 516GG patient's.

### Body size

No parameter has a size term. When [the scaling switch](help:models/fat-free-mass) is on, the clearance and the volume scale by fat-free mass, anchored at Csajka's cohort (66 kg, 172 cm, 38 years, 170 men and 65 women). The model was fitted in adults; the label also doses children from 3 months by weight, and the curve for a child is an extrapolation.

### Dose

The adult dose is 600 mg once daily at bedtime, on an empty stomach (a high-fat meal raises the tablet's AUC 28% and its peak 79%, which the model does not include). Enter `600 mg PO qd`. Steady state takes about one to two weeks.

### Checks

At steady state on 600 mg daily, with [the scaling switch](help:models/fat-free-mass) off (with it on, the values move with the patient's fat-free mass: a 70 kg, 170 cm, 40-year-old man has an AUC of about 60 mg·h/L), the model gives an AUC of 63.8 mg·h/L, a peak of 3.2 mg/L and a trough of 1.9 mg/L. The label's 35 patients had an AUC of 58.1, a peak of 4.1 and a trough of 1.8 mg/L. The trough is Csajka's own predicted population trough, 1876 µg/L.

The model's half-life is 19 hours. The label gives 40 to 55 hours after multiple doses. Csajka's samples were sparse and taken mostly 8 to 20 hours after the dose: they identify the clearance well and the terminal phase poorly. Read the curve's average and trough as the model's strength, its peak and its fall after the last dose as less certain.

### Therapeutic range

The band is 1 to 4 mg/L (1000 to 4000 µg/L), the range Csajka proposed from the relation of exposure to viral suppression and central nervous system effects in his patients: in the abstract for the average concentration over the dose interval, in the Discussion for the concentration in the middle of the interval. With once-daily dosing and a long half-life the two are close.

### Not modelled

Efavirenz induces its own metabolism (the label: a shorter half-life after repeated doses than after one); the model describes steady state and does not show the induction over the first weeks. Drug interactions (rifampin, the CYP3A4 inducers and inhibitors) are not modelled.
