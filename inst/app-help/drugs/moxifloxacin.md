### The model

Willmann and colleagues (2019, *CPT Pharmacometrics Syst Pharmacol* 8:654-663) built a population model from Bayer's two pediatric studies of moxifloxacin: 186 children aged 3 months to under 18 years and 1,562 plasma concentrations. A phase I study gave single intravenous doses of 5 to 10 mg/kg, and a phase III study in complicated intra-abdominal infection gave intravenous doses and then tablets. The model has three compartments, and every clearance is scaled by weight^0.75 and every volume by weight. The authors fixed that scaling before the fit:

- CL = 0.45 L/h × weight^0.75, V1 = 0.906 L × weight
- Q2 = 1.74 L/h × weight^0.75, V2 = 0.732 L × weight
- Q3 = 0.0889 L/h × weight^0.75, V3 = 0.615 L × weight
- oral: ka = 0.537 /h, bioavailability 0.866, no lag

No other covariate (age, serum creatinine, eGFR or sex) improved the model. The parameters are in the paper's Supplementary Table S2, checked against its NONMEM control stream.

### When stanpumpR uses it

For every patient. Fitted in children, it lands inside the adult label's ranges when extrapolated. At 70 kg it gives a clearance of 10.9 L/h, a steady-state volume of 2.25 L/kg and a bioavailability of 0.87. The US label gives, after 400 mg intravenously over an hour, a peak of 3.9 mg/L and an area of 39.3 mg·h/L (a clearance of 10.2 L/h), a volume of distribution of 1.7 to 2.7 L/kg and a bioavailability of about 90%. stanpumpR gives a peak of 4.5 mg/L and an area of 36.7 mg·h/L.

The oral peak is slower and lower than the label's. After 400 mg by mouth stanpumpR gives 2.0 mg/L at 2.7 hours, where the label gives 3.1 mg/L. The area agrees (31.8 against 36.1 mg·h/L), so what differs is the rate of absorption, not the amount absorbed: the model's absorption rate comes from only 28 children who were switched to oral doses.

### Why not an adult model

The one adult model read so far that has both intravenous and oral data is Colin and colleagues' (2014, *Br J Clin Pharmacol* 78:84-93): three compartments, every volume and clearance scaled by James lean body mass. Its 12 volunteers had all had a Roux-en-Y gastric bypass. The same group found their exposure "more than 50% higher than those described for subjects without gastric bypass" (De Smet 2012), and Colin's clearance for an average man is a fifth below the label's. stanpumpR therefore uses it only as a check. Whether moxifloxacin should have an adult model of its own is an open question.

### Choices stanpumpR made

The model's weight terms are its own. With **Adjust weight to fat-free mass** ticked they take stanpumpR's pharmacokinetic weight, and unticked, total weight. The label gives no dose change for renal or hepatic impairment, and the model has no renal term.

### The MIC line

The line is free moxifloxacin at 0.5 mg/L, EUCAST's breakpoint for *Streptococcus pneumoniae*. Moxifloxacin is 30 to 50% bound, so the line sits at 0.83 mg/L of total moxifloxacin. The target is an exposure, the area under the curve over a day (30 to 60 mg·h/L in adults given 400 mg, the range the pediatric doses were chosen to reach), so there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).

### Pregnancy

Nothing is applied. One small study found exposure five times lower at caesarean section than in non-pregnant women, a single dose measured around delivery, and one case report found exposure lower in pregnancy than after it. That gives a direction, not a size.
