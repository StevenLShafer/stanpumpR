### The model

Guo and colleagues (2022, *Clin Pharmacokinet* 61:869-879) pooled three Dutch studies of intravenous ciprofloxacin in 140 intensive care patients. The median patient was 67 years old and weighed 80 kg, and two thirds were men. Each received 400 mg two or three times a day. The model has two compartments:

- CL = 14.7 L/h × (weight/70)^0.75 × [1 + 0.008 × (eGFR − 58.64)]
- V1 = 61.2 L × weight/70, Q = 44.9 L/h × (weight/70)^0.75, V2 = 71.6 L × weight/70

eGFR is the MDRD estimate in mL/min/1.73 m², from the serum creatinine entered in the Patient Profile. If the field is blank, a normal creatinine for the patient's age and sex is assumed. Age, sex, albumin, illness severity and haemofiltration did not improve the model.

### Choices stanpumpR made

- **The ICU model is used for every patient.** Intravenous ciprofloxacin is given almost only in hospital. Critically ill patients clear it more slowly than healthy volunteers, though. The label gives a clearance of about 35 L/h. For a 35-year-old 70 kg man with a normal creatinine this model gives 19.1 L/h. That is about 65% more exposure than the label's volunteers had after 400 mg every 12 hours. Whether patients outside intensive care should get a healthy-volunteer model is an open question.
- **Oral ciprofloxacin is not offered yet.** This model has no absorption phase.
- With **Adjust weight to fat-free mass** ticked, the weight terms use stanpumpR's pharmacokinetic weight. Unticked, they use total weight.
- **Children** are scaled from this adult model, which is an extrapolation.

### The MIC line

The line is free ciprofloxacin at 0.5 mg/L. That is the top of EUCAST's range for *Pseudomonas aeruginosa* treated at the high dose, the ICU pathogen the source studied. Ciprofloxacin is 20 to 40% bound to protein, so the line sits at 0.71 mg/L of total ciprofloxacin. The target is an exposure: the area under the curve over a day divided by the MIC should be at least 125. So there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
