### The model

Edwina and colleagues (2023, *Eur J Clin Pharmacol* 79:787-797) modelled intravenous fosfomycin in eight healthy men. Each was given 8 g every 8 hours and, on another occasion, 8 g followed by 1 g an hour, with dense plasma and urine sampling. The model has two compartments:

- CL = 6.34 L/h × (eGFR / 120)^0.774
- V1 = 10.2 L, Q = 11.8 L/h, V2 = 9.74 L

eGFR is the CKD-EPI estimate in mL/min for the patient's own body surface, not indexed to 1.73 m². It comes from the serum creatinine entered in the Patient Profile, or, if the field is blank, from a normal creatinine for the patient's age and sex. Fosfomycin is not metabolised and is not bound to plasma proteins. Almost all of it is filtered by the kidney.

### Choices stanpumpR made

- **The US product is CONTEPO**, fosfomycin disodium for injection, labelled in grams of fosfomycin (6 g every 8 hours, less when the creatinine clearance is 50 mL/min or below).
- **The label's clearance is higher.** The CONTEPO label gives healthy adults a clearance of 8.5 L/h and a volume of 27 L. For a 35-year-old 70 kg man with a normal creatinine this model gives 6.1 L/h and a steady-state volume of 17 L, so it predicts about a third more exposure than the label. Eight men is a small source, so this may change.
- **Oral fosfomycin tromethamine (Monurol) is not offered yet.** It needs an absorption source.
- **Body size.** Clearance carries body size through the eGFR. The volumes and the intercompartmental clearance are scaled by fat-free mass about the study's typical man. With **Adjust weight to fat-free mass** unticked, the published values are used.
- **Children** are scaled from this adult model, which is an extrapolation.

### The MIC line

The line is fosfomycin at 8 mg/L, EUCAST's breakpoint for intravenous fosfomycin against *Escherichia coli* from the urinary tract. Fosfomycin is not protein bound, so the line is also the total concentration. The target is an exposure, an area under the curve over a day of 25 to 83 times the MIC, so there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
