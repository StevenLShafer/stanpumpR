### The model

Tang and colleagues (2023, *Crit Care* 27:164) studied intravenous polymyxin B in 105 intensive care patients in China with pneumonia caused by carbapenem-resistant bacteria. The median patient was 65 years old and weighed 55 kg, and 76 were men. Most got a loading dose of 100 mg and then 40 to 100 mg every 12 hours. The model has two compartments and no covariates:

- CL = 1.56 L/h, V1 = 12.5 L
- Q = 2.41 L/h, V2 = 29.9 L

Age, sex, weight, the liver tests, albumin and creatinine clearance did not improve the model. Polymyxin B is cleared almost entirely outside the kidney: only 4% of a dose appears in the urine (Sandri 2013). So the model has no renal term.

### Choices stanpumpR made

- **Body size.** The source has no size term, so every parameter is scaled by fat-free mass about the study's typical patient. A 70 kg man gets a clearance of 1.86 L/h. Sandri and colleagues (2013, 24 critically ill patients in Brazil) found clearance proportional to total body weight, 0.0276 L/h per kg, which gives 1.93 L/h at 70 kg and 1.52 L/h at Tang's 55 kg. Whether polymyxin B should be scaled by total weight instead is an open question.
- **Doses are in mg** of polymyxin B base, as clinicians and the 2019 international consensus guideline dose it. The US label doses in units: 10,000 units are 1 mg, so its 15,000 to 25,000 units/kg/day is 1.5 to 2.5 mg/kg/day. stanpumpR does not yet offer units.
- The label's intramuscular and intrathecal routes are not offered.
- With **Adjust weight to fat-free mass** unticked, the published values are used for every patient.

### The MIC line

The line is free polymyxin B at 2 mg/L, the breakpoint for the carbapenem-resistant *Acinetobacter* and Enterobacterales it is given for. Sandri found a median unbound fraction of 0.42, so the line sits at 4.8 mg/L of total polymyxin B. The target is an exposure, an area under the curve over a day of 50 to 100 mg·h/L, so there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
