Letermovir (Prevymis) prevents cytomegalovirus (CMV) infection and disease after a hematopoietic stem cell or kidney transplant. It inhibits the viral terminase complex. It is given by mouth or as a 1-hour intravenous infusion.

### The model

Prohn 2021 fitted 2888 concentrations from 399 people at steady state, 363 of them recipients of an allogeneic hematopoietic stem cell transplant (HSCT), aged 18 to 75 years and weighing 35 to 142 kg. The model is the one the Prevymis label's exposures come from.

- **Clearance:** 4.84 L/h. With ciclosporin it is 3.38 L/h.
- **Volumes:** central 19.7 L, peripheral 25.8 L (39% smaller in Asian patients: enter **Race** in the Patient Profile), intercompartmental clearance 1.54 L/h.
- **Absorption:** in HSCT recipients, 35% of an oral dose reaches the circulation (85% with ciclosporin), at 0.150 /h after a lag of 0.674 h. Healthy volunteers absorb almost all of it, ten times faster; the model uses the HSCT recipients' values, the patients letermovir is given to. (The label gives 56% in kidney transplant recipients without ciclosporin.)
- **Body size:** no parameter has a size term (weight did not improve the fit). When [the scaling switch](help:models/fat-free-mass) is on, every volume and clearance scales by fat-free mass, anchored at the study's cohort (75 kg, 51 years, 209 men and 190 women): the published values belong to the cohort as a whole, the weighted geometric mean of its typical man and woman, not to either one of them.

### Ciclosporin is not modelled

stanpumpR models no drug interactions here, so the curve is for a patient not taking ciclosporin. The label's dose with ciclosporin is 240 mg once daily, because ciclosporin lowers letermovir's clearance and raises its oral bioavailability: the label's median steady-state AUC is 60,800 ng·h/mL for 240 mg by mouth with ciclosporin, against 34,400 for 480 mg without it.

### Dose

The label's adult dose is 480 mg once daily by mouth or as a 1-hour intravenous infusion (240 mg with ciclosporin). Enter `480 mg PO qd` at time 0. The intravenous form is infused over 1 hour and never given as a bolus (the label), so it is offered only as a rate: enter `480 mg/hr` at the start of each infusion and `0 mg/hr` an hour later.

Without ciclosporin the model gives a steady-state AUC of 34,300 ng·h/mL by mouth and 99,200 intravenously for a typical patient, against the label's medians of 34,400 and 100,000 (its Table 12, which comes from this model).

### Peaks

The model reproduces exposure (AUC) but not peaks: Prohn found that virtually all of its predicted oral peaks were below those measured, and it does not describe the peak after an intravenous dose well either (its central volume has no between-patient variability, and the authors suggest a third compartment would be needed). Read the curve's peaks as low.

### An independent check

Royston 2025 measured troughs in 40 adult HSCT recipients in Geneva taking letermovir by mouth and found them about 1.8-fold lower than this model predicts (2.6-fold with ciclosporin). The curve may overstate the concentrations of patients outside the trials.

### Children and other patients

The label also doses children by weight and kidney transplant recipients; the model was fitted in adult HSCT recipients only, and its curve for a child is an extrapolation. Moderate and severe hepatic impairment raise exposure 1.6- and 3.8-fold, and renal impairment up to 1.9-fold (label); the model includes neither.

### What is not plotted

No concentration-response relation is plotted, and there is no band (no therapeutic range is established).
