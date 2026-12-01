### The model

Alqahtani and colleagues (2018, *Antimicrob Agents Chemother* 62:e02241-17) studied 78 adults having coronary artery bypass surgery with cardiopulmonary bypass in Riyadh. The patients were 18 to 80 years old, weighed 41 to 112 kg, and 76% were men. They were given 1.5 g before incision, then 1.5 g every 12 hours or 1 g every 8 hours for 48 hours. All 468 samples came from the radial artery, which is why stanpumpR prefers this model for adults: the brain and the other organs see the arterial concentration.

The model has two compartments. Clearance is 3.43 L/h × (creatinine clearance / 78.5)^0.56, the creatinine clearance by Cockcroft-Gault. V1 is 3.88 L, Q 22.2 L/h and V2 5.7 L. A blank serum creatinine is taken as normal for the patient's age and sex (0.9 mg/dL in men, 0.8 in women).

### When stanpumpR uses it

This is one of [three cefuroxime models](help:drugs/cefuroxime). stanpumpR uses it for adults within the study's 18-80 years and 41-111.8 kg.

### Choices stanpumpR made

**The renal floor.** The power term would give no clearance at all with no renal function, so the creatinine clearance is held at 1 mL/min or more. That gives a clearance of 0.29 L/h and a half-life of about a day, near what is reported in anuria. Nothing above 1 mL/min changes. This is a recommendation awaiting Steven Shafer's decision.

**Body size.** Clearance already carries weight through Cockcroft-Gault, so it takes no further size factor. The volumes and Q have no size term of their own. stanpumpR scales them by fat-free mass about the study's typical patient (76.7 kg, 54 years, BMI 28.6, 76% men), so a patient like the study's gets the published values. With **Adjust weight to fat-free mass** unticked, they are the published values for everyone.

Cardiopulmonary bypass itself was not a covariate in the final model, so the plot does not change at bypass.
