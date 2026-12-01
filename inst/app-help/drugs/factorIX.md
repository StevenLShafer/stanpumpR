### The model

The factor IX of [Kcentra](help:drugs/Kcentra), a four-factor prothrombin complex concentrate. It is not offered on its own: enter Kcentra, in units of factor IX, and this factor is drawn with the other three. Each IU of factor IX of Kcentra carries 1 (Kcentra is dosed in units of factor IX) IU of factor IX (Table 1 of the source).

The source is Ostermann and colleagues (*Thromb Haemost* 2007), the study behind the Kcentra label's pharmacokinetics: 15 healthy volunteers (8 men and 7 women, 41 years and 74.5 kg on average) given 50 IU/kg of Beriplex P/N (Kcentra) in about 19 minutes and sampled for 144 hours. The paper reports medians of each volunteer's own fit, not a population model; no population model of any prothrombin complex concentrate has been published. This model is derived from the medians: terminal half-life 16.7 hours, in vivo recovery 1.57 IU/dL per IU/kg, clearance 3.63 mL/kg/h and Vss 92.4 mL/kg. It is one compartment of the printed clearance, 3.63 mL/kg/h, and Vss, 92.4 mL/kg (Steven L. Shafer, 2026-11-29). No two-compartment model can have the printed medians: a terminal half-life cannot be shorter than ln 2 times Vss divided by clearance, 17.6 hours, and the printed one is 16.7. The model's half-life is therefore 17.6 hours, and its rise at the end of a bolus 1.08 IU/dL per IU/kg, 31% under the printed recovery, which was measured 5 minutes after a 19-minute infusion. The clearance and Vss, and so the area, are kept.

The Factor IX baseline field is shared with ALPROLIX (eftrenonacog alfa), whose blank is a severe haemophiliac's 0.5 IU/dL; for this factor a blank is 100 IU/dL. The label's mean terminal half-life, 42.4 hours, is carried by three volunteers whose half-lives exceeded 100 hours; without them Ostermann's mean was 23.7 hours.

### What is plotted

The patient's own factor IX activity plus the activity infused, in IU/dL (% of normal), by the one-stage clotting assay the source used. The patient's own activity is the Patient Profile's **Factor IX baseline**; a blank field is 100 IU/dL, normal activity, the source's healthy volunteers. A patient taking warfarin has much lower levels, which should be entered. No band is drawn: Kcentra is dosed to the INR, and no target level of this factor is established for reversing a vitamin K antagonist.

### Covariates

- **Size**: the parameters are per kilogram with no size covariate, so they are the cohort's: they are taken at the cohort's 74.5 kg and scaled by fat-free mass from the cohort's typical man and woman. With **Adjust weight to fat-free mass** unticked, every parameter is per kilogram of total weight, as published.
- **Age, sex, renal and hepatic function**: none in the model. The volunteers were 18 to 65 years old; the label is for adults.
- **Pregnancy**: nothing measured (see the pregnancy section below).

### What the model does not show

The volunteers were not anticoagulated and not bleeding. The label (12.3) cautions that their kinetics may not apply to a patient whose INR is raised by a vitamin K antagonist; a bleeding patient consumes factors, and the vitamin K given with Kcentra restores the patient's own production over the following hours. Neither is modelled, nor is the INR.
