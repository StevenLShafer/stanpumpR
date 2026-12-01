### The model

The factor VII of [Kcentra](help:drugs/Kcentra), a four-factor prothrombin complex concentrate. It is not offered on its own: enter Kcentra, in units of factor IX, and this factor is drawn with the other three. Each IU of factor IX of Kcentra carries 0.56 IU of factor VII (Table 1 of the source).

The source is Ostermann and colleagues (*Thromb Haemost* 2007), the study behind the Kcentra label's pharmacokinetics: 15 healthy volunteers (8 men and 7 women, 41 years and 74.5 kg on average) given 50 IU/kg of Beriplex P/N (Kcentra) in about 19 minutes and sampled for 144 hours. The paper reports medians of each volunteer's own fit, not a population model; no population model of any prothrombin complex concentrate has been published. This model is derived from the medians: terminal half-life 4.2 hours, in vivo recovery 2.43 IU/dL per IU/kg, clearance 7.06 mL/kg/h and Vss 41.8 mL/kg. It is two compartments: a central volume of 41.2 mL/kg (100 divided by the recovery), a peripheral volume of 0.6 mL/kg, a clearance of 7.06 mL/kg/h and an intercompartmental clearance of 0.18 mL/kg/h, closed exactly from the central volume, Vss, clearance and terminal half-life. It is almost one compartment.

Factor VII has the shortest half-life of the four, about 4 hours, so it falls first: the INR rises again as it falls unless vitamin K has restored the patient's own production, which is why the label gives vitamin K with Kcentra.

### What is plotted

The patient's own factor VII activity plus the activity infused, in IU/dL (% of normal), by the one-stage clotting assay the source used. The patient's own activity is the Patient Profile's **Factor VII baseline**; a blank field is 100 IU/dL, normal activity, the source's healthy volunteers. A patient taking warfarin has much lower levels, which should be entered. No band is drawn: Kcentra is dosed to the INR, and no target level of this factor is established for reversing a vitamin K antagonist.

### Covariates

- **Size**: the parameters are per kilogram with no size covariate, so they are the cohort's: they are taken at the cohort's 74.5 kg and scaled by fat-free mass from the cohort's typical man and woman. With **Adjust weight to fat-free mass** unticked, every parameter is per kilogram of total weight, as published.
- **Age, sex, renal and hepatic function**: none in the model. The volunteers were 18 to 65 years old; the label is for adults.
- **Pregnancy**: nothing measured (see the pregnancy section below).

### What the model does not show

The volunteers were not anticoagulated and not bleeding. The label (12.3) cautions that their kinetics may not apply to a patient whose INR is raised by a vitamin K antagonist; a bleeding patient consumes factors, and the vitamin K given with Kcentra restores the patient's own production over the following hours. Neither is modelled, nor is the INR.
