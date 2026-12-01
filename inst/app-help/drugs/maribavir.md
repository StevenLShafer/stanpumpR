Maribavir (Livtencity) treats cytomegalovirus (CMV) infection after a transplant that has not responded to ganciclovir, valganciclovir, cidofovir or foscarnet. It inhibits the viral UL97 protein kinase.

### The model

Sun 2025 fitted 7431 plasma concentrations from 930 people: 206 healthy volunteers and 724 transplant recipients with CMV, weighing 36 to 141 kg. Every parameter is apparent (divided by the bioavailability).

- **Clearance:** 3.94 L/h at 70 kg in healthy volunteers, 32% lower (× 0.678) in transplant recipients with CMV. Maribavir is given only to such patients, so that factor is applied to every patient here: 2.67 L/h at 70 kg.
- **Weight:** clearances scale as (weight/70)^0.301 and volumes as (weight/70)^0.536, the exponents the source estimated. When [the scaling switch](help:models/fat-free-mass) is on, weight is read with the patient's fat-free mass.
- **Absorption:** after a lag of 0.212 h, at a rate that falls with the size of the dose, 0.697 /h × (dose/800 mg)^−1.02: 1.41 /h at 400 mg. Each dose size is simulated as its own system and the curves are added. The dose in that term is held to the 50 to 1600 mg studied.
- **Not applied:** strong CYP3A4 inhibitors lower clearance by 29% and strong inducers raise it 2.3-fold, and proton-pump inhibitors slow absorption; the curve is for a patient taking none of them. Age, sex, race and the type of transplant had no effect.

### Dose

The label's dose is 400 mg twice daily, for adults and for children 12 years and older weighing at least 35 kg. Enter `400 mg PO bid` at time 0. Steady state is reached within 2 days.

At that dose the model gives a steady-state AUC of 150 µg·h/mL at 70 kg, against the geometric mean of 142 µg·h/mL in Sun 2025's Table 3, which the label reprints (Table 6).

### What is not plotted

There is no concentration-response relation: Sun 2025 found the clearance of CMV unrelated to exposure, while nausea and vomiting rose with it. No band is drawn. Maribavir is 98% bound to plasma proteins; the curve is the total plasma concentration.
