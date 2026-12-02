### The model

This is the children's model of [baloxavir](help:drugs/baloxavir), chosen for children under 12 years and for patients heavier than the 217 kg that Koshimichi's adolescent and adult model studied. It is not offered on its own.

Retout and colleagues (*Clin Pharmacol Ther* 2026, doi 10.1002/cpt.70204) pooled six studies: 1795 patients aged 1 year and over, 245 of them under 12. The curve is plasma baloxavir after doses of baloxavir marboxil.

The model has two compartments and a lagged first-order absorption. Its parameters are apparent, for a non-Asian patient of 70 kg:

- **Clearance:** 11.02 L/h × (weight/70)^0.467.
- **Central volume:** 735 L × (weight/70)^0.887.
- **Peripheral compartment:** volume 260 L × (weight/70)^0.887, intercompartmental clearance 2.12 L/h × (weight/70)^0.467.
- **Absorption:** 1.39 per hour × (age/37)^0.242 (21% slower in women), after a lag of 0.223 hours.

Because clearance rises with weight less steeply than volume, the half-life is shorter in lighter patients.

### Covariates

- **Race:** an Asian patient's clearance is 50%, central volume 34% and intercompartmental clearance 39% lower. Enter the **Race** in the Patient Profile; not entered is non-Asian.
- **Age:** age speeds the absorption. It is held at 1 year below that, the youngest patient studied, so an infant's curve is an extrapolation.
- **Weight:** read with the patient's fat-free mass when [the scaling switch](help:models/fat-free-mass) is on.

Every parameter was read in the paper's full text.
