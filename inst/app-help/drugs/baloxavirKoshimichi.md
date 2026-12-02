### The model

This is the adolescents' and adults' model of [baloxavir](help:drugs/baloxavir), chosen for patients from 12 years. It is not offered on its own.

Koshimichi and colleagues (*Antimicrob Agents Chemother* 2020, doi 10.1128/AAC.00119-20) pooled 13 studies: 1827 healthy subjects and patients with influenza, 664 of them at high risk of complications, aged 12 to 85 years and weighing 36 to 217 kg. The curve is plasma baloxavir after doses of baloxavir marboxil.

The model has three compartments and a lagged first-order absorption. Its parameters are apparent, for a non-Asian patient of 67.7 kg:

- **Clearance:** 10.8 L/h × (weight/67.7)^0.362.
- **Central volume:** 565 L × (weight/67.7)^0.833.
- **Peripheral compartments:** 141 L and 139 L, with intercompartmental clearances of 12.4 and 1.43 L/h, scaled by weight as the central volume and the clearance are.
- **Absorption:** 1.03 per hour (32% slower in women), after a lag of 0.345 hours.

For a 70-kg adult the half-lives are about 6, 38 and 88 hours (the label: 79 hours).

### Covariates

- **Race:** an Asian patient has a clearance 0.519 times and a central volume 0.564 times the non-Asian values. The authors note that the two factors are alike, so they may reflect bioavailability rather than clearance. Enter the **Race** in the Patient Profile; not entered is non-Asian.
- **Weight:** read with the patient's fat-free mass when [the scaling switch](help:models/fat-free-mass) is on.
- **Not kept:** age, renal and hepatic function, food and the risk factors for complicated influenza were tested and not kept.

Every parameter was read in the paper's full text.
