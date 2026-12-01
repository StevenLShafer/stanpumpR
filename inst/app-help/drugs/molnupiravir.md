### The model

Molnupiravir is a prodrug. During or after absorption it is converted to NHC (β-D-N4-hydroxycytidine), which is what circulates; molnupiravir itself is not detectable in plasma. Cells take up NHC and convert it to its active triphosphate, which is not modelled. **The curve is plasma NHC in ng/mL.**

The model comes from Bihorel and colleagues (*CPT Pharmacometrics Syst Pharmacol* 2023, doi 10.1002/psp4.13031). They studied 1207 adults: 100 healthy volunteers and 1107 patients with COVID-19, aged 18 to 91 years (median 46) and weighing 36 to 172 kg (median 85). Doses ranged from 50 to 1600 mg.

The model has two compartments, and its parameters are apparent values (divided by the bioavailability):

- **Clearance:** 70.6 L/h at 80 kg.
- **Central volume:** 63.9 L in a man with a BMI of 28.
- **Peripheral:** volume 68.3 L, intercompartmental clearance 2.99 L/h.
- **Absorption:** the drug passes through a chain of transit compartments, with a mean transit time of 0.435 hours, and is then absorbed at 0.797 per hour.

The model works in moles. One mg of molnupiravir becomes 0.787 mg of NHC, the ratio of their molecular weights (259.2 and 329.31). The bioavailability of 0.787 in the absorption table below is this conversion, not a measured fraction absorbed. The model's parameters are apparent, so the fraction absorbed is inside them.

The half-lives are 0.6 and 16.5 hours. Most of each dose is gone within the 12-hour dosing interval.

### Covariates

- **Weight:** clearance goes as (weight/80)^0.412.
- **BMI:** the central volume is in proportion to BMI.
- **Sex:** the central volume is 33% smaller in women.
- **Other covariates:** age, race, renal function and hepatic function were tested and had no clinically important effect, within the patients studied: mild and moderate renal impairment, and mild hepatic impairment. The fact sheet says the pharmacokinetics have not been evaluated at an eGFR below 30 mL/min/1.73 m², on dialysis, or in moderate or severe hepatic impairment; for those patients the curve is an extrapolation.

When [the scaling switch](help:models/fat-free-mass) is on, weight and BMI are read with the patient's fat-free mass. The intercompartmental clearance and peripheral volume carry no size term in the source. When the switch is on they scale by fat-free mass, anchored at the source's typical patient (85 kg, 46 years, BMI 30.4).

### The transit chain

Bihorel's absorption uses 7.84 transit compartments. A chain must have a whole number of compartments, so stanpumpR uses 9 with the same mean transit time. After one 800-mg dose the curve differs from the exact 7.84-compartment input by at most 0.1% of the peak.

The curve is for a capsule taken fasting or with a standard meal. A high-fat meal lengthens the transit about fivefold. The fact sheet reports that this lowers the peak by about a third without changing the AUC; the model does not include it.

### Checks

These checks are for an 80-kg, 46-year-old man with a BMI of 28, taking 800 mg every 12 hours, with [the scaling switch](help:models/fat-free-mass) off:

| Steady state | This model | Lagevrio fact sheet, Table 2 (patients, geometric mean) |
|---|---|---|
| AUC over 12 h (ng·h/mL) | about 8900 | 8260 |
| Peak (ng/mL) | about 2970 | 2330 (2970 in healthy subjects) |

For Bihorel's reference man (78 kg, BMI 28), the model peaks at about 11,500 nmol/L 1.4 hours after a dose; the paper reports about 11,400 nmol/L at about 1.5 hours.

### Dose

Lagevrio is 800 mg (four 200-mg capsules) every 12 hours for 5 days. Enter it as `800 mg PO bid` at time 0 and `0 mg PO bid` at 120 hours to end the course; without the 0 the schedule continues to the end of the plot. It is authorised in the United States under an Emergency Use Authorization for adults, not approved, and is not authorised for patients under 18 years. The fact sheet does not recommend it in pregnancy.

### What is not plotted

No band is drawn. The sponsor's exposure-response analysis ties the response to the NHC AUC over 12 hours. Bihorel used bounds of 0.7 to 2.0 times the reference exposure to judge subgroups, which is not a concentration target.
