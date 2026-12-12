### The model

No adult population model of cetirizine has been published, so stanpumpR derived this one (Steven Shafer's decision, 3 December 2026), as it derived [methylene blue's](help:drugs/methyleneBlue) from its label.

The FDA's review of intravenous cetirizine (Quzyttir, NDA 211415, 2019, Table 16) reports study ETTAU-01. In this study 24 healthy adults, fasting, were given 10 mg of cetirizine hydrochloride intravenously over 1 to 1.5 minutes and, on another occasion, as a 10 mg Zyrtec tablet. The geometric means were:

| | Intravenous 10 mg | Tablet 10 mg |
|---|---|---|
| Peak | 1162 ng/mL at 0.03 h (1.8 min) | 313 ng/mL at about 1 h |
| Area under the curve | 2694 ng·h/mL | 2617 ng·h/mL |
| Half-life | 7.7 h | |

Five numbers fix a two-compartment model with first-order absorption exactly, with no freedom left. They are the clearance (the dose over the intravenous area), the bioavailability (the ratio of the areas, 0.97), the half-life, the intravenous peak and the tablet's peak and its time:

- CL = 3.71 L/h
- V1 = 8.33 L, V2 = 25.4 L, Q = 10.0 L/h
- ka = 0.823 /h, F = 0.97

The model's volume at steady state, 33.7 L (0.48 L/kg), matches the 0.45 L/kg of the old Zyrtec prescribing information. Its clearance and terminal volume (41 L) are close to those Desager found in 16 young adults (3.2 L/h and 39 L, as Pitsiu 2004 quotes them). Taken once daily, 10 mg reaches a peak of 338 ng/mL at steady state, against the label's 311 ng/mL. None of these entered the derivation.

### When stanpumpR uses it

This is one of [two cetirizine models](help:drugs/cetirizine). stanpumpR uses it from 16 years.

### Choices stanpumpR made

- **A renal term from the label's groups.** The derivation has no patients with renal impairment, so clearance is multiplied by a ramp built from the label's renal groups: 1 at a Cockcroft-Gault creatinine clearance of 42 mL/min or more (mild impairment, "similar" to normal), 0.30 at 31 or less (moderate impairment and haemodialysis, "a 70% decrease"), and linear between. The volumes do not change, as Matzke 1987 found, so the terminal half-life lengthens about 2.9-fold at the lower plateau (the label's 3-fold). There is no age term beyond Cockcroft-Gault's; see [cetirizine](help:drugs/cetirizine).
- **Body size.** The review prints no weights for its 24 adults, so the values belong to the 70 kg reference man and are scaled by fat-free mass. With **Adjust weight to fat-free mass** unticked they are the derived values for everyone.
