### The model

Dalla Rosa and colleagues (2025, *J Antimicrob Chemother* 80:1893-1901) studied oral amoxicillin in 50 Brazilian adults aged 24 to 50: 30 without surgery (some of them obese) and 20 after a Roux-en-Y gastric bypass. Thirty-nine were women. The model has one compartment:

- CL/F = 27.01 L/h × (adjusted body weight / 66 kg) × (age / 35.8 years)^−0.67
- V/F = 23.57 L × (adjusted body weight / 66 kg)

Absorption has two parts. After 0.39 hours, 49% of the dose enters the circulation at a constant rate over 1.1 hours. The other 51% is then absorbed first order (0.98 per hour) from 1.49 hours. This shape reproduces the double peak many of the volunteers showed. In obese patients (BMI 30 or more) the relative bioavailability is 0.92.

Adjusted body weight is ideal body weight plus 40% of the excess over it. The paper does not say which ideal-weight formula it used; stanpumpR uses Devine's.

### Choices stanpumpR made

- **Gastric bypass is not applied.** The Patient Profile has no field for it, so every patient is taken as not having had the surgery. After a bypass the source found the bioavailability nearly halved (0.57).
- **No renal term.** Amoxicillin is cleared mostly unchanged by the kidney, but the study's patients all had normal renal function, and no renal measure improved the model. The label reduces the dose only when the GFR is below 30 mL/min.
- **Age** lowers clearance as a power of age. The study covered 24 to 50 years, so older ages are extrapolated, and under 18 the term is held at its value at 18.
- **Children** are scaled linearly on weight from this adult model, which is an extrapolation.
- With **Adjust weight to fat-free mass** ticked, adjusted body weight is computed from stanpumpR's pharmacokinetic weight; unticked, from total weight.

### Checks

- **The US label:** an 875 mg tablet gives an area under the curve of 35.4 ± 8.1 mg·h/L. The model gives 32.4 for a 35.8-year-old with an adjusted body weight of 66 kg.
- **de Velde 2016** (28 healthy men): 500 mg twice daily gave 17.2 mg·h/L per dose, an apparent clearance of 29 L/h against this model's 27. De Velde found that absorption saturates: 875 mg gave 14% less exposure per milligram than 500 mg. This model's absorption is linear, so it does not show that.
- **Mellon 2020** (27 obese adults, median 109 kg, given co-amoxiclav by vein and by mouth; not used to build this model): an apparent clearance of 18.3 L/h and a volume of 19.3 L. For their median patient this model gives 21.5 L/h and 22.1 L with **Adjust weight to fat-free mass** ticked, 17% and 14% higher, and 26.9 L/h with it unticked, 47% higher. So the default setting is the closer one for a very obese patient.

### The MIC line

The line is free amoxicillin at 1 mg/L, the top of EUCAST's range for *Streptococcus pneumoniae* treated with oral amoxicillin. Amoxicillin is about 20% bound, so the line sits at 1.25 mg/L of total amoxicillin. The target is a time above the MIC (40% of the dosing interval), so there is no band. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).
