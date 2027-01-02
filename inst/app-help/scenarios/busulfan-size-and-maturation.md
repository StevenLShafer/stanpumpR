## What to look for

A six-month-old boy of 7.9 kg and 68 cm is given one dose of [busulfan](help:drugs/busulfan), 0.8 mg/kg over two hours, which is 6.3 mg. That is the dose per kilogram its label gives to patients over 12 kg. The point here is what one dose per kilogram does in patients of different size and age. The model is that of McCune and colleagues (2014), fitted to 1,610 transplant recipients aged 0.1 to 66 years. It builds clearance in two steps.

- **Size first.** Clearance follows normal fat mass to the three-quarter power. Normal fat mass is fat-free mass plus a share of the fat, and for busulfan's clearance the share is 0.509. The boy's fat-free mass is 7.1 kg, so his normal fat mass is 7.5 kg, against the 62 kg to which the model's adult clearance of 11.4 L/h belongs. Size alone gives him 0.205 of that, 2.34 L/h. Per kilogram that is 4.9 mL/min/kg, where a man of 70 kg has 2.7: the smaller the patient, the more clearance per kilogram.
- **Then maturation.** Six months after a term birth his postmenstrual age is 66 weeks. The model's maturation function is half complete at 45.7 weeks and 90% complete at 119 weeks, a year and a half after a term birth. At 66 weeks it is 0.70, so his clearance is 0.70 of what size alone predicts: 1.63 L/h, or 3.4 mL/min/kg.
- **Together they put the highest clearance per kilogram in the toddler.** Size raises it as patients get smaller and immaturity lowers it in the youngest:

| Patient | Postmenstrual age, weeks | Maturation | Clearance by size alone, mL/min/kg | Clearance, mL/min/kg |
|---|---|---|---|---|
| 5 weeks, 4.5 kg, 55 cm | 45 | 0.49 | 5.8 | 2.8 |
| 6 months, 7.9 kg, 68 cm | 66 | 0.70 | 4.9 | 3.4 |
| 2 years, 12.5 kg, 87 cm | 144 | 0.93 | 4.4 | 4.1 |
| 5 years, 18.5 kg, 110 cm | 300 | 0.99 | 4.0 | 4.0 |
| 10 years, 32 kg, 138 cm | 560 | 1.00 | 3.5 | 3.5 |
| 40 years, 70 kg, 170 cm | 2,120 | 1.00 | 2.7 | 2.7 |

- **So one dose per kilogram gives different exposures.** In this boy the concentration is 894 ng/mL when the infusion ends and 257 ng/mL four hours later. The same 0.8 mg/kg in the 70 kg man gives 1,041 and 338. Four hours after the infusion the boy's concentration is 24% below the man's, because he clears the drug faster for his size.

## Try next

- **Born early.** Enter 28 in **Gestational age at birth**, which the Patient Profile shows while busulfan is in the dose table. His postmenstrual age is now 54 weeks and his maturation 0.59, so his clearance falls from 1.63 to 1.39 L/h, and four hours after the infusion his concentration is 321 ng/mL where it was 257. Empty the field again: blank means a term birth, 40 weeks.
- **Two years old.** Set the age to 2 years, the weight to 12.5 kg and the height to 87 cm. This is the patient with the most clearance per kilogram, 4.1 mL/min/kg. Four hours after the infusion his concentration is 195 ng/mL, 42% below the man's 338 on the same dose per kilogram.
- **The label's dose for a small child.** Busulfan's label gives 1.1 mg/kg to children of 12 kg or less. Put the patient back to 6 months, 7.9 kg and 68 cm, and change the infusion from 0.4 to 0.55 mg/kg/hr. Four hours after the infusion the concentration is 354 ng/mL, close to the man's 338 on 0.8 mg/kg.
- **An adult.** Set the age to 40 years, the weight to 70 kg and the height to 170 cm, with the infusion back at 0.4 mg/kg/hr: 1,041 ng/mL at the end of the infusion and 338 four hours later.
- **Untick *Adjust weight to fat-free mass*.** Nothing changes: the model carries its own size terms.

## Background

- **Size first, then maturation** is the order Anderson and Holford set out for describing clearance from infancy to adulthood (*Annu Rev Pharmacol Toxicol* 2008;48:303-332): standardize for size with a fixed exponent of three quarters, and what is left in the youngest patients is maturation, described by postmenstrual age because it begins before birth. Organ function comes third, and this model has no term for it.
- **Postmenstrual age** is the gestational age at birth plus the age since birth. stanpumpR takes the first from the **Gestational age at birth** field and assumes 40 weeks when it is blank, as McCune and colleagues did for every infant in their data.
- **Normal fat mass** is explained in [Dexmedetomidine in obesity: normal fat mass](help:scenarios/dexmedetomidine-obesity). For busulfan the share of fat that counts is 0.509 for clearance and 0.203 for the volumes, so the volumes stay between 0.61 and 0.71 L/kg at every age in the table while the clearance per kilogram varies by half.
- The model computes fat-free mass with the adult equations of Janmahasatian and colleagues at every age, as its authors did. stanpumpR's own fat-free-mass scaling multiplies those equations by the maturation function of Al-Sallami and colleagues; see [Covariates and body size](help:models/covariates).
- The model also lowers clearance by 6.8% from six hours after the first dose of a course and by 8.1% from 36 hours. A single dose on this plot meets only the first step, in its last two hours.
- The model is McCune JS, Bemer MJ, Barrett JS, Baker KS, Gamis AS and Holford NHG, *Clin Cancer Res* 2014;20:754-763. Everything on this page is that model as published. stanpumpR adds no scaling of its own to it.
- Busulfan is dosed to an exposure over the whole course, which this single dose does not show, and the plot has no band. A predicted concentration is not a dose recommendation. See [Cautions](help:cautions).
- Related scenarios: [One fat-free mass, two patients](help:scenarios/same-fat-free-mass), [A five-year-old: adult models scaled to fat-free mass](help:scenarios/child-fat-free-mass) and [Propofol in a five-year-old](help:scenarios/child-propofol).
