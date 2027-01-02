## What to look for

A 40-year-old man of 120 kg and 170 cm is given [dexmedetomidine](help:drugs/dexmedetomidine) per kilogram of his actual weight: 1 mcg/kg over 10 minutes, which is 120 mcg, and then 0.5 mcg/kg/h, which is 60 mcg/h, until four hours after the start. The model is that of Morse, Cortínez and Anderson (2020). It was fitted to children and adults, obese adults among them, and it asked how much of a patient's fat counts toward size. That is **normal fat mass**: fat-free mass plus a share of the fat, where the share is a property of the drug and of the parameter.

- **His fat-free mass is 71.1 kg and his fat 48.9 kg.** For the volumes the model estimated that 0.293 of the fat counts, so his normal fat mass is 71.1 + 0.293 × 48.9 = 85.4 kg. For clearance its authors found fat-free mass the better descriptor and fixed the share at 0, so the size that sets his clearance is his fat-free mass, to the three-quarter power.
- **Set him against a man of 70 kg of the same height and age**, whose fat-free mass is 54.5 kg and normal fat mass 59.0 kg. The heavy man's weight, and so his dose, is 71% larger. His volumes are 45% larger (177 L against 123 L at steady state) and his clearance 22% larger (1.05 against 0.86 L/min).
- **So the dose per kilogram gives him more drug than his body can dilute or clear.** His effect-site concentration peaks at 1.03 ng/mL, against 0.76 in the lean man. At four hours it is 0.82 against 0.61. If the infusion ran on, he would settle at 0.96 ng/mL against 0.68, which is 40% higher and above the shaded band (0.4 to 0.8 ng/mL).
- **He also takes longer to come down.** After the infusion stops, his effect-site concentration falls below 0.4 ng/mL in 90 minutes, and the lean man's in 47.
- **Neither total weight nor fat-free mass alone describes him.** A dose per kilogram of total weight assumes his volumes and his clearance are both 71% larger. Fat-free mass alone would make his volumes 30% larger. The model, from concentrations measured in obese patients, says 45% for the volumes and 22% for the clearance.

## Try next

- **Set the weight to 70 kg.** These are the lean man's curves: a peak of 0.76 ng/mL and 0.61 at four hours.
- **Put the weight back to 120 kg and change the infusion from 0.5 to 0.36 mcg/kg/h**, which is 43 mcg/h. At four hours the effect site now reads 0.63 ng/mL, close to the lean man's 0.61. That rate is the lean man's 35 mcg/h times 1.22, the ratio of the two clearances: a maintenance rate follows clearance, and clearance here follows fat-free mass.
- **Untick *Adjust weight to fat-free mass*** in the Patient Profile. Nothing changes. This model carries its own size terms, so the switch, which replaces a published scaling that takes no account of body composition, has nothing to replace. Tick the box again.
- **A woman of the same weight.** Put the infusion back to 0.5 mcg/kg/h, then change the sex to female and the height to 160 cm. Her fat-free mass is 55.8 kg, close to the lean man's, so her clearance is 0.87 L/min, almost his. Her dose is still 71% larger than his. At four hours her effect site reads 0.97 ng/mL, and at steady state it would be 1.15.

## Background

- **Normal fat mass** is fat-free mass + Ffat × (weight − fat-free mass). An Ffat of 0 is fat-free mass and an Ffat of 1 is total body weight. Holford and Anderson described it (*Eur J Pharm Sci* 2017;109S:S59-S64) as a way to let the data say how much of the fat matters for each parameter of each drug.
- **The estimates differ from drug to drug, and between clearance and volume.** Four models in the library carry an Ffat that their sources estimated or fixed:

| Drug | Source | Ffat for clearance | Ffat for volumes |
|---|---|---|---|
| Dexmedetomidine | Morse 2020 | 0, fixed | 0.293 |
| [Busulfan](help:drugs/busulfan) | McCune 2014 | 0.509 | 0.203 |
| [Ibuprofen](help:drugs/ibuprofen) | Morse 2022 | 0.863 | 0.718 |
| [Acetaminophen](help:drugs/acetaminophen) | Morse 2022 | 0.816 | 1, fixed |

- Acetaminophen's volumes were published on total body weight, which is an Ffat of 1. stanpumpR draws them that way only with *Adjust weight to fat-free mass* unticked. With the box ticked they follow fat-free mass, as its page explains.
- **Where a drug's source estimated no such share, stanpumpR takes it as 0**, for volumes and clearances alike. That is the fat-free-mass scaling described in [Scaling to fat-free mass](help:models/fat-free-mass), and it is stanpumpR's assumption, not a measurement. The table shows why it is an assumption: for three of these four drugs half or more of the fat counts toward clearance.
- The model is Morse JD, Cortínez LI and Anderson BJ, *J Clin Med* 2020;9:3480. Its clearance also carries a maturation with postmenstrual age, which is 0.98 at 40 years and the same for both men here. stanpumpR uses this model above one year of age.
- Related scenarios: [Busulfan in an infant: size, then maturation](help:scenarios/busulfan-size-and-maturation), [One fat-free mass, two patients](help:scenarios/same-fat-free-mass), [Obesity: dosing by weight against fat-free mass](help:scenarios/obesity-fat-free-mass) and [A five-year-old: adult models scaled to fat-free mass](help:scenarios/child-fat-free-mass).
- A predicted concentration is not a dose recommendation. See [Cautions](help:cautions).
