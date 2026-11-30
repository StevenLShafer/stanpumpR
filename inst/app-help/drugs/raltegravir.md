### The model

The model comes from Gurjar and colleagues (*Pharmacogenomics J* 2023;23:14-20, doi 10.1038/s41397-022-00293-5), a sub-study of the NEAT001/ANRS143 trial. They studied 349 treatment-naive adults with HIV in 15 European countries, all taking raltegravir 400 mg twice daily with ritonavir-boosted darunavir. Each patient gave one sample at week 4 and one at week 24, 602 samples in all. The patients were 20 to 71 years old (median 37), weighed 41 to 135 kg (median 72), and 88% were men.

The model has two compartments and first-order absorption, with apparent (oral) parameters:

- **Absorption:** ka 1.12 /h, no lag.
- **Central volume:** Vc/F 194 L.
- **Distribution:** Q/F 13.0 L/h to a peripheral Vp/F of 117 L.
- **Clearance:** CL/F 55.8 L/h.

With one sample per visit, the authors used the estimates of an earlier study (Arab-Alameddine 2012) as priors for every parameter except the clearance. They tested weight, age, sex, ethnicity and the UGT1A1 and SLC22A6 genotypes on the clearance and kept none. Patients with two copies of UGT1A1\*28 had a clearance 21% lower, which was not significant.

The curve is total raltegravir in plasma. Raltegravir is about 83% bound to plasma protein.

### Body size

No parameter in the source carries a size term. Weight was tested on the clearance and not kept, but a cohort of similar weights cannot show that size does not matter, so every volume and clearance is scaled by fat-free mass from Gurjar's typical patient when [the scaling switch](help:models/fat-free-mass) is on. The paper prints no height, so the heights are the mean adult heights of men and women born in 1974 in six Western European countries (NCD Risk Factor Collaboration, *eLife* 2016), less the small loss with age: 176.8 cm for men and 163.5 cm for women. A patient like Gurjar's typical patient (72 kg, 37 years) receives the published values.

### Other antiretrovirals

Every patient took ritonavir-boosted darunavir, which the Isentress label lists among the drugs with no clinically meaningful effect on raltegravir at 400 mg twice daily, so the model is used without a correction. Raltegravir is cleared mainly by UGT1A1. Its concentrations are raised by atazanavir and lowered by rifampin and by aluminium and magnesium antacids. None of these interactions is modelled.

### Checks

At 400 mg twice daily, at steady state, for Gurjar's typical patient, this model gives:

| | This model | Gurjar's post hoc means | Isentress label (6 patients) |
|---|---|---|---|
| AUC over 12 hours (mg·h/L) | 7.17 | 8.70 | 6.36 |
| Peak (mg/L) | 1.34 at 1.5 h | 1.44, Tmax 1.5 h | 2.0 |
| 12-hour concentration (mg/L) | 0.148 | 0.29 | 0.063 |
| Half-life (h) | 1.8 and 8.3 | 9.13 | about 1 and about 9 |

The label's values are geometric means converted from micromolar (molecular weight 444.42). Gurjar's are means of a highly variable quantity: the 12-hour concentration has a coefficient of variation of 205%, so its mean lies far above its median. Raltegravir's concentrations vary greatly between patients and from one dose to the next in the same patient.

### Dose

The model is that of the 400 mg film-coated tablet, taken as one tablet twice daily, with or without food. Doses are entered in mg of raltegravir, as labelled (the tablet holds 434.4 mg of raltegravir potassium, equivalent to 400 mg of raltegravir).

The label says three other forms have higher bioavailability than the 400 mg tablet, without giving a ratio: the chewable tablet, the oral suspension, and the 600 mg tablet of Isentress HD, taken as 1200 mg once daily. The model would draw them too low, so their doses are not offered. The children's doses by weight use the chewable tablet and the suspension, and are not offered for the same reason.

### A curve assumes every dose was taken

Raltegravir is taken at home twice a day, and patients miss doses: see [A curve assumes the drug was taken](help:cautions).

### Children

The model is an adult one. The label reports exposures in children on the 400 mg tablet (25 kg or more: AUC over 12 hours 14.1 µM·h, 12-hour concentration 233 nM) that are similar to adults'. There is no children's model in the library.

### What is not plotted

There is no therapeutic range for plasma raltegravir. Gurjar found no relation between exposure and virological failure, the change in CD4 count or integrase resistance at 400 mg twice daily. The IMPAACT P1026s study of pregnancy used a 12-hour concentration of 0.035 mg/L, the 10th percentile in non-pregnant adults, as its target. The label reports that most children had troughs above 45 nM (0.020 mg/L). Neither is a therapeutic range, so no band is drawn.

### Pregnancy

Raltegravir's exposure falls in late pregnancy. Blonk and colleagues (*Clin Infect Dis* 2015;61:809-816) measured 22 women in the third trimester and again postpartum: the AUC over 12 hours fell to 0.71 of the postpartum value. Zheng and colleagues (*Antimicrob Agents Chemother* 2020;64:e00759-20) fitted a population model in 43 women and found clearance 37% higher in pregnancy. With **Pregnant** ticked, the clearance is multiplied by 1/0.71 = 1.41.

Watts and colleagues (IMPAACT P1026s, *J Acquir Immune Defic Syndr* 2014;67:375-381) found a larger fall in the median AUC (5.4 against 11.6 mcg·h/mL postpartum), but their clearances did not differ significantly. Zheng also found absorption slower in pregnancy, which this model does not carry.
