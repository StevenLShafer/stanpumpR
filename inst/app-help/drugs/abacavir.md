### The model

The model comes from Tikiso and colleagues (*Br J Clin Pharmacol* 2022;88:403-415, doi 10.1111/bcp.14984). They pooled four studies of 230 African children living with HIV, aged 0.1 to 12.8 years and weighing 2.5 to 30 kg, with 2760 concentrations. The children took abacavir by mouth twice daily, mostly 8 mg/kg, as the oral solution or the tablet with lamivudine.

The model has two compartments. Absorption passes through a short chain of transit compartments (a mean delay of 6.2 minutes) into a depot emptied at 2.29 /h. The parameters are apparent (divided by the bioavailability), at 9.8 kg:

- **Clearance:** CL/F 10.7 L/h × (weight/9.8)<sup>0.75</sup> × maturation.
- **Volumes:** V1/F 11.0 L and V2/F 3.33 L, each × weight/9.8, with Q/F 1.10 L/h × (weight/9.8)<sup>0.75</sup>.
- **Maturation:** clearance matures with postmenstrual age, as PMA<sup>2.57</sup> / (8.10<sup>2.57</sup> + PMA<sup>2.57</sup>) with PMA in months. The source had no gestational ages and assumed 9 months for every child, so stanpumpR takes PMA as the age plus 9 months. Clearance is then 64% of mature at 0.1 years, the youngest child studied, and 90% at 10 months. Below 0.1 years the maturation is held at its value for 0.1 years, because the source has no younger children. (The paper's text says 54% at birth, which its own equation does not give: it gives 57%.)

The curve is total abacavir in plasma; about half is bound to protein.

### Adults

The children weighed at most 30 kg, so an adult's curve is an extrapolation by weight. At 70 kg the model's clearance is 46.8 L/h. That agrees with Jullien's model in 188 adults (47.5 L/h), and its AUCs are within 7% of the Ziagen label's. Its steady-state peak is 22% below the label's mean, within the label's standard deviation, and its single-dose peak is 9% above it:

| Adult, 70 kg | This model | Ziagen label |
|---|---|---|
| 300 mg twice daily, AUC over 12 h at steady state (mcg·h/mL) | 6.41 | 6.02 ± 1.73 |
| 300 mg twice daily, peak at steady state (mcg/mL) | 2.34 | 3.0 ± 0.89 |
| 600 mg once, peak (mcg/mL) | 4.63 | 4.26 ± 1.19 |
| 600 mg once, total AUC (mcg·h/mL) | 12.8 | 11.95 ± 2.51 |

These are computed with [the scaling switch](help:models/fat-free-mass) off, so that the source's parameters are used as printed.

### The other drugs

The model's typical child took lopinavir/ritonavir, which speeds abacavir's glucuronidation; in adults it lowers exposure by about 30% (Waters 2007). Most patients now take abacavir with dolutegravir, which the authors expect to give higher exposure. Because the model's adult clearance already agrees with the label, stanpumpR uses it as published. The source also measured these effects, which are not applied:

- **Efavirenz:** clearance 12% higher.
- **Rifampicin with super-boosted lopinavir:** bioavailability 29% lower.
- **The first dose:** clearance 18% lower than at steady state.
- **Malnutrition:** at the start of nutritional rehabilitation, bioavailability 115% higher and clearance 64% lower, both waning with a half-life of 12 days.
- **Formulation and timing:** the abacavir/lamivudine tablet is absorbed 25% more slowly than the solution, and an evening dose's absorption starts 2.5 hours later. The curve is the solution's, with no evening delay.

### Body size

Weight is the source's own covariate on every clearance and volume, so it is kept as fitted and evaluated at the pharmacokinetic weight when the scaling switch is on.

### Dose

Doses are entered in mg of abacavir, as labelled (a Ziagen tablet holds abacavir sulfate equal to 300 mg of abacavir):

- **Adults:** 300 mg twice daily or 600 mg once daily.
- **Children from 3 months:** 8 mg/kg twice daily or 16 mg/kg once daily of the oral solution, at most 600 mg a day; tablets by weight band from 14 kg.

Abacavir is also in Epzicom (with lamivudine) and Triumeq (with dolutegravir and lamivudine); enter its abacavir dose here.

### Before the first dose

Screen for HLA-B\*5701 before starting abacavir: carriers are at high risk of a hypersensitivity reaction, and the label contraindicates it for them. This does not change the pharmacokinetics.

### A curve assumes every dose was taken

The model was fitted to concentrations measured at study visits, around doses whose times were recorded. A patient taking abacavir at home who misses or delays doses will have less exposure than the curve shows. See [A curve assumes the drug was taken](help:cautions).

### What is not plotted

There is no therapeutic range for plasma abacavir. The active moiety is carbovir triphosphate inside cells, which is not plotted.

### Pregnancy

Pregnancy does not change abacavir's total exposure. Two paired studies, Best 2006 (300 mg twice daily) and Schalkwijk 2016 (600 mg once daily), found ratios of third-trimester to postpartum AUC of 1.04 and 1.05. Best also found a peak 21% lower in the third trimester, which Schalkwijk did not (ratio 1.00). Nothing is changed when **Pregnant** is ticked.
