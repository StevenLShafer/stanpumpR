### The model

Bictegravir is given only in combination, so it is not dosed on its own. In stanpumpR it is given as [Biktarvy](help:drugs/Biktarvy): a tablet gives 50 mg of it. It is also in Bixlenvo (with lenacapavir), which the library does not yet offer.

The model comes from Ekobena and colleagues (*J Antimicrob Chemother* 2025;80:2782-2789, doi 10.1093/jac/dkaf297). They studied 572 people with HIV in the Swiss HIV Cohort Study during routine drug monitoring: 396 men and 176 women, aged 19 to 81 years (median 51), weighing 37 to 135 kg (median 74).

The model has one compartment and first-order absorption, with apparent (oral) parameters:

- **Absorption:** ka 0.64 /h, fixed by the authors because they had few early samples.
- **Volume:** V/F 10.9 L.
- **Clearance:** CL/F 0.46 L/h × exp(0.35 × ln(weight/70) − 0.20 × (age − 51)/51).

The curve is total bictegravir in plasma, more than 99% bound to protein. Sex, ethnicity, albumin and pregnancy were tested and not kept.

### Body size

The clearance carries the source's own weight term, evaluated at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. The volume has no size term in the source, so it is scaled by fat-free mass from Ekobena's typical patient (74 kg, 173 cm, 51 years). The age term is held at 18 years in younger patients.

### Checks

The Biktarvy label (Table 5) gives a steady-state AUC over 24 hours of 102 mcg·h/mL and a trough of 2.61 mcg/mL in adults with HIV. This model, at 70 kg and 51 years, gives 109 and 2.80, 7% above both. The label's median half-life is 17.3 h; this model's is 16.4 h.

### What is not plotted

There is no therapeutic range. The label gives a protein-adjusted EC95 of 0.162 mcg/mL. Ekobena compares troughs with a minimum of 760 ng/mL, 4.7 times that. A minimum is a floor rather than a target, so no band is drawn.

Antacids and supplements containing magnesium, aluminium, iron or calcium lower bictegravir's absorption, and so do strong inducers such as rifampin. The curves do not show either effect.

### Children

The model is an adult one. The label reports lower troughs in adolescents than in adults. There is no children's model in the library.

### Pregnancy

Powis and colleagues (*J Acquir Immune Defic Syndr* 2025;98:300-307) compared 24 women in the third trimester with the same women 6 to 12 weeks after delivery. CL/F was 2.07 times higher in pregnancy, and V/F 1.30 times higher, so exposure was about half. With **Pregnant** ticked, the model applies both ratios.
