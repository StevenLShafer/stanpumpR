### What is plotted

The curve is the plasma concentration of pantoprazole, in mcg/mL. Pantoprazole suppresses gastric acid by binding the proton pump (H+/K+-ATPase) of the parietal cells irreversibly, so its effect lasts long after the drug has left the blood: the acid suppression follows the exposure, not the concentration at a given moment. The acid suppression is not plotted.

### The model

The model is William Knebel and colleagues' population model (*J Clin Pharmacol* 2011;51:333-345, doi [10.1177/0091270010366146](https://doi.org/10.1177/0091270010366146)), from Metrum Research Group and Wyeth, the analysis behind the Protonix labels' dosing for children. It pooled six trials: 22 children aged 1 to 16 years given a single intravenous dose, and 180 children from birth to 16 years with reflux given delayed-release tablets or granules, 922 concentrations in all. Half the children were under 8 months old, and 77 were born preterm.

It has two compartments. For a 10 kg girl the clearance is 1.93 L/h, the central volume 1.3 L, the peripheral volume 0.596 L and the intercompartmental clearance 0.23 L/h, each scaled by weight (to the 0.75 power for the clearances, in proportion for the volumes). Clearance also matures with age: it is half its mature value at 0.153 years (about 8 weeks) after a term birth, and at 0.211 years after a preterm one, and nearly mature by one year. The tablet is absorbed at 1.32 /h after a lag of 0.444 hours.

The source's other covariates, all on clearance, are used: a boy's clearance is 6% higher, a CYP2C19 poor metaboliser's 93% lower, and an African American child's 29% higher. These come from the Patient Profile's **CYP 2C19**, **Race** and **Gestational age at birth** fields. The source separated only poor metabolisers from everyone else, so the intermediate, rapid and ultrarapid phenotypes draw the same curve as normal. A birth before 38 weeks is preterm, the source's definition, and a blank gestational age is a term birth.

### Why this model

It is the only population model of pantoprazole that covers both the intravenous and the oral forms, and the largest. Its authors scaled it to a 70 kg adult who is not a poor metaboliser and found a clearance of 8.3 L/h and a steady-state volume of 13.3 L, against the 8 L/h and 11 L of the drug's new drug application.

### What to keep in mind

- **Adults are an extrapolation by weight.** For the reference man (70 kg, 170 cm, 35 years), a 40 mg tablet gives an area under the curve of 4.5 mcg·h/mL, against the label's 4.8 (range 1.4 to 13.3), but the peak comes earlier and lower than the label's, 1.8 mcg/mL at 1.3 hours against 2.5 mcg/mL at 2.5 hours: the absorption was fitted in children, and an adult's enteric-coated tablet leaves the stomach later. A 40 mg intravenous dose over 15 minutes peaks at 3.9 mcg/mL, against the label's 5.5 ± 1.4.
- **The tablet's bioavailability is taken as 1.** The source fixed it at 1 and fitted one clearance to the intravenous and oral data together, so its clearance already absorbs part of the true bioavailability, which the label gives as about 77%. As published, the model reproduces the label's oral area.
- **The terminal half-life is 3.4 hours** here, where the labels say about one hour. The slow phase carries little of the area, and the peripheral volume behind it is the source's least precise estimate.
- **Poor metabolisers** are the least certain covariate: the source had four, three of them preterm infants. Its factor is a 14-fold fall in clearance and a terminal half-life of 16.5 hours in an adult; the label says about a 10-fold fall in children and a half-life of 3.5 to 10 hours in adult poor metabolisers.
- **A curve assumes every dose was taken.** The source's oral doses were given in clinical trials; a patient taking tablets at home may take fewer than are entered, and then less than the curve shows ([Cautions](help:cautions), *A curve assumes the drug was taken*).
- **The granules are not offered.** In the source they were absorbed more slowly, with a bioavailability of 0.295 against the tablet, which its authors attribute to infants not taking the whole dose; in adults the label finds the granules bioequivalent to the tablet.
- **Liver disease** raises exposure five- to sevenfold (label) and is not represented. Kidney disease does not change the concentrations, and the model has no renal term.
- **Before 0.025 years** (about 9 days), the youngest age studied, the maturation is held at its value at that age. The intravenous label does not cover children under 3 months.

### Body size

Weight is the source's own covariate on every clearance and volume, and it is kept as fitted. With [the scaling switch](help:models/fat-free-mass) on, the weight it is evaluated at is the pharmacokinetic weight, the total weight that gives the patient's fat-free mass at the reference proportions; with it off, the patient's total weight. Nothing more is applied.

### Dose

Protonix tablets and Protonix I.V. are labelled as pantoprazole (the label's 40 mg is "equivalent to 45.1 mg of pantoprazole sodium"). Doses are entered as labelled. An adult's intravenous dose is given by injection over at least 2 minutes or by a 15-minute infusion; the label gives children (3 months and older) the 15-minute infusion only, 0.8 mg/kg under one year and 12.5 kg, or 10, 20 or 40 mg by weight. Enter a 15-minute infusion as a rate followed by 0 at 15 minutes: 160 mg/hr for 40 mg, or 3.2 mg/kg/hr for 0.8 mg/kg.

### The band

No band is drawn. No therapeutic plasma range for pantoprazole is established; the labels dose by indication, and children by age and weight to match the adult exposure.
