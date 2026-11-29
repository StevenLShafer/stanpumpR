### The model

Chotsiri and colleagues (*Malaria Journal* 2024;23:159) studied 28 men in Mali, 18 to 50 years old and 44 to 83 kg, some with normal G6PD activity and some deficient, none with malaria visible on a blood film. Each took one oral dose of 0.40, 0.45 or 0.50 mg/kg (17.6 to 41.5 mg) from a crushed 15 mg tablet after a fatty snack. Venous plasma was sampled to 24 hours.

The model has one compartment. The drug is absorbed through a chain of five transit compartments with a mean transit time of 0.563 hours. Its parameters are apparent oral ones, with the bioavailability fixed at 1:

- clearance 15.4 L/h × (weight/62.5)^0.75;
- volume 163 L × weight/62.5.

The weight terms are the paper's own, fixed allometry centred on the cohort's median weight of 62.5 kg. Age, malaria, the G6PD genotype and phenotype, and the CYP2D6 phenotype were tested, and none was kept. The half-life is 7.3 hours, against the paper's post hoc median of 7.4.

The paper gives the number of transit compartments and the mean transit time, but not how the transit rate is defined. stanpumpR uses the convention of the authors' group: the dose depot and the five transit compartments each empty at 6/MTT, 10.7 per hour. This puts the typical patient's plasma peak at 1.2 hours. The paper's median of individual peak times is 0.87 hours. With 63% variability between people in the transit time, the median of the individuals' peaks need not be the typical patient's peak.

Table 3 of the paper gives the area under the curve to 24 hours as 130 h·ng/mL. That cannot be right: a 32 mg dose cleared at 15.4 L/h gives about 2000 h·ng/mL. It is treated as a misprint.

### Other estimates of clearance

Published clearances of primaquine differ more than twofold:

- **Mihaly 1985** (five healthy men, an intravenous radiolabelled tracer with an oral dose) measured a bioavailability of 0.96 and a clearance of 24.2 ± 7.4 L/h. At 70 kg this model's clearance is 16.8 L/h, 31% lower.
- **The US label** (adults with vivax malaria taking 15 mg daily) gives an apparent clearance of 37.6 ± 14.7 L/h and a half-life of 5.6 hours.
- **Sridharan 2019** (53 adults in Mumbai, 31 of them with liver or kidney disease) gives 39.1 L/h.

So a patient like those in the label may have about half the exposure this curve shows. Food explains little of that: the label gives a 14% rise in exposure with a fatty meal. Steven L. Shafer chose Chotsiri 2024 on 29 November 2026, with all three estimates in front of him. It is the best-identified of the models: rich sampling, a modern assay and a weight term to scale with.

### Dose

Primaquine phosphate tablets contain 26.3 mg of the phosphate, equal to 15 mg of primaquine base. The label, like the paper, doses in base, so a dose is entered in mg of base. The label's regimen for the radical cure of vivax malaria is 15 mg of base daily for 14 days, given with chloroquine. The WHO's single low dose to block transmission of falciparum malaria is 0.25 mg/kg.

### A curve assumes every dose was taken

The model comes from one dose given under direct observation. The radical cure is 14 daily doses taken at home, and patients miss doses: see [A curve assumes the drug was taken](help:cautions). A patient at home may take less than the curve shows.

### What is not plotted

Primaquine's antimalarial activity, and its haemolysis in G6PD deficiency, are attributed to metabolites. The quinone-imine and orthoquinone are proposed, but neither has been measured in plasma. The paper also modelled carboxy-primaquine, the main circulating metabolite, which is not expected to be active, and the carbamoyl glucuronide. Neither is drawn. There is no therapeutic range for the parent drug, so no band is drawn.

### Who it is used for

Every patient. The model was fitted in adult men only. There is no children's model in the library yet: Goncalves 2017, a model of children aged 2 to 14 years, is waiting to be obtained. Its own weight terms are applied to everyone else. With [the scaling switch](help:models/fat-free-mass) on, the weight in them is the pharmacokinetic weight, as for every model with its own weight covariate.

### Pregnancy

Primaquine is contraindicated in pregnancy, because it can cause haemolysis in a G6PD-deficient fetus whatever the mother's G6PD status. No pharmacokinetics in pregnancy have been measured.
