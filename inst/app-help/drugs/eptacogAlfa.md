### The model

Recombinant activated factor VII (eptacog alfa; NovoSeven RT) is a bypassing agent. It is approved for bleeding in haemophilia with inhibitors, congenital factor VII deficiency, acquired haemophilia and Glanzmann's thrombasthenia, and is given off label for massive bleeding in surgery and trauma. Its model is that of Klitgaard and colleagues (*Crit Care* 2006). They studied 230 patients with blunt or penetrating trauma, 16 to 64 years old (mean 32) and 83% of them men, in the two randomised trials of rFVIIa in trauma. Patients received 200 mcg/kg after their eighth unit of red cells, then 100 mcg/kg one and three hours later.

The model has two compartments, every parameter per kilogram of body weight:

- clearance 40.45 mL/kg/h, central volume 89 mL/kg, intercompartmental clearance 24 mL/kg/h, peripheral volume 31 mL/kg;
- initial and terminal half-lives of 0.57 and 2.38 hours (the paper: 0.6 and 2.4).

Clearance rose with the red cells transfused after the dose: 40.45 × 1.014^(units − 8.7) mL/kg/h, from 36 mL/kg/h with none to 62 with 40 units. Klitgaard attributes the rise to bleeding and volume replacement. stanpumpR has no field for the units transfused after the dose, which are known only afterwards. It holds them at the trial's mean of 8.7 units, because a patient given rFVIIa is bleeding (Steven L. Shafer, 2026-11-28). With no bleeding the model's 36 mL/kg/h matches the healthy volunteers' 33 to 37 (the label, Table 4).

### What is plotted

The curve is the concentration of rFVIIa in ng/mL, above the patient's own factor VII. Klitgaard measured factor VII coagulant activity (FVII:C) in U/mL. That clotting assay counts the patient's own factor VII (about 0.3 U/mL in these patients) with the drug. The model's volumes and clearances do not depend on the unit, so a dose in micrograms gives a mass concentration directly.

Klitgaard equates FVII:C with molar concentrations: 65 U/mL is about 43 nM, and 40 U/mL about 26 nM. At the label's molecular mass of about 50 kDa, the trials' target of an average FVII:C above 40 U/mL is about 1,300 ng/mL. That is a derived conversion: Klitgaard's own areas imply about 31 U of FVII:C per microgram, and the label's healthy volunteers about 34. It is also a trial's dosing aim, not a validated range. The label (5.4) states that no laboratory measure, PT/INR, aPTT or FVII:C, has been shown to correlate with achieving haemostasis, so no band is drawn.

### Who else has been studied

Klitgaard and Nielsen (*Br J Clin Pharmacol* 2008) reviewed fourteen Novo Nordisk studies. They found two groups:

- Clearance near 30 to 40 mL/kg/h: healthy volunteers, adults with haemophilia, and patients with cirrhosis who were not bleeding.
- Clearance near 60 to 90 mL/kg/h: children with haemophilia, patients with congenital factor VII deficiency, and adults bleeding heavily during liver transplantation or resection.

The trauma patients of this model lie between them, near the lower group at the mean transfusion. The label gives per-kilogram clearance in children with haemophilia 82% (2 to 5 years) and 42% (6 to 12 years) higher than in adults. The model is adult and is not changed for a child, who is drawn with the adult model, scaled by size.

### Covariates

- **Size**: every parameter is published per kilogram. As for the library's other per-kilogram models, the 70 kg values are scaled by fat-free mass, volumes and clearances separately; with **Adjust weight to fat-free mass** unticked, every parameter is per kilogram of total weight, as published. Klitgaard tested body weight and did not keep it as a further covariate.
- **Red cells transfused**: held at 8.7 units (above).
- **Age, sex, renal and hepatic function**: none in the model.
- **Pregnancy**: nothing measured (see the pregnancy section below).

### Product and doses

NOVOSEVEN RT comes in vials of 1, 2, 5 and 8 mg. Doses are in `mcg/kg` (the label's unit; 90 mcg/kg every 2 hours for bleeding in haemophilia with inhibitors), or `mcg` and `mg`. A continuous infusion, studied but not approved, is `mcg/kg/hr`. Klitgaard's trauma regimen is `200 mcg/kg` at 0, then `100 mcg/kg` at 60 and 180 minutes. The trials used NovoSeven, the original formulation, which the label (12.3) finds pharmacokinetically equivalent to NovoSeven RT. Eptacog beta (Sevenfact), a different recombinant factor VIIa, is not this model.
