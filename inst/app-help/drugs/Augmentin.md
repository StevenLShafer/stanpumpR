### One product, one drug drawn

Augmentin is amoxicillin with clavulanate potassium. Its strengths are named by their amoxicillin: a 500 mg tablet holds 500 mg of amoxicillin and 125 mg of clavulanate, an 875 mg tablet 875 and 125. Enter Augmentin in **mg of amoxicillin**, as it is prescribed: one 875 mg tablet twice daily is `875 mg PO bid`. The curve is [amoxicillin](help:drugs/amoxicillin), drawn with the library's amoxicillin model. Clicking its panel opens the dose dialog for Augmentin.

Clavulanate is not drawn. It inhibits the bacterial beta-lactamases that destroy amoxicillin and has no antibacterial effect of its own; Steven Shafer decided on 2026-11-23 that a component given only inside a combination is not a drug of its own.

### Why amoxicillin's model serves

The Augmentin label (section 12.3) says that "amoxicillin serum concentrations achieved with AUGMENTIN are similar to those produced by the oral administration of equivalent doses of amoxicillin alone". Against the label's own Table 3 (14 healthy adults, light meal), the amoxicillin model for a 70 kg man gives:

| Regimen | Cmax, label | Cmax, model | AUC 0-24 h, label | AUC 0-24 h, model |
|---|---|---|---|---|
| 250 mg every 8 hours | 3.3 | 3.2 | 26.7 | 26.7 |
| 500 mg every 8 hours | 7.2 | 6.3 | 53.4 | 53.5 |
| 875 mg every 12 hours | 11.6 | 11.0 | 53.5 | 62.4 |

Concentrations in mcg/mL and areas in mcg·h/mL; the model's values are at steady state on the third day.

### Doses

Adults and children over 40 kg: 500 or 875 mg every 12 hours, or 250 or 500 mg every 8 hours. Children from 3 months: 25 to 45 mg/kg/day divided every 12 hours, or 20 to 40 mg/kg/day divided every 8 hours, by the amoxicillin, entered per dose (`22.5 mg/kg PO bid` for 45 mg/kg/day). The label notes that two 250 mg tablets are not the same as one 500 mg tablet, because they carry twice the clavulanate; the amoxicillin, which is what is drawn, is the same.

Augmentin XR (extended release) is not offered.

### What to keep in mind

The amoxicillin page gives the model, its population (non-obese, obese and post-gastric-bypass adults) and its MIC line. The curves assume every dose was taken; a patient at home may take less ([cautions](help:cautions)).
