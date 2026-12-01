### One product, two drugs drawn

Bactrim is trimethoprim and sulfamethoxazole in a ratio of 1 to 5 by weight. A double-strength (DS) tablet holds 160 mg of trimethoprim and 800 mg of sulfamethoxazole, and a single-strength tablet half that. The intravenous product holds 16 mg/mL of trimethoprim and 80 mg/mL of sulfamethoxazole, and its label gives each dose "based on trimethoprim content".

Enter Bactrim in **mg of trimethoprim**, as US prescribers order it: a DS tablet twice daily is `160 mg PO bid`. Each mg of trimethoprim brings 5 mg of sulfamethoxazole. Steven Shafer chose this unit on 2026-12-01. Both components have an antibacterial effect of their own, so both are drawn, [trimethoprim](help:drugs/trimethoprim) and [sulfamethoxazole](help:drugs/sulfamethoxazole), each in its own panel. Clicking either panel opens the dose dialog for Bactrim.

The intravenous label gives every dose as an infusion over 60 to 90 minutes, never as a bolus, so enter an intravenous dose as a rate, not as `mg` or `mg/kg`, which stanpumpR gives at once. To enter 320 mg of trimethoprim over an hour, enter `320 mg/hr` at its start and `0 mg/hr` an hour later; for 5 mg/kg over an hour, `5 mg/kg/hr` and then `0 mg/kg/hr`.

### The model

Both components are from one study: Leegwater and colleagues (2024, *Clin Pharmacol Ther* 117:184-192, doi [10.1002/cpt.3421](https://doi.org/10.1002/cpt.3421)), in 168 hospitalised adults given the drug by mouth or intravenously. Each component's clearance follows the estimated glomerular filtration rate. The component pages give the parameters.

### What to keep in mind

- **Inpatients, not outpatients.** No population model of either component fitted in outpatients with a renal term was found. Compared with the label's healthy volunteers, the trimethoprim curve runs about 60% high; sulfamethoxazole agrees with the label's unacetylated drug.
- **No MIC line yet.** Susceptibility to the combination is tested with the two drugs together, so a line drawn on either panel alone would not mean what it does for a single drug. How to draw one is a decision for Steven Shafer.
- **Trimethoprim raises serum creatinine** by blocking its secretion, without changing filtration. An eGFR read during treatment therefore understates renal function, and the curve read from it runs high.
- **Adherence.** The curves assume every dose was taken; a patient at home may take less ([cautions](help:cautions)).
