### The model

Sulfamethoxazole is drawn as a component of [Bactrim](help:drugs/Bactrim), which is dosed in mg of trimethoprim, each mg bringing 5 mg of sulfamethoxazole.

Leegwater and colleagues (2024, *Clin Pharmacol Ther* 117:184-192, doi [10.1002/cpt.3421](https://doi.org/10.1002/cpt.3421)) fitted routine drug monitoring in 168 hospitalised adults in three Dutch hospitals. The model has one compartment with first-order absorption, and all of each oral dose is absorbed:

- CL = 0.97 L/h × (eGFR / 68)^0.27, where eGFR is the CKD-EPI estimate in mL/min/1.73 m²
- V = 37.0 L
- absorption rate 0.978 per hour

For the reference man (eGFR 110) the clearance is 1.1 L/h and the half-life 23 hours.

### What to keep in mind

- **The label's steady state agrees.** At 800 mg twice daily the label's healthy volunteers reached a mean of 57.4 mcg/mL of "free" sulfamethoxazole, by which the label means drug that is not acetylated, protein-bound drug included: the drug this curve shows (their 68.0 mcg/mL "total" includes the acetyl metabolite); this model gives about 60 mcg/mL for the reference man. The label gives a half-life of about 10 hours, shorter than this model's 23.
- **Its acetyl metabolite is not drawn.** About 40% of the clearance forms N-acetyl-sulfamethoxazole, which is inactive. The clearance above is the total.
- **Renal function.** CKD-EPI 2009 at the entered serum creatinine, or an assumed normal creatinine for age and sex when the field is blank. The source's renal effect on sulfamethoxazole is small. Trimethoprim raises serum creatinine without changing filtration.
- **Body size.** As for trimethoprim: no size effect in the source, scaled by fat-free mass from the patients' average with the switch on.
- **Total drug.** The label gives 70% bound to plasma proteins.
