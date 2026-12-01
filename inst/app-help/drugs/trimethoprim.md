### The model

Trimethoprim is drawn as a component of [Bactrim](help:drugs/Bactrim), which is dosed in mg of trimethoprim.

Leegwater and colleagues (2024, *Clin Pharmacol Ther* 117:184-192, doi [10.1002/cpt.3421](https://doi.org/10.1002/cpt.3421)) fitted routine drug monitoring in 168 hospitalised adults in three Dutch hospitals; trimethoprim was measured in 52 of them. The model has one compartment with first-order absorption, and all of each oral dose is absorbed:

- CL = 4.21 L/h × (eGFR / 68)^0.317, where eGFR is the CKD-EPI estimate in mL/min/1.73 m²
- V = 134 L
- absorption rate 0.337 per hour

For the reference man (eGFR 110) the clearance is 4.8 L/h and the half-life 19 hours. At a serum creatinine of 2 mg/dL the clearance falls to 3.5 L/h.

### What to keep in mind

- **Hospitalised patients.** The label's healthy volunteers had half-lives of 8 to 10 hours and, at 160 mg twice daily, a mean steady-state concentration of 1.72 mcg/mL. This model gives about 2.7 mcg/mL for the reference man, about 60% higher. No outpatient model with a renal term was found.
- **Renal function.** CKD-EPI 2009 at the entered serum creatinine, or an assumed normal creatinine for age and sex when the field is blank. Trimethoprim raises serum creatinine by blocking its secretion, so an eGFR read during treatment understates filtration.
- **Body size.** The source found no effect of weight, age or BMI. With **Adjust weight to fat-free mass** ticked, the volume and clearance are scaled by fat-free mass from the average of the 52 patients whose trimethoprim was measured (80.6 kg, 174 cm, 60 years, 33 men and 19 women).
- **Total drug.** The curve is total trimethoprim; the label gives 44% bound to plasma proteins.
- **The absorption rate** was poorly estimated (relative standard error 54%).
- **Continuous renal replacement therapy**, which the source modelled, is not applied.
