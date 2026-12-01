### The model

Vourc'h and colleagues (2019, *Prog Neuropsychopharmacol Biol Psychiatry* 92:450-456, doi [10.1016/j.pnpbp.2019.02.016](https://doi.org/10.1016/j.pnpbp.2019.02.016)) measured baclofen in 20 men in a surgical intensive care unit. The men were ventilated, drank heavily before admission, and were given 50 to 150 mg a day of crushed tablets by feeding tube. The model has one compartment with first-order absorption after a lag. Its parameters are apparent (divided by the unknown bioavailability):

- CL/F = 13.5 L/h × (eGFR / 103)^0.839, where eGFR is the CKD-EPI estimate in mL/min/1.73 m²
- V/F = 105 L
- absorption rate 2.2 per hour, after a lag of 0.37 hours

For the reference man (eGFR 110) CL/F is 14.0 L/h and the half-life 5.1 hours. At a serum creatinine of 2 mg/dL (eGFR 42) the clearance falls to 6.2 L/h and the half-life rises to 11 hours.

### Why this model

Baclofen is excreted mostly unchanged by the kidney, and its toxicity in renal failure is the main hazard of the drug. Vourc'h's model is the only population model of oral baclofen with a renal term, so Steven Shafer chose it (2026-12-01) over models fitted in outpatients:

- Chevillard and colleagues (2018, *Fundam Clin Pharmacol* 32:239-248, doi [10.1111/fcp.12330](https://doi.org/10.1111/fcp.12330)), in 143 outpatients treated for alcohol dependence, found CL/F 8.0 L/h, V/F 44.5 L and an absorption rate of 2.23 per hour, with no effect of renal function.
- Marsot and colleagues (2014) found CL/F 9.9 L/h and V/F 80.7 L.

So the curve here may run lower than an outpatient's at the same dose.

### What to keep in mind

- **Intensive care patients and crushed tablets.** The authors attribute the lag to altered absorption and ileus in critical illness, which an outpatient taking whole tablets would not have.
- **Renal function.** CKD-EPI 2009 at the entered serum creatinine, or an assumed normal creatinine for age and sex when the field is blank. Only five patients had renal impairment, so the size of the renal effect is uncertain (its 95% confidence interval runs from 0.18 to 1.55).
- **Body size.** The source found no effect of weight. With **Adjust weight to fat-free mass** ticked, the volume and clearance are scaled by fat-free mass from the volunteers' average (a man of about 71 kg, 174 cm and 60 years); unticked, they are the published values for everyone.
- **No band.** The label states no therapeutic range, and the AGNP consensus guideline (Hart 2026) does not list baclofen. Vourc'h cites 1.1 mg/L as a toxic level, from a compilation; it is not drawn.
- **Intrathecal baclofen** is not modelled.
- **Adherence.** The curve assumes every dose was taken; a patient at home may take less ([cautions](help:cautions)).
