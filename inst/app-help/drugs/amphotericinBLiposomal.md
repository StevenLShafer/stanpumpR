### The model

Hope and colleagues (2012, *Antimicrob Agents Chemother* 56:5303-5308) studied liposomal amphotericin B (AmBisome) in 30 adults with leukaemia or lymphoma whose fever persisted through neutropenia, in the United Arab Emirates. The patients were 17 to 55 years old, 22 were men, and the mean weight was 68 kg. Half got 3 mg/kg a day and half got 10 mg/kg, then 5 mg/kg at 48 and 120 hours, each over 2 hours. The pharmacokinetics were linear at both. The curve is total amphotericin B in serum, the drug in the liposomes and out of them together, as the assay and the label measure it.

The model has three compartments in a chain: the central compartment exchanges with a second, which exchanges with a third. stanpumpR uses the means of Table 2, as the authors did for their simulations:

- CL = 1.60 L/h, V1 = 20.6 L
- rate constants 1.94 /h and 15.34 /h between the central and second compartments, 11.35 /h and 5.69 /h between the second and third

stanpumpR's engine draws compartments that each exchange with the central one, so the chain is converted to that form, which gives exactly the same plasma curve: V1 20.6 L, V2 0.64 L, V3 7.17 L, CL 1.60 L/h, Q2 18.7 L/h and Q3 21.3 L/h. The **Peripheral compartments** panels show these, not the chain's own compartments. The terminal half-life is 12.4 hours.

### Choices stanpumpR made

- **Hope rather than Stott.** Stott and colleagues (2023, *J Antimicrob Chemother* 78:276-283) studied 87 adults with HIV-associated cryptococcal meningitis in southern Africa, mostly given 10 mg/kg once. Their patients cleared a third as much as the label's at 5 mg/kg, which fits the label's finding that clearance falls as the dose rises. Hope's clearance, 23.5 mL/h/kg at 68 kg, agrees with the label's 21 mL/h/kg at 5 mg/kg, and Hope's patients are the label's. So stanpumpR draws Hope's model.
- **The peaks are low against the label.** At 5 mg/kg over 2 hours this model peaks at 11.7 mg/L, with an area over the first day of 154 mg·h/L. The label gives 58 mg/L and 269 mg·h/L. Hope's own measurements peak well below the label's too. Clearance is the comparison that counts, and it agrees.
- **The means, not the medians.** The model was fitted nonparametrically, and the medians of six separate distributions do not describe one patient.
- **Body size.** Hope found clearance rising with weight among the fitted patients but put no weight term in the model, so every parameter is scaled by fat-free mass about the study's typical patient, whose height the paper does not give. The label doses by total weight.
- **Doses are in mg** of amphotericin B, usually per kg, as the label doses it. AmBisome is not interchangeable with amphotericin B deoxycholate or the lipid complex, whose pharmacokinetics differ.
- With **Adjust weight to fat-free mass** unticked, the published values are used for every patient.

There is no band and no effect site: no therapeutic range of liposomal amphotericin B is established.
