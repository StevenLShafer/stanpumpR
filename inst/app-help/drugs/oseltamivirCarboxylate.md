### The model

Oseltamivir carboxylate is the active metabolite of [oseltamivir](help:drugs/oseltamivir). It is formed from it and is not dosed. Kamal and colleagues (*Antimicrob Agents Chemother* 2013, doi 10.1128/AAC.02438-12) modelled it in one compartment. Its parameters are apparent, divided by the fraction of the dose absorbed and converted:

- **Clearance:** 20.7 L/h × (weight/70)^0.560 × (creatinine clearance/95)^0.487.
- **Volume:** 238 L × (weight/70)^0.830 − 2.25 L for each year of age above 21.

Oseltamivir carboxylate is not metabolised further. It is eliminated entirely by the kidneys, by filtration and tubular secretion, and its half-life is about 7 hours in a young adult (the label: 6 to 10 hours).

### Renal function

The creatinine clearance is in mL/min/1.73 m², computed as Kamal computed it:

- **From 18 years:** Cockcroft-Gault, on the ideal body weight when the patient weighs more than it, normalised to 1.73 m² of body surface area. The serum creatinine is held at no less than 0.7 mg/dL.
- **Below 18 years:** the bedside Schwartz equation, 0.413 × height / serum creatinine, on the child's own creatinine, held at no less than 0.2 mg/dL.

The creatinine is the Patient Profile's, or an assumed normal value for the patient's age and sex when it is blank.

### Age

Age is held within the 1 to 78 years Kamal studied. The age term is additive, so it would leave a small elderly patient (under about 33 kg at 78 years) with no volume at all. stanpumpR therefore holds the volume at no less than a quarter of its weight term. That floor is stanpumpR's own; no patient in the source reaches it.

### Pregnancy

Two studies found the carboxylate's clearance about 45% higher, and its exposure about 30% lower, in pregnant women. Only their abstracts have been read, so no factor is applied.

### What is plotted

Plasma oseltamivir carboxylate in ng/mL. There is no band.
