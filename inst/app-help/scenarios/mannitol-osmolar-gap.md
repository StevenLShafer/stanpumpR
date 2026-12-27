## What to look for

A 45-year-old, 80 kg man with a severe head injury is given **mannitol 1 g/kg over 30 minutes every 6 hours** for raised intracranial pressure: eight doses over two days. The dose table holds them as two rows: 1 in **g/kg over 30 min qid** at time 0, which repeats every six hours, and 0 in the same unit at 48 hours, which stops it. Before the first dose his **osmolar gap** is 17 mOsm/kg. It is then drawn before each dose, and once more six hours after the last: 20, 30, 35, 38, 37, 45, 40 and 49. The scenario puts those nine values into the **Therapeutic Drug Monitoring** panel in the left sidebar. Open the panel to see them.

The gap is the measured osmolality less what the chemistry panel accounts for:

gap = measured osmolality − (2 × sodium + glucose/18 + BUN/2.8)

**A level of mannitol is entered as this gap, not as the osmolality.** [Mannitol: monitoring by the osmolar gap](help:models/osmolar-gap) says why: most of the rise in osmolality during osmotherapy is sodium, not mannitol.

- There are **two panels**. The upper one, *mannitol*, is the serum osmolality mannitol alone is predicted to produce above the **Baseline serum osmolality** of the Patient Profile, 280 mOsm/kg here. The lower one, *mannitol osmolar gap*, appears because there are measured gaps: it draws the predicted gap and the measured ones as **points**.
- On the gap panel the **lighter line** is the model's own prediction. Its troughs level off near **23** mOsm/kg within a day. The measured troughs do not level off: they pass 35 on the second morning and reach 49.
- The **darker line** is mannitol after the [Bayesian update](help:models/bayesian). Below the sliders the panel reports a clearance about **0.41 times** the model's, a volume 1.13 times, and this patient's own gap without mannitol, about **16** mOsm/kg. The terminal half-life is 11 hours where the model's is 4. The updated troughs climb through the points to **41** at 48 hours.
- The first value, 17, was measured **before any mannitol**. For every other drug a level before the first dose is set aside. For mannitol it is used: it is a measurement of the patient's own gap, which the fit needs. Both lines start from the estimate of it, 16, between the measured 17 and the 10 of a typical patient.
- The individual points scatter about the line by several mOsm/kg (37 after 38, 40 after 45). One gap is four laboratory measurements, and its error is about 6 mOsm/kg. No single trough shows the accumulation; the run of them does.
- **After the last dose** the lines part further. A day later the patient's gap is still near **21**, five above his own, where the model would have had it back at 16.
- On the upper panel the same estimate puts the osmolality mannitol alone produces at **294** at the 48-hour trough, 14 above the baseline, where the model has 284. The measured osmolality of such a patient would be higher than either, by however much his sodium has risen.

## Try next

- **Clear the first row** of the measurements (the gap of 17 at time 0). The fit loses its direct measurement of the patient's own gap and has to find it from the troughs alone. The estimates move a little: the clearance to 0.40 times the model's and the patient's own gap to 15.
- Change a level to an osmolality, say **310**. It is not used, and a note under the table says a level of mannitol is its osmolar gap.
- Move **Within-patient variability** from 23% to 10%. Each gap now counts for more, and the estimated clearance falls further, to 0.36 times the model's.
- **Load the other patient**: [Mannitol: the osmolality rises and the gap does not](scenario:mannitol-osmolality-not-mannitol). The doses are the same and his trough gaps stay between 10 and 15, which the fit reads as a clearance about the model's own.
- Enter a **Serum creatinine** of 2.0 mg/dL in the Patient Profile. The model's own line rises toward the points (its 48-hour trough from 23 to 36), and the fitted clearance moves to 0.77 times the model's: much of what the gaps showed is now in the model. The updated line moves much less (41 to 44).

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda 2010), three compartments, with clearance following creatinine clearance. A level is compared with the plasma mannitol under the plotted osmolality, one mOsm/kg of gap for each mmol/L.
- The gaps here were made up for teaching: a patient clearing mannitol at 0.37 of this model's clearance, his own gap 12, and an error of 4 mOsm/kg, rounded. The fit recovers 0.41 and 16. (They were made when the model's clearance was lower, as 0.45 of it; the model's clearance was raised on 26 December 2026 and the gaps were left as they were, as a patient's would be.)
- The method, the numbers behind it (García-Morales 2004, Gondim 2005, Dorman 1990) and the solutes other than mannitol that raise the gap are on [Mannitol: monitoring by the osmolar gap](help:models/osmolar-gap). No threshold is drawn, because none has been validated.
- [Suggest a schedule](help:models/tdm-schedule) is not offered for mannitol.
- This is a research and teaching model, and so is its update: a predicted gap is **not** a dose recommendation. Mannitol is titrated to the intracranial pressure, which is measured.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
