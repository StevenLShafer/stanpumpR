Mannitol is the one drug whose measured level is **not** entered in the units of its plot. Its panel plots the serum osmolality it is predicted to produce. Its level, in the [Therapeutic Drug Monitoring](help:models/bayesian) panel, is its **osmolar gap**. This page says why, how to calculate the gap, how it is fitted, and what it can and cannot tell you.

## Why not the osmolality itself

Serum osmolality is what is measured, every few hours, in a patient on osmotherapy. It is tempting to enter it. It does not work, because most of the osmolality is not mannitol, and most of its *change* during osmotherapy is not mannitol either.

- **Most of the rise is sodium.** Mannitol's diuresis removes water, and hypertonic saline is often given beside it. In ten neuro-intensive-care patients given about 1 g/kg every 2 to 8 hours for more than three days, the trough osmolality was 313 mOsm/kg against 298 before mannitol, while the trough osmolar gap was 13 against 11 (García-Morales 2004). Of the 15 mOsm/kg, about 2 were mannitol. In 84 patients of the same unit, the osmolality peaked 19 mOsm/kg above its baseline and the gap 5.5 above its own (Gondim 2005).
- **And when mannitol accumulates, sodium falls.** Mannitol draws water out of cells, which dilutes the sodium. One osmolality of 310 mOsm/kg is then a mannitol of 364 mg/dL with a sodium of 140, or of 1080 mg/dL with a sodium of 120 (Dorman 1990's worked example).

So the osmolality overstates mannitol when the patient is dry and understates it when mannitol is accumulating, which is when it matters. Until 2026-12-26 stanpumpR read a level of mannitol as its osmolality; a patient clearing mannitol at 40% of the model's rate, with troughs to show it, was fitted as clearing it normally.

A number above 200 typed as a level of mannitol is taken to be an osmolality. It is not used and not drawn, and a note under the table says so. A serum osmolality that low is not seen in practice, and in the published cases of mannitol intoxication no gap was that high (the largest was 180). Another solute can raise a gap past 200, a very large ingestion of an alcohol or a glycol for one; such a reading is set aside in the same way, and it does not measure mannitol.

## Calculating the gap

The osmolar gap is the measured osmolality less the osmolarity calculated from the solutes a chemistry panel reports, drawn in the same sample:

```
gap = measured osmolality - (2 x sodium + glucose / 18 + BUN / 2.8)
```

with sodium in mmol/L and glucose and urea nitrogen in mg/dL. Where glucose and urea are reported in mmol/L:

```
gap = measured osmolality - (2 x sodium + glucose + urea)
```

Whatever the sodium does is in both terms, so the gap follows the solute the panel does not report, which here is mannitol. **Use this formula.** There are many, and each has its own normal gap, from 1 to 24 mOsm/kg among the eleven García-Morales compared; stanpumpR's numbers below are for this one, which is also the one Dorman and Gondim used.

The grid takes numbers above zero. A gap that calculates to zero or less, which happens before any mannitol in about one reading in ten, is entered as 1; the difference is well inside the gap's own scatter.

## What the gap is made of

```
measured gap = this patient's own gap + plasma mannitol (mmol/L) + error
```

- **Plasma mannitol.** One mOsm/kg of gap for each mmol/L of mannitol (18.2 mg/dL). García-Morales measured mannitol beside the gap in 57 samples and reported "a 1 to 0.81 relationship", the least-squares slope of mannitol on the gap. That slope is flattened by the scatter of the gap, which is on the horizontal axis of their figure. The points of that figure were digitized for stanpumpR (they reproduce the printed line): the gap and the mannitol have the same spread, the symmetric slope is 1.02, and the gap less the mannitol averages 10, which is the patients' gap before mannitol. That reading of the figure is stanpumpR's, not the authors'.
- **The patient's own gap.** It is not zero. With this formula it was 9 ± 5 mOsm/kg in 18 neuro-intensive-care patients and 13 ± 6 in 95 healthy controls (García-Morales), and 9.9 ± 6.9 in 84 patients before mannitol (Gondim). stanpumpR starts from **10 ± 5** and estimates each patient's own from the levels. **A gap measured before the first dose is the best single measurement of it**, so enter one when there is one: for mannitol, unlike every other drug, a level at or before the first dose is used.
- **The error.** One gap is four measurements, and their errors add. In the digitized figure the gap less the mannitol has a standard deviation of 7.9 mOsm/kg over all ten patients; with 5 of that between patients, about **6** is left within one. That is the error of one gap at the default **Within-patient variability** of 23%; the slider scales it in proportion, so lowering the slider puts more weight on the levels, as it does for every drug. The error is the same size at a trough as at a peak, so it is not a percentage of the prediction, as other drugs' is.

The three numbers, 10, 5 and 6, are stanpumpR's reading of those tables and that figure, and are awaiting Dr Shafer's review.

## What is drawn

As soon as mannitol has a level, a panel named **mannitol osmolar gap** appears under its own. It draws the predicted gap, the patient's own plus the mannitol, and the measured gaps as points. Once a level after a dose has updated the drug, the model's own line is drawn beside the patient's, from the same starting gap, since that is the patient's and not the model's. The hover reads the gap and its two parts. The estimate under the sliders gives the clearance and volume and the patient's own gap.

A gap measured before any mannitol is given, even while its dose in the table is still 0, is already used: it sets the patient's own gap, and the panel is drawn from it.

Mannitol's own panel still plots the serum osmolality mannitol alone would produce above the **Baseline serum osmolality** of the Patient Profile. The levels are never drawn there.

## How much it can tell you

Not as much as a drug assay. With an error of 6 mOsm/kg on each gap, a trough tells you little by itself; several troughs tell you whether mannitol is being cleared between doses. In a simulation of 1 g/kg every 6 hours in a patient clearing at 40% of the model's rate, with one gap before mannitol:

| Trough gaps entered | Fitted clearance, as a multiple of the model's (true 0.40) |
|---|---|
| 4 (one day) | 0.67 (5% to 95% of patients: 0.47 to 0.92) |
| 8 (two days) | 0.53 (0.40 to 0.73) |
| 12 (three days) | 0.49 (0.38 to 0.63) |

A patient who clears as the model does is fitted as 1.00 (0.75 to 1.22). At 0.5 g/kg the signal is half as large, and eight troughs give 0.79 (0.59 to 0.97). So this is a way of seeing accumulation over a day or two of dosing, not of adjusting a single dose.

It tells you nothing about intracranial pressure, which is measured directly and is what mannitol is titrated to.

## Teaching scenarios

Six scenarios use mannitol. The last two are about the gap: one patient whose gaps show accumulation, and one whose osmolality rises while the gap does not.

<!-- generated: mannitol-scenarios -->

## What else raises the gap

Any solute the formula leaves out. García-Morales excluded, and so should a level entered here:

- ethanol, methanol, isopropyl alcohol, ethylene glycol, glycerol and sorbitol;
- a glucose above 300 mg/dL;
- a sample drawn during an intravenous phenytoin infusion, or with lorazepam running above 6 mg/hr, both of which are given in propylene glycol;
- shock, ketoacidosis, lactic acidosis, chronic renal insufficiency, and marked hyperlipidemia or hyperproteinemia.

## No threshold is drawn

There is no validated one. The unit that reported Gondim's series reduced or stopped mannitol when the trough gap doubled or passed 20 mOsm/kg, and did not hold it for any osmolality; under that rule neither the osmolality nor the gap predicted renal insufficiency, which followed heart failure and the severity of illness instead. Dorman proposed keeping the gap below 55, a mannitol of 1000 mg/dL, from the renal vasoconstriction of animals above that concentration and on the assumption that the gap without mannitol is zero. The 2020 Neurocritical Care Society guideline suggests the gap in preference to an osmolality threshold and finds no evidence for any cutoff (Cook 2020). stanpumpR draws the predicted and measured gap and leaves the limit to the clinician.

García-Morales' own conclusion is the practical one: a trough gap back at the patient's own value means the last dose has been cleared and the next can be given. They add that waiting for the laboratory makes the gap impractical for routine dosing. A model answers part of that: it predicts the next trough before it is drawn.

## Suggest a schedule

[Suggest a schedule](help:models/tdm-schedule) is not offered for mannitol. Its target would be the plotted osmolality, most of which is not mannitol: asked to hold 310 mOsm/kg it wrote a continuous infusion of 29 g an hour, about 700 g a day, several times the doses of the published cases of mannitol-induced renal failure. Mannitol's doses over 30 or 15 minutes, alone or repeated every 8, 6 or 4 hours, are for entering what was given (see [mannitol](help:drugs/mannitol)); a schedule is not written in them either, for the same reason.

## Cautions

- **The model's troughs against measured ones.** For García-Morales' regimen the model predicts steady-state troughs of 3.6, 6.0 and 11 mmol/L in a 70 kg, 35-year-old man at intervals of 8, 6 and 4 hours, and more in a smaller or older patient, where the lowest third of their measured concentrations averaged 4. The paper reports neither weights nor each patient's interval, so this is a range and not a check of a value. Until 26 December 2026 the model's clearance was lower (70 mL/min in that man, now 86; see [mannitol](help:drugs/mannitol)) and those troughs were 5 to 15. A fit to a patient's own gaps corrects the clearance for that patient.
- **Clearance is not constant when mannitol itself injures the kidney.** In Dorman's cases the gap reached 74 ± 39 mOsm/kg on 189 g a day, which the model reaches only at a clearance near 11 mL/min, about an eighth of a healthy 70 kg man's. The fit gives one clearance for the whole course; a rising run of troughs that it cannot follow is itself the finding.
- **One formula.** A gap calculated another way has another baseline.
- **The physiology sliders** do not enter the fit, as for every drug: the levels already carry the patient's physiology.

stanpumpR is an advisory simulator intended to facilitate perioperative patient care, teaching and research. It does not control drug delivery and has not been reviewed or cleared by any regulatory agency. How its predictions apply to a patient is a matter of clinical judgement (see [Cautions](help:cautions)).

## References

- García-Morales EJ, Cariappa R, Parvin CA, Scott MG, Diringer MN. Osmole gap in neurologic-neurosurgical intensive care unit: its normal value, calculation, and relationship with mannitol serum concentrations. *Crit Care Med* 2004;32:986-991. [doi:10.1097/01.ccm.0000120057.04528.60](https://doi.org/10.1097/01.ccm.0000120057.04528.60)
- Gondim FAA, Aiyagari V, Shackleford A, Diringer MN. Osmolality not predictive of mannitol-induced acute renal insufficiency. *J Neurosurg* 2005;103:444-447. [doi:10.3171/jns.2005.103.3.0444](https://doi.org/10.3171/jns.2005.103.3.0444)
- Dorman HR, Sondheimer JH, Cadnapaphornchai P. Mannitol-induced acute renal failure. *Medicine (Baltimore)* 1990;69:153-159. [doi:10.1097/00005792-199005000-00003](https://doi.org/10.1097/00005792-199005000-00003)
- Cook AM, Morgan Jones G, Hawryluk GWJ, et al. Guidelines for the acute treatment of cerebral edema in neurocritical care patients. *Neurocrit Care* 2020;32:647-666. [doi:10.1007/s12028-020-00959-7](https://doi.org/10.1007/s12028-020-00959-7)
