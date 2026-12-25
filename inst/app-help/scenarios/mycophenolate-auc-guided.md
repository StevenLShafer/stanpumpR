## What to look for

A 50-year-old, 70 kg, 175 cm man is a kidney-transplant recipient on **cyclosporine**, taking **mycophenolate mofetil 1000 mg twice a day** (`mg PO mofetil bid`), the usual starting dose. His serum creatinine is 1.3 mg/dL and his albumin 4.0 g/dL. The *Time units* are **days**, and the plot runs for four weeks. Mycophenolic acid (MPA, the active drug released from the mofetil ester) is plotted in mcg/mL, which is the same as mg/L.

Mycophenolic acid is dosed to its **area under the curve over a dosing interval**, not to a single concentration: its trough correlates poorly with exposure. The target with cyclosporine is an **AUC₀₋₁₂ of 30 to 60 mg·h/L** (Shaw 2001, the range van Hest cites). Over 24 hours, which is two doses, that is **60 to 120 mg·h/L** -- the number this scenario targets. Cyclosporine blocks the biliary return of MPA's glucuronide and lowers MPA exposure, so the standard 1 g twice a day often leaves exposure at the low end of the target, which is the whole reason the AUC is measured.

One plasma MPA level is drawn **2 hours after the morning dose on day 7**, a single pragmatic sample. It is **3.6 mg/L**. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one level as a clearance **1.081 times the model's** and a volume **1.008 times** -- a slightly faster clearer than the typical patient his covariates describe. A single MPA level is a weak predictor of an AUC, so the estimate stays close to the population: this one level nudges the predicted concentration at the sample from the population's 4.0 mg/L toward the measured 3.6 (to about 3.7), refining the model rather than overturning it.
- **His area under the curve over 24 hours on 1000 mg twice a day is about 61 mg·h/L**, at the low end of the 60 to 120 band and well below the target of 90. The line named *mycophenolate (population)* in the legend is the model's typical patient on cyclosporine; the individualized line sits just below it, at the lower exposure his faster clearance produces. The standard dose leaves this patient at the bottom of the acceptable range.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. For mycophenolate the target is not read from a therapeutic range, since no concentration band is drawn. So set the target yourself:

- leave **Start** at 7.5 days, the next dose after the level, and the **Dose unit** at `mg PO mofetil bid`;
- change **Target read as** to **Area under the curve over 24 hours**;
- enter the **Target** 90, with a band of **60** to **120** mg·h/L (the AUC₀₋₁₂ target of 30 to 60, doubled for a day of two doses);
- set **Maintenance from** to **7.5** and **Reach the target by** to **7.5**, the start -- the dialog offers later defaults for both, so change them; the patient is near steady state, so there is no loading phase to protect. Set **hold it to** **28**, the end of the plot, and leave **Round doses to** at its default of 250 (a quarter of the 1000 mg dose running at the start, which is also the mofetil formulation step).

**Suggest** gives **1500 mg twice a day from day 7.5**.

- Every reading from the start to day 28 is in the band: the schedule holds the AUC24 at 100% of the window inside 60 to 120.
- Its highest AUC24 is 91.8 mg·h/L, near the target of 90.
- The AUC24 rises in proportion to the dose, so raising it from 2000 to 3000 mg/day (1000 to 1500 mg twice a day) raises the AUC24 by half, from about 61 to about 92 mg·h/L, into the middle of the target.

The AUC24 is drawn on an axis of its own in the preview, in mcg/mL × h (the same as mg·h/L), not mixed with the concentration curve, because the two are different quantities. The measured level is a concentration and is not on that axis.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes **day 13.25**, the middle of a dosing interval on the new dose, where the schedule predicts a concentration of **2.22 mg/L**. A level reads a concentration, not an AUC, so the suggestion gives the concentration a draw would find mid-interval, before the dose can next change at day 14.5. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- The single level is a weak basis for an AUC. In practice MPA is measured by a **limited-sampling strategy** -- several timed levels over the first hours after a dose, fitted together -- which pins the AUC far better than one sample. Enter two or three timed levels in the panel and the fit, and the schedule, rest on the sampled profile rather than one point.
- Before raising a dose for a low level, ask whether the patient has been given it. The update cannot tell a fast clearance from a missed dose.

## Background

Mycophenolate's model is van Hest's, fitted to 140 renal transplant recipients on cyclosporine. [Mycophenolate](help:drugs/mycophenolate) gives it and its limits: it carries no enterohepatic recirculation, and it holds the cyclosporine dose at the equation's reference, so it does not show the higher MPA exposure of a patient on tacrolimus. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how the area under the curve over 24 hours is read: as 24 times the average concentration over a dosing interval, which at steady state equals the daily dose divided by the clearance. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Mycophenolate exposure targets vary with the time after transplantation, the co-medication (cyclosporine lowers MPA exposure, tacrolimus less so), the assay and the transplant center's protocol, and MPA AUC-guided dosing in practice uses a limited-sampling profile, not a single level.
