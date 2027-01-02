## What to look for

A 62-year-old, 80 kg, 178 cm man with normal renal function is started on vancomycin for a serious infection, at the common empiric dose of **1000 mg every 12 hours** (`mg bid`). The *Time units* are **days**, and the plot runs for a week. Vancomycin is plotted in mcg/mL, which is the same as mg/L.

Vancomycin is dosed to its **area under the curve over 24 hours**, not to a single concentration. The 2020 ASHP/IDSA/PIDS/SIDP consensus guideline targets an AUC24 of **400 to 600 mg·h/L** against a *Staphylococcus aureus* with a minimum inhibitory concentration of 1: below 400 is likely to be ineffective, above 600 carries a risk of nephrotoxicity. On the empiric dose, the model's typical patient would sit at an AUC24 of about 470 mg·h/L, inside the target.

Two levels are drawn on the second day, around the fourth dose, as AUC-guided monitoring draws them: **30.5 mg/L** two hours after the dose and **18.3 mg/L** towards the end of the interval. The scenario puts them in the **Therapeutic Drug Monitoring** panel.

- **The update** reads the two levels as a clearance **0.68 times the model's** and a volume **0.94 times**. The slower clearance is the point: this patient removes vancomycin more slowly than the typical patient his covariates describe.
- **His area under the curve over 24 hours on 1000 mg q12h is about 680 mg·h/L**, above the 400 to 600 target. The line named *vancomycin (population)* in the legend is the model's typical patient; the individualized line sits above it, at the higher trough his slow clearance produces.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurements. Vancomycin has no therapeutic range drawn, since its target is an area and the band on its panel is a concentration. Its target is recorded instead, and the dialog opens with it: **Target read as** is **Area under the curve over 24 hours**, with a **Target** of 500 and a band of **400** to **600** mg·h/L, the consensus band and its middle. The line under the numbers says where they came from.

- Leave **Start** at 2.5 days, the next dose after the second level, and the **Dose unit** at `mg bid`.
- Set **Reach the target by** to **2.5**, the start. The patient is already near steady state, with an AUC24 above the band, so there is no loading phase to protect: he should be back in the band at once. Leave **hold it to** at 7, the end of the plot, and **Round doses to** at its default of 250 (a quarter of the 1000 mg dose running at the start).

**Suggest** gives **750 mg q12h from day 2.5**.

- Every reading from the start to day 7 is in the band: the schedule holds the AUC24 at 100% of the window inside 400 to 600.
- Its highest AUC24 is 507 mg·h/L, and on 750 mg q12h it settles at 510 mg·h/L, near the target.
- At steady state the AUC24 is simply the daily dose divided by the clearance, so lowering the dose from 2000 to 1500 mg/day lowers the AUC24 in proportion, from about 680 to 510.

The AUC24 is drawn on an axis of its own in the preview, in mg·h/L, not mixed with the concentration curve, because the two are different quantities. The measured levels are concentrations and are not on that axis.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes **day 2.75**, the middle of the first dosing interval on the new dose, where the schedule predicts a concentration of **20.2 mg/L**. A level reads a concentration, not an AUC, so the suggestion gives the concentration a draw would find, in time to change the dose at day 3 if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- Leave **Reach the target by** at its default of day 4 and suggest again. The tool then lowers the dose further for the first day, to bring the accumulated drug down faster, before settling at the maintenance: a schedule that is closer to the target early, at the cost of an extra change. Which you want depends on how far above the band the patient has gone.
- Before raising a dose for a low level, ask whether the patient has been given it. The update cannot tell a fast clearance from a missed dose.

## Background

Vancomycin's model is Thomson's, fitted to routine therapeutic drug monitoring. [Vancomycin](help:drugs/vancomycin) gives it and its limits, and says what the plotted band is: free drug at the concentration that kills the common pathogens, and not a range to keep a level in. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how the area under the curve over 24 hours is read: as 24 times the average concentration over a dosing interval, which at steady state equals the daily dose divided by the clearance. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Vancomycin AUC-guided dosing in practice uses a validated Bayesian tool, two levels within the first day or two, and the patient's own renal function as it changes; nephrotoxicity is watched for whatever the AUC.
