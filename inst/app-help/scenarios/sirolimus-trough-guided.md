## What to look for

A 50-year-old, 70 kg, 175 cm man had a kidney transplant and has been **converted to sirolimus, his cyclosporine withdrawn** -- **10 mg once a day** (`mg PO qd`) with mycophenolate. The *Time units* are **days**, and the plot runs for four weeks. Sirolimus is plotted in ng/mL in whole blood.

Sirolimus is a trough-guided drug, dosed once a day to a **whole-blood trough** (the concentration about twenty-four hours after a dose, just before the next). This patient is on the cyclosporine-withdrawal regimen, whose Rapamune-label maintenance target is **12 to 20 ng/mL** by a specific (chromatographic) assay -- the band this scenario uses; the higher 16 to 24 target belongs to the earlier phase, when sirolimus is given alongside cyclosporine. Two things set sirolimus apart from tacrolimus and cyclosporine. Its half-life is long -- about sixty hours -- so it accumulates slowly over a week or two, and a trough drawn early is still on its way up. And because cyclosporine inhibits sirolimus's clearance, a patient whose cyclosporine has been withdrawn clears sirolimus faster and needs a larger dose than the familiar 2 mg a day.

A week after the switch, one trough is drawn, about twenty-four hours after the previous dose, as sirolimus is monitored (a single C0). It is **22 ng/mL** -- above the 12 to 20 ng/mL band. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **0.83 times the model's**. The slow clearance is the point: this patient clears sirolimus a little more slowly than the typical patient his covariates describe, so the same milligrams reach a higher trough.
- **The day-7 trough is only just above the band, but it is still climbing.** With sirolimus's long half-life the drug has not reached steady state by day 7; on 10 mg a day the fitted curve heads from about 20 ng/mL at day 7 toward about 25 at steady state, a clear overshoot. A trough that looks only a little high early is the warning of a larger one to come.
- The line named *sirolimus (population)* in the legend is the model's typical patient, whose trough on 10 mg a day settles near the top of the band (about 19 ng/mL); the measured trough of 22 ng/mL is plotted as a point above it, and the individualized line passes just below that point and climbs higher.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. Sirolimus's range is drawn, so the target and the way it is read are filled in for you -- **Target read as** is already **Trough before each dose**, with a **Target** of 16 and a band of **12** to **20** ng/mL:

- leave **Start** at 7 days, the next dose after the level, the **Dose unit** at `mg PO qd`, and **Time between levels** at 1 week;
- the dialog opens **Maintenance from**, **Reach the target by** and **hold it to** at later days (sirolimus is a chronic drug). Set **Maintenance from** to **7** and **Reach the target by** to **7**, the start; set **hold it to** to **28**, the end of the plot. The maintenance dose must start no later than the hold-to time, so lower Maintenance from before (or with) the hold-to time.
- set **Round doses to** **1** (sirolimus tablets come in 0.5, 1 and 2 mg).

**Suggest** gives **6 mg once a day from day 7**.

- Every trough from the start to day 28 is in the band: the schedule holds the trough at 100% of the window inside 12 to 20.
- Its highest trough is 19.2 ng/mL, just under the upper edge, as the slowly cleared drug left over from the higher dose washes down -- over a week or more, with the long half-life -- to the new steady state.
- At steady state the trough is in proportion to the dose. The fitted curve is still climbing on 10 mg a day, toward about 25 ng/mL, so lowering the dose to 6 mg a day -- three-fifths the dose -- brings its steady-state trough to about 15 ng/mL.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough on **day 13** -- just before a dose, before the dose can next change at **day 14** -- where the schedule predicts about **16 ng/mL**, the trough a draw would find, in time to adjust the dose if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- The band is the **cyclosporine-withdrawal maintenance** range, 12 to 20 ng/mL; earlier, while sirolimus is given alongside cyclosporine, the label targets 16 to 24. Both are for a **specific** assay (chromatography or mass spectrometry); the older immunoassays, which also measure sirolimus's metabolites, read higher, so a trough is only as good as the assay it was drawn for.
- Sirolimus is usually started with a loading dose, because its long half-life would otherwise take a week or two to reach a useful concentration; this scenario shows a flat once-daily dose for simplicity. Before lowering a dose for a high trough, check that the sample was a true trough: a level drawn too soon after a dose reads higher than the trough.

## Background

Sirolimus's model is Dansirikul 2006's (adult kidney transplant): two compartments with first-order oral absorption, apparent oral parameters, whole blood. [Sirolimus](help:drugs/sirolimus) gives it and the source of the band. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how a trough is read. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Sirolimus targets vary with the time after transplantation, the assay, the organ and the co-medication (cyclosporine raises sirolimus levels, so the two are not given together without lowering the sirolimus dose), and the dose is set by the transplant center's protocol.
