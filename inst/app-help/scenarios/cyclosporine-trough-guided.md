## What to look for

A 50-year-old, 70 kg, 175 cm man is **five days after a kidney transplant**, on **cyclosporine 250 mg twice a day** (`mg PO bid`). The *Time units* are **days**, and the plot runs for two weeks. Cyclosporine is plotted in ng/mL in whole blood.

Cyclosporine, like tacrolimus, is a trough-guided drug. It is dosed to a **whole-blood trough** (the concentration twelve hours after a dose, just before the next), and the Sandimmune label's range -- a 24-hour trough by a specific assay (HPLC) -- is **100 to 200 ng/mL**. Between-patient variability is large, and the CYP3A inhibitors it is so often given with (the azoles, diltiazem, the macrolides, grapefruit juice) lower its clearance and raise the trough, so the starting dose rarely lands in the band and every patient is titrated by trough.

One trough is drawn, on the morning of day 5, twelve hours after the evening dose, as cyclosporine is monitored (a single C0). It is **260 ng/mL** -- above the band, in the range that carries a risk of nephrotoxicity. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **0.73 times the model's** (and a volume about 1.14 times). The slow clearance is the point: this patient clears cyclosporine more slowly than the typical patient his covariates describe -- a CYP3A inhibitor such as an azole, or simply the low-clearance end of the between-patient spread -- so the same milligrams reach a higher trough.
- The line named *cyclosporine (population)* in the legend is the model's typical patient, whose trough on 250 mg twice a day sits around 120 ng/mL, in the lower half of the band; the measured trough of 260 ng/mL is plotted as a point well above it, and the individualized line passes just below that point (near 230, since a fit does not pass exactly through a single level).

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. Cyclosporine's range is drawn, so the target and the way it is read are filled in for you -- **Target read as** is already **Trough before each dose**, with a **Target** of 150 and a band of **100** to **200** ng/mL:

- leave **Start** at 5 days, the next dose after the level, the **Dose unit** at `mg PO bid`, and **Time between levels** at 1 week;
- the dialog opens **Maintenance from**, **Reach the target by** and **hold it to** at later days (cyclosporine is a chronic drug). Set **Maintenance from** to **5** and **Reach the target by** to **5**, the start: the patient is already at steady state, so there is no loading phase and one maintenance dose from day 5 is all that is needed. Set **hold it to** to **14**, the end of the plot. The maintenance dose must start no later than the hold-to time, so lower Maintenance from before (or with) the hold-to time.
- leave **Round doses to** at **25** (cyclosporine capsules come in 25 and 100 mg).

**Suggest** gives **150 mg twice a day from day 5**.

- Every trough from the start to day 14 is in the band: the schedule holds the trough at 100% of the window inside 100 to 200.
- Its highest trough is 185 ng/mL, just under the upper edge, as the slowly cleared drug left over from the higher dose washes down to the new steady state.
- At steady state the trough is in proportion to the dose. The fitted curve sits a little below the measured 260 ng/mL, near 230 ng/mL on 250 mg twice a day, so lowering the dose to 150 mg twice a day -- three-fifths the dose -- brings its steady-state trough to about 140 ng/mL.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough on **day 11** -- just before a dose, six days after the change and before the dose can next change at **day 12** -- where the schedule predicts about **140 ng/mL**, the trough a draw would find, in time to adjust the dose if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- The band is for a **specific** assay (HPLC or LC-MS/MS). The older nonspecific immunoassays, which also measure cyclosporine's metabolites, read about twice as high, so a trough is only as good as the assay it was drawn for: 260 ng/mL means very different things on the two scales. The app's band is the specific one.
- Before lowering a dose for a high trough, check that the sample was a true trough: a level drawn too soon after a dose reads higher than the trough, and the update cannot tell that from a slow clearance.

## Background

Cyclosporine's model is Fanta 2007's (paediatric renal transplant, scaled to the adult): a linear three-compartment model with first-order oral absorption, apparent oral parameters, whole blood. [Cyclosporine](help:drugs/cyclosporine) gives it and the source of the band. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how a trough is read. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Cyclosporine targets vary with the time after transplantation, the assay, the organ and the co-medication (the Zortress regimen, for instance, lowers the cyclosporine trough stepwise from 100-200 ng/mL in month 1 to 25-50 ng/mL from month 6), and the dose is set by the transplant centre's protocol, with watch for nephrotoxicity whatever the trough.
