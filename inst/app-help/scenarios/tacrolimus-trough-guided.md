## What to look for

A 50-year-old, 70 kg, 175 cm man is **five days after a kidney transplant**, on **tacrolimus 3 mg twice a day** (`mg PO bid`). The *Time units* are **days**, and the plot runs for two weeks. Tacrolimus is plotted in ng/mL in whole blood.

Tacrolimus is the textbook trough-guided drug. It is dosed to a **whole-blood trough** (the concentration twelve hours after a dose, just before the next), and its therapeutic range after a kidney transplant with mycophenolate is **4 to 11 ng/mL** (the Prograf label). Between-patient variability is large -- the CYP3A5 genotype alone changes clearance twofold, and the azoles, diltiazem and macrolides lower it further by inhibiting CYP3A -- so the starting dose rarely lands in the band, and every patient is titrated by trough.

One trough is drawn, on the morning of day 5, twelve hours after the evening dose, as tacrolimus is monitored (a single C0, not a peak-and-trough pair). It is **13.7 ng/mL** -- above the band. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **0.69 times the model's**. The slow clearance is the point: this patient clears tacrolimus more slowly than the typical patient his covariates describe -- a CYP3A inhibitor such as an azole, or simply the low-clearance end of the between-patient spread -- so the same milligrams reach a higher trough. (The model's typical patient is already a CYP3A5 non-expresser, so the genotype is not what puts him below it.)
- **His trough of 13.7 ng/mL is above the 4 to 11 band**, in the range that carries a risk of nephrotoxicity. The line named *tacrolimus (population)* in the legend is the model's typical patient, whose trough on 3 mg twice a day sits near the middle of the band; the individualized line sits above it.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. Tacrolimus's range is drawn, so the target and the way it is read are filled in for you -- **Target read as** is already **Trough before each dose**, with a **Target** of 7.5 and a band of **4** to **11** ng/mL:

- leave **Start** at 5 days, the next dose after the level, the **Dose unit** at `mg PO bid`, and **Time between levels** at 1 week;
- the dialog opens **Maintenance from**, **Reach the target by** and **hold it to** at later days (tacrolimus is a chronic drug). Set **Maintenance from** to **5** and **Reach the target by** to **5**, the start: the patient is already at steady state, so there is no loading phase and one maintenance dose from day 5 is all that is needed. Set **hold it to** to **14**, the end of the plot. The maintenance dose must start no later than the hold-to time, so lower Maintenance from before (or with) the hold-to time.
- set **Round doses to** **0.5** (tacrolimus is dosed in half-milligram steps).

**Suggest** gives **2 mg twice a day from day 5**.

- Every trough from the start to day 14 is in the band: the schedule holds the trough at 100% of the window inside 4 to 11.
- Its highest trough is 10.5 ng/mL, just under the upper edge, as the slowly cleared drug left over from the higher dose washes down to the new steady state.
- At steady state the trough is in proportion to the dose. The fitted curve sits a little below the single measured 13.7 ng/mL, near 12 ng/mL on 3 mg twice a day, so lowering the dose to 2 mg twice a day lowers its steady-state trough by a third, to about 8 ng/mL.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough on **day 11** -- just before a dose, six days after the change and before the dose can next change at **day 12** -- where the schedule predicts about **8.0 ng/mL**, the trough a draw would find, in time to adjust the dose if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- The model holds the CYP3A5 genotype at a non-expresser, because the app has no CYP3A5 field. This patient's low fitted clearance is what a non-expresser on an interacting drug, or simply the low-clearance end, would show; the trough, not the genotype, is what the schedule is fitted to.
- Before lowering a dose for a high trough, check that the sample was a true trough: a level drawn too soon after a dose reads higher than the trough, and the update cannot tell that from a slow clearance.

## Background

Tacrolimus's model is Woillard 2011's (Prograf, adult kidney transplant): two compartments behind a three-compartment Erlang absorption, apparent oral parameters, whole blood. [Tacrolimus](help:drugs/tacrolimus) gives it and the source of the band. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how a trough is read. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Tacrolimus dosing in practice follows the transplant centre's protocol and genotype where known, uses troughs drawn at defined times as renal function and interacting drugs change, and watches for nephrotoxicity whatever the trough.
