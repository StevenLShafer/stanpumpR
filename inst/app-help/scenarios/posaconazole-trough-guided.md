## What to look for

A 50-year-old, 70 kg, 175 cm man is **after an allogeneic stem-cell transplant**, on immunosuppression for graft-versus-host disease, and given **posaconazole 300 mg intravenously once a day** (`mg qd`) to prevent invasive fungal disease. The *Time units* are **days**, and the plot runs for two weeks. Posaconazole is plotted in mg/L (micrograms per millilitre).

Posaconazole is dosed to a **trough floor, not a window**. For prophylaxis the target is a trough (Cmin) above about **0.7 mg/L**; there is no validated upper limit, so posaconazole has **no therapeutic range band** -- its library row is `none_established`, the position paper giving a floor rather than a range. There is nothing shaded on the panel. The lesson of this scenario is how a floor is dosed: you raise the dose until the trough clears it, and there is no ceiling to fall below.

One trough is drawn, before the dose on the morning of day 7, as posaconazole prophylaxis is monitored (a single pre-dose Cmin). It is **0.5 mg/L** -- below the floor. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **1.49 times the model's**. The fast clearance is the point: the typical patient his covariates describe sits near **1.1 mg/L** on 300 mg a day -- above the floor -- but this patient clears posaconazole faster and runs below it. The line named *posaconazole (population)* in the legend is that typical patient; the individualized line sits well under it.
- **His trough of 0.5 mg/L is below the 0.7 floor**, so his prophylaxis is at risk. Standard dosing is adequate for most patients and not for him, which is exactly what posaconazole TDM exists to catch.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. Posaconazole has no drawn range, so unlike tacrolimus the target is not filled in -- you **type it in**, the way mycophenolate's area target is typed in:

- leave **Start** at 7 days (the day-7 dose, just after the trough) and the **Dose unit** at `mg qd`, and **set Time between levels** to **1 week** (it opens at 1 day, the dosing interval);
- set **Target read as** to **Trough before each dose**, with a **Target** of **1.0** and a band of **0.7** (the prophylaxis floor) to **3.75** mg/L (the putative, unvalidated upper limit the EMA cites, used here only to bound the dialog);
- set **Maintenance from** to **7** and **Reach the target by** to **7** (the patient is at steady state, so there is no loading phase), and **hold it to** **14**, the end of the plot;
- set **Round doses to** **300** -- the posaconazole injection vial is 300 mg, so the dose moves in 300 mg steps.

**Suggest** gives **600 mg a day from day 7**.

- Six hundred milligrams a day is given in practice as **300 mg twice a day** -- the injection vial is 300 mg. The schedule works in total daily dose; splitting it into twice-daily doses gives a steadier and slightly higher trough than the once-daily line drawn here, so for a floor that only adds margin.
- Every trough from the start to day 14 is in the band: the schedule holds the trough at 100% of the window above 0.7 and below 3.75.
- At steady state the trough is in proportion to the dose. The fitted curve sits near 0.56 mg/L on 300 mg a day, so doubling the dose doubles the trough, to about **1.1 mg/L** -- clear of the 0.7 floor, and back where the typical patient started.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough about a week after the change, at the end of the plot, where the schedule predicts about **1.1 mg/L** -- clear of the floor, in time to escalate again if it is still low. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- **A floor has no overshoot to avoid.** Posaconazole's exposure-related toxicity "has not been described", so raising the dose to clear the floor carries no matching ceiling risk -- the opposite of voriconazole, whose 2 to 6 mg/L window is bounded above by neurotoxicity and hepatotoxicity. Compare the two mould-active azoles in the [voriconazole trough scenario](scenario:voriconazole-trough-bayesian).
- **A low posaconazole trough is not only a dose problem.** In practice, before escalating, the clinician checks adherence and absorption (the oral suspension is erratic; the tablet and the injection are not), drug interactions that induce clearance, and whether a formulation switch would do. The schedule shows the dose that the fitted clearance needs; it does not diagnose why the clearance is high.
- The intravenous dose is modelled as a once-daily input (`mg qd`). Posaconazole injection is really given over about 90 minutes; over its 27-hour half-life the infusion and an instantaneous daily dose are indistinguishable at the trough, which is what the schedule reads.

## Background

Posaconazole's model is the NOXAFIL **injection** label derivation: two compartments fitted to the label's clearance, terminal half-life and volume, with no oral route. [Posaconazole](help:drugs/posaconazole) gives it. There is no band because the literature gives a prophylaxis floor (Cmin above about 0.7 mg/L) and a treatment floor (above 1 mg/L), not a range, and the putative toxicity threshold of 3.75 to 4 mg/L is unvalidated (Abdul-Aziz 2020). [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded; [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Posaconazole dosing in practice follows the centre's protocol, confirms the trough is a true pre-dose sample, checks absorption and interacting drugs before escalating, and uses the formulation (tablet, suspension or injection) the setting calls for.
