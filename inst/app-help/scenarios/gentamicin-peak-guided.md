## What to look for

A 60-year-old, 80 kg, 175 cm man with sepsis and normal renal function is started on **extended-interval ("once-daily") gentamicin**, at the common empiric dose of **400 mg (about 5 mg/kg) as a 30-minute infusion once a day** (`mg over 30 min qd`). The *Time units* are **days**, and the plot runs for three days. Gentamicin is plotted in mcg/mL, which is the same as mg/L.

The dose is given as a real **30-minute infusion**, not a bolus. An aminoglycoside is always infused, and its peak is drawn *after* the infusion ends, so the rising-then-falling shape over the first hour is the infusion, not an instantaneous jump. This is what the `over 30 min` unit draws: at each dose time the drug runs in over thirty minutes.

Two levels are drawn on the first day, as extended-interval monitoring draws them: a **peak of 12 mg/L**, thirty minutes after the first infusion ends (one hour after the dose), and a **trough of 0.6 mg/L**, before the next dose. The scenario puts them in the **Therapeutic Drug Monitoring** panel.

- **The update** reads the two levels as a clearance **0.96 times the model's** and a volume **1.3 times**. The enlarged volume is the point: sepsis has expanded this patient's volume of distribution, which is why the same milligrams reach a lower peak than the model's typical patient.
- **His peak of 12 mg/L is low.** Extended-interval gentamicin relies on a high peak relative to the organism's minimum inhibitory concentration (a peak-to-MIC ratio of 8 to 10); at 12 mg/L and an MIC of 2, the ratio is only 6. The line named *gentamicin (population)* in the legend is the model's typical patient, whose peak on the same dose is higher.

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurements. Set the target yourself, because the peak, not a trough or an average, is what matters for an aminoglycoside:

- leave **Start** at 1 day, the next dose after the levels, and the **Dose unit** at `mg over 30 min qd`;
- change **Target read as** to **Time after each dose**, and enter **1** hour -- the peak is drawn thirty minutes after the 30-minute infusion, so one hour after the dose;
- enter the **Target** 16, with a band of **12** to **20** mg/L (a peak-to-MIC ratio of 8 at an MIC of 2);
- set **Reach the target by** to **1**, the start: the patient is already at steady state on a once-daily interval, so there is no loading phase, and the peak should be right from the first adjusted dose. Set **Maintenance from** to **1** and **hold it to** to **3**, the end of the plot: one once-daily maintenance dose, from the start. The dialog opens these two at later days, and the maintenance dose must start no later than the hold-to time, so lower **Maintenance from** to 1 before (or with) the hold-to time. Leave **Round doses to** at its default of 25 (a sixteenth of the 400 mg dose). For the next-level suggestion below, set **Time between levels** to 1 day.

**Suggest** gives **450 mg over 30 min once a day from day 1**.

- Every peak from the start to day 3 is in the band: the schedule holds the one-hour concentration at 100% of the window inside 12 to 20.
- Its highest peak is 15.9 mg/L, and on 450 mg once a day it settles at 16 mg/L, at the target.
- The trough stays low on the long interval, which is the safety of extended-interval dosing: the drug clears almost completely before the next dose, so raising the peak does not raise the trough into the range that carries a risk of toxicity.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes **day 2**, the peak after that day's dose, where the schedule predicts about **15.8 mg/L** -- the concentration a draw would find, in time to change the dose if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- Change **Target read as** to **Trough before each dose** and target a trough below 1 mg/L instead. On a once-daily interval the trough is already far below 1, so the schedule barely moves: the peak, not the trough, is what limits an extended-interval regimen.
- Before raising a dose for a low peak, ask whether the infusion ran as prescribed and the level was drawn at the right time. A level drawn during, rather than after, the infusion reads lower than the true peak, and the update cannot tell that from a large volume of distribution.

## Background

Gentamicin's model is a linear two-compartment fit. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how a concentration a set time after each dose is read. [Bayesian updating](help:models/bayesian) explains what the update estimates. The `over 30 min` unit is the finite-infusion unit the aminoglycosides offer so that a peak can be targeted; it draws each dose as a 30-minute infusion.

This is a teaching scenario, not a dosing protocol. Extended-interval aminoglycoside dosing in practice uses a validated nomogram or Bayesian tool, a level or two drawn at defined times, and the patient's renal function as it changes; the peak target depends on the organism's measured MIC, and drug levels are followed for the risk of nephrotoxicity and ototoxicity whatever the peak.
