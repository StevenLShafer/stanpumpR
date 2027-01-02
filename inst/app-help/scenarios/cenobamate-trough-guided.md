## What to look for

A 45-year-old, 75 kg, 175 cm man with focal seizures is started on cenobamate and titrated as the label directs: **12.5 mg once a day** for two weeks, then 25, 50, 100 and 150 mg for two weeks each, and **200 mg once a day** from day 70 (`mg PO qd`). The slow titration is there to lower the risk of a serious drug reaction, and the plot shows what it does to the concentration: a staircase, each step taking most of its two weeks to level off, because cenobamate's half-life is about two and a half days. The *Time units* are **days**, and the plot runs for 26 weeks. Cenobamate is plotted in mcg/mL, which is the same as mg/L.

He also has **mild liver disease** (compensated cirrhosis). Cenobamate is cleared by the liver, and the model has no term for it.

Four weeks into 200 mg a day he is drowsy and dizzy. A trough is drawn on the morning of day 98, before that day's dose: **27 mg/L**, above the **10 to 25 mg/L** range, which is the shaded band. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **0.61 times the model's**. The line named *cenobamate (population)* in the legend is the model's typical patient, whose trough on 200 mg a day is 12.8 mg/L, low in the band. The individualized line runs well above it through the whole titration.
- **The fitted trough is 21.9 mg/L, not the measured 27.** One level is a weak anchor, so the estimate stays part of the way toward the model. The European assessment report found cenobamate exposure 1.9 times normal in mild hepatic impairment, which is a clearance 0.53 times normal; the update, from one level and knowing nothing of his liver, has moved most of the way there.

## Suggest a schedule from the level

Open **Suggest a schedule...** under the measurement. Cenobamate's range is drawn, so the target and the way it is read are filled in for you: **Target read as** is **Time after each dose**, 24 hours, which for a drug taken once a day is the trough, with a **Target** of 18 and a band of **10** to **25** mg/L.

- Leave **Start** at 99 days, the next dose after the level, the **Dose unit** at `mg PO qd`, and **Time between levels** at 1 week.
- Set **Maintenance from** to **99**, the start. The dialog opens it at a later day, which lets the tool change the dose more than once on the way to the maintenance dose; with an antiseizure drug you want one change, to a dose he can stay on (see *Try next*).
- Leave **Reach the target by** at 120 and **hold it to** at 182, the end of the plot, and **Round doses to** at 25.

**Suggest** gives **150 mg once a day from day 99**.

- Every trough from the reach-by time to day 182 is in the band: 100% of the window.
- Its highest trough is 21.2 mg/L, a day after the change. The trough then falls slowly, to 18.4 mg/L after a week and 17.2 after two, and settles near **16.5 mg/L**. At steady state the trough is in proportion to the dose, so three quarters of the dose gives three quarters of the fitted 21.9.
- 150 mg is one tablet. The tablets are 12.5, 25, 50, 100, 150 and 200 mg.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough on **day 105**, six days after the change and before the dose can next change at day 106, where the schedule predicts **18.7 mg/L**. A trough near that says the estimate was right; one still in the mid-twenties says he clears cenobamate more slowly than the update allowed, which his liver disease makes likely. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- Put **Maintenance from** back to **155**, its opening value, and suggest again. The tool now gives **75 mg a day from day 99 and 175 mg from day 113**: a deep cut for two weeks to bring the concentration down quickly, then a maintenance dose. The arithmetic is right. The tool knows concentrations and not the risk of seizures when an antiseizure drug is cut sharply, so that is a schedule to read and not to follow, and it is why this page asked for one dose from the start.
- Set **Maintenance from** to **99** again, suggest, and press **Apply**: the 150 mg dose is added to the dose table from day 99. Then type a second trough of **24** at day 105 into the measurements. With two levels the update moves further from the model, to a clearance **0.56 times** the model's, close to the 0.53 that the assessment report's figure for mild hepatic impairment implies, and it now puts his trough on 150 mg a day near 18 mg/L. The schedule can be suggested again from day 106.
- Before lowering a dose for a high trough, check that the sample was a true trough. A level drawn a few hours after a dose reads higher, and the update cannot tell that from a slow clearance.

## Background

- The model is the sponsor's population model (Vashi 2023): two compartments, apparent oral, fitted to healthy volunteers and adults with focal seizures. [Cenobamate](help:drugs/cenobamate) gives it, what it leaves out (hepatic impairment among them) and the source of the band.
- **The range is new and weak.** It is the mean and standard deviation of the concentrations of 36 seizure-free patients (Hart 2026), and a clinical series found no range that separated the patients who responded from those who did not. A trough above it is a reason to look at the patient. Here it is his drowsiness and dizziness, together with the level, that make the case for a lower dose.
- The labels limit the dose in mild or moderate hepatic impairment to 200 mg a day. This case shows why a limit on the dose is a blunt tool: at that limit his exposure is already that of a typical patient on more than 300 mg a day.
- [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Cenobamate is titrated and adjusted by the patient's seizures and adverse effects; a level supports that judgment and does not replace it.
