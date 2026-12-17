## What to look for

A 60-year-old, 70 kg, 170 cm man starts amiodarone on a loading regimen within the label's ranges:
- 1200 mg/day for two weeks;
- 800 mg/day for two weeks;
- 600 mg/day for four weeks;
- 400 mg/day from day 56.

The label loads at 800 to 1600 mg/day for one to three weeks, gives 600 to 800 mg/day for a month, and then gives a maintenance dose, usually 400 mg/day. The *Time units* are **days**, and the plot runs for 26 weeks. Each row is a daily oral dose given as a constant rate (`mg/day PO`), which is how Pollak's model was fitted.

His serum amiodarone at four weeks, drawn as the dose falls to 600 mg/day, is **2.8 mg/L**. That is above the therapeutic range of 1 to 2.5 mg/L, the shaded band. The scenario puts it in the **Therapeutic Drug Monitoring** panel at day 28. Amiodarone is plotted in mcg/mL, which is the same as mg/L.
- **The model's typical patient** would be at 1.81 mg/L at day 28. The second line, named *amiodarone (population)* in the legend, is that patient. It reaches 1.88 mg/L at day 56 and settles near 1.70 mg/L on 400 mg/day.
- **The update** puts his clearance at **0.81 times the model's** and his volumes at **0.78 times**. A single level during loading speaks to both: the large peripheral volume is still filling, so the level depends on how much room the drug has as well as on how fast it leaves.
- **The updated line passes 2.28 mg/L at day 28, not 2.8.** One level is weighed against between-patient variabilities of 35% on clearance and 35% on volume, and a within-patient variability of 23%. The within-patient variability allows for the timing, the assay and the model's own error. So the update moves only part of the way from the model to the level.
- **On the plan as written**, the updated line rises to 2.35 mg/L at day 56 and settles near 2.1 mg/L on 400 mg/day. That is inside the band, but well above its middle.

## Suggest a schedule from the level

Open **Suggest a schedule...** under the measurements. Its entries start from what the panel knows:
- **Start** 28, the day of the level;
- a level **every week**, the **Time between levels**, so the dose may change weekly;
- **Maintenance from** 119;
- the target 1.5 mg/L, with a band of 1 to 2.5. These come from the therapeutic range, which is read as the concentration.
- **Reach the target by** 49, and **hold it to** 182, the end of the plot.

Change one entry: **Round doses to** 100. The Cordarone tablet is a scored 200 mg tablet, so 100 mg is half a tablet. The default step, 25 mg/day, comes from the size of the dose running at the start, and is finer than the tablet allows.

**Suggest** gives **0 mg/day, a hold, from day 28, and 300 mg/day from day 42**.
- Every reading from day 49 to day 182 is in the band.
- The highest reading, 1.75 mg/L, is the first after the start: the fast phase empties within a day or two once the drug is held.
- On 300 mg/day the concentration reaches 1.59 mg/L at one year. Its steady state is later, since amiodarone's terminal half-life is about 55 days.

The schedule is what the tool finds closest to 1.5 mg/L on a 100-mg step, with each change of dose charged a fixed cost, whatever its size. The levels are drawn weekly anyway, so a change costs no assay of its own, but each is a new prescription and another chance for an error. So the tool changes the dose only where a change brings the schedule closer to the target by more than it costs. Here one change, from the hold to 300 mg/day, is worth it. The steps a closer schedule would take on the way are not.

Before the reach-by time the tool counts only a level above the target against a schedule. So it lets the concentration fall while the drug is held, here to 0.97 mg/L at day 42, just below the band. 300 mg/day then brings it back to the target and holds it there as his peripheral volume goes on filling.

**Apply** replaces the 600 and 400 mg/day rows with the two new rows. The updated line then falls to 0.96 mg/L at day 42 and climbs from there: 1.40 at day 49, 1.42 at day 56, 1.47 at day 84 and 1.56 at day 182.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes day 34, a day before the first weekly level at which the dose could change, where the schedule predicts 1.07 mg/L. A level then shows whether holding the drug is right, in time to change the dose at day 35. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- Move **Time between levels** and suggest again. Fewer levels mean fewer chances to change the dose.
  - **2 weeks** gives the same schedule. The next level is day 41, at the end of the hold, at 0.97 mg/L.
  - **4 weeks** lets the dose change only at day 56. The tool gives 200 mg/day from day 28 and 300 from day 56. The highest reading is 1.89 mg/L, and the next level is day 55, at 1.32 mg/L.
  - **90 days** leaves no change before the maintenance, and so no hold. The tool gives 300 mg/day from day 28, and the highest reading is 1.96 mg/L.
- If a level below 1 mg/L would worry you in this patient, move **Reach the target by** to 35 and suggest again. The tool then gives 300 mg/day from day 28 with no change after it. The highest reading is 1.96 mg/L, and every reading from day 35 on is in the band.
- Leave **Round doses to** at its default, 25. The tool gives 275 mg/day from day 28 and no change after it. That dose cannot be given with 200 mg tablets.
- Move **Within-patient variability** from 23% to 5%, then suggest again.
  - The level now counts for more against the model: the update puts his clearance at 0.68 times the model's and his volumes at 0.64, and the updated line passes 2.75 mg/L at day 28.
  - The tool gives 200 mg/day from day 28 and no change after it. At his clearance that settles below 1.5 mg/L, at 1.27 mg/L by one year, but every reading from day 49 is in the band. A schedule that moved between 200 and 300 mg/day would come closer to the target, not by enough to pay for its changes.
- Move **Between-patient variability, volume** from 35% to 100%, about the between-patient variability of the volumes in Pollak's own model.
  - The same level is now read mostly as a smaller volume: his clearance is 0.88 times the model's and his volumes 0.57 times. The updated line passes 2.54 mg/L at day 28, and on the plan as written falls to 1.97 mg/L at day 182.
  - **Suggest** holds the drug for one week, not two, then gives 300 mg/day from day 35. A small volume is a level that will fall on its own.
  - Put the volume back to 35% and move **Between-patient variability, clearance** to 100% instead. The level is then read mostly as a slow clearance, 0.58 times the model's, with volumes 0.85 times. The updated line rises to 2.80 mg/L at day 182 on the plan as written, above the band. One level during loading cannot tell the two apart; the next level can.
- Change the level to **1.1 mg/L**, below the model's 1.81. The update puts his clearance at 1.26 times the model's. The tool raises the dose to 600 mg/day, then lowers it to 400 mg/day from day 98.
  - Before raising the dose, ask whether he has been taking it. The update cannot tell a fast clearance from missed tablets, and a low level in a patient treated at home is often the second.
  - [A curve assumes the drug was taken](help:cautions) gives the evidence.

## Background

Pollak, Bouillon and Shafer fitted their model to 605 trough levels from 77 patients, drawn over a mean of two years of therapy. [Amiodarone](help:drugs/amiodarone) gives the model and its limits, and the therapeutic range's source. The scenario [Amiodarone: Pollak's stepped loading regimen](help:scenarios/amiodarone-pollak-regimen) shows the regimen they designed to hold 1.5 mg/L from the first day.

[Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded. [Bayesian updating](help:models/bayesian) explains what the update estimates. Desethylamiodarone, the active metabolite, has its own panel. Neither tool looks at it, since no therapeutic range has been established for it.

This is a teaching scenario, not a dosing protocol. The label's own advice still applies: use the lowest effective dose, and watch for its pulmonary, hepatic, thyroid and visual toxicity, whatever the level.
