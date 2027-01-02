**Suggest a schedule...**, under the measurements in the **Therapeutic Drug Monitoring** panel, writes a dose schedule for a drug from a chosen time on. The dose can change as the drug accumulates. Amiodarone is the example: its large peripheral volume fills over weeks, so a loading dose gives way to a smaller maintenance dose.

It doses the patient the measured levels found. Where levels of the drug have been entered, that is the patient the [Bayesian update](help:models/bayesian) fitted. With none, it is the model's typical patient for the covariates entered. The clinical events in force apply either way. The schedule is for the most likely patient, and the next level is what corrects it.

**The [physiology sliders](help:models/physiology) are not used, none of them.** The measured levels already reflect the patient's physiology, whatever it is: liver and renal function, cardiac output, absorption, temperature. Take reduced renal function as an example. The levels are higher than the model predicts, and the update's clearance is lower: the reduced function is already in the estimate. A slider that reduced clearance further would count the same physiology twice, and so would any other slider for the function it changes. So the update fits at normal physiology, and the schedule is computed for the patient it found, at normal physiology. The prior is the model adjusted only for the patient's covariates. The sliders remain a what-if on the plot: they show what would happen if the patient's physiology changed from what it was when the levels were drawn. While they are off normal, the dialog says that the schedule does not use them, and its preview curve can differ from the plot.

This is phase 1 of the tool, described in `docs/tdm-dose-schedule.md` in the repository. It covers drugs whose concentration is in proportion to their dose, a concentration target or a course's area under the curve, and doses given at a rate (`mg/day PO`, `mg/hr`) or repeated (`mg PO bid`, `mg tid`).

## The dialog

Each time the dialog is opened, its entries start from the case as it is then: the doses, the measured levels, the Time units and the plot's length. What was typed in it the time before, and the schedule it suggested, are not kept. Close it, change the case, and open it again, and its times, its defaults and the level it says it was fitted to are the new case's.

- **Drug.** The drugs in the dose table that can be scheduled. Those that cannot be scheduled yet are listed below the menu. Among them is a drug the table holds only as part of a combination product (amoxicillin, given as Augmentin): the table holds the product's rows, so Apply could not replace the drug's doses without replacing the product's.
- **Start.** The time the schedule starts, typed as the dose table's times are. It must be after the drug's last measured level. It may be at the level's time only where it changes no dose given then: a rate may change there, but a dose given at the level's time is in the level the update fitted. The default is the next dose of a running schedule after the level. For a schedule of doses with a dose given at the level and none running, it is the next whole hour.
- **Dose unit.** One of the drug's own rate or repeated-dose units.
- **Time between levels.** A slider on a log scale, from 4 hours to 360 days. **The dose changes only where a level is drawn**: at the start, then once each time between levels until the maintenance. Choose it for when the patient can have a level, from every few hours in intensive care to every few months in clinic: fewer levels mean fewer chances to change the dose. A repeated dose can change only at a dose, so its slider starts at its dosing interval, and a time that is not a whole number of doses is taken to the nearest that is, and said. The default follows the route of the dose unit the dialog opens with: **12 hours for an intravenous unit and a week for an oral or sublingual one** (Steven Shafer, 14 December 2026: "Use 12 hours as the default time between levels for intravenous drugs, and 1 week as the default time between levels for oral drugs"). A unit by another route (subcutaneous, intramuscular, transdermal) has a week where the drug's terminal half-life is three days or more and a day otherwise. The default is never less than the dosing interval. Changing the unit afterwards leaves the slider where it is.
- **Maintenance from.** The last dose of the schedule starts here and runs on past the end of the plot, as a prescription would. In a course (below) it is the course's last dose and stops at the hold-to time. The maintenance need not fall on a level. A level less than half the time between levels before it is left out, so the dose before it runs on to the maintenance rather than for a day or two.
- **Target read as.**
  - the **concentration** at every time;
  - the **trough** before each dose;
  - the concentration a stated time **after each dose**, within the dose's interval (a time of one whole interval is the trough);
  - the **average** over each dosing interval;
  - the **area under the curve over 24 hours** at steady state, 24 times the average over a dosing interval. This is vancomycin's target: an AUC24 of 400 to 600 mg·h/L at a minimum inhibitory concentration of 1 (the 2020 ASHP/IDSA/PIDS/SIDP consensus). It is a maintenance target, not a course one, and is drawn on an axis of its own, in the drug's units times hours. At steady state it equals the daily dose divided by the clearance.
  - the **area under the curve of the course**: one number for the whole course, from the time typed as **Area from** until the drug is gone (below). It needs **A course** ticked.

  For a dose given at a rate, the first four all read the concentration itself. For repeated doses, the concentration is also read at each dose's peak (a bolus's at the dose itself, an oral dose's when one dose alone peaks). Those readings count for the band's top and the highest value, not for the fit to the target.
- **An aminoglycoside's peak needs the infusion, which the `over 30 min` unit draws.** Gentamicin, tobramycin and amikacin offer a finite-infusion unit — `mg over 30 min` and `mg/kg over 30 min`, and the scheduled forms `mg over 30 min qd`, `bid` and `tid` — which gives each dose as a real 30-minute infusion rather than a bolus. The peak of an aminoglycoside is drawn after the infusion, so to dose to it, choose the infusion unit and set **Target read as** to **Time after each dose**, one hour (the peak thirty minutes after the 30-minute infusion ends). The scenario [Gentamicin: dosing to the peak after the infusion](help:scenarios/gentamicin-peak-guided) works an example.
- **Target**, **band bottom** and **band top**, in the units of the drug's plot. An area is in those units times hours: mcg/mL·hour for methotrexate, whose targets are usually written in µM·hour (multiply by 0.4544). With Graph Options' **Units used outside the United States** ticked the dialog asks for them in the units it shows — for methotrexate that is µmol/L, so its published µM·hour target is typed as it is written — and the suggested schedule's own curve, levels and target are drawn in them. See [Units](help:units).
  - Where the drug's therapeutic range is drawn, these and the way the target is read come from it, and the range's source is named. Amiodarone's 1 to 2.5 mg/L, for example, is read as the concentration. Lamotrigine's 3 to 15 mg/L is read 12 hours after a dose.
  - Where no range is drawn and a target is recorded for the drug in its place, the dialog opens with that target and says that it is a recorded target and not a therapeutic range, with its source. Vancomycin is the first: it is dosed to its area under the curve over 24 hours, 400 to 600 mg·h/L with 500 as the target (the 2020 consensus guideline), which the band on its panel, a concentration, cannot carry.
  - The numbers belong to the reading they came with. Change **Target read as** from a concentration to an area, or from an area to a concentration, and the three fields are emptied, because the same number read the other way is a different quantity: vancomycin's 500 is an area, and a trough of 500 mg/L would be a hundred times too high. Type the target for the new reading. Changed back with nothing typed, the numbers return. Between two readings of a concentration, a trough and an average for example, the fields are left as they are.
  - For any other drug, the target is typed.
- **Reach the target by** and **hold it to.** Before the first time the schedule must not overshoot the target. From that time to the second it holds the target. The default for "hold it to" is the end of the plot. An area is reached only once the course is over, so for an area the reach-by time is the start.
- **A course.** Ticked, the drug is stopped at the hold-to time, as a 24-hour infusion of high-dose methotrexate is stopped at 24 hours. The last segment is then the course's last dose, not a maintenance, and nothing is judged at a steady state. For repeated doses, no dose is given at or after the hold-to time. The box is ticked when the drug's plan already ends in a stop after the start. Then the hold-to time is that stop, there is one dose from the start, and the target is reached a quarter of the way through what is left.
- **Round doses to** and **largest dose.** The default step is 2.5 in the place below the first digit of the dose given at the start (25 for 400 mg/day). Leave the step blank for no rounding, and the largest dose blank for no limit. A number field that holds anything but a number (`1,600`) is refused, not read as blank.
- **Fewer changes or closer to the target.** A slider from 20% on the left to 1% on the right, at 5% by default. It sets how much a change of dose must buy: a rounded dose changes only where that brings the schedule closer to the target than a steady miss of the size shown would cost (below). To the left the schedule is simpler; to the right it follows the target more closely, with more changes. Moving it to the right never gives fewer changes or a schedule farther from the target. Steven Shafer, 14 December 2026: "clinicians would welcome the choice between simpler schedule (everyone's preference) and target precision (important for some drugs, like warfarin and anti-seizure drugs, and nearly irrelevant for others, like vitamin D)". It acts on the rounding alone, so with no step it does nothing, and the result says so if it was moved. Phase 1 cannot yet schedule warfarin, whose plot is an INR, or phenytoin, whose clearance saturates; it can schedule the antiseizure drugs whose concentration is in proportion to the dose, lamotrigine among them.

In minutes or hours a plot ends at 24 hours, so a longer schedule needs the Time units set to days; the dialog says so. In a ventilated case that stops for unsustainable hypoxia, the target cannot be held past the stop, and the maintenance is judged no later than it.

While it searches, the page is covered and says "Executing lattice search. This may take a minute or two." Most schedules take a few seconds. **Suggest** then shows the schedule, how much of the window it keeps in the band, its highest value, and what the maintenance reaches at steady state. It also draws the predicted curve, with the band, the target and the measured levels.

**Suggest when to take the next level** is a box under the result, unticked, since the clinician often knows: a drug read at its trough is drawn just before a dose. Ticked, it gives a time, at the point of the dosing interval where the drug's target is read, and marks it on the preview with an open circle:
- before the dose can next change: the first level the time between levels places, or the maintenance if that comes sooner. The level is the last reading at least a day before it (or half the time to it, if that is shorter), so that it shows whether the dose given is right in time to change it. This holds even where the schedule keeps the same dose at that level;
- if the dose cannot change before the hold-to time, when the concentration has gone 90% of the way to where the schedule takes it, or at the hold-to time if it gets there later.

It also gives the level the schedule predicts then, so that a level that comes back different says the patient is not the one the update fitted. This is a sample rule, not settled.

**Apply** writes the schedule into the dose table:
- Every row of the drug before the start is kept, since those doses are what the update fitted.
- The rows at or after the start are the plan the schedule replaces.
- Anything still running at the start in another unit (an infusion, or a repeated dose) gets a 0 row there to stop it.
- A course gets a 0 row at the hold-to time, its end.
- Undo does not take it back. Like the other dialogs that write the dose table, Apply starts the table's undo history afresh; change or remove the rows with **Edit doses**.

If the dose table changes between **Suggest** and **Apply**, the schedule is suggested again.

## How it is computed

A schedule is a series of **segments**, each one row of the dose table. A segment's dose runs until the next segment starts. A dose of 0 is a hold.

For a drug whose concentration is in proportion to its dose, the concentration is what the doses already given produce, plus each segment's own curve times its dose. The tool simulates the drug once with the history alone, and once more for each segment. After that, every schedule it tries is a sum of those curves.

It finds the doses by least squares, with the same bounded search the Bayesian update uses. It weighs:
- the target from the reach-by time to the hold-to time;
- any reading above the target before the reach-by time;
- any reading above the band's top, and from the reach-by time any reading below its bottom (a stiff penalty, the same either side: an overdose and an underdose are taken as equally bad);
- the maintenance's value at its steady state, five terminal half-lives after it starts, or at the longest plot if that comes first (not for a course, which ends at the hold-to time);
- a small penalty on the size of each change from one segment to the next, which keeps the unrounded doses from swinging. The rounding replaces it with a cost for each change, below.

The doses are then rounded to the step. Of all the schedules on the step, the tool takes the one closest to the target by the same measure, with one change: **each change of dose costs a fixed amount, whatever its size** (Steven Shafer, 13 December 2026: "Fewer changes would be the goal, because future dose changes require more drug assays, which are expensive"). The time between levels decides where the dose can change, and the cost decides whether each change is worth making. The levels are drawn anyway, so a change costs no assay of its own. It is still a new prescription, and another chance for an error in giving it. The cost is what a miss held across the whole window would cost, the miss being the one the **Fewer changes or closer to the target** slider shows, so a change is made only where it brings the schedule closer to the target by more than that. A schedule that holds the band with one dose has no change at all. The slider's default is 5%. A smaller cost was tried as the default and set aside: from 2% to 4%, one patient in the amiodarone scenario was moved from 200 to 300 mg/day for three weeks and back again, a trade between the window and the maintenance's steady state that a clinician would not usually make. The slider reaches no lower than 1%: with nothing charged for a change, the closest schedule on a step of 25 mg/day changed the dose eight times, 275 and 300 by turns week after week. The tool proves its schedule the closest by this measure. Where it cannot within the search's limit, which happens with a step that is coarse against the doses and more often at the slider's right, it searches again from the schedules it finds at each of the slider's larger costs, so that it never gives a schedule its own measure puts behind one a larger cost found, and where it still cannot, it says so and gives the closest it found. If an overdose and an underdose are not equally bad for the drug, change the dose by the step a tablet allows.

With no step there is no rounding, and no cost per change: each segment keeps its own unrounded dose.

Finally the rounded schedule is simulated once more, as the plot will run it, and compared with the sum of its segments. If the two disagree, the drug's concentration is not in proportion to its dose here, and the tool says so rather than offer a schedule. That happens, for example, to carbamazepine when the antiseizure interactions are on, because it induces its own clearance.

**A course's area under the curve** is taken by the trapezoidal rule. It runs from **Area from** (the course's first dose, by default) to three course lengths past the hold-to time, on 960 points with every dose change and the stop among them. The drug's terminal phase from there on is added as the last concentration times the terminal half-life over log 2. For a 24-hour infusion of methotrexate, the three days after it hold all but 0.3% of the area. The area counts the doses given before the start too. That is how a rate changed at 8 hours is chosen to bring the whole course to its target. Nothing is drawn as a band on the preview for an area: the result gives the course's area, and the preview marks where the course ends.

## What phase 1 does not do

- **Drugs whose concentration is not in proportion to the dose.** The tool does not offer these yet:
  - drugs with saturable elimination (phenytoin, voriconazole, 5-fluorouracil);
  - drugs plotted as an INR (warfarin) or an ACT;
  - drugs whose absorption depends on the size of the dose.

  A later phase will continue the search for them, after the Bayesian update learns to estimate phenytoin's Km and warfarin's sensitivity.
- **A table of default targets.** Vancomycin's AUC over each 24 hours at steady state is now a target you can choose (the read-as **Area under the curve over 24 hours**), but its band, 400 to 600 mg·h/L, is typed, since the plotted band is a concentration rather than an AUC. A later phase adds a table of targets, each read in its source — busulfan's and carboplatin's course AUCs among them — so they need not be typed. 5-fluorouracil's AUC target waits on saturable elimination.
- **Mannitol.** Its plot is the serum osmolality, most of which is not mannitol, so the plotted band is not a target for a mannitol schedule, and its measured level, the osmolar gap, has no validated target. Its doses over 30 or 15 minutes, alone or repeated, are for entering what was given; see [Mannitol: monitoring by the osmolar gap](help:models/osmolar-gap).
- **Single doses, each chosen.** A unit with no rate and no repetition (`mg`, `mg PO`) is not offered yet.
- **Uncertainty.** The schedule says nothing about the probability of landing in the band.

## An example: amiodarone

This is a 70 kg, 170 cm, 60-year-old man on Pollak's model.
- **Settings:**
  - target 1.5 mg/L, band 1 to 2.5 mg/L;
  - doses in `mg/day PO`, with a level a week for eight weeks, then the maintenance;
  - reach the target by day 21, hold it to day 112;
  - doses rounded to 100 mg/day, at most 1600 mg/day.
- **Schedule:** 700 mg/day for six weeks, then 400 mg/day from week 6.
- **Result:**
  - every reading from day 21 to day 112 is in the band, the highest 1.69 mg/L;
  - on the maintenance the concentration settles at about 1.71 mg/L.

A taper that stepped down by 100 mg/day as the peripheral volume filled would come a little closer to the target, but not by enough to pay for four changes. With a level every four weeks the dose can change only at days 28 and 56, and the tool gives 800 mg/day, then 500 from day 28 and 400 from day 56.

Suppose instead that the patient was given the label's regimen (1200 mg/day for two weeks, 800 for two, 600 for four, then 400), and a level at day 28 shows a clearance 0.6 times the model's. That regimen, continued, would climb above the band. The tool, from day 28, gives 200 mg/day and no change after it.

The teaching scenario [Amiodarone: a high level during loading](help:scenarios/amiodarone-level-taper) works through a case like this in the app. The level, 2.8 mg/L at day 28, goes into the Therapeutic Drug Monitoring panel, and the update estimates the patient from it rather than from an assumed clearance. One level during loading moves both his clearance and his volumes, and only part of the way from the model. The tool then holds the drug for two weeks and gives 300 mg/day from day 42.

## A second example: high-dose methotrexate

The teaching scenario [High-dose methotrexate: dosing a course to its area under the curve](help:scenarios/methotrexate-individualized-course) follows Evans 1998. A 5-year-old boy's levels at 1 and 6 hours show that he clears the drug fast. The tool raises his 24-hour infusion at 8 hours from 62.5 to 112.5 mg/m²/hr, so that the course's area reaches 800 µM·hour.
