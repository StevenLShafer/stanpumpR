## What to look for

A 68-year-old, 80 kg man with atrial fibrillation is started on **warfarin 5 mg once a day** (`mg PO qd`) and, in the same week, on **amiodarone**. He has been genotyped, and the Patient Profile holds the result: CYP2C9 \*1/\*1 and VKORC1 GA. The *Time units* are **days**, and the plot runs for four weeks. The panel plots the INR, and the shaded band is the 2 to 3 target.

Amiodarone inhibits the enzyme that clears warfarin, so warfarin stays longer and the INR climbs higher on the same dose. The Patient Profile has no field for it, so the model draws a patient who is not taking it.

His INR is measured in the morning, before that day's dose, on days 3, 5, 7, 10 and 14: **1.3, 1.8, 2.2, 2.7 and 3.2**. The scenario puts those five values into the **Therapeutic Drug Monitoring** panel in the left sidebar. Open the panel to see them.

- The **lighter line**, named *warfarin (population)* in the legend, is the model's own prediction for a man of his size and genotypes. It reaches 2.3 on day 14 and settles at **2.4**, inside the target. On the model alone, 5 mg a day is the right dose.
- The measured INRs are the **points**, and they leave the lighter line behind: 1.3 where the model says 1.3 on day 3, then 2.7 against 2.1 on day 10 and 3.2 against 2.3 on day 14.
- The **darker line** is warfarin after the [Bayesian update](help:models/bayesian). It reads the five INRs as a clearance **0.79 times** the model's (and a volume 0.94 times) and shows where that patient is going: **3.2 by four weeks**, above the target, and level from there.
- **Day 10 is the day to look at.** The INR was 2.7, inside the target, and read by itself it says to leave the dose alone. The INR answers a change in warfarin slowly, because the clotting factors already made have to be used up first, so today's INR reports on the doses of several days ago. With only the first four INRs entered, the update already puts this patient at the very top of the target by four weeks (3.0): on day 10, 2.7 was a point on the way up and not a place to stay.

## The update is cautious

The five INRs in this case were not chosen freely. They are what the source model itself (Xue 2017) predicts for this man when he takes amiodarone, rounded to one decimal: the source estimated that amiodarone lowers the clearance of S-warfarin to 0.76 and of R-warfarin to 0.87 of normal. That patient's INR reaches 3.6 by four weeks and settles at **3.7**.

The update does not know why the INRs are high. It weighs five measurements, each of which it allows to be 23% off, against a model fitted to 264 patients, and it moves part of the way: its 3.2 is right in direction and short of 3.7 in size. Each new INR moves it further. Four INRs gave a clearance 0.84 times the model's, and five gave 0.79. That is what a Bayesian estimate does with few measurements, and it is the reason to keep measuring while the estimate is still moving.

## Try a lower dose by hand

**Suggest a schedule is not offered for warfarin.** The **Suggest a schedule...** button sits below the measurements, but clicking it refuses, reporting that no drug in the dose table can be given a schedule: the tool is for drugs whose concentration is in proportion to the dose, and an INR is not. So try the dose yourself.

In the dose table, add a row for `warfarin` at time **14** with dose **4** and units `mg PO qd`, and press **Apply Changes**. A later daily dose takes the place of the earlier one from its own time, so the plot now gives 5 mg a day to day 14 and 4 mg a day from then on.

- The darker line turns over after day 14, is back inside the target at 2.6 a week later, and reaches **2.5** by four weeks, settling just below that: the middle of the target.
- The estimate does not change. The update is fitted to the doses given up to the last INR, so a dose you try for the future changes the forecast and leaves the fit alone.
- Is 4 mg enough if the update is short? For the source model's own patient on amiodarone, 4 mg a day from day 14 settles at **2.7**, also inside the target. A dose that is right both for the fitted patient and for the patient the fit is moving toward is a sound choice, and an INR a week later says which of the two he is.

## Try next

- Change the new row's dose from 4 to **3**. The fitted INR falls to 2.1 a week later and to 1.9 by four weeks, below the target: too large a cut. The INR is not in proportion to the dose, which is why the schedule tool does not take it.
- Delete the row you added at day 14 and press **Apply Changes**, so that the plot is 5 mg a day throughout again; the next three exercises are on that dose. Then delete the day-14 INR from the measurements (right-click its row). With four INRs the clearance is 0.84 times the model's and the darker line ends at 3.0; typing 3.2 back in at day 14 moves it to 0.79 and 3.2.
- With all five INRs in place, move **Within-patient variability** from 23% down to 10%. Each INR now counts for more against the model: the clearance becomes 0.75 times the model's, and the darker line reaches 3.4 by four weeks, closer to the 3.6 the measurements came from.
- Put **Within-patient variability** back at 23%, and change **VKORC1** in the Patient Profile from GA to **AA**, the most sensitive genotype and the one stanpumpR assumes for a patient who has not been genotyped. The model alone now predicts an INR of 4.3, above every measurement, so the same five INRs are read the other way, as a clearance 1.19 times the model's, and the darker line ends at 3.3. The update corrects whatever model it is given, which is why the genotype belongs in the Patient Profile when it is known.

## Background

- The INR model is the library's [warfarin](help:drugs/warfarin) (Xue 2017): S- and R-warfarin, each in one compartment, driving the turnover of the clotting factors. Amiodarone and fluconazole are covariates of that model, for scripts; the Patient Profile has no field for an interacting drug, which is the gap this case is about.
- The update changes **clearance and volume only**. It holds the link between warfarin and the INR at the model's, so it cannot tell a patient who clears warfarin slowly from one who is more sensitive to it. Here the cause really is clearance. In a patient whose sensitivity differs, the same fit can match the INRs measured so far and still forecast the wrong response to a change of dose. That is the reason a schedule is not offered, and the reason to check the INR after any change you make from this picture.
- [Warfarin: updating the model from measured INRs](help:scenarios/warfarin-bayesian-inr) is the companion case, in the other direction: the INRs run below the model's prediction and no change of dose is needed.
- [Bayesian updating from measured concentrations](help:models/bayesian) explains what is estimated, the two variabilities and the cautions. This is a research and teaching model, and so is its update: a simulated INR is **not** a dose recommendation, a bleeding risk or a procedure-safe time.
