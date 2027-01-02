# A dose schedule from the Bayesian update: design

*Written 2026-12-11 at Steven L. Shafer's request. Every choice that is his is marked `[decision]` and collected at the end. Phase 1 was built the same day, at his word "Start phase 1 of the dose schedule tool": see [Phase 1 as built](#phase-1-as-built), which says where it departs from this design and which decisions it takes provisionally.*

He asked, the same day:

> Can we use the "Suggest Drug Dose" along with the TDM / Bayesian updating so that users can get new dose recommendations following a bayesian update. I think the answer is "no", because "Suggest Dose" is limited to intravenous drugs. Expanding this to all drugs / routes of delivery would make the Bayesian updating / TDM section immeasurably more useful to clinicians.

and then:

> Yes, write the design first. Also, rather than "suggest next dose" the suggestion would be for a dose schedule. Amiodarone is a great example. The dose needs to be tapered as drug accumulates.

The answer to the first question is no, for more reasons than the route. This document says why, and then designs a new tool. **Suggest a schedule** takes the patient the Bayesian update has fitted, and the doses already given. It writes a dose schedule from a chosen time on, whose dose can change as the drug accumulates. It works for every route and every engine.

## Why Suggest Dosing cannot do this

`suggest()` (`R/suggest.R`) was built for anesthesia: it works backward from effect-site targets to an intravenous bolus-and-infusion regimen. Four things stop it from serving drug monitoring, and the route is only the first.

1. **It offers none of the monitored drugs.** It needs an intravenous bolus unit, an intravenous infusion unit and an effect site (`suggestSupported()`, `suggestDrugChoices()`). On the current master it offers 53 drugs. None of them is one of the 41 models in the monitoring inventory (`docs/bayesian-tdm-review/tdm-variability-inventory.md`):
   - every one of those 41 lacks an effect site except `digoxinIV`, and `digoxinIV`'s only infusion unit, `mcg/kg`, is not a rate;
   - most are given by mouth or on a schedule (`mg PO bid`, `mg tid`);
   - amiodarone and digoxin are given only as `mg/day PO`.
2. **It deletes the drug's history.** On Apply, `app_server()` removes every row of the drug before writing the regimen (`R/app_server.R:4601`, `dt <- dt[!dt$Drug %in% targetDrug, ]`). `suggest()` itself starts the drug's clock at the first target, "because the regimen replaces the drug's previous rows". After a Bayesian update the doses already given are the evidence. Delete them and the update refits the measured levels against doses that were never given. Any level before the new first dose is then set aside as "at or before the first dose".
3. **It assumes the drug is linear in its doses.** It simulates one unit-dose curve per row and treats every regimen as their sum. That holds for most of the monitored drugs but not for all of them:
   - phenytoin, voriconazole and 5-fluorouracil are on the Michaelis-Menten engine;
   - warfarin's INR is a turnover model of the concentrations;
   - carbamazepine induces its own clearance when the antiseizure interactions are on.
4. **It fits a curve to a step.** Its targets are effect-site concentrations held over intervals. Monitoring targets are a trough before a dose, a peak at a set time after one, an AUC over 24 hours or over a course, an average at steady state, or an INR.

So Suggest Dosing stays what it is. The new tool shares its central idea, and much of its machinery is the Bayesian update's own.

## What the tool does

A clinician who has entered levels opens **Suggest a schedule** from the Bayesian Updating panel and gives:
- the drug;
- the time the new schedule starts, at or after the drug's last measured level;
- the unit to dose in (one of the drug's own);
- the time between levels, since the dose changes only where a level is drawn;
- the target;
- when the target should be reached;
- how long the schedule should hold it.

The tool finds the doses, rounds them to practical steps, and shows the schedule and its predicted curve. **Apply** writes it into the dose table. Every row before the start time is kept as it was.

The patient the tool doses is the individual the update fitted, with the clinical events in force. With no levels entered it doses the population model for the patient's covariates (a priori dosing), and the dialog says so.

**The physiology sliders do not reach it** (Steven L. Shafer, 2026-12-15: "the physiology do not influence TDM. The measured levels reflect the patients physiology. A physician can twiddle the sliders to see how physiology affects the prediction. However, the prior is the PK model only adjusted for patient covariates", and, asked whether the schedule should ignore them too, "Schedule ignores sliders"). The measured levels already reflect the patient's physiology, all of it (Shafer, the same day: "That applies to all functions, not just renal clearance"). Reduced renal function, for example, shows as levels above the model's and a lower estimated clearance, and a slider reducing clearance as well would count the same physiology twice; so would the liver, cardiac output, absorption or temperature slider for what it changes. So the update fits at normal physiology (as it has since 2026-11-16), and the schedule is computed for the patient it found at normal physiology (`scheduleDrugs()` in `app_server()`), whatever the Physiology panel says. The sliders stay a what-if on the plot, a change from the patient as the levels found them. While they are off normal the dialog says the schedule does not use them (`TDM_SCHEDULE_PHYSIOLOGY_NOTE`). Until that day the schedule was computed for the patient as drawn, sliders included. Tests `tests/testthat/test-tdm-schedule-physiology.R`.

## The schedule

A schedule is a series of **segments**. Each segment has a start time and one dose in the chosen unit. Its dose runs until the next segment's start. The last segment is the **maintenance**, and it runs on past the horizon, as a prescription would. A segment's dose may be 0, which is a hold: "hold for three days, then 200 mg/day".

The dose table already says all of this through its own rules, so a schedule is one row per segment, at the segment's start:
- **A rate unit** (`mg/day PO`, `mg/hr`): each row sets the running rate from its time. This is amiodarone, digoxin, and continuous infusions (busulfan, 5-fluorouracil, heparin).
- **A scheduled unit** (`mg PO bid`, `mg tid`, `IU/kg SC`, `mg PO qd`): each row repeats every interval until replaced. A later whole-day scheduled row replaces the running sequence from its own time. On the oral routes it ends every running oral schedule (`R/scheduled.R`). A 0 stops it.
- **A one-off unit** (`mg`, `mg PO`): one row per dose. This is for a short course whose every dose is chosen (busulfan, an aminoglycoside course), where "segment" means "dose".

The clinician chooses the time between levels, and the dose changes only where a level is drawn: at the start, then once each time between levels (Shafer, 2026-12-13: "a slider could represent time to next assay, with a log scale from 1 day to 360 days"; "Build the time-to-next-level slider"). They also choose the time from which the maintenance starts. The default follows the dose unit's route `[decision 3]`, decided by Shafer on 2026-12-14: 12 hours for an intravenous unit (vancomycin), a week for an oral one (amiodarone's `mg/day PO`).

**Fewer changes are better.** A schedule that alternates 300 and 400 mg/day week by week to average 355 is what an unconstrained fit gives after rounding. No clinician would write it. The rounding charges each change of dose between neighboring segments a fixed cost, whatever its size, so that the dose changes only where the change pays for itself (`[decision 4]`, decided by Shafer on 2026-12-13: "Use a fixed cost per change in the rounding search. Fewer changes would be the goal, because future dose changes require more drug assays, which are expensive"). The time between levels then says where the dose may change, and the cost whether each change is worth it. Since 2026-12-14 the cost is the clinician's to set, by the dialog's slider between fewer changes and closer to the target (Shafer: "clinicians would welcome the choice between simpler schedule (everyone's preference) and target precision (important for some drugs, like warfarin and anti-seizure drugs, and nearly irrelevant for others, like vitamin D [which isn't a drug, per se])").

## The targets

### What can be targeted

| Metric | What is read | Drugs it suits |
|---|---|---|
| Curve | the concentration at every time in the window | rate inputs (amiodarone, digoxin) and drugs whose levels barely vary within a dosing interval |
| Trough | the concentration just before each dose in the window | most oral monitored drugs (tacrolimus, cyclosporine, everolimus, sirolimus, voriconazole, linezolid) |
| Concentration at a time after the dose | at a stated time after each dose | the antiseizure drugs' "12 h after a dose", clozapine; an aminoglycoside peak |
| Average at steady state | AUC over a dosing interval divided by the interval | theophylline |
| AUC over 24 h | the integral over each 24 hours in the window | vancomycin (400 to 600 mg·h/L) |
| AUC over a course | the integral from the course's start to its end | busulfan, carboplatin, 5-fluorouracil, methotrexate |
| INR | the INR at each time | warfarin, fluindione, acenocoumarol |

Every one of these except the INR is a linear functional of the concentration. That matters for the method below.

The **AUC over 24 hours** (`auc24`, built 2026-12-24 for vancomycin AUC-guided dosing) is read at steady state as 24 times the average over a dosing interval, so it is the "average" metric's rows with every weight scaled by 24 (`tdmScheduleMetricRows()`); its value is then an area in the plotted units times hours. It is a maintenance metric, not a course one: it needs a scheduled or rate unit, and is distinct from the course's cumulative `auc`. At steady state AUC24 equals the daily dose divided by the clearance, whatever the number of compartments, which is the identity the test checks. The dialog and the next-level rule read it as an area (mg*h/L) and draw it on an axis of its own, not mixed with the concentration curve.

### Where a target comes from

The default target is the drug's therapeutic range (`inst/extdata/therapeuticRanges.csv`): the Typical value, with the band's Lower and Upper as limits. Its `sampling` column names the metric in words ("12 h after a dose", "24-hour trough", "average concentration at steady state"). The clinician can change the value and the metric.

The range covers only some of the monitored drugs. Of the 41 models in the inventory:
- **19 have a drawn range** that the tool can use as its default. They are amiodarone, carbamazepine, clozapine, cyclosporine, digoxin, digoxinIV, ethosuximide, everolimus, lamotrigine, levetiracetam, linezolid, phenobarbital, phenytoin, sirolimus, tacrolimus, theophylline, valproate, voriconazole and warfarin.
- **8 have a library band that is not a therapeutic range**: the antibiotics' MBC bands (amikacin, cefazolin, gentamicin, meropenem, piperacillin, tobramycin, vancomycin) and caffeineNeonatal's display range.
- **5 are `not_applicable`**: busulfan, carboplatin, fluorouracil, heparin and methotrexate. The library's rule is that an AUC target is never a band, which is right for the plot and leaves these with no target at all.
- **9 have none established.**

The drugs monitored most, vancomycin and the aminoglycosides, are among those with no usable default. Their targets are an AUC over 24 hours and a peak over the MIC, which a band cannot carry.

So the tool needs a table of its own: `inst/extdata/tdmTargets.csv`, one row per drug and target. Each row gives:
- the drug and the metric (from the table above);
- the target value with its lower and upper limits;
- for a timed metric, the time after the dose, and for an AUC, its window;
- the analyte and units;
- the source with its DOI, how far it was read, and a `verification` column.

It follows the therapeutic ranges' rules: a target is drawn only from a source that states it and was read, and a row not yet read is `pending_verification`. Until a drug has a row, the clinician types the target. The first rows would be:
- vancomycin's AUC24 of 400 to 600 mg·h/L (the 2020 ASHP/IDSA/PIDS/SIDP consensus guideline);
- busulfan's cumulative AUC;
- the aminoglycosides' peak.

`[decision 1]`

### When and for how long

- **Reach by.** Before this time the schedule is judged only on not overshooting: not above the target while the concentration is rising to it, and never above the band's top. From this time it is judged on hitting the target. A loading phase that overshoots the target and comes back is not what a clinician wants from amiodarone. `[decision 5]`
- **Hold to.** The schedule is judged from the reach-by time to this one. It defaults to the end of the plot.
- **And beyond.** The maintenance runs on past the horizon, so it is also judged at its own steady state. A drug with a long half-life is otherwise still rising when the horizon ends. In the example below, amiodarone's maintenance of 400 mg/day reads 1.59 mg/L at 16 weeks and settles at 1.72. A linear drug's steady state comes from the simulation run on for five terminal half-lives. That tail must stay within `MAX_SCHEDULED_DOSES`; a schedule whose tail would not is judged at the horizon alone, and says so.

## The method

### One framework: least squares on the schedule's doses

Let `d` be the vector of the segments' doses. The tool simulates the drug with the history and the schedule, reads the target metrics, and forms the residuals. Each residual is relative to its target, so that every drug and unit gives an objective of the same size, as `suggest()` does:
- in the window: `(M_i(d) - T_i) / T_i` at each target time;
- before the reach-by time: the one-sided penalty above;
- anywhere: a stiff penalty above the band's top, and from the reach-by time one as stiff below its bottom (Steven L. Shafer, 2026-12-12: "Assume that overdose and underdose are equally bad"; the first build penalized only the top);
- for the maintenance: its steady-state value against the target;
- in the fit, a small smoothing penalty `lambda (d_k - d_{k-1}) / d_max` for each neighboring pair, which keeps the unrounded doses from swinging; the rounding replaces it with a fixed cost for each pair that differs (below).

The doses are bounded below by 0 and above by the maximum dose, per dose and per day `[decision 6]`.

The search is `bayesianSearch()` (`R/bayesian.R`), the Bayesian update's own Gauss-Newton search with Levenberg-Marquardt damping and an active set at the bounds. It suits this problem for the same reason it suits the update: the objective is a sum of squares. One search serves every drug.

### A linear drug takes one step

For a drug that is linear in its doses, the concentration is the history plus a sum of segment responses:

    C(t) = C_history(t) + sum over k of d_k u_k(t)

where `u_k` is the concentration that segment `k` gives at a dose of 1. Every metric in the table except the INR is linear in `C`, so the residuals are linear in `d`. The Jacobian is the matrix of the `u_k`'s metrics, exactly and everywhere, and the search converges in one step. It costs `K + 1` simulations: the history alone, and one per segment, each with every row present so that every dose time is on the engine's time line. This is the same basis `suggest()` builds. After that, every evaluation is a matrix product.

### A nonlinear drug takes several, and the engine says which it is

The tool does not consult a list of nonlinear drugs. After the first step it simulates the schedule it found and compares the result with the linear prediction, as `suggest()` already compares the rounded regimen with the sum of its curves. If the two agree, the drug was linear and the search is done. If not, the search continues, with the Jacobian taken by finite differences about the current schedule: `K + 1` simulations per iteration.

The engine decides which case applies, which matters because it varies with the patient and the settings:
- Lamotrigine with valproate is linear in lamotrigine's dose. Valproate changes lamotrigine's clearance, but lamotrigine's dose does not change valproate.
- Carbamazepine with the interactions on is nonlinear, because it induces its own clearance.
- Phenytoin is nonlinear always.

By the engine features of the 41 models, read with `getDrugPK()` at a reference adult on the current master:
- **Linear (one step):** every model but the ones below. That includes the transit chains (linezolid, tacrolimus), busulfan's course steps, isavuconazole's pulsed release and the metabolite-forming drugs (amiodarone, clozapine).
- **Nonlinear always:**
  - phenytoin, voriconazole and fluorouracil (Michaelis-Menten);
  - warfarin (the INR).
- **Nonlinear with the interactions on:** carbamazepine (autoinduction). Its partners in the interactions (ethosuximide, lamotrigine, phenobarbital, valproate) are linear in their own dose as victims only. Phenytoin is nonlinear on its own already.

### Time

A schedule is computed while the clinician waits, so it shares the update's limit of `BAYES_MAX_SECONDS` (30 s) and says so if it runs out.

- **Linear drugs** are fast. The amiodarone example below built its basis of 10 simulations over 16 weeks in 0.85 s, and 0.09 s for the second case once the code was warm.
- **Nonlinear drugs** cost `K + 1` simulations per iteration. Phenytoin with eight weekly segments over eight weeks took 0.48 s per simulation here, so each iteration takes about 4 s and five iterations come close to the limit. Phenytoin's schedules will need fewer segments, a shorter horizon or a faster engine.
- **The antiseizure interactions** multiply each simulation by the drugs they connect. A schedule there may need fewer segments, or must say it ran out of time.

### Rounding to doses that can be given

A continuous dose of 829 mg/day cannot be given. The doses are rounded to practical steps (the tablet strengths, half tablets, a vial's increment). Steven L. Shafer, 2026-12-12: "Round to be as close to the target as possible. Assume that overdose and underdose are equally bad. If they aren't, the clinician can change the actual dose by whatever unit the pill size permits. For intravenous drugs, doses can be more precisely adjusted, of course." So the rounded schedule is the one, of all the schedules on the steps, that the fit's own measure puts closest to the target, with each change of dose charged a fixed cost, `TDM_SCHEDULE_CHANGE_COST`, whatever its size (Shafer, 2026-12-13). He declined a rule that would keep the rounded doses in the direction of the unrounded ones.

The search (`tdmScheduleRoundClosest()`) first tries every combination of the step below and the step above each fitted dose, and improves the best by moving one dose a step, or one up and another down. That alone missed the closest schedule in 6 of 300 random problems built to be hard, so a sphere search follows: the objective's squares, without its one-sided terms, are a quadratic that is never more than the objective, and Schnorr and Euchner's enumeration on its QR visits every schedule on the steps that could be closer than the best so far and measures it. That proves the result the closest. It agreed with brute force on all 300 problems and on the 262,144 schedules near the example's, and sixteen segments take about a second. It stops after `TDM_SCHEDULE_ROUND_NODES` schedules, and the dialog then says the rounding was not shown to be the closest.

The fixed cost per change (2026-12-13) is no quadratic, so the bound leaves it out and the search adds it as it places each dose: the changes between the doses placed so far are a cost no schedule completed from them avoids. The QR is taken without pivoting, so that the doses are placed from the last segment to the first, each beside a neighbor already placed. Without the squared change penalty's rows the bound can be singular: amiodarone's weeks before the reach-by time reach the window only through the slow exponential, which all their doses share, so their columns are proportional (a QR diagonal of 1e-14 against 0.02). Those doses are held instead by a cap. A dose adds to every reading after it and never takes from one, so each reading is at least what the history and that one dose give it, and the objective's terms that grow with the concentration, summed as functions of that one dose, must stay below the best value so far. Against brute force on 120 random problems with a fixed cost, half with two proportional columns, the search found and proved the closest every time. On the amiodarone cases it takes about a second. A step coarse against the doses can still reach the node limit: a 200 mg/day step in the amiodarone scenario, against doses near 280, took 237,000 schedules to prove, and at the limit of 200,000 the dialog gives one 0.4% farther by the measure and says it was not shown the closest. Two refinements were measured and dropped because they made no difference on these cases: counting the one-sided terms as they rise with the doses placed, and measuring the last segment's values at once.

The step, and the dose limits, come from a column of the targets table where one is recorded, and are otherwise typed `[decision 6]`.

The rounded schedule is then simulated once more, as the engine runs it. That simulation reports what the dialog shows: the share of the window in the band, the highest concentration, and any time above the band's top.

## A worked example: amiodarone

These numbers come from a prototype of the method above. It was a scratch script, not the tool, and its numbers illustrate the method; they are not a recommendation. The tool as built (phase 1) adds the maintenance's steady state to the objective, which the prototype left out. It therefore gives a slightly different first case, pinned by `test-tdm-schedule.R`:
- the schedule is 700 mg/day for six weeks, then 400 from week 6, since each change of dose costs a fixed amount (2026-12-13; under the squared change penalty it was 800 mg/day for three weeks, then 700, 600 for two weeks, 500, and 400 from week 8);
- it keeps every reading in the band from day 21, the highest 1.69 mg/L (1.58 for the taper);
- it settles at 1.71 mg/L.

The first build rounded in time order and gave 900 mg/day for two weeks, then 800, 700, 600 (two weeks), 500 (two weeks) and 400, the highest 1.62: farther from the target by the fit's measure (0.0219 against 0.0205). The second case is below.

- **The patient:** a 70 kg, 170 cm, 60-year-old man on Pollak 2000's model (`R/drugs_amiodarone.R`).
- **The settings:**
  - doses in `mg/day PO`, changing weekly;
  - target 1.5 mg/L (the range's Typical), band 1.0 to 2.5 mg/L;
  - doses rounded to 100 mg/day (half of the label's 200 mg tablet), the maximum 1600 mg/day, the top of the label's loading range;
  - a light change penalty (in the prototype, squared; in the tool, since 2026-12-13, a fixed cost per change).

**Starting therapy, on the population model.** Weekly segments for eight weeks, then maintenance; reach 1.5 mg/L by day 21; hold to day 112. The tool's schedule:

| Weeks | 1-3 | 4 | 5-6 | 7-8 | 9 on |
|---|---|---|---|---|---|
| mg/day | 800 | 700 | 600 | 500 | 400 |

The predicted concentration:
- weekly from week 1: 1.11, 1.30, 1.48, 1.50, 1.49, 1.58, 1.53, 1.58, 1.49, 1.51 ... 1.59 mg/L at week 16;
- in the band throughout from day 21, never above 1.59;
- settling at 1.72 mg/L on the 400 mg/day maintenance (day 600).

The taper emerges from the fit: as the large peripheral volume (V2/F 12,700 L) fills, each week needs less to hold the same concentration. The tool did not set the taper's steps; the fit found them. For comparison, the label (CORDARONE, revised 10/2018, section 2) loads with 800 to 1600 mg/day for one to three weeks, reduces to 600 to 800 mg/day for one month, and then gives the maintenance dose, usually 400 mg/day. A regimen within those ranges, 1200 mg/day for two weeks, 800 for four, then 400, gives the same patient 1.66 to 2.07 mg/L over the first six weeks and 1.63 to 1.68 after: in the band, and above the target.

**After a level.** Suppose the patient was given that label-range regimen, and a level at day 28 leads the update to a clearance 0.6 times the model's. The estimate is assumed here, not fitted. In that individual the concentration at day 28 is 2.21 mg/L. Continued, the regimen reaches 2.59 mg/L at day 42, above the band, and on the 400 mg/day maintenance it climbs back to 2.52 at day 140 and settles at 2.86.

The tool, from day 28, reaching the target by day 35 and holding it to day 140, gives **200 mg/day from day 28, and no change**: it holds 1.44 to 1.46 mg/L from day 35 and settles at 1.43. Its unrounded fit was 170 mg/day for the first week, to let the level fall, and about 220 after that. Under the squared change penalty the rounding gave 200, 300 for the week from day 42, then 200 (1.46 to 1.62 mg/L): closer to the target, since the week of 300 makes up for 200 being below the fit's 220, but not by enough to pay for two changes. The doses of days 0 to 28 are untouched, so the update's fit to the day 28 level stands as it was.

## The Bayesian side

**The schedule starts at or after the last level of the drug.** A schedule that started earlier would replace doses the update fitted, so the dialog refuses it, and says why.

**The history is kept.** Apply removes only the drug's rows at or after the start time: they are the plan being replaced. It then writes the schedule through `commitDoseTable()`, which already refuses while the dose grid holds unapplied edits. Undo does not take it back: a write to the committed table starts the draft's history afresh, as every dialog's write does (CodeRabbit on PR 1267, which found the earlier "Undo takes it back" false).

**The fit is not redone when the future changes.** Until 2026-12-11 it was. `bayesianUpdateDrugs()` cached each fit under a key that held the whole dose table of the relevant drugs. Adding doses after the last level therefore changed the key and ran the fit again, which cost up to 30 seconds and gave the same answer.

The fit simulates only to a minute past the last level, and `simCpCe()` simulates no dose at or after that. Every engine is causal:
- the scheduled repeats run forward from their rows;
- a later scheduled row replaces a schedule only from its own time;
- the TCI controller plans forward;
- course steps, dose phases and dose occasions are set by doses before them.

Since Shafer's word that day ("Fix the Bayesian fit cache key now"), the fit is given, and keyed on, only the doses and events before that minute (`bayesianFitTables()` in `R/bayesian.R`). A drug dosed only after the last level is no longer part of the fit, even with the antiseizure interactions on. Two things still read the whole table:
- the check that the drug has been dosed before its levels;
- whether the pump runs on the library's model. A TCI target set after the last level is still planned on that model.

The tests in `test-bayesian.R` check that a later dose, a later bypass, a later interacting drug and a later target each leave the estimate as it was without searching again. They also check that the fit given the whole table reaches the same estimate: exactly, or within 3e-11 where a bypass event after the last level sends the simulation down the event engine.

**What the schedule inherits from the update.** The schedule is computed for the most likely patient, so it is only as good as the update's estimate.
- **The generic prior.** The update still uses one prior for every drug. Step 3 of the review (`docs/bayesian-tdm-review.md`) gives the monitored drugs their published priors.
- **Warfarin's sensitivity.** The update estimates clearance and volume only, but warfarin's INR depends on its sensitivity, which Bayesian INR tools estimate (EC50). A warfarin schedule fitted to a wrong sensitivity is confidently wrong.
- **Phenytoin's Km.** For phenytoin it is Km, which Bayesian practice since 1981 estimates. The step from dose to level is steep there, so an error in Km is magnified.

Step 2 of the review lets each model declare what it updates. **It should come before the tool offers phenytoin and warfarin.** `[decision 7]`

**Prodrugs, products and metabolites.** The target is on the measured drug's plotted concentration, and the dose is in the unit chosen. A prodrug dosed in its own unit (`mg PO mofetil`, `mg PO valganciclovir`) and a parent that forms a metabolite work without change, because the tool simulates the drug as the plot does. A combination product (Zosyn, measured as piperacillin) needs the schedule written in the product's rows, and phase 1 does not offer it (below).

## The dialog

**Suggest a schedule...** sits in the Bayesian Updating panel, under the measurements, since its inputs are the levels and the fitted patient there `[decision 2]`. Its dialog asks for:
- **Drug.** The drugs in the dose table. A measured drug is marked as updated; an unmeasured one is dosed on the population model.
- **Start at.** A time in the dose table's format. The default is the next dose time of the drug's running schedule after its last level, or the last level itself.
- **Dose unit.** The drug's own units. The default is the unit of its latest row.
- **Time between levels.** A slider on a log scale, from 4 hours to 360 days, the dose changing only at a level; and the time the maintenance starts.
- **Target.** Metric, value, and the band's limits, with the defaults from `tdmTargets.csv` or the therapeutic range, and the source named.
- **Reach by, hold to.**
- **Dose step and maximum.**

**Suggest** shows:
- the schedule as a table, with equal neighboring segments joined into one line ("800 mg/day for 3 weeks");
- the predicted metric at each target time, against the band;
- the predicted curve drawn on the main plot as a companion line, `<drug> (suggested schedule)`, as the population line is drawn now `[decision 8]`.

**Apply** writes the schedule. **Cancel** removes the companion line.

The dialog's inputs are kept out of the bookmark, as Suggest Dosing's are. The written schedule travels in the dose table as any rows do.

A help page, `inst/app-help/models/tdm-schedule.md`, explains the method. It should be explicit that the schedule is for the most likely patient, and that the next level is what corrects it. A teaching scenario, amiodarone started and then adjusted after a level, would show both halves. It is built as `amiodarone-level-taper` (2026-12-13): a level of 2.8 mg/L at day 28 of a loading regimen, and the schedule from that day.

## What this design leaves for later

- **Uncertainty.** A schedule for the most likely patient says nothing about the probability of landing in the band, and a schedule judged on that probability is what the literature calls risk-based dosing:
  - Jelliffe and Bayard's multiple-model design;
  - Maier and Huisinga's assimilation;
  - posologyr's quantile targets.

  It needs a posterior sample or grid, which is step 4 of the review; the schedule would follow as step 9. Until then the dialog says what the schedule assumes.
- **When to measure next.** Steven L. Shafer, 2026-12-12: "After deciding a dose, ask if the clinician wants a suggestion for when the next level should be taken. Often it isn't necessary. For example, many drugs are taken at trough levels, before the next pill." So the suggestion is offered, not given: after the schedule is suggested, a box asks whether the clinician wants one. He asked for a sample rule to be built ("Yes, build a sample rule now", the same day), and it is `tdmScheduleNextLevel()`, which `[decision 11]` may replace. The rule as built: the time of day is where the drug's range is read (a trough just before a dose, lamotrigine 12 hours after one, amiodarone any time), and the day is the last before the dose can next change, at the first level the time between levels places, or the maintenance if that is sooner: the last of the target's readings at least a day (or half the time to it, if that is shorter) before it, so that the level checks the dose given and arrives in time to change it. Until the time between levels was a slider it was before the first change the schedule made, which skipped the levels the clinician had chosen while the dose stayed the same. Where the dose cannot change before the hold-to time, it is the first reading by which the target has gone 90% of the way from its first reading to its steady state, or the last before the hold-to time if it gets there later. The dialog gives the time, why, and the level the schedule predicts then, and marks it on the preview. Step 9 of the review is the principled version: the time at which a level would most narrow the forecast at the target time, which needs the posterior's spread (step 4).
- **Intermittent infusions.** `[decision 9]`, **built 2026-12-24** (Steven L. Shafer, "Build the scheduled infusion unit"). The aminoglycosides (gentamicin, tobramycin, amikacin) now offer a finite-infusion unit, `mg over 30 min` and `mg/kg over 30 min`, and their scheduled forms `mg over 30 min qd|bid|tid`. The unit draws each dose as a real 30-minute infusion, so the peak -- drawn after the infusion -- can be targeted via the **time after each dose** metric (one hour after the dose for a 30-minute infusion, the peak thirty minutes after it ends). The spelling is freq-last so it parses with the existing scheduled-unit grammar (`scheduleBaseUnit`/`scheduleInterval`), and `qd/bid/tid` is reused rather than adding `q8h/q12h/q24h` interval names, so q8h is `tid` and q24h (extended-interval) is `qd`. `expandFiniteInfusions()` (R/finite-infusion.R) rewrites each finite-infusion row into an `mg/hr` (or `mg/kg/hr`) rate on at its time and a 0 rate after the duration, which the engines simulate as any infusion, so the finite infusion is identical to the explicit rate pair (test-finite-infusion.R) and differs from a bolus. The duration is 30 minutes only for now; a 60-minute form (vancomycin over an hour) is a one-line addition to `FINITE_INFUSION_MINUTES`. Teaching scenario `gentamicin-peak-guided`. Since 2026-12-26 mannitol offers the unit in grams, `g over 30 min` and `g/kg over 30 min`, alone or with `tid`, `qid` or `q4h` (Steven L. Shafer, "Build both"), for entering what was given: a schedule is still refused for it (an osmotic agent's target would be its plotted osmolality).
- **Extended intervals.** No drug offers q36h or q48h, which vancomycin and the aminoglycosides use in renal failure. A schedule that would choose the interval as well as the dose would need them.
- **A weekly pattern.** Warfarin is prescribed as a weekly total spread over the days ("5 mg daily, 7.5 mg on Mondays and Fridays"). A segment of one daily dose cannot say that, and a step fine enough to hit the weekly total can make a daily dose no tablet gives.

## Phases

1. **Linear drugs, concentration targets.** *Built 2026-12-11; see below.*
   - Metrics: curve, trough, time after the dose and average, on the drugs with a drawn range: amiodarone, digoxin, carbamazepine (interactions off), clozapine, cyclosporine, ethosuximide, everolimus, lamotrigine, levetiracetam, linezolid, phenobarbital, sirolimus, tacrolimus, theophylline, valproate.
   - All units, the dialog, the preview, Apply.
2. **AUC targets.**
   - `tdmTargets.csv`, with each target's source read.
   - Vancomycin (AUC24), busulfan, carboplatin and 5-fluorouracil (course AUC), mycophenolate.
   - A course's AUC was built ahead of this phase, for methotrexate (below, *Phase 1 as built*); its targets are still typed.
3. **Nonlinear drugs.**
   - Gauss-Newton beyond the first step, for voriconazole, then phenytoin and warfarin once step 2 of the review lets their models update Km and EC50.
   - The interactions on.
4. **Uncertainty.** The probability of being in the band, then a risk-based schedule and advice on sampling (review steps 4 and 9).

## Tests

- **The method against independent solutions.** A one-compartment drug's schedule against the closed-form trough and steady state: the schedule hits them, and the linear prediction agrees with the engine's simulation to rounding.
- **The history is kept.** Every row before the start time is identical after Apply. The update's estimate is unchanged and not recomputed.
- **The refusals.** A start before the last level; a unit the drug does not offer; a target with no value; a time out.
- **Rounding.** The rounded schedule is on the steps, and is the closest to the target of every schedule on the steps: against brute force on random problems built to be hard and on the example's neighborhood.
- **Nonlinear.** Phenytoin and warfarin schedules hit their targets as the engine simulates them, within the tolerance the dialog reports.
- **Amiodarone.** The worked example's schedule pinned, from both a fresh start and after a level.

## Phase 1 as built

Built 2026-12-11. The engine is `tdmSchedule()` in `R/tdm-schedule.R`, with no Shiny, and the dialog is `R/tdm-schedule-server.R`. The help page is `inst/app-help/models/tdm-schedule.md`, and the tests are `tests/testthat/test-tdm-schedule.R`.

**What it does.** It follows the method above:
- the basis of `K + 1` simulations;
- each metric as a weighted sum of the concentration at a set of times, so that phase 2's AUC is one more set of weights;
- least squares by `bayesianSearch()`;
- rounding to the schedule on the steps closest to the target, proven by a sphere search (`tdmScheduleRoundClosest()`; the first build rounded in time order, re-fitting the later doses after each);
- the rounded schedule simulated once more and compared with the sum of its segments.

The rows it writes are the stops of what runs at the start, then the segments with equal neighbors joined. A schedule in the same lane as a running one (another frequency on that route, or any whole-day oral schedule) is not given a stop, since its first row replaces the running one.

**Where it departs from the design.**
- **One-off units (`mg`, `mg PO`) are not offered.** They come with phase 2's course AUCs (busulfan, an aminoglycoside course), where every dose is chosen and a dosing interval has to be typed as well.
- **The preview is drawn in the dialog** (decision 8). The design proposed a companion line on the main plot; that is not built.
- **Phase 1 refuses a nonlinear drug.** Phenytoin, voriconazole, 5-fluorouracil, the INR and ACT, and the dose-dependent absorptions are refused before anything is simulated (`tdmScheduleNonlinear()`). A drug the engine runs nonlinearly here (carbamazepine with the interactions on) is refused by the final comparison, at a tolerance of 0.1% of the target. Phase 3 continues the search for them.
- **Combination products are not offered.** A product's components are simulated from rows written in the product's units, so a drug the dose table holds only as a component (amoxicillin in Augmentin) is not offered: Apply could remove only the component's own rows, and the product's would bring its doses back.
- **A target-controlled infusion running at the start is refused.** The clinician is asked to stop it first.

**From Devin's review of the pull request** (2026-12-12; nine findings, each reproduced before it was fixed, tests `tests/testthat/test-tdm-schedule-review.R`, each failing on the commit reviewed):
- A schedule may start at the drug's last level only where it changes no dose given then: the update read the level after a dose given at its time, so changing that dose changed the fit the schedule was computed for. The default start is the next dose after the level.
- A level read after each dose must be read within the dose's interval; past it the reading was the next dose's trough, described as the time typed.
- A number field holding text that is not a number (`1,600`) is refused. It had been read as blank, which made a largest dose no limit.
- The dialog's times are read as the dose table will write them, so a clock-time start typed as a fraction of a minute is not written a fraction early, beside the rate it replaces.
- In minutes or hours, whose plots end at 24 hours, a schedule held past that is refused and the dialog asks for days: the rows past the plot's end were written and never simulated.
- In a ventilated case that stops for unsustainable hypoxia, the target cannot be held past the stop, and the maintenance is judged no later (`tdmSchedule(stopTime =)`).
- A drug held only as a combination product's component is not offered (above).
- A concentration target of repeated doses is read at each dose's peak (below).
- The rounding's sphere search lists no more values at a place than the nodes it has left: a step tiny against the doses put about 10^12 values in reach, and listing them held the worker.

**From CodeRabbit's review of the pull request** (the same day; fourteen findings and four on the design, six of them Devin's too; each reproduced, tests in the same file and `tests/testthat/test-bayesian.R`):
- Apply said "Undo takes it back", which is false: a write to the committed table starts the draft's history afresh. The dialog, the help page and this document no longer say it.
- Apply refuses a schedule for a patient the update no longer fits as it did at Suggest: a level entered or changed behind the dialog, or one that reached the fit after Suggest read it.
- The count of rows Apply replaces is taken from the rows Apply deletes, which include a row the simulation skips (a drug and a time with no dose).
- A start within `SCHEDULE_TIME_TOLERANCE` after the last level is held to the same rule as a start at it, since the repeat cut of that tolerance would drop a repeat the level was read after.
- One dose past the end is given to the metric, so that a trough just before a dose past the hold-to time is read.
- The next level of an average target is the curve at the interval's middle, which a draw then would read, not the interval's mean.
- The default reach-by time is held before the hold-to time when the year's end caps it.
- The page's cover stays up when the server's busy message arrives before the click's own deferred step (`inst/www/app.js`).
- The Bayesian fit is keyed on the rows at or before the last level, numbered afresh: a dose in the minute between the last level and the fit's horizon ran the fit again (`bayesianFitTables()`).

**Courses** (built 2026-12-12, for the methotrexate teaching scenario Shafer asked for that day). A course of chemotherapy ends: a 24-hour infusion of high-dose methotrexate is stopped at 24 hours, where phase 1's maintenance ran on past the plot. The dialog's **A course** box (`tdmSchedule(course = TRUE)`) stops the drug at the hold-to time with a 0 row in the schedule's unit (a 0 rate, or a scheduled 0, which ends its sequence). Its last segment is then the course's last dose, nothing is judged at a steady state, and repeated doses give none at or after the end. A trough is read before the dose the course leaves out only where the course ends at that dose. The box is ticked where the drug's plan already ends in a stop after the start `[decision 12]`. Tests `tests/testthat/test-tdm-schedule-course.R`, against an independent eigen-solution of the rows past the end. Writing them found that Apply formatted a schedule's doses together, so a stop beside an unrounded dose was written as `0.000000000000`; each dose is now written alone.

**A course's area under the curve** (built 2026-12-12, the same day). Evans 1998 (St. Jude Total XII, read in full on a PDF Shafer supplied that day) targeted methotrexate's exposure as the area under the curve of the course, 580 to 950 µM·hour, the 50th to 90th percentile of children on the conventional 1500 mg/m² over 24 hours. Clearance was estimated from levels at 1 and 6 hours, with a two-compartment model and a Bayesian algorithm, and the rate was changed once, at 8 hours, to reach 800 µM·hour. It was never lowered below a rate giving a steady state of 20 µM, 25% above the 16 µM that Evans 1986 tied to relapse. So the course needed an AUC metric ahead of phase 2. The metric "Area under the curve of the course" (`target$metric = "auc"`, `target$from` the time the area starts) is one more set of weights, as this design intended: `tdmScheduleAucRows()` gives the trapezoidal rule from `from` to three course lengths past the hold-to time (`TDM_SCHEDULE_AUC_TAIL_COURSES`), on `TDM_SCHEDULE_AUC_POINTS` (960) points with every dose change and the stop added. The terminal phase's tail, the last concentration times the terminal half-life over log 2, is added on the last point. The area is one value, read at the hold-to time, in the plot's units times hours. It needs a course, and it counts the doses before the start (which the 8-hour change depends on). The reach-by time is the start. The default for `from` is the first dose above 0 at or after the drug's last stop at or before the start. Against `total dose / clearance` it agrees to 2e-4 (`tests/testthat/test-tdm-schedule-course.R`). There is no smallest dose: the scenario's page says how to work out Evans's 20 µM floor. The teaching scenario is `methotrexate-individualized-course`, whose numbers `test-tdm-schedule-course.R` pins.

**The amiodarone teaching scenario** (2026-12-13). `amiodarone-level-taper` loads a 60-year-old man on a regimen within the label's ranges (1200 mg/day for two weeks, 800 for two, 600 for four, then 400), with a level of 2.8 mg/L at day 28, above the range. The update puts his clearance at 0.81 and his volumes at 0.78 times the model's. The dialog's defaults, with doses rounded to 100 mg/day (half the scored 200 mg tablet), give a hold from day 28 and 300 mg/day from day 42 (under the squared change penalty, 100 mg/day from day 28, 200 from day 42 and 300 from day 49). `tests/testthat/test-tdm-schedule-scenarios.R` pins the page's numbers. Two things it showed, both taken up the same day: the default step for amiodarone, 25 mg/day, comes from the 600 mg/day running at the start, and its search ran into the time limit (26 s here; [decision 6]), where with the fixed cost per change it takes under a second and gives 275 mg/day with no change; and the change penalty's strength depended on the Largest dose, which led to [decision 4]'s fixed cost.

**The time between levels** (built 2026-12-13; Shafer, that day: "Would there be a point in asking physicians to make a choice between 'fewer changes' (which I interpret as fewer assays, not as more precise doses such as a taper with 5 steps) and 'many changes'. If that is the decision, a slider could represent time to next assay, with a log scale from 1 day to 360 days", then "Build the time-to-next-level slider"). It replaced the select of how often the dose may change (every dose, day, week or two weeks), which an R caller may still name.
- **The slider** holds the position of one of `TDM_SCHEDULE_LEVEL_TIMES`: 4, 6, 8 and 12 hours, then 1 to 5 days, a week, 10 days, 2, 3, 4, 6 and 8 weeks, and 90, 120, 180, 270 and 360 days, each 1.25 to 2 times the one before. It starts at 4 hours rather than Shafer's 1 day, for the drugs measured every 12 to 24 hours (vancomycin) and the courses that last a day (high-dose methotrexate). The page shows each position's words, written into the dialog by the server (`tdmScheduleLevelsInput()`, `formatLevelSlider()` in `inst/www/app.js`).
- **A repeated dose** changes only at a dose, so its slider starts at its own dosing interval (every scheduled unit's is one of the times), and `tdmSchedule()` takes a time that is not a whole number of doses to the nearest that is, at least one, and says so.
- **The maintenance** need not fall on a level. A level less than half the time between levels before it is left out (`tdmScheduleSegments()`): a slider moved after the maintenance was typed would otherwise give a dose for a day or two, as levels every 90 days from day 28 did at day 118 before a maintenance at day 119.
- **The change cost was not made smaller.** The levels are drawn anyway, so a change costs no assay of its own, and Claude proposed a smaller cost for that reason. At 2% to 4% of a miss the scenario's patient with a within-patient variability of 5% was given 200 mg/day, then 300 for three weeks, then 200 again, a trade between the window and the maintenance's steady state; at 5% he is given 200 throughout. So `TDM_SCHEDULE_CHANGE_COST` stays at 0.05^2 and now stands for the change itself: a new prescription, and another chance for an error in giving it.
- **In the amiodarone scenario** levels every week or two weeks give the same hold and 300 mg/day from day 42; every four weeks, 200 from day 28 and 300 from day 56; every 90 days, 300 from day 28, and no hold. `tests/testthat/test-tdm-schedule-scenarios.R` pins them.

**The decisions it takes provisionally**, each a constant or a default the dialog shows:
- **1. Targets table:** none yet. The default target is the drawn therapeutic range, read through its `sampling` text (`tdmScheduleMetricFromSampling()`), in the session's units. Any other drug's target is typed.
- **2. Where it lives:** a new dialog, **Suggest a schedule...**, in the Bayesian Updating panel.
- **3. Time between levels:** decided by Shafer on 2026-12-14 ("Use 12 hours as the default time between levels for intravenous drugs, and 1 week as the default time between levels for oral drugs"): by the route of the dose unit the dialog opens with (`tdmScheduleLevelsDefault()`), 12 hours for an intravenous unit (`TDM_SCHEDULE_LEVELS_INTRAVENOUS`) and a week for an oral or sublingual one (`TDM_SCHEDULE_LEVELS_ORAL`, `TDM_SCHEDULE_ORAL_ROUTES`; sublingual taken as oral, as the schedule rules take it), and never less than the unit's dosing interval. The routes his rule does not name (SC, IM, IN, RA, TD) keep the rule it replaced, a week when the plotted drug's terminal half-life is at least 3 days (`TDM_SCHEDULE_WEEKLY_HALF_LIFE`) and a day otherwise, which is still Claude's. A change of unit in the dialog moves only the slider's start (its dosing interval), not its value, since the maintenance and the window are read from the default and are not recomputed. Until that day every route took the half-life rule, so vancomycin had a level a day. The other defaults, read from it:
  - reach by: three levels after the start;
  - hold to: the end of the plot, or at least seven levels;
  - maintenance from: the level midway between them.
- **4. Change penalty:** decided by Shafer on 2026-12-13, a fixed cost per change in the rounding (`TDM_SCHEDULE_CHANGE_COST`, 0.05^2, Claude's size: a change must bring the schedule closer by more than a miss of 5% held across the whole window). The fit keeps `TDM_SCHEDULE_CHANGE_WEIGHT` 0.3 as a smoothing of the unrounded doses, which the rounding starts from. With no step there is no rounding, so no cost per change.
- **The cost is a slider** (2026-12-14, Shafer's request): **Fewer changes or closer to the target**, positions `TDM_SCHEDULE_CHANGE_MISSES` (20, 15, 10, 7, 5, 3, 2 and 1%, Claude's), the cost the square of the miss shown, the default 5% (`tdmSchedule(changeCost =)`, appended; `tdmScheduleMissCost()` reads the browser's position as untrusted, and a slider not yet reported is the default). It acts on the rounding alone: with no step it does nothing, and the result says so where it was moved. There is no 0%: with nothing charged for a change, the closest schedule on a step of 25 mg/day in the amiodarone scenario changed the dose eight times, 275 and 300 by turns, took 12 seconds and was not proven. A small cost prunes little, and alone the search stopped at its node limit with a schedule its own measure put behind one a larger cost had found (amiodarone on a step of 50 mg/day at 3%: 0.00457 against 0.00352, three changes and a larger miss, where 5% gave two changes), so that moving the slider toward the target gave a schedule farther from it. A search that stops unproven is therefore run again from the schedules found at each of the slider's larger costs, from the fewest changes on, each of those started from the ones before it; a proven schedule is kept as it is, so the default's results and speed did not move. With that, across the slider the number of changes never falls and the miss never rises as the cost falls, on every case tried; the worst case seen, a within-patient variability of 5% at 1%, takes 13 seconds and is not proven. Tests `test-tdm-schedule.R` (*a slider sets the cost of a change*).
- **5. Loading:** one-sided, as designed. Before the reach-by time only a reading above the target counts.
- **6. Dose step and limits:** typed. (Shafer decided on 2026-12-15 that a dose other than an intravenous one will be made of whole units of the strengths the clinician ticks, from the labels; see decision 6 below. It is not yet built.) The step defaults to 2.5 in the place below the first digit of the dose in force at the start, in the unit (25 for 400 mg/day), or the latest dose where none is given by the start, and the largest dose defaults to none. The first build took the largest dose given, which for amiodarone is the 1200 mg/day loading dose: a step of 250 rounded a taper from 600 mg/day into 250, 500 for one week, then 250. The rounding itself is decided (Shafer, 2026-12-12): the closest to the target, overdose and underdose equally bad, with no rule on the doses' direction.
- **7. Phenytoin and warfarin:** wait, as designed.
- **8. The preview:** in the dialog, as above.
- **10. A priori dosing:** offered. With no levels the dialog says the schedule is for the model's typical patient.
- **12. A course's defaults:** where the drug's plan ends in a stop after the start, the box is ticked, the hold-to time is that stop, the course has one dose from the start, and the target is to be reached a quarter of the way through what is left.

Decision 9 (intermittent infusions) is taken and built: the aminoglycosides' finite-infusion unit, above.

**Further choices of Claude's**, each a constant in `R/constants.R`:
- The steady state is judged five terminal half-lives after the maintenance starts, within the longest plot, and weighs as much as the whole window (`TDM_SCHEDULE_STEADY_WEIGHT` 1).
- The band's top and bottom each weigh ten times the window (`TDM_SCHEDULE_BAND_WEIGHT`), and apply to the metric's own readings, so a trough band is not applied to peaks. A concentration target of repeated doses is also read at each dose's peak (`tdmSchedulePeakDelay()`: the time one dose alone peaks, 0 for a bolus), for the band's top and the highest only; its regular readings, every 1/240 of the window, passed between every dose.
- The rounding tries every combination of the steps either side of the fit while there are at most 2^16 (`TDM_SCHEDULE_ROUND_BOX`), and its sphere search stops after 200,000 schedules (`TDM_SCHEDULE_ROUND_NODES`).
- A trough is read one minute before the dose. "12 h after" a twice-daily dose is that trough.
- A schedule has at most 16 segments (`TDM_SCHEDULE_MAX_SEGMENTS`), and gets 30 seconds (`TDM_SCHEDULE_MAX_SECONDS`).

**Measured.**
- The amiodarone start-of-therapy schedule (nine segments over 16 weeks, the steady state at day 334) takes about 1.5 s, and about 3.5 s from the click to the answer in the app. From the click the page is covered and says "Executing lattice search. This may take a minute or two." (Shafer, 2026-12-12: "Clinicians will expect nearly instant answers from stanpumpR ... so the user doesn't think it is broken"; `data-working-text` on the button, `inst/www/app.js`).
- The after-a-level case takes 1.3 s, and lamotrigine with valproate and the interactions on 1.1 s.
- The linear check's discrepancy is 1e-15 to 2e-13 of the target on every linear case tried. The vancomycin schedule's curve agrees with an independent eigen-solution of its rows to 1e-6.

**The dialog's form belongs to one showing of the dialog** (2026-12-31). The form's entries start from the case as it is when the dialog opens, and are read once, so that nothing rebuilds the form, and loses what was typed, while the dialog is open. Until that day the form was built when the drug chosen in the dialog changed and at no other time. Opened a second time for the same drug, the dialog showed the first opening's form: in days the default hold-to time was 182, and after the Time units were set to weeks the same form came back and Suggest read its 182 as 182 weeks and refused it. A level or a dose entered between two openings was not in the form either. Devin's browser check of pull request 1494's preview found it.

- The form now depends on the showing (counted as the dialog is asked for) and on the drug, which is the one the dialog opens on and then the one chosen in it.
- That alone left the old form on screen for half a second, measured in a browser, and for longer whenever the server is kept by other work: a browser draws an output it is handed again with the last value it was sent, and an output off screen is not built until the browser reports it on screen, which is after the dialog has been drawn. Suggest pressed in that time read the old form's entries. So the form is built in the flush that asks for the dialog, and the dialog is shown once the form has been sent. The cost is that the dialog appears with its form, about a third of a second after the click here, where its frame used to appear at once and fill in.
- The result is cleared when the dialog is asked for, and that too is sent before the dialog. Until then the last showing's result, with its **Apply** button, was drawn again until the server had answered. Apply pressed then did nothing, the suggestion behind it having been cleared.
- Tests `test-tdm-schedule-reopen.R` for the server, and `tests/playwright/schedule-reopen.test.js` for what the browser draws, which a server test cannot see.

## Decisions for Shafer

1. **A targets table.** Add `inst/extdata/tdmTargets.csv` for the metrics a band cannot carry (AUC, a peak, the time after a dose), each read in a stated source, starting with vancomycin's AUC24, busulfan and the aminoglycosides' peak. Or should these targets only ever be typed by the clinician? **Taken for vancomycin, 2027-01-01** (Steven L. Shafer, asked what to do for vancomycin, which TDMEngineR did not offer: "Offer it in TDMEngineR", with an AUC over 24 hours of 400 to 600 mg·h/L as its default target). The table exists with that one row (`R/tdmTargets.R`): the dialog of both apps and the schedule endpoint open with a recorded target where no range is drawn, and say that it is a recorded target and not a therapeutic range (`tdmScheduleTargetDefault()`, `tdmScheduleTargetNote()`). Still open: whether busulfan's course area and the aminoglycosides' peak get rows (a course's area is not a reading the table takes, its length being the patient's course), and the target inside vancomycin's band, which the guideline does not give: 500, the middle, is Claude's choice.
2. **Where it lives.** A new dialog from the Bayesian Updating panel, with Suggest Dosing left as the intravenous effect-site tool. Or a second mode of Suggest Dosing?
3. **Default time between levels.** Decided, 2026-12-14: "Use 12 hours as the default time between levels for intravenous drugs, and 1 week as the default time between levels for oral drugs." Still open: the routes the rule does not name (subcutaneous, intramuscular, intranasal, regional, transdermal), which keep the half-life rule (a week from a terminal half-life of 3 days, else a day), and whether sublingual is oral, as built.
4. **The change penalty.** Decided, 2026-12-13: "Use a fixed cost per change in the rounding search. Fewer changes would be the goal, because future dose changes require more drug assays, which are expensive." Under the squared penalty it replaced, each change was measured against a dose scale, the **Largest dose** where one was typed and otherwise the larger of the largest dose given and the fit's, so a bound no dose reached changed the schedule (in the amiodarone scenario 600 gave 200 then 300, where a blank or 1600 gave 100, 200 and 300), and it favored many small steps over one. The clinician's choice of fewer or more changes is the time between levels, built the same day (above), and since 2026-12-14 the cost itself, a slider (above). Still open: the slider's default, `TDM_SCHEDULE_CHANGE_COST` (0.05^2, Claude's; smaller costs were tried and set aside, above), its positions (`TDM_SCHEDULE_CHANGE_MISSES`, Claude's), and whether a drug should open it at a default of its own, closer to the target for warfarin or an antiseizure drug, simpler for one where precision matters little.
5. **The loading rule.** Before the reach-by time, penalize only rising above the target and above the band's top. Or should loading be allowed to overshoot the target within the band, as the label's amiodarone regimen does?
6. **Dose steps and limits.** Decided in principle, 2026-12-15, not yet built. The doses come from the labels, chosen by the clinician. Shafer: "I also want the session New Paper Management to scan the package inserts and prepare a file of all doses sizes for all drugs where dose size is an integer of available doses. IV drugs can be given in non integer units, but other drugs are constrained be integer units", and "once we have the dose sizes, we will ask the clinician to click on acceptable dose (e. g. pill) sizes. Those will be used to recommend future doses."
   - An intravenous dose stays continuous, rounded to a step as now.
   - Any other dose is a sum of whole units, or a scored tablet's parts, of the strengths the clinician ticks.
   - The marketed strengths come from `inst/extdata/doseStrengths.csv`, which New Paper Management built from the labels in `papers/labels/` (PR #1331, merged 2026-12-15).
   - Decided by Shafer on 2026-12-15, answering that session's questions:
     - **A scored tablet counts in the parts its score gives.** "Yes, scored tablets count as half-units. Stating the obvious, that is why they are scored", and, confirming the reading, "A table quarter scored can be divided into quarters" (2026-12-15). So the file's `scored` column is the number of parts: 2 for a single score, 4 for a quarter-scored tablet (Xanax 2 mg), 3 for the one three-part row.
     - **One dose may combine several strengths.** "Yes, one dose can combine several tablets strengths. If there is a role for immediate and extended release tablets to be used concurrently, that would be fine."
     - **An oral liquid is measured to 5 mL in an adult and 0.5 mL in a child.** "If oral liquids exist, they can be titrated to the nearest 5 mls (a teaspoon - the closest one can titrate in an adult). If given to a child, they can be calibrated to the nearest 0.5 mls, as these are often given with a syringe." The step belongs to the patient, not the product, so the schedule reads it from the patient. Where a child ends is not yet decided; the library's adult age of 18 is the obvious reading.
     - **A multi-dose pen gives any multiple of its dial step, up to its label maximum.** "Yes on the pen dose" (2026-12-15, answering the recommendation). So an insulin or GLP-1 pen's doses are the dial's steps (1 unit, or half a unit for some pens) and not free, and a single-dose pen (the EpiPen, the Trulicity or Humira pen) stays one whole unit. The dial step and the per-injection maximum are per label and are NOT yet in `doseStrengths.csv`; New Paper Management adds them in a PR of its own as two columns, `pen_step` (the dial increment) and `pen_max` (the label's per-injection maximum), read from the label PDF, blank on a single-dose pen (2026-12-15). Until those columns exist a pen drug cannot be scheduled on its own units.
   - Still open:
     - whether there is a limit on the number of units in one dose;
     - how a rate unit (`mg/day PO`) is made of units: the day's total, or each dose of the day;
     - the largest dose, which the labels state for some drugs.
   (The rounding itself is decided: the closest to the target.)
7. **Phenytoin and warfarin wait** for step 2 of the review (Km, EC50), so that their schedules are not built on the wrong parameter.
8. **The preview on the plot.** Draw the suggested schedule as a companion line before Apply, or show it only in the dialog?
9. **Intermittent infusions.** TAKEN and built 2026-12-24 (Shafer, "Build the scheduled infusion unit"): the aminoglycosides' `mg over 30 min` unit and its scheduled forms, so the peak is targeted via the time after each dose. See the *Intermittent infusions* limitation above for the spelling and the mechanism. Still open: a 60-minute form for vancomycin, and whether the duration should be a field rather than part of the unit.
10. **A priori dosing.** Offer the tool for a drug with no levels, on the population model? It costs nothing extra, and it is how vancomycin is started.
11. **When to take the next level.** Offered after the schedule, at the clinician's request (Shafer, 2026-12-12), and built as a sample rule (*When to measure next*): the range's sampling point, on the last day before the dose can next change (the first level the time between levels places), or 90% of the way to steady state where the dose cannot change before the hold-to time. Is that the rule?
12. **A course's defaults.** A plan that already ends in a stop is taken as a course: stop at that time, one dose from the start, the target reached a quarter of the way through. Is one dose the right default, and when should the target be reached? Evans 1998 changed the rate once, at 8 hours, from levels at 1 and 6 hours, which one dose from the start matches. With an area under the curve the reach-by time does not apply: the area is read at the end.
