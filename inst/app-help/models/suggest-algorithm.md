*Suggest Dosing* takes a drug, a set of target effect-site concentrations each holding from its time, and an end time, and returns a dose table that approximately achieves them. This page describes what it does; [Suggest Dosing](help:suggest-dosing) describes how to use it.

## Which drugs

The dialog lists only the drugs the search can target: those whose model has an effect site (ke0 greater than zero), with intravenous bolus and infusion units in the drug library. A drug with no effect site (the antibiotics, the corticosteroids, mannitol and the prodrugs codeine and tramadol, for example; see [The effect site and ke0](help:models/effect-site)) has no effect-site concentration to fit; an oral-only drug or an inhaled agent has no bolus and infusion to fit it with.

## Cleaning the targets

Times and targets are parsed as the dose table parses them. Rows with a blank time, or a blank or zero target, are dropped; a time of 0 is a target at the start. Rows at or after the end time are dropped. Of several rows at the same time, the last one entered is kept, as for a [target-controlled infusion](help:tci). The rest are sorted and kept as entered, a falling target included. Until 7 December 2026 a target lower than the one before was silently raised to it, so a request for 3 then 2.5 mcg/mL held 3 for the whole second interval while the search reported that it had converged.

The search then works from the first target, which it treats as time zero; nothing of the drug is given before it, because the suggestion replaces the drug's previous rows.

## The shape of the regimen

For each target time that is not below the one before it the regimen gets a **bolus** at that time, and every target time gets up to **two infusion rates** in the interval that follows, which runs to the next target time or to the end time: one from the target time plus tPeak, and one a fifth of the way from there to the end of the interval. Both are rounded to whole minutes from the first target, except a falling interval's first rate, which sits exactly at the target time. A rate change that would fall at or after the end of its interval is left out, so the rates of one interval never run into the next, and an interval shorter than tPeak gets its bolus alone. A drug whose model gives ke0 directly, with no tPeak, starts its infusion with the bolus.

The regimen ends with a single infusion rate of **zero at the end time**. It is not part of the search, and as every other rate change is before the end it is the only infusion row there. That matters because the simulator adds the rates of infusion rows entered at the same time: a zero alongside a non-zero rate would not stop the infusion. The bolus is in the drug's bolus units and the infusions in its infusion units, from the drug library.

The idea is the one behind the Shafer-Gregg effect-site targeting algorithm: a bolus reaches the target at the time of peak effect, and an infusion then holds it; a second rate soon after lets the regimen correct for the bolus's redistribution.

A **falling** target is reached by giving less, so its interval differs in two ways. It gets no bolus, a bolus being able only to raise the concentration; before 7 December 2026 the search set one to zero anyway and left a row of 0 mg in the dose table. And its first rate starts at the target time rather than tPeak later, because the previous interval's higher rate runs on until the next rate row replaces it: tPeak exists to let a bolus reach its peak before the infusion takes over, which is a step up's problem and not a step down's. The search then holds that first rate low while the concentration falls and sets the second to hold the new target.

How fast a concentration can fall is the drug's business, not the regimen's. Measured in the reference patient against a *Plasma target* / *Effect site target* run of the same targets, which adjusts the rate continuously, these regimens reach the lower target at much the same time as that run does (propofol 4 to 1 mcg/mL, 22 minutes against 25; fentanyl 2 to 1 ng/mL, 22 against 21), and then hold it to within 3 to 19%, where a rising or steady target is held to within about 5%. That difference is the cost of two rate changes rather than continuous adjustment. A third rate change in a falling interval was measured and does not pay for itself: it helped one of five cases and slightly worsened two.

## Reading the effect site

The kinetics are linear in the doses, so the effect-site concentration of any regimen of this shape is the sum of each row's own curve, for that row at a unit dose and every other row at zero, scaled by the row's dose. Each row's curve is simulated once, with all the rows present, so that every dose time is a point on the simulation's timeline and the effect site is read there exactly. The search then evaluates a regimen as a weighted sum of those curves rather than by simulating it again, and the final, rounded regimen is simulated directly as a check.

## Proportional correction

All doses start at 1. Ten times over, each dose is multiplied by the ratio of the target in force at its time to the effect-site concentration at the next later rate change (or at the end time): a bolus is judged where the infusion takes over, an infusion where the next rate replaces it. A dose whose effect site reads zero there is left as it is. This gets each dose into the right range quickly.

## Non-linear regression

The regimen is then refined with R's `nlm()` optimiser. The objective is a concentration and nothing else: the squared difference between the effect-site concentration and the target in force, at 100 evenly spaced times from the first target to the end time, with the concentration between the simulation's own time points interpolated linearly, as the plot is. A target that is in force for less time than the spacing of those 100 times could fall between two of them and be judged at none, so each interval the grid misses is given one time of its own, at its midpoint, weighted by the share of a grid step it covers; the 100 evenly spaced times each count 1. A brief target is therefore fitted without counting for more than the time it occupies, and a regimen whose targets the grid already covers is fitted exactly as before. It is divided by the number of times and by the square of the highest target. That does not move the minimum, but it puts the objective on the same scale for every drug and concentration unit, so that the optimiser's stopping rules mean the same thing for each; each dose is likewise scaled by its starting value, because a bolus in mg and a rate in mcg/kg/min can differ by orders of magnitude. A negative dose counts as zero. The optimiser stops when its gradient or its steps fall below its default tolerances, or after 1000 iterations. The doses are rounded to three significant figures and written into the dose table, replacing the drug's previous rows.

## Why it is "good but not provably optimal"

The objective is a least-squares fit, which treats overshoot and undershoot alike and spreads error evenly in time. It does not minimise the time to target, limit the peak plasma concentration, or guarantee no overshoot, and a different parameterisation of the regimen (more rate changes, or rates at different times) would do better. It is the best fit only for the rate-change times above, only at the times it is judged at, and only to the optimiser's tolerance and the rounding of the doses. The dialog says so. For the drugs that offer *Plasma target* and *Effect site target* units, a [target-controlled infusion](help:tci) computes the loading dose and maintenance infusion directly from the kinetics at every update, and is the right tool for a target.

## Reference

Shafer SL, Gregg KM. Algorithms to rapidly achieve and maintain stable drug concentrations at the site of drug effect with a computer-controlled infusion pump. *J Pharmacokinet Biopharm* 1992;20:147-169.
