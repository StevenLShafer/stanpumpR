**Suggest Dosing**, the link in the *Dose table* panel of the left sidebar, works backwards: you say what effect-site concentration you want and when, and it finds doses that get you there.

## Using it

1. Click **Suggest Dosing**. It is offered when the time unit is minutes or hours.
2. Choose the **Drug**. Only drugs it can target are listed: those with an effect site and with intravenous bolus and infusion units among the units the drug takes (atropine and propranolol, given only as boluses, are not). Drugs plotted as plasma concentrations only (among them the antibiotics, the corticosteroids, the antidepressants, the antiseizure drugs, the local anesthetics other than lidocaine, mannitol, and the prodrugs codeine and tramadol), oral-only drugs and the inhaled agents are not.
3. In the table, enter pairs of **Time** and **Target** effect-site concentration, with the times in the dose table's time unit and the targets in the unit the dialog names under the drug, which is the unit the plot shows for that drug. With *Units used outside the United States* ticked in Graph Options, that is µmol/L or nmol/L for a drug shown in molar units, and the targets are converted back before the regimen is found ([Units](help:units)). Each target holds from its time until the next target's time.
4. Enter an **End Time** for the regimen. The OK button appears once you have.
5. Press **OK**. After a moment the dose table is replaced with a bolus at each target time and infusion rates between them, ending with a rate of zero at the end time, and the plot redraws.

The suggested regimen is applied directly to the dose table, bypassing the draft. Your previous doses for that drug are replaced; doses of other drugs are kept.

## How the targets are read

- **A row with a blank time is ignored**, and so is a row whose target is blank or zero. A time of **0** is a real target, at the start of the plot.
- **Targets at or after the End Time are ignored.** If none is left, no doses are suggested, and a notice says so. With clock times, a time earlier than the start of the plot is read as the next day; it is ignored, like any other, if that puts it at or after the End Time.
- **Two rows at the same time:** the one lower in the table is used, as for a target-controlled infusion.
- **A target may fall.** A row that asks for a lower concentration than the one before is fitted as entered: the regimen turns the rate down or off at that time, waits for the concentration to fall, and sets a rate to hold the new target. Falling cannot be hurried by dosing, only by waiting, so the concentration takes as long to come down as the drug takes, and the suggestion is held to the lower target only once it arrives there. Until 7 December 2026 a falling target was raised to the previous value instead, without a word: a request for 3 then 2.5 mcg/mL of propofol held 3 for the whole second interval.
- **Nothing runs past the End Time.** Every rate change falls before it, and the last row is an infusion rate of zero at the End Time. A target that leaves less time before the next target (or the end) than the drug takes to reach its peak effect gets a bolus with no infusion of its own.

## Limitations, as the dialog states them

- **A falling target is held less tightly.** Across six cases measured in the reference patient, a rising or steady target was held, once reached, to within about 5% of its value, though a steady target can be overshot by up to 10% soon after the first bolus (fentanyl at 2 ng/mL, sufentanil at 0.3 ng/mL and propofol at 4 mcg/mL in a 70 kg man: 4 to 5% under and 9 to 10% over, rechecked in December 2026 after an outside review), and after a step down the new target to within 3 to 19%, once the concentration had fallen to it. Two rate changes per interval cannot follow a fall as closely as continuous adjustment can. Those figures are what was measured, not a bound the search enforces: it minimises the mean squared difference from the target over the times it samples, and another patient or another set of targets can do better or worse.
- **It takes a moment.** The doses are found by non-linear regression on the simulated effect site.
- **The result is good, not provably optimal.** Better algorithms exist. For a target-controlled regimen computed exactly, the method of Shafer and Gregg is in the dose table as the *Plasma target* and *Effect site target* units; see [Target-controlled infusion](help:tci).

## How it searches

The regimen is seeded with a unit bolus at each target time and unit infusions in the intervals, scaled in ten rounds of proportional correction, then refined by minimizing the squared difference between the simulated and the target effect-site concentration. The details are under [How Suggest Dosing searches](help:models/suggest-algorithm).

## Example

With the time unit in minutes, choose remifentanil, enter a target of 4 ng/mL at 1 minute and 6 ng/mL at 30 minutes, and an end time of 60. For the default patient the suggestion is a bolus of about 72 mcg at 1 minute; an infusion of about 0.18 mcg/kg/min from 3 minutes, easing to 0.16 mcg/kg/min at 8 minutes; a second, smaller bolus of about 35 mcg at 30 minutes, with the rate raised to about 0.24 and then 0.23 mcg/kg/min; and a rate of zero at 60 minutes. The effect site reaches each target within a couple of minutes, holds it to within a few per cent, and falls once the infusion stops.
