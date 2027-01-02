## What to look for

A 40-year-old, 70 kg man still has seizures on **phenytoin 300 mg once a day**, as extended capsules (`mg PO ER qd`). The *Time units* are **days**, and the plot runs for thirteen weeks. Phenytoin is plotted as total phenytoin in serum, in mcg/mL, which is the same as mg/L; the shaded band is the **10 to 20 mg/L** therapeutic range.

A level is drawn on the morning of day 21, twelve hours after the evening dose: **8 mg/L**, below the range. The scenario puts it in the **Therapeutic Drug Monitoring** panel in the left sidebar. Open the panel to see it.

- The **lighter line**, named *phenytoin (population)* in the legend, is the model's own prediction: 10.7 mg/L at the time of the level, on the lower edge of the range.
- The measured level is the **point**, below it.
- The **darker line** is phenytoin after the [Bayesian update](help:models/bayesian). The panel reports *Clearance x 1.15*. For phenytoin that factor is applied to **Vmax**, the most drug the patient can eliminate in a day: the model's typical man can eliminate about 520 mg of phenytoin a day, and this patient about 600. The darker line passes just above the point, at 8.3 mg/L, and stays there.

So he is a patient who eliminates phenytoin a little faster than most, and on 300 mg a day he will stay below the range. He needs more. The question this case is about is how much more.

## Why there is no schedule

**Suggest a schedule cannot build one for phenytoin.** The **Suggest a schedule...** button sits below the measurements, but clicking it refuses, reporting that no drug in the dose table can be given a schedule because the tool is for drugs whose concentration is in proportion to the dose.

Phenytoin's is not. Its elimination is **saturable**: the enzymes that clear it work near their limit at therapeutic concentrations. The dose is a demand on that limit. His 300 mg capsules hold 276 mg of phenytoin itself, which is 46% of what he can eliminate in a day. The nearer the demand comes to the limit, the higher the concentration has to rise to meet it, and the longer it takes to get there.

## Try the next dose by hand

In the dose table, add a row for `phenytoin` at time **28** with dose **400** and units `mg PO ER qd`, and press **Apply Changes**. A later daily dose takes the place of the earlier one from its own time, so the plot now gives 300 mg a day for four weeks and 400 mg a day after.

- **The level is not in proportion to the dose.** A third more drug takes the darker line from 8.3 to **15.2 mg/L**, nearly double, into the middle of the range. The new dose asks for 61% of what he can eliminate.
- **The rise is slow.** A week after the change the level is 13.5 mg/L, and it has covered nine tenths of its rise only after two weeks (14.6). It is still creeping up at four weeks. A level drawn a week after a change of phenytoin dose reads low, and a second change made on it would be a mistake.
- **The level decided the dose.** The lighter line, the model's typical patient, is carried by the same 400 mg to **22.6 mg/L**, above the range, where nystagmus begins. Without the level, 400 mg looks like too much; with it, 400 mg is what this patient needs.

## Try next

- Change the new row's dose from 400 to **500**. The darker line reaches 20 mg/L within a week, is at 24 after two, and is at 30.5 mg/L and still rising when the plot ends. The second 100 mg does twice what the first did. This is why phenytoin is raised in small steps once the level is above about 10 mg/L: the extended capsules come as 100 mg and 30 mg.
- Change it to **360** (three 100 mg capsules and two of 30 mg). The darker line settles at 11.9 mg/L: inside the range, with room left.
- Put the row back to 400, and move **Within-patient variability** from 23% down to 5%. One level now counts for more against the model, and the estimate moves from 1.15 to just under 1.18 times the model's Vmax. It hardly changes, because near saturation a small difference in Vmax already explains a large difference in level: phenytoin levels are unusually informative about Vmax.
- **Clear measurements**, then type the level in again. It takes effect as soon as the row is complete.

## Background

- The disposition is the library's [phenytoin](help:drugs/phenytoin) (Odani 1996): one compartment with Michaelis-Menten elimination, total phenytoin in serum. [Phenytoin: three equal dose steps, three unequal steady states](help:scenarios/phenytoin-saturable-metabolism) shows the same saturation in the model's typical patient, without a measured level.
- The update changes **Vmax and the volume only**, and holds Km, the concentration at which elimination is half its maximum, at the model's value. One level at one dose cannot separate the two: a patient with a lower Km would show the same 8 mg/L and would rise further on 400 mg than the darker line does. That is the reason a schedule is not offered for phenytoin, and the reason a level after every change of dose is the rule. A second level at the new dose is what separates Vmax from Km.
- The level is **total** phenytoin. With a low serum albumin, in renal failure or with valproate, less of the total is bound, and a total level that looks low can hide an unbound level that is not. The model does not carry albumin, and the update would read such a level as fast elimination.
- [Bayesian updating from measured concentrations](help:models/bayesian) explains what is estimated, the two variabilities and the cautions. This is a research and teaching model, and so is its update: a simulated phenytoin level is **not** a dose recommendation.
