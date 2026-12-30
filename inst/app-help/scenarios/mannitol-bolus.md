## What to look for

A 50-year-old, 70 kg man is given **mannitol 1 g/kg over 5 minutes**, a bolus: 70 g, 350 mL of the 20% solution, at 70 mL a minute. The dose table holds it as one row, 1 in **g/kg over 5 min** at time 0. He is the patient of [Mannitol at craniotomy](help:scenarios/mannitol-craniotomy-dose) and [Mannitol over 15 minutes](help:scenarios/mannitol-fifteen-minutes), and the dose is the same. His osmolality before mannitol was 290 mOsm/kg. The *Time units* are minutes and the plot runs for two hours.

**This scenario shows why mannitol is infused. It is not a way to give it.**

- The predicted osmolality rises to **316 mOsm/kg** at 5 minutes, **26 above the baseline**. That is 5 mOsm/kg a minute. The same dose over 15 minutes rises 1.2 a minute, and over 30 minutes 0.5 a minute. The plasma mannitol under the peak is 47 mmol/L (about 850 mg/dL).
- **The peak is over almost at once.** One minute after the bolus ends the rise is 18.6, and three minutes after it ends 14.7. Half of the rise is gone 8 minutes after the bolus ends.
- **From there the bolus has bought nothing.** The table gives the rise above his baseline for the same 1 g/kg at three lengths.

| Given over | Peak | At 30 minutes | At 1 hour | At 2 hours |
|---|---|---|---|---|
| 5 minutes (as loaded) | 26.0 at 5 minutes | 10.3 | 7.5 | 5.2 |
| 15 minutes | 17.5 at 15 minutes | 11.0 | 7.8 | 5.3 |
| 30 minutes | 14.2 at 30 minutes | 14.2 | 8.5 | 5.5 |

- **What the plot does not show is the blood pressure.** A hyperosmolar solution given this fast dilates the vessels of skeletal muscle, and the arterial pressure falls for some minutes. The faster the plasma osmolality rises, the larger the fall (see Background). The steep first five minutes of this curve are that hazard, drawn as an osmolality.
- There is **no effect-site line**. The model predicts the osmolality of plasma, and nothing of the brain.

## Try next

- **Slow it down.** Change the row's units to **g/kg over 15 min** and then to **g/kg over 30 min**. The peak falls to 307.5 and then to 304.2, and the rest of the curve hardly moves: the second and third rows of the table.
- **Halve the dose.** Put the units back to g/kg over 5 min and enter **0.5**. The peak is 303.0, 13.0 above the baseline. That is about what the whole dose reaches when it is given over 30 minutes (14.2), and it leaves half as much behind: 3.7 above the baseline at one hour and 2.6 at two.
- **Run in a whole bag.** Change the units to **g over 5 min** and the dose to **100**, a 500 mL bag of the 20% solution. In this 70 kg man the peak is 327, 37 above the baseline and past the top of the band. Over 15 minutes the same bag peaks at 315.0, and over 30 minutes at 310.3.
- **Find the dose that reaches 320.** From this baseline it is 1.15 g/kg over 5 minutes, 1.7 g/kg over 15 minutes and 2.1 g/kg over 30 minutes. A single dose reaches 320 only when it is large or fast, and then only for minutes.

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda, Todd and colleagues, *J Clin Pharmacol* 2010;50:536-543), three compartments.
- **The fall in blood pressure.** Coté, Greenhow and Marshall (*Anesthesiology* 1979;50:30-35, [doi:10.1097/00000542-197901000-00007](https://doi.org/10.1097/00000542-197901000-00007)) studied the transient hypotension seen after 25% mannitol was given rapidly in clinical doses. In six patients the mean arterial pressure fell by 23% and the total peripheral resistance by 38%, and the cardiac output rose from 3.6 to 4.4 L/min with no change in heart rate. In eighteen patients on cardiopulmonary bypass, where the output could not rise, the pressure fell by 30 to 40%, depending on the dose and the rate. The serum osmolality rose as the pressure fell. In rabbits, the greater the dose or the rate of injection, the greater the fall in pressure.
- **It is the osmolality arriving fast, not mannitol itself.** In the rabbits of the same study an equiosmotic hypertonic glucose solution nearly doubled the muscle blood flow, as mannitol did, and isotonic saline did not. The authors' conclusion is about hyperosmotic solutions, not about mannitol.
- **And in the head.** Ravussin and colleagues (*J Neurosurg* 1986;64:104-113, [doi:10.3171/jns.1986.64.1.0104](https://doi.org/10.3171/jns.1986.64.1.0104)) gave 1 g/kg over 4 minutes to three people and measured a rise in cerebral blood volume of 8 to 14% in the first three minutes. In dogs given 2 g/kg over 3 minutes the intracranial pressure rose by 4 mm Hg at one minute before it fell sharply, and the study reports a significant fall in mean arterial pressure after the infusion. In 49 patients given 1 g/kg over 10 minutes (*J Neurosurg* 1988;69:869-876, [doi:10.3171/jns.1988.69.6.0869](https://doi.org/10.3171/jns.1988.69.6.0869)) the arterial pressure fell and the central venous pressure rose. The cerebrospinal fluid pressure fell at once in the patients whose pressure was raised, and rose briefly in those whose pressure was normal.
- The numbers in the three paragraphs above are from the papers' abstracts.
- **Read the first minutes with caution.** The model was fitted to 15-minute infusions sampled every 5 minutes. What sets the peak of a 5-minute bolus is the model's first, fastest phase, a mixing volume of 2.9 L that empties with a half-life of under a minute, and that is the part of the model those samples say least about. The factor that turns mannitol into osmolality, 0.555, comes from the end of 30-minute infusions. That a faster infusion gives a higher and briefer peak is not in doubt. The height of the peak is the model's extrapolation.
- **Five minutes is the fastest dose stanpumpR offers**, and it is offered once, not as a repeated dose. There is no instantaneous bolus of mannitol in the library. The US label gives mannitol "as an intravenous infusion over 30 minutes".
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
