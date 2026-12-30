## What to look for

A 50-year-old, 70 kg man having a craniotomy is given **mannitol 1 g/kg over 15 minutes**: 70 g, 350 mL of the 20% solution, at 23 mL a minute. The dose table holds it as one row, 1 in **g/kg over 15 min** at time 0. He is the patient of [Mannitol at craniotomy](help:scenarios/mannitol-craniotomy-dose), given the same dose in half the time. His osmolality before mannitol was 290 mOsm/kg. The *Time units* are minutes and the plot runs for two hours.

- The predicted osmolality rises to **307.5 mOsm/kg** at 15 minutes, **17.5 above the baseline**. The same dose over 30 minutes reaches 304.2, 14.2 above. The plasma mannitol under this peak is 32 mmol/L (about 570 mg/dL).
- **The extra height does not last.** At 30 minutes this curve has fallen to 11.0 above the baseline, below the 14.2 the 30-minute infusion has just reached. At one hour the two read 7.8 and 8.5, and at two hours 5.3 and 5.5.
- Half of the rise is gone by 49 minutes, 34 minutes after the infusion ends.
- The curve is inside the shaded band, 300 to 320 mOsm/kg, from 6 to 37 minutes.
- **Fifteen minutes is the infusion the model was fitted to.** The patients of the study behind it were given mannitol over 15 minutes. The US label gives 30 minutes, which is the more usual length outside a study. The three lengths stanpumpR offers as a dose are 30, 15 and 5 minutes.

## Try next

- **Enter the study's typical patient.** The patients given 1 g/kg in that study averaged 93 kg, 168 cm and 56 years, and nine of the twelve were women. Set the Weight to **93**, the Height to **168**, the Age to **56** and the Sex to female. The dose becomes 93 g and the peak **314.5**, 24.5 above the baseline, with a plasma mannitol of 44 mmol/L, 8.1 mg/mL. With the Sex set to male the peak is 20.5 above the baseline and the mannitol 6.7 mg/mL. The peak measured in those patients was 7.1 mg/mL (see Background). Set the patient back to 70 kg, 170 cm, 50 years and male before going on.
- **Change the dose.** With **0.5** the peak is 298.7, 8.7 above the baseline. With **1.5** it is 316.2, 26.2 above, and with **2** it is 325, past the top of the band. Over 15 minutes the dose that just reaches 320 from this baseline is 1.7 g/kg.
- **Give it over 30 minutes.** Change the row's units to **g/kg over 30 min**: the peak is 304.2 at 30 minutes, and from an hour on the curve is within 1 mOsm/kg of this one.
- **Give it over 5 minutes.** That is [Mannitol as a bolus](help:scenarios/mannitol-bolus), with what a fast infusion does to the blood pressure.
- **Repeat it.** Change the units to **g/kg over 15 min qid**, the *Time units* to days and the *Max time* to 3. The dose is given every 6 hours. The peaks settle at 311.6 and the troughs 4.3 above his baseline. With kidneys that clear mannitol normally, repeated doses do not carry mannitol's own part of the osmolality to 320. What does is in [Mannitol with reduced renal function](help:scenarios/mannitol-reduced-renal-function) and [Mannitol: the osmolality rises and the gap does not](help:scenarios/mannitol-osmolality-not-mannitol).

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol): the three-compartment model of Kaneda, Todd and colleagues (*J Clin Pharmacol* 2010;50:536-543), fitted in 22 adults having elective craniotomy who were given 0.5 or 1.0 g/kg over 15 minutes. The paper's title calls that infusion a bolus. On these pages a bolus is a dose over 5 minutes.
- **A check against the study's own measurements.** The plasma mannitol measured as the infusion ended was 7.1 ± 1.1 mg/mL after 1 g/kg and 3.3 ± 0.7 mg/mL after 0.5 g/kg. For the typical patient of each group the model gives 8.1 mg/mL (a woman) and 6.7 (a man) after 1 g/kg, and 3.7 and 3.1 after 0.5 g/kg for a patient of 79 kg and 167 cm. The measured means lie between the model's woman and man in both groups. The model's volumes are stanpumpR's scaling of the published ones to fat-free mass, so this is a check of that scaling at the size of the patients it came from.
- **Why the rate changes the peak and little else.** In the model mannitol first mixes in a small volume, 2.9 L in this patient, and spreads from there into 25 L with half-lives of under a minute and 24 minutes. While mannitol is running in faster than it spreads, the plasma is ahead of the rest of the extracellular fluid. Once the infusion stops the two come together, and after about an hour the plasma holds what the dose alone decides.
- **The osmolality is 0.555 times the plasma mannitol.** That factor comes from the end of the 30-minute infusions of Rudehill and colleagues (*J Neurosurg Anesthesiol* 1993;5:4-12), where the water mannitol drew out of cells had diluted the sodium. It is applied unchanged to an infusion of any length.
- The model predicts neither intracranial pressure nor brain bulk, and it does not predict the blood pressure. Mannitol is titrated to what is observed.
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
