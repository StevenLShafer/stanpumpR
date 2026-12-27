## What to look for

A 45-year-old, 80 kg man with a head injury is on **mannitol 1 g/kg over 30 minutes every 6 hours**, 80 g a dose. His osmolality before mannitol was 290 mOsm/kg. **At 24 hours his renal function falls to a quarter of normal.** The scenario records that as a **physiology event**: the *Events* panel at the foot of the plot shows it at day 1, and hovering over its label reads what it set. The dose table does not change. The *Time units* are days and the plot runs for three.

- **The first day** is what the model expects of normal kidneys. It clears mannitol at 87 mL/min, with a half-life of 4.2 hours. The troughs settle **4 mOsm/kg above his baseline** and the peaks at 308.
- **From the event** the clearance is 22 mL/min and the half-life 15 hours. The very next trough, before the dose at 30 hours, is 9.7 above his baseline. The troughs then read 13.7 at 36 hours, 16.8 at 42, **19.1 at 48 hours** and 23.9 at 72.
- **The peaks pass 320 mOsm/kg** with the dose at 42 hours and reach 328 by the third day. An osmolality 30 above his baseline from mannitol alone is a plasma mannitol of 54 mmol/L, close to 1,000 mg/dL.
- **The gray ribbon** fills the space between the curve and where it would be with normal physiology. It opens at day 1 and widens with every dose. While it is drawn the shaded band is not: the plot shows one comparison at a time.
- The **Physiology** panel in the left sidebar says that the event table holds one physiology event. Type **1** in the panel's **Time** field and its controls show what that event set: Renal function ×0.25, everything else normal.

## Try next

- **Stop mannitol at 36 hours.** Add a row with **0** in **g/kg over 30 min qid** at 1.5 days. The osmolality is 13.7 above his baseline at that moment, 7.9 at 48 hours, 4.5 at 60 and still 2.6 at 72 hours, a day and a half after the last dose. With normal kidneys it would have been 0.6 at 48 hours.
- **Reduce instead of stopping.** In that row put **0.5** in **g/kg over 30 min tid**. The troughs before its doses fall slowly: 12.4 at 44 hours, 11.5 at 52, 10.8 at 60 and 10.4 at 68.
- **Change how far the kidneys fall.** Open the Physiology panel, type **1** in its **Time** field, move **Renal function** to ×0.5 and press **Apply**. The new event takes the place of the one at day 1. The trough is then 10.4 above his baseline at 48 hours and 11.1 at 72. At ×0.1 it is 29 at 48 hours and 45 at 72.
- **Remove the event** (Edit events, tick Delete) to see the first day's pattern carry on: troughs 4 above his baseline for all three days.

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda 2010). The Renal function setting multiplies all of mannitol's clearance, because mannitol is cleared by the kidney alone. [Physiology](help:models/physiology) describes the panel and its events.
- **This is a what-if, and you supply the if.** The model does not know that mannitol can injure the kidney, and it does not lower the clearance as mannitol accumulates. You say when renal function falls and by how much. The plot then shows what the unchanged doses do.
- That is the circle the published cases describe. In the series of mannitol-induced acute renal failure collected by Dorman and colleagues (*Medicine* 1990;69:153-159) the osmolar gap reached 74 ± 39 mOsm/kg, which this model reaches only at a clearance near 11 mL/min, about an eighth of a healthy adult's. Dorman proposed keeping the gap below 55 mOsm/kg, a mannitol of about 1,000 mg/dL. The label says to stop mannitol if renal function worsens.
- **Do not combine this with measured gaps.** A fit in the [Therapeutic Drug Monitoring](help:models/bayesian) panel finds the clearance from the levels themselves, which already carry whatever the kidneys are doing. An event applied on top would count the kidney twice. With gaps to enter, remove the event and see [Mannitol: accumulation seen in the osmolar gap](help:scenarios/mannitol-osmolar-gap).
- A serum creatinine that has been steady belongs in the Patient Profile, not here: [Mannitol with reduced renal function](help:scenarios/mannitol-reduced-renal-function).
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation, and mannitol is titrated to the intracranial pressure, which is measured.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
