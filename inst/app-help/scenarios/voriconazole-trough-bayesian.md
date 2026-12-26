## What to look for

A 55-year-old, 70 kg man, after an allogeneic stem-cell transplant, is treated for invasive aspergillosis with **voriconazole 200 mg twice a day** (`mg PO bid`). He is a **CYP2C19 intermediate metaboliser** (set in the Patient Profile), and like most such patients he also takes **omeprazole**. The trough target is **2 to 6 mg/L** (the critically-ill position paper; it is the shaded band on the panel). His trough, drawn on the morning of day 7, twelve hours after the evening dose, is **3.0 mg/L**. The scenario puts that one value into the **Therapeutic Drug Monitoring** panel in the left sidebar. Open the panel to see it.

- The measured trough is the **point** on the *voriconazole* panel. The **lighter line**, named *voriconazole (population)* in the legend, is the model's own prediction: for an intermediate metaboliser on 200 mg twice a day it settles near a trough of **1.2 mg/L**, below the 2 mg/L target floor. On the model alone this patient looks under-exposed.
- The **darker line** is voriconazole after the [Bayesian update](help:models/bayesian): the model's clearance adjusted to the one measurement. Below the sliders the panel shows the clearance it fitted, about **0.56 times** the model's typical patient. The updated trough settles near **2.3 mg/L**, inside the 2 to 6 band.
- The measured level **overturns the model's prediction**. The model knows this patient's genotype but not that omeprazole, a CYP2C19 inhibitor, has slowed his clearance (nor the liver and the inflammation that also raise voriconazole) -- the covariates it carries under-predict his exposure, and only the measured trough reveals it. That is why voriconazole, more than most drugs, needs therapeutic drug monitoring.
- A single trough is a weak anchor, so the updated estimate stays **below** the measured point (2.3 against 3.0), partway toward the population: with 35% between-patient and 23% within-patient variability, one level does not pull the estimate all the way to the observation.

## Why there is no schedule

**Suggest a schedule cannot build one for voriconazole.** The **Suggest a schedule...** button sits below the measurements, but clicking it refuses, reporting that no drug in the dose table can be given a schedule because the tool is for drugs whose concentration is in proportion to the dose. Voriconazole's elimination is **saturable** (Michaelis-Menten): the enzymes that clear it are near saturation at therapeutic concentrations, so the trough does not scale with the dose -- doubling the dose more than doubles the exposure. The schedule tool is built on linear superposition, which fails here, so it would give the wrong dose. The clinician instead raises or lowers the dose and **re-measures the trough**, iterating, rather than reading a dose off a straight line. (Voriconazole's clearance also falls over the first day of dosing, as the drug inhibits its own metabolism; the plot shows this as the trough climbing over days 1 to 3 before it settles.)

## Try next

- Change **CYP 2C19** in the Patient Profile from intermediate to **normal**. The population line falls far below the band -- a normal metaboliser on 200 mg twice a day is predicted near a trough of **0.25 mg/L** -- and the update now attributes a much larger share of the gap to clearance. A normal metaboliser without an inhibitor is the common reason a standard voriconazole dose misses the target low.
- Change it to **poor**. In this model a poor and an intermediate metaboliser are treated alike (both lose the saturable pathway over the first day), so the prediction does not move.
- Move **Within-patient variability** from 23% down to 5%. The one trough now counts for more against the model, and the updated line passes closer to the measured 3.0.
- **Clear measurements** and type the trough in again. It takes effect as soon as the row is complete.

## Background

- The disposition is the library's [voriconazole](help:drugs/voriconazole) (Friberg 2012), two compartments with linear plus Michaelis-Menten elimination, fitted in **healthy adults**; the 2 to 6 mg/L trough band is from **critically ill** patients (Abdul-Aziz 2020). Healthy adults clear voriconazole faster, so the model's troughs on label doses run below the critically-ill target -- which is itself part of the lesson that standard dosing often under-exposes.
- The model carries CYP2C19 in adults but **not** CYP2C9 or CYP3A4 interactions (omeprazole is one of many), liver disease, inflammation, or age and sex in adults. The slow clearance the fit finds here stands in for an effect the covariates do not carry; it is an estimate, not a mechanism.
- [Bayesian updating from measured concentrations](help:models/bayesian) explains what is estimated, the two variabilities and the cautions. This is a research and teaching model, and so is its update: a simulated voriconazole trough is **not** a dose recommendation.
