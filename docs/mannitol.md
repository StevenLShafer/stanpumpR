# Mannitol in stanpumpR

Mannitol is the library's first osmotic agent. stanpumpR plots it as the
**serum osmolality** it is predicted to produce, not as a drug concentration:

```
osmolality(t) = baseline + 0.555 × Cp(t)
```

- `Cp(t)` is the plasma mannitol concentration in mOsm/L (1 mmol of mannitol is
  1 mOsm, because it does not dissociate; 1 g is 1000 / 182.17 = 5.49 mOsm).
- `baseline` is the patient's serum osmolality before mannitol, in mOsm/kg. It is
  the **Baseline serum osmolality** field in the Patient Profile, 280 by default, and the
  `osmolality` argument of `getDrugPK()` and `simulateDrugsWithCovariates()`.
- 0.555 is the net rise in measured osmolality per mOsm/L of plasma mannitol
  (see *The pharmacodynamic link*, below).

Doses are entered as infusions only: as a dose over 30 or 15 minutes (g over
30 min or g/kg over 30 min, and the same over 15 min, alone or repeated every
8, 6 or 4 hours; *Dose units*, below), as one dose over 5 minutes, kept for
teaching what a fast infusion does, or as a rate in g/hr or g/kg/hr. Mannitol
is run in over 15 to 60 minutes, never pushed, and the library offers no
instantaneous bolus for it (a dose is a rate, stopped with a rate of zero). The shaded band is 300–320
mOsm/kg, the usual target range during osmotherapy, with 320 the conventional
ceiling. Mannitol has no effect site, so only the plasma line is drawn, and the
panel's y-axis starts just below the baseline instead of at zero.

The model is in `R/drugs_mannitol.R`; the transform is applied at the end of
`simCpCe()`.

---

## Where this came from, and what changed

The starting point was a Python prototype written with ChatGPT
(`mannitol_pkpd.py`, version 1.1, literature searched to 2026-10-06). It
reconstructed the Kaneda 2010 population means, offered both of Kaneda's
dose-group clearances, added a pediatric extension, and linked plasma mannitol
to osmolarity as `background + 1 × Cp`. Its numerical verification (mass
balance, an independent ODE solve, superposition) was sound, and stanpumpR's
closed-form solution reproduces the same three-compartment model to machine
precision. Three of its choices were changed after checking them against the
literature.

### 1. The PK model: Kaneda 2010 — confirmed

Kaneda K, Baker MT, Han TH, Weeks JB, Todd MM. *Pharmacokinetic characteristics
of bolus-administered mannitol in patients undergoing elective craniotomy.* J
Clin Pharmacol 2010;50(5):536–543. [PMID 20051588](https://pubmed.ncbi.nlm.nih.gov/20051588/),
[doi:10.1177/0091270009348973](https://doi.org/10.1177/0091270009348973).

A PubMed search for mannitol pharmacokinetic studies (titles containing
*mannitol* and *pharmacokinetic*, *kinetics* or *disposition*) found no other
population model of therapeutic intravenous mannitol in adults. The
alternatives are older two-compartment fits in a handful of subjects (Cloyd
1986, n = 4; Rudehill 1993, n = 15), studies of oral mannitol, neonatal data,
and mannitol used as a GFR marker. Kaneda is the right choice. The parameters
below were checked against the abstract and match the prototype:

| | V1 | V2 | V3 | CL1 | CL2 | CL3 |
|---|---|---|---|---|---|---|
| Kaneda population mean | 2.80 L | 8.86 L | 12.0 L | 0.04 / 0.07 L/min | 2.07 L/min | 0.16 L/min |

Kaneda found weight to be a covariate on V2 and dose on CL1. The full paper
gives V2 = 8.86 × exp(0.0136 × (WT − 87)) L, so its 8.86 L belongs to an
87 kg patient (7.03 L at 70 kg by Kaneda's own exponential); the dose term
multiplies CL1 by (1 − 0.344) in the 0.5 g/kg group (0.0448 against
0.0683 L/min). stanpumpR applies neither equation. It takes the population
means as the 70 kg reference adult's and scales them to fat-free mass, with
one correction, made at Dr Shafer's direction on 2026-10-28: V2 is first
re-anchored from Kaneda's typical patient to the reference man by fat-free
mass. Kaneda's typical patient, 87 kg at the cohort's mean height (167.5 cm)
and age (56 years), weighted 6 men to 16 women as the cohort was, has a
fat-free mass of 52.69 kg, against the reference man's 54.48 kg. So the
re-anchored V2 is 8.86 × 54.48 / 52.69 = 9.16 L, 3.4% *larger* than
published: the cohort was heavy but mostly women, and carried less fat-free
mass than the 70 kg man. With *Adjust weight to fat-free mass* off, V2 is the
published 8.86 L (see the size-scaling note in `R/drugs_mannitol.R`).

Since 2026-11-18 the other size-free parameters, V1, V3, CL2 and CL3, are
anchored at Kaneda's cohort too, by Dr Shafer's standing rule
(`docs/weight-adjustment.md`, *Anchoring at the source's cohort*): Table I's
two dose groups (0.5 g/kg: 79 kg, 167 cm, 56 years, 3 men and 7 women;
1.0 g/kg: 93 kg, 168 cm, 56 years, 3 men and 9 women) give factors of 0.960
on volume and 0.970 on clearance, so the reference man's V1 is 2.92 L and
V3 12.5 L. CL1 is not anchored: it follows the creatinine clearance, whose
Cockcroft-Gault weight already carries the size.

### 2. Clearance: 0.07 L/min, not 0.04 — changed

Kaneda reported clearance separately for the two dose groups: 0.04 L/min after
0.5 g/kg and 0.07 L/min after 1.0 g/kg. stanpumpR simulates linear kinetics and
cannot switch clearance on dose, so one value had to be chosen. The prototype's
example used 0.04.

An independent study settles it. Rudehill et al. gave 1 g/kg over 30 minutes to
15 neurosurgical patients and measured plasma mannitol for 8 hours.
Simulating their regimen with the Kaneda model (70 kg, Kaneda's published
V2 of 8.86 L):

| | End of infusion | 8 hours | Terminal half-life |
|---|---|---|---|
| Rudehill, observed | 5.91 mg/mL | 0.58 mg/mL | 2.4 h |
| Kaneda, CL 0.07 L/min | 4.85 mg/mL | 0.68 mg/mL | 4.4 h |
| Kaneda, CL 0.04 L/min | 5.06 mg/mL | 1.23 mg/mL | 7.3 h |

With V2 re-anchored to the reference man (9.16 L, section 1) the 0.07 L/min
row becomes 4.77 mg/mL, 0.68 mg/mL and 4.5 h, and the 0.04 L/min row
4.97 mg/mL, 1.23 mg/mL and 7.4 h; none of the conclusions below changes.

With 0.04 the eight-hour concentration is twice the observed value. 0.07 L/min
is also closer to the clearances others report (Rudehill, 87 mL/min) and to
the glomerular filtration rate, which is how mannitol is cleared. Both settings
underpredict the end-of-infusion peak by about 15%, and both have a longer
terminal half-life than the 1.2 to 2.4 hours reported elsewhere. Kaneda sampled
for 12 hours, long enough to see a slow phase that shorter studies missed. That
part of the curve remains the least certain.

The 0.5 g/kg dose group cleared mannitol more slowly. After small or repeated
doses the model may therefore underpredict how long the osmolality stays up.

Which patient the 1.0 g/kg group's clearance belongs to was settled on
2026-12-26: see *Whose clearance it is*, below. The reference man's CL1 is
0.0860 L/min since then, not 0.07.

### 3. The pharmacodynamic link: 0.555, not 1 — changed

The prototype linked osmolarity to plasma mannitol as `background + φ × Cp`
with φ = 1, the ideal-solute assumption, and noted that this was not estimated
from clinical data. In patients the measured rise is much smaller than the
mannitol concentration.

Mannitol stays in the extracellular fluid and draws water out of cells. That
water dilutes sodium and every other endogenous solute, so the calculated
osmolality *falls* while the mannitol concentration rises. The osmolal gap
still equals the mannitol concentration, which is why the gap is used to
monitor mannitol, but the measured osmolality rises by less. Rudehill measured
both in the same patients. Mean plasma mannitol peaked at 5.91 mg/mL
(32.4 mOsm/L) while serum osmolality rose from 292 to 310 mOsm/kg:

```
φ = (310 − 292) / (5.91 × 1000 / 182.17) = 0.555
```

With φ = 1, the Kaneda model predicts a rise of 27 mOsm/kg after 1 g/kg over
30 minutes. With φ = 0.555 it predicts 15. Rudehill observed 18. The
ideal-solute link overpredicts the peak osmolality, so it would understate how
much mannitol can safely be given before the 320 mOsm/kg ceiling. Because φ was
fitted from paired measurements, it does not depend on the PK model.

φ is a single constant from a single study. The true relationship changes with
time: as cells equilibrate the rise should shrink, and as the osmotic diuresis
removes free water it should grow. The constant describes the first hour or so
best.

### 4. Body size: stanpumpR's fat-free-mass scaling — changed

The prototype scaled an exploratory pediatric model with total body weight,
fat-free mass supplied separately, and a renal maturation function of
postmenstrual age (O'Hanlon 2023). stanpumpR's **Gestational age at birth** field
is read only by models that name it; mannitol does not, and every model in the library must follow `docs/weight-adjustment.md`.
Mannitol therefore uses the library rule. The population means are taken to
describe the 70 kg reference adult. Volumes scale with fat-free mass relative
to the 54.5 kg reference, and clearances with that ratio to the 0.75 power. With
**Adjust weight to fat-free mass** off, the published means are used unscaled.
This matches Kaneda's own finding that weight-based dosing gave higher than
expected concentrations in obese patients.

No renal maturation is applied. In infants the model will overpredict
clearance, and it has not been validated in children.

### Renal function — added

Mannitol is filtered at the glomerulus and not reabsorbed, and nearly all of a
dose is excreted unchanged, so its clearance tracks GFR. stanpumpR scales CL1 by
the patient's Cockcroft-Gault creatinine clearance. Until 2026-12-26 that was
over the reference patient's (70 kg, 35 years, male, creatinine 0.9 mg/dL:
113 mL/min), `CL1 = 0.07 L/min × CrCl / 113`; since then, with **Adjust weight
to fat-free mass** on, it is over the creatinine clearance of Kaneda's own
patients (*Whose clearance it is*, below):

```
CL1 = 0.0683 L/min × CrCl / 90.0
```

With the switch off it is as it was.

CrCl is computed from the **Serum creatinine** field in the Patient Profile, or
from an assumed normal creatinine (0.9 mg/dL in men, 0.8 in women) when the field
is blank. A child's creatinine, entered or assumed, is read against the normal for
age and put on the adult scale (`R/renalFunction.R`), so a blank field gives a child
the adult value. Cockcroft-Gault carries body size, so this factor replaces the
fat-free-mass factor on CL1. It sees the pharmacokinetic weight with the switch
on and total weight with it off, as the other renal models do. The volumes and
the distribution clearances are unchanged.

This is an assumption layered on Kaneda, not part of it. As a check, the label
gives a half-life of about 36 hours in renal impairment. A 70 kg, 50-year-old man
with a creatinine of 10 mg/dL gets CL1 = 0.0066 L/min here, and a terminal
half-life of 43 hours, which is the same order (0.005 L/min and 52 hours before
the clearance was re-anchored). Clearance falls with age, by about 14% at 50
years compared with 35.

### Whose clearance it is — changed 2026-12-26

Kaneda's clearance belongs to Kaneda's patients. The 0.07 L/min is the
1.0 g/kg group's (Table IV: θ4 = 0.0683, 10% to 90% 0.0605 to 0.0755; Table III
prints it as 0.07), and that group was 93 ± 26 kg, 168 ± 9 cm and 56 ± 14 years
old, with a creatinine of 0.8 ± 0.1 mg/dL, nine of the twelve women (Table I,
read on the PDF 2026-12-26). The renal scaling above gave the 0.07 to the
35-year-old reference man and scaled everyone else from him, on the
fat-free-mass weight. For Kaneda's own patients that came to 0.0556 L/min, 81%
of the clearance measured in them: they were older, mostly women, and at 93 kg
carried much less fat-free mass than their weight suggests.

Dr Shafer's cohort rule of 2026-11-18 (`docs/weight-adjustment.md`, *Anchoring
at the source's cohort*: a patient like the cohort's receives the published
value) had been applied to V1, V3, CL2 and CL3 and not to CL1, because CL1's
Cockcroft-Gault term already carries size, and the size factors on top of it
would correct twice. It is now applied through that term, once: the reference
of the renal factor is the creatinine clearance stanpumpR itself computes for
Kaneda's 1.0 g/kg patients, the geometric mean of the cohort's man and woman
weighted 3 to 9, at the paper's creatinine, 90.0 mL/min
(`mannitolCohortCrcl()`). So:

| | Creatinine clearance, as stanpumpR computes it | CL1 until 2026-12-26 | CL1 now |
|---|---|---|---|
| Kaneda's 1.0 g/kg patients | 90.0 mL/min | 0.0556 L/min | 0.0683 L/min (as measured) |
| The reference man (70 kg, 170 cm, 35 y) | 113.4 mL/min | 0.0700 L/min | 0.0860 L/min |

Put to Dr Shafer as a recommendation on 2026-12-26 ("I welcome your
recommendations for the 4 questions"), with the renal share below, and asked
for the same day ("Build both").

What it was checked against, and not fitted to:

| | End of infusion | 8 hours | Terminal half-life | Clearance |
|---|---|---|---|---|
| Rudehill, observed (1 g/kg over 30 min, n = 15) | 5.91 mg/mL | 0.58 mg/mL | 2.4 h | 87 mL/min |
| The reference man, CL1 0.0700 | 4.70 mg/mL | 0.69 mg/mL | 4.6 h | 70 mL/min |
| The reference man, CL1 0.0860 | 4.60 mg/mL | 0.51 mg/mL | 3.8 h | 86 mL/min |

(These rows are with every parameter as the model has it now, cohort-anchored
volumes included, which is why the 0.07 row differs a little from section 2's.)
The label gives 87 to 109 mL/min in subjects with normal renal function.
Rudehill's patients averaged 59 years and nine of his fifteen were women, and
their weights are not reported, so for a patient like his the model's
clearance is below the reference man's; the comparison is with the reference
man because that is all the paper allows. The eight-hour concentration is now
under the observed value by about as much as it was over it. García-Morales'
measured concentrations are in the next section.

With **Adjust weight to fat-free mass** off nothing changed: CL1 is the printed
0.07 L/min at the reference man's creatinine clearance on total weight. Kaneda's
own patients then receive 0.074 L/min, 9% above what was measured: their
Cockcroft-Gault clearance on total weight is 120 mL/min by this calculation,
which is the figure the paper's own Table I prints (120 ± 48).

`data-raw/mannitolClearance.R` reproduces every number of this section and the
next in base R, without the package.

### The renal share of the Physiology panel — changed 2026-12-26

The **Renal function** slider scales the renal share of a drug's clearance
(`inst/extdata/physiologyParameters.csv`). Mannitol's was 0.8, from the label:
"approximately 80% of an administered dose of mannitol is estimated to be
excreted in the urine in three hours with lesser amounts thereafter". That is a
recovery over three hours, not a route, and the row's own note said so. It is
now 1, on Dr Shafer's decision of 2026-12-26 ("Build both"), for three reasons:

- **0.8 cannot reproduce the label's own figure for renal failure.** The label
  gives a half-life of about 36 hours "in patients with renal impairment
  including acute renal failure and end stage renal failure" (estimated from
  serum osmolarity, so a soft number). With a renal share of 0.8 the model's
  half-life is 12 hours at a tenth of normal renal function and 17 hours with
  none at all. Thirty-six hours needs a total clearance of 8 mL/min, 9% of the
  reference man's, so the nonrenal share can be about a tenth at most.
- **It is what the Serum creatinine field already does.** That field scales all
  of CL1. Two controls for one physiology gave different answers.
- **It errs toward showing more accumulation** in renal failure, not less.

| Renal share | Half-life at a tenth of normal renal function | With no renal function |
|---|---|---|
| 0.8 | 12 h | 17 h |
| 0.9 | 18 h | 33 h |
| 1 | 33 h | not cleared |

One measurement points the other way and was not used. Rudehill 1993 reports a
renal clearance of 67.7 ± 25.3 mL/min and a nonrenal clearance of 14.1 ±
8.1 mL/min beside the total of 87.4 ± 34.6 (Table 4, as the digest card
`papers/digests/PMID_8431668.md` records it; the PDF is a 42 MB scan that the
session could not download, so it was not confirmed on the page). The
nonrenal figure is the total less the renal, a difference of two measured
numbers, with the urine collected during a craniotomy; and a nonrenal
clearance of 14 mL/min would by itself hold the half-life to 21 hours with no
renal function at all, against the label's 36. If a nonrenal share of about a
tenth is ever wanted, the Serum creatinine scaling should leave the same tenth.

### Measured levels: the osmolar gap — added 2026-12-26

A measured level of mannitol is its **osmolar gap**, the measured osmolality
less (2 × sodium + glucose/18 + BUN/2.8), not the osmolality stanpumpR plots
(Steven L. Shafer, 2026-12-25: "Is it possible to use measurements of serum
osmoles to provide therapeutic drug monitoring to improve mannitol dosing?",
then "Build gap monitoring"). The whole of it is `R/osmolarGap.R`, whose
header carries the derivations; the user's account is
`inst/app-help/models/osmolar-gap.md`; `data-raw/osmolarGap.R` reproduces
every number. In short:

- **Why not the osmolality.** Read as an osmolality, a level could not move
  the estimate: the residual was a percentage of the whole osmolality, 97% of
  which is the patient's own solutes (a patient clearing at 40% of the model
  was fitted as 1.00 at the default settings and 0.67 at the slider's
  minimum), and the baseline is fixed while the patient's sodium is not. In
  García-Morales 2004's patients the trough osmolality was 15 mOsm/kg above
  its baseline and the trough gap 2 above its own; fitted to a trend like
  that, the old reading put the clearance at 0.17 of the model's.
- **The model of a gap.** gap = the patient's own gap + plasma mannitol in
  mmol/L + a normal error. The patient's own gap has a prior of 10 ± 5 mOsm/kg
  and is integrated out exactly; the error is 6 mOsm/kg at the default
  Within-patient variability. A gap measured before the first dose is used,
  as a measurement of the patient's own gap. All three numbers are Claude's
  reading of García-Morales 2004 and Gondim 2005, awaiting Dr Shafer's review.
- **What it buys.** At 1 g/kg every 6 hours in a patient clearing at 40% of
  the model, the fitted clearance factor after 4, 8 and 12 troughs is 0.67
  (5% to 95%: 0.47 to 0.92), 0.53 (0.40 to 0.73) and 0.49 (0.38 to 0.63). It
  is a way of seeing accumulation over a day or two, not of adjusting a dose.
- **The plot.** A panel *mannitol osmolar gap* under the drug's own, with
  the predicted gap, the model's line beside the patient's once there is an
  estimate, and the measured gaps as points. The levels are never drawn on
  the osmolality panel.
- **Suggest a schedule** is refused for mannitol: asked to hold 310 mOsm/kg
  it wrote a continuous 29 g/hr.

García-Morales 2004 also checks two things in the model itself:

- **The 0.555 factor**, independently of Rudehill: from trough to peak the
  osmolality rose 11 mOsm/kg and the gap 20 (0.55); from trough to an hour
  after the dose, 8 and 14 (0.57). So section 3's "single constant from a
  single study" now has a second study behind it, in a different setting
  (repeated doses, days into intensive care).
- **The clearance, which looked too low for such patients.** For their mean
  dose of 0.99 g/kg the model's steady-state trough in the reference man was
  5.3, 8.4 and 14.9 mmol/L at 8-, 6- and 4-hour intervals, where the 19
  lowest of their 57 measured concentrations average 4.2. Matching 4.2 needs
  a clearance of 79, 105 or 155 mL/min, against the model's 70 then (the
  label: 87 to 109; Rudehill: 87). The paper gives neither weights nor each
  patient's interval, so this is a range, and it is not what the clearance
  was changed on (*Whose clearance it is*, above). With the reference man's
  clearance at 86 mL/min the troughs are 3.6, 6.0 and 11.1 mmol/L.

### Dose units — added 2026-12-26

Until 2026-12-26 mannitol was offered only as a rate, g/hr or g/kg/hr, so one
dose was two rows (the rate, and a zero when it stops) and eight doses were
sixteen. It now also offers a dose over 30 minutes, on the finite-infusion
mechanism built for the aminoglycosides (`R/finite-infusion.R`):

| Unit | What one row does |
|---|---|
| `g over 30 min`, `g/kg over 30 min` | One dose, infused over 30 minutes from the row's time |
| the same with `tid`, `qid` or `q4h` | That dose every 8, 6 or 4 hours to the end of the plot; a 0 in the same unit stops it |

Thirty minutes is the label's own figure for raised intracranial pressure
("0.25 gram/kg given intravenously as an intravenous infusion over 30 minutes
which may be repeated every six to eight hours") and the length Rudehill's
study used; Kaneda's doses ran over 15 minutes. A dose over another length is
still entered as a rate and a zero. `expandFiniteInfusions()` rewrites each
row into the `g/hr` or `g/kg/hr` rate and its zero before the engine sees it,
so a dose over 30 minutes is drawn exactly as those two rows would be (held to
1e-12 by `test-finite-infusion.R`).

Two limits, both the mechanism's:

- One rate is in force at a time, so the end of a 30-minute dose also ends a
  continuous rate of mannitol running beside it. The two are not meant to be
  mixed.
- A dose of 0 in the dose's unit is a rate of 0 from its own time. Placed
  while a dose is being given, by hand or by **Stop** in the plot's dose
  dialog, it ends that dose there (only the part given by then is delivered)
  and cancels the repeats; placed after the dose has finished, it cancels the
  repeats alone. Stop says "the dose being given and the repeated doses" when
  it will do the first. Until Devin's review of pull request 1448 this
  document and the help page said that Stop does not cut a running dose
  short, which was never what the code did. A single dose that is not
  repeated is not offered Stop; a 0 typed in its unit while it runs ends it
  the same way.

The default unit is still g/hr. Suggest a schedule is still refused for
mannitol: the unit is for entering what was given, and the teaching scenario
`mannitol-osmolar-gap` now holds its eight doses as two rows.

**Over 15 and over 5 minutes — added 2026-12-30** (*The expert review of
2026-12-30*, below):

| Unit | What one row does |
|---|---|
| `g over 15 min`, `g/kg over 15 min` | One dose over 15 minutes, the infusion of Kaneda 2010 |
| the same with `tid`, `qid` or `q4h` | That dose every 8, 6 or 4 hours, as for 30 minutes |
| `g over 5 min`, `g/kg over 5 min` | One dose over 5 minutes, a bolus; it has no repeating form |

The lengths are `FINITE_INFUSION_GRAM_MINUTES` (30, 15, 5) in
`R/constants.R`, and the two that repeat
`FINITE_INFUSION_GRAM_REPEATED_MINUTES`; nothing in
`R/finite-infusion.R` changed, the expansion reading the minutes from the
unit. The 30-minute units stay first in the list, so mannitol's row offers
them in the order it did. The bolus is for teaching what a fast infusion
does and is not a way to give the drug: five minutes is the fastest dose
offered, the instantaneous bolus removed in October 2026 stays out, and the
model, fitted to 15-minute infusions sampled every 5 minutes, extrapolates
in a 5-minute dose's first minutes (its first phase, a 2.8 L volume emptying
with a half-life under a minute, is what those samples say least about).
That it has no repeating form is Claude's choice, since nobody gives a bolus
every six hours and six more units would never be chosen; Dr Shafer can
reverse it by adding 5 to `FINITE_INFUSION_GRAM_REPEATED_MINUTES` and the
six units to mannitol's row.

### Teaching scenarios — added 2026-12-27

Dr Shafer, 2026-12-27: "Please create several teaching scenarios for the use
of stanpumpR in titrating mannitol. I want to share these with [a colleague]
and ask for his feedback on what we've built." There were six, and since his
review of 2026-12-30 (below) there are eight, meant to be read
in this order (`MANNITOL_SCENARIOS` in `R/help-scenarios.R`; each page ends
with the same generated list of them all, and the osmolar gap's help page
carries it in a *Teaching scenarios* section):

| # | Scenario | What it shows | What of stanpumpR it uses |
|---|---|---|---|
| 1 | `mannitol-craniotomy-dose` | One dose of 1 g/kg over 30 minutes: a rise of 14 mOsm/kg, half gone 49 minutes after the infusion ends | The osmolality panel, the Baseline serum osmolality field, a dose over 30 minutes and a dose as a rate |
| 2 | `mannitol-fifteen-minutes` | The same dose over 15 minutes: a rise of 17.5, and within 1 mOsm/kg of the 30-minute curve from an hour on | A dose over 15 minutes; the study's own patient entered in the Patient Profile |
| 3 | `mannitol-bolus` | The same dose over 5 minutes: a rise of 26 in five minutes, half gone 8 minutes later; the fall in blood pressure a fast hyperosmolar infusion causes | A dose over 5 minutes; a dose in grams |
| 4 | `mannitol-obesity` | 1 g/kg of actual weight in a 120 kg woman peaks 40% higher than in a 60 kg woman of the same height; one 100 g bag | Fat-free-mass scaling; a dose in grams |
| 5 | `mannitol-reduced-renal-function` | A creatinine of 2.0 mg/dL: 0.5 g/kg every 6 hours accumulates to a trough 14 above baseline; four regimens compared | The Serum creatinine field; repeated doses (`qid`, `tid`); a change of regimen |
| 6 | `mannitol-kidney-injury` | Renal function falls to a quarter at 24 hours with the doses unchanged | A physiology event on an intravenous drug; the comparison ribbon |
| 7 | `mannitol-osmolar-gap` | Trough gaps that climb: clearance 0.41 of the model's | Therapeutic Drug Monitoring with the osmolar gap |
| 8 | `mannitol-osmolality-not-mannitol` | The osmolality passes 320 while the gap stays level: the rise is sodium | The same, with the chemistry behind each gap written out |

`tests/testthat/test-mannitol-scenarios.R` recomputes every number the seven
pages written since quote; `test-osmolar-gap.R` holds the osmolar gap
scenario's. The patients and
their measured values are made up for teaching, and each page says so where
it has measurements.

**What the scenarios put to an expert reader.** This list is Claude's, for
Dr Shafer to edit before he sends it. Each item is an assumption a scenario
makes visible, and each is one a neuroanesthesiologist is better placed to
judge than the papers read so far:

1. **The size of the peak.** For 1 g/kg over 30 minutes the model gives a
   rise of 14 mOsm/kg in a 70 kg man. Rudehill measured 18 in fifteen
   patients whose weights are not reported. Is 14 too low?
2. **How long the gradient lasts.** The model has half of the rise gone 49
   minutes after the infusion ends. Does that match what is seen at the
   dura?
3. **The 0.555 factor.** The osmolality is taken as 0.555 times the plasma
   mannitol at every time, from Rudehill's values at the end of the infusion.
   Is one factor reasonable for hours and for repeated doses?
4. **Which weight.** The volumes are scaled to fat-free mass, so a dose by
   actual weight overshoots in obesity (Kaneda's own simulation said the
   same). Is that how mannitol is dosed in obese patients in practice?
5. **Renal function.** Clearance is taken in proportion to the
   Cockcroft-Gault creatinine clearance, which is stanpumpR's assumption and
   not a finding of Kaneda's. Is that a fair first approximation?
6. **No effect is modelled.** There is no intracranial pressure, no brain
   water and no effect site, only the osmolality of plasma. Is a plasma
   osmolality by itself useful for teaching, or misleading without the rest?
7. **The osmolar gap.** A patient's own gap is taken as 10 ± 5 mOsm/kg and
   one measurement's error as 6 (the open decision below). Do those match
   experience, and is the gap measured often enough to be worth fitting?
8. **No threshold.** Neither 320 mOsm/kg nor a gap of 20 or 55 is drawn as a
   limit, because none is validated. Should one be shown anyway, as a
   convention?
9. **The doses.** Only a 30-minute dose has a unit of its own; other lengths
   are entered as a rate. Are 15 and 20 minutes common enough to want their
   own?

### The expert review of 2026-12-30

Dr Shafer sent the six scenarios to an expert on mannitol, who replied on
2026-12-30 and is not named here until he has given permission (Dr Shafer,
2027-01-02). Dr Shafer, on 2026-12-30: "[He] replied with several
suggestions. Please implement his suggestions." His points are paraphrased
below with what was done for each. His email is not
in the repository, and neither are the unpublished measurements he attached
to it, which are not reproduced or summarized here; how the model compares
with them was reported to Dr Shafer directly.

| His point | What was done |
|---|---|
| The 15-minute infusion of Kaneda 2010 was for research; 30 minutes is the likelier length in practice. A curve "over 15 min" would be useful for teaching. | The units `g over 15 min` and `g/kg over 15 min`, alone or repeated (*Dose units*, above); the scenario `mannitol-fifteen-minutes`; the craniotomy page's *Give it faster* now uses the unit. |
| A bolus, say over 5 minutes, would help. He teaches residents what a bolus of mannitol does: it is a vasodilator, the pressure falls for a while, and that is an effect of the intravascular osmolality which any hyperosmolar solution given rapidly has. | The units `g over 5 min` and `g/kg over 5 min`; the scenario `mannitol-bolus`. Its hemodynamics are from published work, not from his email: Coté 1979 and Ravussin 1986 and 1988 (References), read in full since (*The three bolus papers, read in full*, below). |
| The baseline that can be changed is good. | Nothing to change. |
| Obesity is not handled systematically in practice: above about 100 kg a patient is typically given one 100 g bag. | *Give one bag* on the obesity page: 100 g in the 120 kg woman (19.4 above her baseline) and in a 105 kg man (15.8). |
| The creatinine field is welcome. Renal function has little effect on the first peak and a large one on what follows, most of all with repeated doses; a sustained, severe hyperosmolality is the real problem, with the electrolyte disturbances that come with it. | *The first peak hardly notices* on the reduced-renal-function page (299.1 against 298.7; 3.7 against 2.2 left before the second dose), and the label's warnings on sustained hyperosmolarity and electrolytes in its Background. |
| No pharmacodynamic model of intracranial pressure is possible: the change depends entirely on the starting pressure, large when it is high, minimal when it is near normal, and it is seldom measured. | *Why no intracranial pressure is predicted* on the craniotomy page, with Ravussin 1988's two groups and its regression of the first change on the starting pressure. No ICP model remains the decision (*Not modelled*). |
| 320 mOsm/kg is seldom reached, except briefly with larger doses or very rapid administration; it does happen with repeated doses. | *Look for 320* and *When 320 is reached* on the craniotomy page, and the bolus page's doses that reach it (1.15 g/kg over 5 minutes, 1.7 over 15, 2.1 over 30, from a baseline of 290). With repeated doses and normal kidneys the model's mannitol alone does not reach it (peaks 18 above the baseline at 1 g/kg every 6 hours); the pages say that a measured osmolality gets there through slow clearance or a rising sodium, which the curve leaves out. |

**Of the nine questions above** his review answers 4 (in practice a fixed
bag above about 100 kg, not a rule by weight), 5 (the creatinine field and
its direction were welcomed), 6 (no ICP model is possible; a plasma
osmolality is what can be taught), 8 (320 as he sees it reached, with no
request that it be drawn as a limit) and 9 (15 minutes wanted, and 5 for
teaching). It does not address 2, 3 or 7. On 1, the size of the peak, the
published check below was added.

**A check against Kaneda's measured peaks** (read on the PDF, 2026-12-30;
`papers/digests/PMID_20051588.md`). The plasma mannitol as the 15-minute
infusion ended was 7.1 ± 1.1 mg/mL after 1 g/kg (n = 11) and 3.3 ± 0.7 mg/mL
after 0.5 g/kg (n = 6). For each dose group's mean patient (93 kg, 168 cm
and 56 years; 79 kg, 167 cm and 56 years) stanpumpR gives 8.1 mg/mL for a
woman and 6.7 for a man after 1 g/kg, and 3.7 and 3.1 after 0.5 g/kg.
Weighted as the groups were (9 women and 3 men; 7 and 3) that is 7.7 and
3.5 mg/mL, 9% and 7% above the measured means and within one standard
deviation of each. It is not an independent check of the kinetics, these
being the patients the model was fitted to; it checks that the fat-free-mass
scaling returns the cohort's own peaks at the cohort's size.

**After the first hour the measured osmolality runs above the curve.**
Rudehill's Table 3 (digest card `PMID_8431668.md`) has the osmolality 18
above its baseline at the end of the infusion, 10 at 45 and at 60 minutes,
9 at two hours, 4 at three and 10 at four, while the plasma mannitol falls
throughout, from 5.91 to 1.32 mg/mL. The model, for a 70 kg man, gives 14,
10, 8.5, 5.5, 4.4 and 3.7. The peak and the first hour agree as well as the
unknown weights of Rudehill's patients allow; from two hours on the measured
osmolality is held up by something that is not mannitol, the sodium
returning as the water mannitol drew out of cells is excreted. That is the
limit of one constant factor already stated in section 3, and it is why the
pages say the factor fits the first hour best. Whether the osmolality curve
should carry a factor that rises with time is an open decision, below.

**The three bolus papers, read in full** (2026-12-30). The bolus page was
first written from the abstracts of Coté 1979 and Ravussin 1986 and 1988,
and said so. Dr Shafer supplied the three PDFs the same day, and both pages
that cite them were rewritten from the full texts (Coté's as page images,
the scan having no text layer; the two Ravussin tables checked on the page
images against the text layer). Nothing the abstracts had supplied was
wrong. Three things they could not show changed what the pages say:

- **Coté's injections took seconds.** 0.125 g/kg at 0.016 g/kg a second
  before bypass (about 8 seconds), and 0.125 or 0.25 g/kg at 0.017, 0.014
  and 0.008 g/kg a second on bypass (7 to 31 seconds). The 23% fall in
  pressure was lowest at 50 ± 3 seconds and over at 83 ± 8 seconds. The
  scenario's bolus, 1 g/kg over 5 minutes, runs in at a fifth of that rate,
  and the page had let Coté's numbers stand for "given this fast" and "for
  some minutes". It now gives them as what an injection over seconds does,
  and gives Ravussin 1986 as the nearest measurement to the scenario: 1 g/kg
  over 4 minutes in three awake volunteers, mean pressure 111 to 99 mm Hg at
  the first measurement and 112 at the next, heart rate 63 to 93, central
  venous pressure 2 to 11 mm Hg. Under anesthesia (Ravussin 1988, 1 g/kg
  over 10 minutes) the pressure was 7% lower at two minutes, still lower at
  five and back at ten, with no change in heart rate, which the authors put
  down to anesthesia blunting the sympathetic response.
- **Ravussin 1986 is a measured osmolality after a bolus**, the one thing
  the model's 5-minute curve had nothing to be set against. Table 2: 299
  mOsm/kg before, then 335, 334, 325, 322, 319, 308, 308 and 309 at 1, 2, 3,
  5, 8, 15, 30 and 37 minutes (means of three men of 80, 75 and 80 kg; SD 1
  to 9), with the sodium 147, then 133, 128, 132, 131, 133, 137, 139, 140
  and the hematocrit 45, then 36, 32, 35, 36, 37, 38, 41, 43. For 1 g/kg
  over 4 minutes in a 78 kg, 40-year-old man of 176 cm (the heights are not
  given) the model peaks 29.5 above the baseline as the infusion ends, where
  36 was measured; at the paper's 5 and 8 minutes it gives 13 to 17 where 23
  and 20 were measured; from 15 minutes on the two agree within 3.5. So the
  model is low for the first ten minutes after a fast dose, by about a fifth
  at the peak, and right from a quarter of an hour. Coté points the same
  way: the zero-time intercept of the rise in osmolality was 20.1 mOsm/L
  after 0.125 g/kg before bypass (14, 21.1 and 22.7 in the bypass groups),
  where the model's mixing volume gives 9. This is what a mammillary model
  does with a fast input: its central volume is mixed at once, and the
  first minutes of a real injection are not. Ravussin sampled arterial
  blood, as Kaneda did; Coté does not say where his samples were drawn. The bolus page gives the table and says the peak is
  probably low; the model was not changed (*Open decisions*, below).
- **The paper's clock is stated two ways.** Ravussin 1986's Methods, and
  the footnotes of its Tables 3 to 5, set "Time 0" one minute after the
  START of the infusion; its abstract and its figures' axes say "after
  infusion". On the Methods' reading the first three samples of the 4-minute
  infusion in people were taken 2, 3 and 4 minutes into it, and the
  osmolality fell from 335 to 325 while mannitol was still running in, with
  the sodium and the hematocrit past their lowest a minute before the end;
  a steady infusion cannot do that. The 1988 paper describes the same delay
  in its dogs as being "to allow mixing of the mannitol with the blood
  volume", which also reads as a delay after the infusion. Claude's reading
  is that the clock ran from one minute after the infusion ended; the page
  does not choose, and gives the model on both clocks. The conclusion above
  holds on either.

Ravussin 1988's abstract as printed says the cerebrospinal fluid pressure
rose at once in the raised-pressure group; its text, its Table 2 and the
journal's correction (1989;70:662) all say it fell, which is what the pages
say. Its Figure 5 regresses the change in the first five minutes on the
starting pressure across all 49 patients (r = 0.79; the line crosses zero at
14.4 mm Hg), which the craniotomy page now quotes: it is the published form
of the reviewer's point that the response depends on where the pressure starts.
The pressure measured was the lumbar cerebrospinal fluid pressure, in
patients chosen to have no obstruction between the ventricles and the
lumbar cistern.

**The hover reads an osmolality to a tenth** (2026-12-30). The hover on a
drug's panel gives the concentration to two significant figures, which for
an osmolality is the nearest 10 mOsm/kg: the peak of the 5-minute dose, 316
on its page, read "320", the top of the band, and 296 and 304 both read
"300". Devin's browser check of the pull request's preview reported it. The
defect was older than the scenarios (it dates from mannitol's panel
becoming an osmolality) and mattered once a page said "316, below the
band's top" beside a hover that said 320. A panel that plots a serum
osmolality now reads four significant figures (`hoverConcentrationDigits()`
in `R/utils-time-display.R`, `HOVER_OSMOLALITY_DIGITS`); every other panel
keeps two, and so does the osmolality under normalization, where the number
is a per cent of the peak. The four is Claude's choice.

### Decided on 2026-12-26

Four questions were put to Dr Shafer on 2026-12-25 and 2026-12-26. He asked
for Claude's recommendations ("I welcome your recommendations for the 4
questions") and, given them, for the two model changes and the dose units to
be built ("Build both"):

1. **Raise CL1?** Yes, by anchoring it at Kaneda's own patients: *Whose
   clearance it is*, above.
2. **The renal slider moved only 80% of mannitol's clearance.** It moves all
   of it: *The renal share of the Physiology panel*, above.
3. **Intermittent dose units.** Built: *Dose units*, above.

### Open decisions

1. **The gap's three constants** (10, 5 and 6 mOsm/kg), above. Claude's
   recommendation of 2026-12-26 is to keep all three: the patient's own gap
   rests on three samples with the same formula, and the residual, the
   weakest of the three, errs on the cautious side if it is too large (the
   levels then move the estimate more slowly) and is scaled by the
   Within-patient variability slider. The 57 paired samples behind
   García-Morales' Figure 1, by patient, would measure the within-patient
   scatter directly. Dr Shafer has not said whether he accepts them.
2. **A factor that rises with time.** The osmolality is 0.555 times the
   plasma mannitol at every time. Measured osmolality stays higher than
   that from about two hours after a dose (*The expert review of
   2026-12-30*, above), so the tail of the osmolality curve is probably too low, while
   the mannitol under it is not. A factor that rises from 0.555 toward 1
   would need a source that measured mannitol, osmolality and sodium
   together for hours; Rudehill's Table 3 is one, in fifteen patients.
   Claude has not proposed a form, and nothing was changed.
3. **The first ten minutes after a fast dose.** The model's peak for a
   bolus is about a fifth below the one published measurement of one
   (Ravussin 1986, three men), and Coté's osmolality just after an injection
   over seconds is twice the model's (*The three bolus papers, read in
   full*, above). The model was fitted to 15-minute infusions sampled every
   5 minutes and says least about exactly this. The bolus page says the peak
   is probably low and by how much. Whether anything more is wanted (a
   front-end correction for fast doses, or only the caution) is Dr Shafer's
   to decide; three volunteers are a thin basis for a correction, and
   nothing was changed.
4. **The bolus as one dose only**, and **the default unit** (still g/hr,
   where the label's 30-minute dose may be the better default): both Claude's
   choices, in *Dose units*, above.
5. **The hover's figures.** Four significant figures for an osmolality
   (a tenth of a mOsm/kg), two for everything else: Claude's choice of
   2026-12-30, above. Whether other panels with a large baseline under a
   small change (an ACT in seconds) should read more than two was not
   looked at.
6. **Naming the reviewer.** The scenario pages do not attribute anything to
   the review, and since 2027-01-02 nothing in the repository attributes the
   review to anyone by name (Dr Shafer: the reviewer's name stays out until he
   has given permission).
   Whether the help should acknowledge the review is his and Dr Shafer's to
   decide. Citing published work is a different matter and is unchanged.

### Not modelled

- **A fitted renal covariate.** Kaneda's patients had normal renal function
  and the model has none; see *Renal function*, above, for the assumption
  stanpumpR adds.
- **Intracranial pressure.** No ICP model has been published that could be
  attached. Kobayashi 1994 related ICP reduction to the plasma-to-peripheral
  mannitol gradient, which is suggestive but was not fitted to a model.
- **Water and sodium.** Diuresis, the infused water, and the resulting changes
  in sodium are not modelled. Only their average net effect at the peak is
  captured, through φ.
- **Variability.** The curve is a typical-patient prediction.

---

## References

- Kaneda K et al. J Clin Pharmacol 2010;50(5):536–543. [PMID 20051588](https://pubmed.ncbi.nlm.nih.gov/20051588/) — the PK model.
- Rudehill A et al. J Neurosurg Anesthesiol 1993;5(1):4–12. [PMID 8431668](https://pubmed.ncbi.nlm.nih.gov/8431668/), [doi:10.1097/00008506-199301000-00002](https://doi.org/10.1097/00008506-199301000-00002) — the external check, and φ.
- Cloyd JC et al. J Pharmacol Exp Ther 1986;236(2):301–306. [PMID 3080582](https://pubmed.ncbi.nlm.nih.gov/3080582/) — mannitol and serum osmolality in four humans; elimination half-life 71 min.
- García-Morales EJ et al. Crit Care Med 2004;32:986–991. [PMID 15071390](https://pubmed.ncbi.nlm.nih.gov/15071390/), [doi:10.1097/01.ccm.0000120057.04528.60](https://doi.org/10.1097/01.ccm.0000120057.04528.60) — the osmolar gap against measured mannitol; its value before mannitol; trough, peak and one-hour gaps and osmolalities.
- Gondim FAA et al. J Neurosurg 2005;103:444–447. [PMID 16235675](https://pubmed.ncbi.nlm.nih.gov/16235675/), [doi:10.3171/jns.2005.103.3.0444](https://doi.org/10.3171/jns.2005.103.3.0444) — the gap before mannitol in 84 patients; gap-guided dosing in practice.
- Dorman HR et al. Medicine (Baltimore) 1990;69:153–159. [PMID 2111870](https://pubmed.ncbi.nlm.nih.gov/2111870/), [doi:10.1097/00005792-199005000-00003](https://doi.org/10.1097/00005792-199005000-00003) — mannitol-induced renal failure and its gaps; the proposal of a gap below 55.
- Coté CJ, Greenhow DE, Marshall BE. Anesthesiology 1979;50(1):30–35. [PMID 32802](https://pubmed.ncbi.nlm.nih.gov/32802/), [doi:10.1097/00000542-197901000-00007](https://doi.org/10.1097/00000542-197901000-00007) — transient hypotension after rapid 25% mannitol: pressure, resistance and output in patients, dose and rate in rabbits, hypertonic glucose against isotonic saline. Read in full, as page images, on the PDF Dr Shafer supplied on 2026-12-30.
- Ravussin P et al. J Neurosurg 1986;64(1):104–113. [PMID 3079823](https://pubmed.ncbi.nlm.nih.gov/3079823/), [doi:10.3171/jns.1986.64.1.0104](https://doi.org/10.3171/jns.1986.64.1.0104) — 1 g/kg over 4 minutes in three awake volunteers and 2 g/kg over 3 minutes in five dogs: cerebral blood volume, pressures, heart rate, and the osmolality, sodium and hematocrit to 37 minutes (Tables 1 and 2). Read in full on the PDF Dr Shafer supplied on 2026-12-30.
- Ravussin P et al. J Neurosurg 1988;69(6):869–876 (correction 1989;70:662). [PMID 3142971](https://pubmed.ncbi.nlm.nih.gov/3142971/), [doi:10.3171/jns.1988.69.6.0869](https://doi.org/10.3171/jns.1988.69.6.0869) — 1 g/kg over 10 minutes in 49 patients: the lumbar cerebrospinal fluid pressure falls when it was raised and rises briefly when it was normal (Table 2; Figure 5's regression on the starting pressure). Read in full on the PDF Dr Shafer supplied on 2026-12-30.
- Kobayashi et al. Acta Neurochir Suppl 1994;60:538–540. [PMID 7976642](https://pubmed.ncbi.nlm.nih.gov/7976642/), [doi:10.1007/978-3-7091-9334-1_148](https://doi.org/10.1007/978-3-7091-9334-1_148) — mannitol gradient and ICP.
