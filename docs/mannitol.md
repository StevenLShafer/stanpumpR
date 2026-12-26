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

Doses are entered as infusions only, in g/hr or g/kg/hr: mannitol is run in
over 15 to 60 minutes, never pushed, and the library offers no bolus unit for
it (a dose is a rate, stopped with a rate of zero). The shaded band is 300–320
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
the patient's Cockcroft-Gault creatinine clearance over the reference patient's
(70 kg, 35 years, male, creatinine 0.9 mg/dL: 113 mL/min):

```
CL1 = 0.07 L/min × CrCl / 113
```

CrCl is computed from the **Serum creatinine** field in the Patient Profile, or
from an assumed normal creatinine (0.9 mg/dL in men, 0.8 in women) when the field
is blank. A child's creatinine, entered or assumed, is read against the normal for
age and put on the adult scale (`R/renalFunction.R`), so a blank field gives a child
the adult value. Cockcroft-Gault carries body size, so this factor replaces the
fat-free-mass factor on CL1. It sees the pharmacokinetic weight with the switch
on and total weight with it off, as the other renal models do. The volumes and
the distribution clearances are unchanged.

This is an assumption layered on Kaneda, not part of it. As a check, the label
gives a half-life of up to 36 hours in renal impairment. A 70 kg, 50-year-old man
with a creatinine of 10 mg/dL gets CL1 = 0.005 L/min here, and a terminal
half-life of 52 hours, which is the same order. At normal creatinine the model is
unchanged for the reference patient. Clearance now falls with age, by about 14%
at 50 years compared with 35.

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
  the model, the fitted clearance factor after 4, 8 and 12 troughs is 0.63
  (5% to 95%: 0.45 to 0.87), 0.49 (0.38 to 0.65) and 0.46 (0.38 to 0.56). It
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
- **The clearance, which looks too low for such patients.** For their mean
  dose of 0.99 g/kg the model's steady-state trough in the reference man is
  5.3, 8.4 and 14.9 mmol/L at 8-, 6- and 4-hour intervals, where the 19
  lowest of their 57 measured concentrations average 4.2. Matching 4.2 needs
  a clearance of 79, 105 or 155 mL/min, against the model's 70 (the label:
  87 to 109; Rudehill: 87). The paper gives neither weights nor each
  patient's interval, so this is a range, and the model has not been changed.

### Open decisions

Each was put to Dr Shafer on 2026-12-25 or 2026-12-26 and is not yet
answered:

1. **Raise CL1?** The evidence just above, with the label's 87 to 109 mL/min
   and section 2's own remark that both of Kaneda's clearances leave a
   terminal half-life longer than other studies report.
2. **The renal slider moves only 80% of mannitol's clearance**
   (`inst/extdata/physiologyParameters.csv`, `fraction_renal` 0.8, from the
   label's "approximately 80% of an administered dose ... excreted in the
   urine in three hours"), while the Serum creatinine field moves all of it.
   At a tenth of normal renal function the slider gives a terminal half-life
   of 15 hours and the creatinine field 41; the label says about 36. The 0.8
   is a three-hour recovery, not a nonrenal route (the row's own note: "most
   of the remainder also leaves in the urine later"; Dorman 1990 quotes 90%
   in 24 hours from Dominguez 1947, which has not been read). Claude's
   recommendation is a renal fraction of 1.
3. **The gap's three constants** (10, 5 and 6 mOsm/kg), above.
4. **Intermittent dose units.** Mannitol is offered only as g/hr and g/kg/hr,
   so a dose is two rows. A unit such as "g/kg over 20 min", with a
   repetition, is what a schedule for it would need.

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
- Kobayashi et al. Acta Neurochir Suppl 1994;60:538–540. [PMID 7976642](https://pubmed.ncbi.nlm.nih.gov/7976642/), [doi:10.1007/978-3-7091-9334-1_148](https://doi.org/10.1007/978-3-7091-9334-1_148) — mannitol gradient and ICP.
