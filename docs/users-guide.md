# stanpumpR — User's Guide

**Draft.** Written from the code, 2026-09-05, and corrected in places on 2026-10-30. The in-app
Help tab is the maintained reference: where the two differ, the Help tab is right, and its drug
index lists every model (this guide's lists stop at the library of September 2026).

---

## What stanpumpR is

stanpumpR predicts drug concentrations. You describe a patient and a dosing
regimen, and it plots the plasma and effect-site concentrations those doses
would be expected to produce, using published pharmacokinetic models.

**stanpumpR does not control drug delivery.** It is a simulator, for teaching,
research, and thinking about patient care. Nothing it displays is a measurement.
Every curve is a model prediction for a typical patient with the covariates you
entered, and real patients vary substantially around those predictions.

---

## The 60-second tour

1. Open the app. Open a drug category (anesthesia drugs are under
   *Hypnotics and sedatives*, *Opioids* and *Neuromuscular blockade*), tick
   the drugs you want to display, and press **Start**. Nothing is ticked to
   begin with.
   A default patient and a dose table holding a zero dose of each are waiting.
2. In the **Doses** table, edit a row, or type another drug name — the cell
   autocompletes from the drug library.
3. Enter a **Time** and a **Dose**, and pick the **Units**.
4. Press **Apply Changes**.
5. The plot redraws with the predicted concentrations.

Everything else is refinement.

---

## Patient Profile

Left sidebar, first panel. These covariates drive the pharmacokinetic models, so
they change the predictions.

| Field | Units | Notes |
|---|---|---|
| Age | years or months | Toggle the unit beside the field |
| Weight | kg or lb | |
| Height | in or cm | |
| Sex | male / female | |
| Adjust weight to fat-free mass | checkbox | On by default. See below. |
| Baseline serum osmolality | mOsm/kg | Before mannitol; 280 by default. Read only by mannitol, which is plotted as the serum osmolality it produces. See [docs/mannitol.md](mannitol.md). |
| Opioid tolerance | none / mild / somewhat / highly tolerant | Multiplies the MEAC, shaded band and time-until-threshold level of every opioid with a MEAC (including a metabolite formed from codeine or tramadol) by 1, 1.5, 2 or 3 (`OPIOID_TOLERANCE_FACTORS`, applied in `recalculatePK()`); an opioid without a MEAC is unchanged. |

Only age, weight, height, sex and the fat-free-mass box are always shown; every
other field appears only while a drug that reads it is in the dose table
(`relevantFields()` in `R/patient-fields.R`).

**Adjust weight to fat-free mass.** Most of the drug models were reported for a
typical 70 kg adult and, if they scaled at all, scaled with total body weight.
Drug clearance tracks lean tissue, not fat, so with this box ticked stanpumpR
computes the patient's fat-free mass from weight, height, age and sex
(Al-Sallami et al. 2015) and scales each model's volumes by the ratio of that to
the fat-free mass of a 70 kg, 170 cm man, and its clearances by the same ratio to
the 0.75 power. The reference man is unchanged; a 70 kg woman or a 120 kg man is
not. Doses you type per kilogram are still converted with total body weight.
Propofol and remifentanil already carry fat-free mass inside their published
models and ignore the box. Untick it to see what total-body-weight scaling
predicts, or to reproduce a simulation made before this option existed. The
full account, with worked examples, is in
[docs/weight-adjustment.md](weight-adjustment.md).

**Serum creatinine** (mg/dL) is optional. The drugs with a renal covariate (the field's hover tip lists them)
use it to estimate renal function; left blank, they assume a normal creatinine for
the patient's age and sex (in a child, the median for age; see
`R/renalFunction.R` for how the adult equations read a child's creatinine). **Pregnant** (shown for a woman of 12 to 59 years)
applies the pharmacokinetic changes of late pregnancy to the drugs whose model applies a documented adjustment
(a measured ratio, or the 50% rise in filtration for a renal term), each from its own source (`inst/extdata/pregnancyRegistry.csv`; `docs/pregnancy.md`). A drug whose change is known only
in direction is recorded, not applied, and does not respond; the help's Pregnancy page lists every drug and why.

---

## The dose table

This is the main way you talk to the program. It sits to the right of the plot.

### Columns

- **Drug** — autocompletes, and only accepts names in the library. Type a few
  letters and press Enter.
- **Time** — see *Entering times* below.
- **Dose** — a number.
- **Units** — a dropdown whose contents depend on the drug in that row. Propofol
  offers `mg`, `mg/kg`, `mcg/kg/min`, `mg/kg/hr`; remifentanil defaults to
  `mcg/kg/min`. Choosing a per-minute or per-hour unit makes the row an
  **infusion**; a mass unit makes it a **bolus**. For the drugs that support it,
  `Plasma target` and `Effect site target` make the row a **target**: the dose
  is then the concentration you want, and the program works out the infusion
  (see *Target-controlled infusion*).

An infusion runs from its time until the next row for that same drug changes it,
or until the end of the simulation. To stop an infusion, add a row for the same
drug at the stop time with a dose of zero.

### Entering times

Times are in the **Time units** chosen in the Time panel of the left sidebar (see *Time
display*), and the field is forgiving:

- `12` — twelve of the unit: twelve minutes, or twelve days
- `1.5` — one and a half of the unit
- `1:30` — with *Actual time*, the clock time 01:30 (with *Elapsed time* the
  table takes numbers only; an `H:MM` pasted in is read as hours and minutes)
- `130` — 130 of the unit, not 1:30

Minutes above 59 roll over, so `0:80` becomes `01:20`. A blank time or dose
in a new row becomes zero; emptying a filled cell is refused (enter `0` for no
dose). An entry that is not one plain number (or, for a time, `H:MM`) is not
guessed at: `-5`, `.`, `5 mg`, `1.2.3` or `8;30` is refused with a message, and
the cell keeps its previous value (an empty cell stays empty, and the row is
ignored until it is corrected). Scientific notation is read (`1e3` is 1000).

### Applying changes

Edits go into a **draft**. Nothing recalculates until you press **Apply
Changes**. This is deliberate: it lets you make several related edits and
simulate them together rather than watching the plot flicker through
half-finished states.

- **Apply Changes** commits the draft and redraws.
- **Undo** / **Redo** step through your edit history.

The one exception is clicking on the plot to add a dose, which applies
immediately — see below.

### Adding and removing rows

Right-click in the table for the row context menu (insert above, insert below,
remove row). Column editing is deliberately disabled.

---

## Reading the plot

### Plasma and effect site

Each drug can be drawn as up to two lines:

- **Plasma** concentration — generic shorthand for whatever specimen and
  analyte the drug's source model was fitted to (it can be arterial or venous
  blood, serum, total or free drug, or for a few drugs a *change* from
  baseline rather than a concentration at all — see the drug's own Help page).
- **Effect site** concentration — the concentration at the site of drug action,
  which lags plasma, for a drug whose model has one. Not every drug has an
  effect site (a drug with no validated human equilibration rate, such as
  amiodarone, plots plasma/serum only). Where it exists, this is usually what
  you care about clinically, and it is why the effect-site line is drawn solid
  by default while the plasma line is hidden.

Both are configurable under **Graph Options → Plasma line / Effect site line**,
including turning either off.

### The shaded band

**Graph Options → Show typical** controls a shaded reference band behind each drug:

- **Range** — the band for that drug, from the `Lower` and
  `Upper` values in the drug library.
- **Mid** — a narrow band at the typical concentration, ±5%.
- **&lt;none&gt;** — no band.

The band is a rough orientation, not a target, and its basis varies by drug:
most drugs carry a published therapeutic reference range (stated with its
analyte, matrix and sampling time on the drug's own page), but some carry a
different kind of reference instead — an effect-site target, an MEAC
multiple, an antibiotic's expected MBC band, or, where no validated window
exists, an illustrative band built from simulated doses rather than a
clinical treatment range. Check the drug's Help page before treating the
band as a validated therapeutic window. It comes from the drug library
and you can edit it (see *Drug Library*).

### Interacting with the plot

- **Hover** over any curve for the precise concentration at that moment: Ce for a
  drug with an effect site, Cp for one without. The time is shown in the chosen
  time units, or as a time of day under Actual time.
- **Click** to add a dose of that drug at that time. This bypasses the draft and
  applies immediately.
- **Double-click** on a drug's curve to edit or delete that drug's doses.

---

## Graph Options

| Option | What it does |
|---|---|
| Show typical | The shaded band, above |
| Normalize to | Rescale every curve to its own peak plasma or peak effect-site value, so drugs on wildly different scales can be compared in shape |
| Plasma line / Effect site line | Line style, including none |
| Y axis height | Plot height in pixels |
| Time until threshold | Draws, for each drug, how long until it falls to its recovery threshold (`endCe` in the library). Only available when normalization is off |
| Log Y axis | Log-scale the concentration axis. Unavailable when Time until threshold, Events, or Interaction are showing, because those panels do not have a meaningful log form |
| Minto / Schnider | Also run the Schnider (1998) propofol and Minto (1997) remifentanil models, the models most TCI pumps use, beside the library's Eleveld models: a second line in each drug's panel, and under TCI a second pump in the rate panel. Time until threshold stays on the Eleveld model. Shown only while propofol or remifentanil is in the dose table |

---

## Additional plots

Checkboxes at the foot of Graph Options that add panels beneath the
concentration plot. MEAC is offered only while an opioid is in the dose table,
Interaction only while propofol and an opioid are.

### MEAC

Plots concentration as a multiple of the drug's **Minimum Effective Analgesic
Concentration**, so several opioids can be compared on one axis of clinical
effect rather than mass.

### Interaction

Models the synergy between propofol and opioid — the probability of no response
to laryngoscopy, using the Bouillon (*Anesthesiology* 2004;100:1360) response
surface. Opioids are converted to remifentanil equivalents first. This is the
panel that shows why a modest opioid dose lets you use much less propofol.

### Events

Draws clinical events on the time axis. The event list includes Induction,
Intubation, Extubation, Emergence, CPB Start/End with temperatures, Clamp
On/Off, Tourniquet On/Off, and Other.

---

## Target-controlled infusion

A target-controlled infusion (TCI) pump holds a concentration rather than a
rate: you set the concentration you want in the plasma or at the site of drug
effect, and the pump's pharmacokinetic model computes the infusion needed to
reach it quickly and then hold it. stanpumpR simulates such a pump for
propofol, remifentanil, alfentanil, sufentanil, fentanyl, lidocaine,
hydromorphone, oxycodone, etomidate and ketamine.

Enter a row for the drug with units `Plasma target` or `Effect site target`.
The dose is the target concentration, in the drug's concentration units per
ml (mcg/ml for propofol, ng/ml for the opioids). From that time the controller
takes over:

- **Reaching the target.** With the plasma targeted, the pump gives the bolus
  that fills the central compartment and then the infusion that holds it.
  With the effect site targeted, it gives the larger bolus that makes the
  effect-site concentration *peak* exactly at the target, with no overshoot.
  The plasma concentration overshoots, falls while the effect site rises, and
  the two meet at the target at the time of peak effect. After that, holding
  the plasma at the target holds the effect site there too, so that is what
  the controller does. The method is Shafer and Gregg, *J Pharmacokinet
  Biopharm* 1992;20:147, as implemented in the original STANPUMP.
- **The bolus is a rapid infusion** over the pump's update interval (10 seconds at the start of a target, lengthening while a plasma hold is steady; see below).
  On the rate panel it is written as a number rather than drawn, since its
  rate would flatten the rest of the panel to zero.
- **Changing the target.** A higher target gives another, smaller loading dose.
  A lower target turns the pump off until the concentration has fallen to the
  new target, then resumes.
- **A target of 0 stops the TCI infusion.**
- **Boluses are allowed** during a TCI infusion. The concentration rises, and
  the controller gives no more drug until it is back at the target.
- **Manual infusions are not.** Setting a target zeroes any infusion that is
  running for that drug, and entering an infusion row stops the TCI infusion:
  the two cannot run together.

A **TCI rate panel** appears directly below the drug's own concentration panel for each drug under
TCI, in mg/kg/min or mcg/kg/min. Hover over it for the rate at any moment. The
controller re-decides the rate every 10 seconds right after a target changes
or a bolus is given, then lengthens that interval, up to a bounded maximum,
once an effect-site target has settled into a steady plasma-hold rate,
resetting back to 10 seconds on the next target or bolus change. Either way
there are too many rows to keep in the dose table, where they would make it
unusable; they are merged back in when a slide is emailed, so the Excel dose
table lists the pump's complete programme.

Two things the simulated pump does not model. It does not know about oral,
intramuscular or intranasal doses of the same drug, which it treats, like a
real pump would, as an unexpected addition. And it has no upper limit on its
rate, so the loading dose is always delivered within one interval.

**A second pump on the Minto or Schnider model.** Most commercial pumps run
Schnider's propofol model and Minto's remifentanil model rather than the
Eleveld models the library uses. With **Graph Options → Minto / Schnider**
ticked, each propofol or remifentanil target is also run by a pump on that
model: its rates are a second line in the TCI rate panel, its loading dose is
written below the first pump's and named for the model, and the concentrations
it predicts are a second line in the concentration panel. Each pump hits its
own target; the models disagree about how much drug that takes. The same box
draws the second model as a second line under ordinary bolus and infusion
dosing. The time until threshold is always the Eleveld model's.

---

## Suggest Dosing

The **Suggest Dosing** button is the older way to work backwards from a
concentration: you say what effect-site concentration you want and when, and
it searches for doses that get you there. For the drugs that offer target
units, a TCI target row gives a better answer, faster.

Enter time and target concentration pairs, choose the drug, and confirm. Only
drugs with an effect site and intravenous bolus and infusion units are listed.
The regimen ends with an infusion rate of zero at the end time.

A target may fall. The regimen then turns the rate down or off at that time,
waits for the concentration to come down with it, and sets a rate to hold the
lower target. Falling cannot be hurried by dosing, only by waiting, so the
concentration takes as long to come down as the drug takes. Until 7 December
2026 a falling target was silently raised to the value before it.

Two limitations, both stated in the dialog:

- **A falling target is held less tightly** than a rising or steady one.
  Across six cases measured in the reference patient it was held to within
  3 to 19% once the concentration had reached it, against about 5% for a
  rising or steady target, which can be overshot by up to 10% soon after the
  first bolus (rechecked December 2026 for fentanyl, sufentanil and
  propofol, after Devin's audit for Charles Minto). Two rate changes per interval cannot follow a fall
  as closely as continuous adjustment can. Those figures are what was
  measured, not a bound the search enforces, and another patient or another
  set of targets can do better or worse.
- Doses are found by non-linear regression, so it takes a moment. The result is
  good but not provably optimal.

---

## Drug Library and Drug Thresholds

**Drug Library** opens the table behind every drug: colours, units, the
therapeutic range that draws the shaded band, MEAC, and the recovery threshold.
Editing here changes how the current session behaves.

**Drug Thresholds** edits the recovery thresholds alone — the `endCe` values that
*Time until threshold* counts down to.

The library ships with the anaesthetic drugs (propofol, remifentanil, fentanyl,
alfentanil, sufentanil, morphine, pethidine, hydromorphone, methadone, ketamine,
dexmedetomidine, midazolam, etomidate, lidocaine, rocuronium, oxytocin,
oxycodone, oliceridine, remimazolam, codeine, hydrocodone, oxymorphone,
tramadol), six sedatives besides midazolam and remimazolam (diazepam and
lorazepam, intravenous, oral and intramuscular; alprazolam, clonazepam,
zolpidem and temazepam, oral), nine non-opioid analgesics (acetaminophen,
ibuprofen, diclofenac, ketorolac and meloxicam, intravenous and oral; naproxen,
celecoxib, gabapentin and pregabalin, oral), the reversal agents
(naloxone, sugammadex, neostigmine,
glycopyrrolate), seven antibiotics (cefazolin, clindamycin, cefalexin,
ceftriaxone, vancomycin, metronidazole, gentamicin), five corticosteroids
(hydrocortisone, methylprednisolone, dexamethasone, prednisolone, prednisone),
nine antidepressants (escitalopram, citalopram, sertraline, paroxetine,
fluoxetine, venlafaxine, duloxetine, mirtazapine and bupropion, oral, with the
active metabolites **norfluoxetine**, **desvenlafaxine** and
**hydroxybupropion**; fluoxetine's model is
valid only for the steady-state trough; see the help page *Antidepressant models and their
limits*), and amiodarone in two entries: **amiodarone** for long-term oral therapy (dosed
in mg/day PO, best viewed with *Time units* set to days or weeks), with its
active metabolite **desethylamiodarone**, and **amiodaroneIV** for the first one
to three days of intravenous therapy. The two amiodarone entries are separate
models and their concentrations do not add.

Three things to know about the antibiotics and steroids:

- **Enter the creatinine.** Several of these models (cefazolin, vancomycin,
  gentamicin, sugammadex), and many others in the library (the field's hover tip
  lists them), carry a creatinine-clearance or eGFR
  covariate, computed from the **Serum creatinine** field. Left blank, it is an
  assumed normal creatinine (0.9 mg/dL in men, 0.8 in women, and the normal for
  age in children): the decline of
  renal function with age is represented, renal impairment is not, and a patient
  with a raised creatinine will clear these drugs more slowly than the plot
  shows.
- **Some rows are not total concentration.** Cefazolin plots **unbound**
  cefazolin (the source model is written on free drug, and free time above MIC
  is the target). Prednisolone plots **free** prednisolone, and prednisone's own
  row is total prednisone with its prednisolone appearing on the prednisolone
  row. Hydrocortisone plots the **increment in total cortisol above baseline**
  from a linearised form of its source model, which is reasonable for stress
  doses and understates the tail at replacement doses. Each drug's reference
  text says what is plotted.
- **No effect site.** The antibiotics and steroids have no meaningful
  equilibration delay for the engine to model (the steroid effect is genomic
  and takes hours), so they are plotted as plasma only, like codeine.

---

## Pharmacokinetic models and their sources

Every drug in stanpumpR is a published pharmacokinetic model, and which model was
chosen matters as much as the dose you typed. Propofol from Eleveld behaves
differently from propofol from Marsh or Schnider. The table below records the
model actually implemented for each drug.

Each entry is the `reference` field returned by that drug's model function in
`R/drugs_<name>.R`, so this table describes what the program computes rather than
what the literature offers.

| Drug | Model source |
|---|---|
| Propofol | Eleveld DJ et al., *Br J Anaesth* 2018;120(5):942–959. [PMID 29661412](https://pubmed.ncbi.nlm.nih.gov/29661412/). With *Minto / Schnider* ticked, also Schnider TW et al., *Anesthesiology* 1998;88(5):1170–1182. [PMID 9605675](https://pubmed.ncbi.nlm.nih.gov/9605675/) |
| Remifentanil | Eleveld DJ et al., *Anesthesiology* 2017;126(6):1005–1018. [PMID 28509794](https://pubmed.ncbi.nlm.nih.gov/28509794/), **except** adults (age 18+) at BMI 30 and above, who get Kim TK et al., *Anesthesiology* 2017;126(6):1019–1032. [PMID 28509796](https://pubmed.ncbi.nlm.nih.gov/28509796/) instead — Kim was fitted only in adults, so a child stays on Eleveld regardless of BMI, and a patient for whom Kim's equations give a non-positive volume or clearance also falls back to Eleveld. With *Minto / Schnider* ticked, also Minto CF et al., *Anesthesiology* 1997;86:10–23. [PMID 9009935](https://pubmed.ncbi.nlm.nih.gov/9009935/) |
| Fentanyl | Bae J et al., *Br J Anaesth* 2020;125:976-985. [DOI 10.1016/j.bja.2020.06.066](https://doi.org/10.1016/j.bja.2020.06.066) (the five classic data sets refitted with 30 new patients; volumes and clearances on their own weight exponents) |
| Alfentanil | Scott JC, Stanski DR. *J Pharmacol Exp Ther* 1987;240(1):159–166. [PMID 3100765](https://pubmed.ncbi.nlm.nih.gov/3100765/), the parameter set as printed in Shafer SL, Varvel JR, *Anesthesiology* 1991;74:53–63, Table 1 |
| Sufentanil | Gepts E et al., *Anesthesiology* 1995;83(6):1194–1204. [PMID 8533912](https://pubmed.ncbi.nlm.nih.gov/8533912/) |
| Morphine | Lötsch J et al., *Clin Pharmacol Ther* 2002;72(2):151–162. [PMID 12189362](https://pubmed.ncbi.nlm.nih.gov/12189362/) |
| Pethidine (meperidine) | Björkman S, *J Pharmacokinet Pharmacodyn* 2003;30(4):285–307. [PMID 14650375](https://pubmed.ncbi.nlm.nih.gov/14650375/) |
| Hydromorphone | Drover DR et al., *Anesthesiology* 2002;97(4):827–836. [PMID 12357147](https://pubmed.ncbi.nlm.nih.gov/12357147/) |
| Methadone | Henthorn TK, Kharasch ED, *Clin Pharmacol Ther* 2026;119(3):739–750. [doi:10.1002/cpt.70147](https://doi.org/10.1002/cpt.70147). The **CYP 2B6** field scales each enantiomer's non-renal clearance, from Kharasch ED et al., *Anesthesiology* 2015;123(5):1142–1153. [PMID 26389554](https://pubmed.ncbi.nlm.nih.gov/26389554/) |
| Ketamine | Ihmsen H et al., *Clin Pharmacol Ther* 2001;70(5):431–438. [PMID 11719729](https://pubmed.ncbi.nlm.nih.gov/11719729/) |
| Dexmedetomidine | Above 1 yr: Morse JD, Cortinez LI, Anderson BJ, *J Clin Med* 2020;9(11):3480. [doi:10.3390/jcm9113480](https://doi.org/10.3390/jcm9113480)<br>Age ≤ 1 yr: Zuppa AF et al., *Br J Anaesth* 2019;123(6):839–852. [PMID 31623840](https://pubmed.ncbi.nlm.nih.gov/31623840/) |
| Midazolam | Zomorodi K et al., *Anesthesiology* 1998;89(6):1418–1429, Table 3. [PMID 9856717](https://pubmed.ncbi.nlm.nih.gov/9856717/) Kinetics fitted to the data of Bührer M et al., *Clin Pharmacol Ther* 1990;48(5):544–554. [PMID 2225713](https://pubmed.ncbi.nlm.nih.gov/2225713/) Time to peak effect from Bührer M et al., *Clin Pharmacol Ther* 1990;48(5):555–567. [PMID 2225714](https://pubmed.ncbi.nlm.nih.gov/2225714/) |
| Etomidate | Arden JR et al., *Anesthesiology* 1986;65(1):19–27. [PMID 3729056](https://pubmed.ncbi.nlm.nih.gov/3729056/) |
| Lidocaine | Schnider TW et al., *Anesthesiology* 1996;84(5):1043–1050. [PMID 8623997](https://pubmed.ncbi.nlm.nih.gov/8623997/) |
| Rocuronium | Kleijn HJ et al., *Br J Clin Pharmacol* 2011;72:415–433. [DOI 10.1111/j.1365-2125.2011.04000.x](https://doi.org/10.1111/j.1365-2125.2011.04000.x) (the rocuronium arm of the sugammadex fit, without sugammadex); time to peak effect from Cortínez LI et al., *Br J Anaesth* 2007;99:679–685 |
| Vecuronium | Vega-Villa KR et al., *Br J Anaesth* 2014;112(2):304–310. [PMID 24067332](https://pubmed.ncbi.nlm.nih.gov/24067332/) (non-burn reference); effect site and potency from Rupp SM, Fisher DM et al., *Anesthesiology* 1987;67(1):45–49. [PMID 2886080](https://pubmed.ncbi.nlm.nih.gov/2886080/) |
| Cisatracurium | Sorooshian SS et al., *Anesthesiology* 1996;84(5):1083–1091. [PMID 8624002](https://pubmed.ncbi.nlm.nih.gov/8624002/) |
| Acetaminophen | Morse JD et al., *Eur J Drug Metab Pharmacokinet* 2022;47:497–507. [DOI 10.1007/s13318-022-00766-9](https://doi.org/10.1007/s13318-022-00766-9) (intravenous and fasted tablet; clearance on normal fat mass). ke0 from Anderson BJ et al., *Eur J Clin Pharmacol* 2001;57:559–569. [DOI 10.1007/s002280100367](https://doi.org/10.1007/s002280100367) |
| Naloxone | Dowling J et al., *Ther Drug Monit* 2008;30:490–496. [DOI 10.1097/FTD.0b013e3181816214](https://doi.org/10.1097/FTD.0b013e3181816214) (intravenous; clearance on lean body weight). Nasal spray derived from Laffont CM et al., *Front Psychiatry* 2024;15:1399803; k<sub>e0</sub> from Yassen A et al., *Clin Pharmacokinet* 2007;46:965–980 |
| Oxytocin | Shafer SL et al., *Br J Anaesth* 2025;134(5):1513–1522. [DOI 10.1016/j.bja.2024.12.046](https://doi.org/10.1016/j.bja.2024.12.046) (intravenous, Model D: weight and age)<br>Rat model (weight of 1 kg or less): Tanaka A et al., *Mol Pharm* 2018;15(3):1105–1111. [PMID 29338251](https://pubmed.ncbi.nlm.nih.gov/29338251/) |
| Oxycodone | Pöyhiä R et al., *Br J Clin Pharmacol* 1991;32:516–518; Kirvelä M et al., *J Clin Anesth* 1996;8:13–18; Liukas A et al., *Drugs Aging* 2011;28:41–50 (pooled intravenous disposition; age and renal function on clearance); Lalovic B et al., *Clin Pharmacol Ther* 2006;79:461–479 (oral absorption, k<sub>e0</sub>); Balyan R et al., *Pharmacogenomics* 2017;18:337–348 (CYP2D6) |
| Oliceridine | Dahan A et al., *Anesthesiology* 2020;133(3):559–568. [PMID 32788558](https://pubmed.ncbi.nlm.nih.gov/32788558/) |
| Remimazolam | Eleveld DJ et al., *Br J Anaesth* 2025;135(1):206–217. [PMID 40312166](https://pubmed.ncbi.nlm.nih.gov/40312166/) |
| Sugammadex | Kleijn HJ et al., *Br J Clin Pharmacol* 2011;72:415–433. [DOI 10.1111/j.1365-2125.2011.04000.x](https://doi.org/10.1111/j.1365-2125.2011.04000.x) (total sugammadex; rocuronium binding not modelled) |
| Neostigmine | Heier T et al., *Anesthesiology* 2002;97:90–95. [DOI 10.1097/00000542-200207000-00013](https://doi.org/10.1097/00000542-200207000-00013) — three-compartment population model (Table 3) and time to peak effect. Calvey 1979's patient 1 until October 2026 |
| Glycopyrrolate | Bartels C et al., *Br J Clin Pharmacol* 2013;76:868–879. [DOI 10.1111/bcp.12118](https://doi.org/10.1111/bcp.12118) (active cation; bromide-labelled dose) |
| Cefazolin | Komatsu T et al., *Antimicrob Agents Chemother* 2024;68:e00267-24. [DOI 10.1128/aac.00267-24](https://doi.org/10.1128/aac.00267-24) (**unbound** cefazolin) |
| Clindamycin | Bouazza N et al., *Br J Clin Pharmacol* 2012;74:971–977. [DOI 10.1111/j.1365-2125.2012.04292.x](https://doi.org/10.1111/j.1365-2125.2012.04292.x) (final table; IV and oral) |
| Cefalexin | Haynes AS et al., *Antimicrob Agents Chemother* 2024;68:e00182-24. [DOI 10.1128/aac.00182-24](https://doi.org/10.1128/aac.00182-24) (oral only, apparent parameters, **fitted in children**) |
| Ceftriaxone | Sanz-Codina M et al., *J Antimicrob Chemother* 2023;78:380–388. [DOI 10.1093/jac/dkac400](https://doi.org/10.1093/jac/dkac400) (total; six healthy men) |
| Vancomycin | Thomson AH et al., *J Antimicrob Chemother* 2009;63:1050–1057. [DOI 10.1093/jac/dkp085](https://doi.org/10.1093/jac/dkp085) |
| Metronidazole | da Silva Neto MJJ et al., *J Antimicrob Chemother* 2021;76:3212–3219. [DOI 10.1093/jac/dkab337](https://doi.org/10.1093/jac/dkab337) (IV; oral F 0.841 from Bergan 1984, absorption from an experimental tablet) |
| Gentamicin | Smit C et al., *J Antimicrob Chemother* 2020;75:3286–3292. [DOI 10.1093/jac/dkaa312](https://doi.org/10.1093/jac/dkaa312) (not in ICU) |
| Hydrocortisone | Bindellini D et al., *J Pharmacokinet Pharmacodyn* 2024;51:809–824. [DOI 10.1007/s10928-024-09934-7](https://doi.org/10.1007/s10928-024-09934-7) — **linearised** in the CBG-saturated regime; oral F 0.88 from Johnson 2018 |
| Methylprednisolone | Hong Y et al., *Pharm Res* 2007;24:1088–1097. [DOI 10.1007/s11095-006-9232-x](https://doi.org/10.1007/s11095-006-9232-x) (IV); oral F 0.82 from Al-Habet and Rogers 1989; oral absorption constant provisional |
| Dexamethasone | Hong Y et al., *Pharm Res* 2007;24:1088–1097 (IV, phosphate-labelled dose); oral F 0.81 from Spoorenberg 2014; oral and IM absorption from Krzyzanski 2021 |
| Prednisolone | Xu J, Winkler J, Derendorf H. *J Pharmacokinet Pharmacodyn* 2007;34:355–372. [DOI 10.1007/s10928-007-9050-8](https://doi.org/10.1007/s10928-007-9050-8) (reversible pair reduced to its exact mammillary equivalent; **free** prednisolone) |
| Prednisone | Xu J, Winkler J, Derendorf H, as above (oral prodrug; total prednisone, with prednisolone on the prednisolone row) |
| Mannitol | Kaneda K et al., *J Clin Pharmacol* 2010;50(5):536–543. [PMID 20051588](https://pubmed.ncbi.nlm.nih.gov/20051588/)<br>Osmolality: Rudehill A et al., *J Neurosurg Anesthesiol* 1993;5(1):4–12. [PMID 8431668](https://pubmed.ncbi.nlm.nih.gov/8431668/). See [docs/mannitol.md](mannitol.md). |
| Calcium | Ansari JR et al., *Anesthesiology* 2025;142:121–131. [DOI 10.1097/ALN.0000000000005248](https://doi.org/10.1097/ALN.0000000000005248) (parturients at cesarean delivery; plotted as the change in ionized calcium, mmol/L; offered to every patient as an extrapolation; one drug for calcium chloride and calcium gluconate, the units naming the salt, gluconate through the fitted dose ratio of 3.11 g per gram of calcium chloride) |
| Amiodarone | Pollak PT, Bouillon T, Shafer SL. *Clin Pharmacol Ther* 2000;67:642–652. [PMID 10872646](https://pubmed.ncbi.nlm.nih.gov/10872646/) (long-term oral; apparent parameters, constant daily input) |
| Desethylamiodarone | Pollak PT, Bouillon T, Shafer SL, as above (formed from all amiodarone cleared, mass basis; not dosed directly) |
| Amiodarone IV | Korth-Bradley JM et al. *J Clin Pharmacol* 1996;36:715–719. [PMID 8877675](https://pubmed.ncbi.nlm.nih.gov/8877675/) (acute intravenous therapy, first one to three days; no metabolite) |
| Gabapentin | Tran P et al., *J Pharmacokinet Pharmacodyn* 2017;44:567–579. [DOI 10.1007/s10928-017-9549-6](https://doi.org/10.1007/s10928-017-9549-6) (oral only; clearance proportional to creatinine clearance and the disposition re-anchored to the intravenous volume; saturable absorption applied dose by dose) |
| Pregabalin | Chan PLS et al., *Clin Pharmacol Ther* 2021;110:132–140. [DOI 10.1002/cpt.2132](https://doi.org/10.1002/cpt.2132) (oral only, apparent parameters); time to peak effect from van Esdonk MJ et al., *CPT Pharmacometrics Syst Pharmacol* 2018;7:573–580. [DOI 10.1002/psp4.12318](https://doi.org/10.1002/psp4.12318) |

### Reading these honestly

**A citation is the disposition model, not a guarantee of fit.** Each of these
papers fitted a particular population — often healthy volunteers or elective
surgical patients of a particular age and size. The model is extrapolated
whenever your patient sits outside that population, and the plot gives no visual
hint when that is happening.

**Most models are scaled to fat-free mass, not used exactly as published.** Unless
the *Adjust weight to fat-free mass* box is unticked, every model in the table
except propofol and remifentanil has its volumes and clearances scaled
to the patient's fat-free mass. A model published with no size covariate is
anchored at its source's typical patient, who receives the published values
(`docs/weight-adjustment.md`, *Anchoring at the source's cohort*); one whose
source has no usable demographics keeps the 70 kg, 170 cm reference man. Oxytocin is an exception:
its published parameters are for 80 kg and 33 years, so its volumes and
clearances scale from 80 kg and its clearance also changes with age.
Acetaminophen's clearance is
an exception: it keeps Morse's own normal-fat-mass covariate whichever way the
box is set, and her standard man is 70 kg and 176 cm, so the 70 kg, 170 cm man
receives 23.9 L/h rather than the published 24.0. Its volumes and
intercompartmental clearance follow the rule above. See
[docs/weight-adjustment.md](weight-adjustment.md).

**Where a drug has two models**, stanpumpR picks between them on a covariate —
dexmedetomidine switches to the infant model at age ≤ 1 year, for example — so
the reference that applies depends on the patient you entered.

**The effect-site rate constant often comes from a different source than the
disposition model.** Where the two differ, that is noted on the drug's help page
(the drug's own generated help page), which also carries each drug's modelled time to peak
effect and its covariate scaling.

### Inhaled agents

The gas model parameters are GasMan's, taken from `gasman.ini`, and are recorded
with their provenance — including which of them have *no* established provenance
— in `R/gasProperties.R` and `inst/validation/VALIDATION.md`. Nitrogen's MAC in
particular is carried at GasMan's value while being known to be wrong by a
factor of about 55; it is not used in any calculation.

---

## Inhaled anaesthetics

Seven further entries appear in the
drug list and behave like any other row in the dose table:

| Entry | Units | Meaning |
|---|---|---|
| air, oxygen, nitrousOxide | L/min | Fresh gas flows |
| sevoflurane, isoflurane, desflurane | % | Vaporiser settings |
| ventilation | L/min | Minute ventilation |

Set the flows, the vaporiser, and the ventilation, and the program simulates
alveolar and brain tensions for each agent, plus a **MAC equivalents** panel.
Nitrogen is carried implicitly and washes out; you do not enter it.

Two meanings of "MAC" are kept apart. *MAC* is a property of an agent: the
alveolar concentration at which half of patients do not move to incision, 1.8%
for sevoflurane at age 40 (Mapleson 1996; GasMan and the US label give 2.1%), lower in the old and higher in the young. It does
not change during an anaesthetic. What changes is the patient's alveolar
concentration *as a multiple of that MAC* — the MAC equivalents panel, summed
over the potent agents present. "1 MAC of sevoflurane" means an alveolar
concentration of one MAC equivalent.

The engine reproduces the GasMan model, including the concentration and second
gas effect — nitrous oxide taken up in bulk concentrates whatever else is in the
alveolus, so sevoflurane rises faster in its presence. It has been validated
against GasMan itself across five scenarios; see `inst/validation/VALIDATION.md`
for the record.

Cardiac output starts at GasMan's default, 5 L/min at 70 kg scaled by
(weight / 70)^0.75, and the Physiology panel's **Cardiac output** slider
multiplies it; **Body temperature**, **Altitude** and **Endobronchial
intubation** act on the inhaled agents too (`inst/app-help/models/physiology.md`).

Ventilation is **minute ventilation**. Thirty percent of it is taken to be dead
space, so the alveolar ventilation, which is what exchanges gas, is 70% of what
you enter.

Ventilation must be greater than zero whenever a gas is being given. If you
enter a gas without a ventilation row, one is added for you: 6.2 L/min at 70 kg,
in proportion to weight, in the unit `L/min (FGC)` (a ventilator with fresh gas
compensation, which delivers what is set; choose `L/min` for one without),
with air at the same rate unless a fresh gas is already flowing. Together they hold the arterial carbon dioxide at 40 mmHg. Entering
nitrous oxide also adds an oxygen row, starting at 21% of the fresh gas. Gas
flows and ventilation are rounded to the nearest 0.1 L/min.

### Opioids and MAC

Opioids lower MAC. Under **Graph Options**, ticking *Include opioid - MAC
interaction* reports MAC equivalents relative to the opioid-reduced MAC, so
the same end-tidal concentration reads as more MAC equivalents when an opioid
is on board. The gas concentrations themselves do not change.

The opioids are combined by adding their effect-site concentrations, each as a
multiple of that opioid's MEAC: U = sum of Ce / MEAC. This is the total shown in
the % MEAC plot. The fractional reduction in MAC is then

    R = Emax x U^gamma / (U50^gamma + U^gamma)

and the MAC equivalents are divided by (1 - R). Nitrous oxide is already part
of the MAC equivalents, so it is included.

**This is an approximate model.** The published studies of opioid MAC reduction
do not agree well with one another. The parameters in use (Emax 0.9, U50 1.76,
gamma 1) are a rough fit to nine published points: they give a 50% reduction in
MAC at about 2.2 times MEAC and a ceiling of 90%, and they fall short of the
published reductions at low opioid levels. They are expected to be replaced.
The comparison with the published points is in the header of
`R/opioidMacInteraction.R`.

### Time until threshold, for the inhaled agents

*Time until threshold* (Graph Options) works for the inhaled agents and for MAC
equivalents as it does for the intravenous drugs: at every moment, how long until the
concentration would fall to the threshold if the agent were turned off right
then. It is drawn as a thin black line on each panel, read against the minute
labels at the right-hand edge. The Y axis is linear while it is showing.

What "turned off" means for a gas (S. Shafer, 2026-10-05):

- **Each agent is its own decision.** Turning off the vaporiser and turning off
  the nitrous oxide are separate adjustments, so each panel shows the time for
  that agent alone.
- **The fresh gas flow is turned up so that there is no rebreathing.** That is
  what is done to wake a patient, and it is the clinically important number.
  The time shown therefore does not depend on the flow in use at that moment.
  Any fresh gas flow at or above the minute ventilation plus the gas being
  taken up (see below) achieves it; the calculation takes the limit of high
  flow.
- Ventilation stays as it is.

| Panel | What is timed | Default threshold |
|---|---|---|
| sevoflurane, isoflurane, desflurane | Vessel-rich group (brain) tension, the solid line | 0.1 x the age-adjusted MAC of that agent |
| nitrous oxide | Vessel-rich group (brain) tension | 10% |
| MAC equivalents | The summed series itself, which is alveolar, with every agent turned off | 0.1 MAC equivalents |
| oxygen | Not timed | none |

All of these can be changed in the Drug Thresholds dialog. The volatile agents
are shown there at the patient's age and at 37 °C, the values clinicians know;
they follow MAC if the age is changed, and on the plot every potent gas's
threshold moves with body temperature as its MAC does, so the number in the
dialog is the number on the plot only at 37 °C (sevoflurane's 0.18% at age 40
is drawn at 0.138% at 32 °C). Nitrous oxide comes off fast
enough that its threshold matters little.

Every line is calculated by simulating it: the agent is turned off at each
moment in turn and the washout is run forward, with the gases coupled as they
are in the engine, until the concentration comes down through the threshold.
Checked against making the same change in the dose table and simulating on, the
lines agree to within a few hundredths of a minute.

Remember what each line is asking. The sevoflurane line is the time if the
vaporiser alone is turned off. If nitrous oxide is turned off at the same
moment the sevoflurane goes faster, because nitrous oxide on its way out carries
it along: 15.7 minutes instead of 17.3 in one two-hour example.

One approximation remains, which makes the MAC time a little long: with
*Include opioid - MAC interaction* ticked, the opioid's effect on MAC is held at
its value at the moment the agents are turned off. In truth the opioid would
wear off too.

### Where the engine deliberately differs from GasMan

The parameters and defaults are GasMan's, and the intent for now is to give the
same answers GasMan gives. The table lists ten differences. Nine are
deliberate (confirmed by S. Shafer, 2026-10-05) and will remain; the tenth is a
GasMan option, off by default, with no counterpart here:

| | GasMan | stanpumpR | Why |
|---|---|---|---|
| Breathing circuit | Defaults to "Semi-closed": the whole circuit is one well-mixed 8 L volume, so some exhaled gas is rebreathed at any fresh gas flow, however high | The "Ideal" circuit, which GasMan also offers: no rebreathing once fresh gas flow reaches the minute ventilation plus the gas being taken up (see the carbon dioxide paragraph below); below that, the shortfall is made up with exhaled gas. No circuit volume, so no lag | It is how a circle system behaves. The mixing box has no threshold near fresh gas flow = ventilation and understates the inspired concentration at moderate and high flows |
| Ventilation and dead space | The ventilation setting is alveolar ventilation; there is no dead space | The ventilation setting is minute ventilation, 30% of it dead space. The rebreathing threshold is therefore set by the minute ventilation (plus uptake), not the alveolar ventilation | Minute ventilation is what is set on a ventilator and read from a monitor |
| Oxygen consumption and gas volume | No oxygen, so no volume is lost to it | Oxygen consumed (3.5 mL/kg/min) shrinks the gas volume, as uptake of an anaesthetic does. Carbon dioxide replaces most of it in the alveoli and is then removed by the absorber from whatever exhaled gas is rebreathed | Without it the gas fractions do not add up at low flows. With 0.3 L/min of oxygen and 1 L/min of nitrous oxide, what leaves the circuit is the 1.3 L/min delivered less the 0.21 L/min consumed: 92% nitrous oxide and 8% oxygen, not the 77% and 23% delivered |
| MAC at age 40 | Its own values: sevoflurane 2.1, isoflurane 1.1, desflurane 6.0, nitrous oxide 110% (also the US labels') | Mapleson's 1996 meta-analysis: 1.80, 1.17, 6.6 and 104% (since 2026-11-23) | The age relation is Mapleson's, and his values at 40 come from the same fit; validated against GasMan first, the program now follows more recent research. MAC enters no uptake |
| MAC and age | One MAC per agent, no age term | MAC adjusted for the patient's age: MAC(age) = MAC40 x 10^(-0.00269 x (age - 40)) (Mapleson) | MAC falls about 6% per decade, and the patient's age is already an input |
| MAC across agents | Each agent reported separately | A single MAC-equivalents series, the sum of each potent agent's alveolar concentration as a fraction of its own MAC | Agents given together are additive, and one number is what is titrated to |
| Oxygen | Not modelled | Modelled in the circuit and alveoli, with metabolic consumption of 3.5 mL/kg/min; cannot go below zero | The inspired and alveolar oxygen matter whatever else is given, and a hypoxic mixture should be visible |
| Nitrogen | Carried only if nitrogen is added to the run as an agent | Always carried; its washout from the body is part of the summed uptake that couples the gases | The patient starts full of nitrogen whether or not anyone enters it, and it leaves through the same alveoli |
| Starting nitrogen | 80% (`Ambient=80`) | 78.07%, with oxygen at 20.93%. The remaining 1% of air, mostly argon, is not carried: it is neither added to the nitrogen nor scaled away, so room air's carried gases sum to 99%, and an air flow contributes 99% of its volume to the gas fractions | Room air's own nitrogen and oxygen, so that the oxygen now modelled starts at its true value |
| Integration | Each time step is split into sequential sub-updates, with the total uptake that couples the gases held at its value at the start of the step | Within each step every gas is advanced exactly, by matrix exponential, with the total uptake likewise held at its value at the start of the step; it is updated from step to step | This removes GasMan's splitting error. The coupling between steps is still approximate (first order in the step), so the answer depends slightly on the step size: see the Integration section of the in-app help page *The inhaled-gas engine* |
| Vapour volume | An optional setting, off by default, in which the vapour from a liquid agent's vaporiser adds its own volume to the fresh gas, raising the effective fresh gas flow by 1/(1 - delivered fraction) | Not offered. The total fresh gas flow is the sum of the flowmeters, and the vapour displaces carrier gas within it | Keeps the fresh gas flow at what the flowmeters show, which is also GasMan's default |

The breathing circuit follows the rule of thumb that rebreathing stops once
fresh gas flow reaches minute ventilation (Feldman JM, Lampotang S, Hendrickx J. Is rebreathing prevented when FGF equals MV? APSF, 20 October 2022. <https://www.apsf.org/article/is-rebreathing-prevented-when-fgf-equals-mv/>),
with the threshold raised by the gas being taken up, as described below.
The model has no circuit volume, so a change at the vaporiser reaches the
patient at once; the gas already in a real circuit takes a little time to mix
out, which is not clinically important.

Carbon dioxide is not shown as a gas, but it is accounted for. Alveolar gas
holds about 5% of it (100 x carbon dioxide production / alveolar ventilation,
with production at 0.8 of oxygen consumption), so the alveolar concentrations
shown add up to about 95%; inspired gas, which has been through the absorber,
adds up to 100% (less the 1% of any air in it that is not carried). Because the
patient breathes in slightly more than they breathe out, the fresh gas flow that
stops rebreathing is the minute ventilation plus what is being taken up, a
little above the minute ventilation itself. Exactly, rebreathing stops when
fresh gas flow >= minute ventilation + max(total uptake, 0), where the total
uptake is the volume of all the gases leaving the alveoli for the blood
(negative while they come back out) plus the oxygen consumed less the carbon
dioxide that replaces it. That excess is about 0.05 L/min at 70 kg on oxygen
and sevoflurane, and reaches about 0.9 L/min early in an induction with 4 L/min
of nitrous oxide in 6 L/min.

Consequences worth knowing when comparing the two side by side:

- Enter in GasMan the **alveolar** ventilation, 70% of the minute ventilation
  used here, and expect a small difference whenever fresh gas flow is below the
  minute ventilation, where GasMan's ideal circuit has no dead space to return
  unused gas from.
- At low fresh gas flows expect the concentrations here to run higher than
  GasMan's, because the oxygen consumed is no longer there to dilute them.
- Set GasMan's circuit to **Ideal**. This is the largest of the differences.
  With GasMan left on Semi-closed, 2% sevoflurane at 8 L/min gives an alveolar
  concentration of 0.47% at one minute and 1.59% at thirty; with the ideal
  circuit, here and in GasMan, it is 1.09% and 1.71%.

- To compare MAC equivalents with GasMan, set the age to 40, where the age
  adjustment is exactly 1, and the temperature to 37 °C, and compare one agent
  at a time. Even then the MAC values differ (the table above): multiply
  GasMan's MAC equivalents by its MAC over the one here (sevoflurane 2.1/1.8,
  isoflurane 1.1/1.17, desflurane 6.0/6.6, nitrous oxide 110/104), or compare
  the tensions, which do not depend on MAC.
- Leave GasMan's vapour-volume option **off**, its default. In the low-flow
  desflurane validation scenario (8% at 0.5 L/min after ten minutes at 6% and
  4 L/min) turning it on raises GasMan's alveolar desflurane at 60 minutes
  from 4.89%, which the engine here reproduces with GasMan's settings, to
  5.05%.
- The two integrations do not agree digit for digit at any fixed step size, and
  neither is exact at a finite step. They converge to a common answer as the
  step shrinks; `tests/testthat/test-gas-convergence.R` checks this.
- Add Nitrogen as an agent in GasMan, delivered at 0% (or at 78% of any air
  flow), before comparing. Without it GasMan leaves nitrogen washout out of the
  uptake coupling, which by itself moves alveolar sevoflurane by about 0.3-0.5%
  during a wash-in.
- Nitrogen differs slightly throughout because it starts from a different value.
  It is not an anaesthetic here and is not summed into MAC.

---

## Time display

In the Time panel of the left sidebar, which also holds **Max time** (how far the simulation
runs: a slider in the Time units, up to 24 hours for minutes and hours, 365 days or 52 weeks)
and **Min time** (where the time axis starts; everything is still simulated from 0):

- **Time units** — minutes, hours, days or weeks. A number typed as a time is
  in this unit, the time axis is labelled in it, and it sets the range and
  step of the **Max time** and **Min time** sliders. Changing it rewrites every time in the dose table in the new unit
  (90 minutes becomes 1.5 hours), so the doses stay where they were; it also
  applies any unapplied edits.
- **Time Display**
  - **Elapsed time** (the default) — everything counted from zero.
  - **Actual time** (minutes and hours only) — enter a **Procedure start** as
    `HH:MM`; a time with a colon is then a clock time, and a number is counted
    from the procedure start. Switching to elapsed time converts the clock
    times.

This changes display and entry only. The simulation is identical: it always
works in minutes.

Target-controlled infusions and inhaled agents are simulated only on plots of
7 days or less; Suggest Dosing is offered in minutes and hours. A dose beyond
the end of the Max time slider (24 hours, 365 days, 52 weeks) brings a
notification rather than a longer plot.

---

## Export

The **Export** panel (named Email Slide until November 2026) saves the current
simulation as three files, each downloaded on its own:

- **PowerPoint (.pptx)**: the whole plot on the first slide, then one slide per
  panel.
- **Spreadsheet (.xlsx)**: the covariates, the dose table, the simulated
  concentrations and the pharmacokinetic parameters used.
- **Image (.png)**: the whole plot.

Or enter a recipient and optional comments and press **Send**, and the app emails
all three, with a link that reopens the simulation.

The downloads need nothing configured. The email requires the mail settings in
`config.yml` to be filled in; a local development copy made from
`config.yml.sample` will not send mail until you do.

---

## Debug mode

Add `?debug=1` to the URL (`&debug=1` if it already has a query). A panel appears beneath the plot with a log and a
performance profiler, and a **Debug level** selector for normal or verbose
output. Off by default in production.

---

## Cautions

- **Predictions, not measurements.** Every curve is what a published model
  expects for a typical patient with the covariates entered. Individual patients
  differ, sometimes by a lot. Nothing here replaces clinical judgement or
  monitoring.
- **The models have domains.** Pharmacokinetic models are fitted over particular
  ranges of age, weight, and clinical condition. Extrapolating far outside those
  ranges — the very young, the very old, the very large, the critically ill —
  produces numbers, but the numbers deserve less confidence than the plot's
  crispness suggests.
- **Fields only some drugs read.** Pregnancy changes only the drugs whose model applies a documented adjustment,
  and the help's Pregnancy page says which drugs the review it follows describes
  without a figure. A blank serum creatinine means an assumed normal one, not a
  measured one.
- **The interaction panel is one model of one stimulus.** Bouillon's surface
  describes response to laryngoscopy. It is not a general-purpose depth monitor.
- **The shaded band is orientation, not a target.** It is a published typical
  range, editable in the drug library, and it is not tailored to your patient.

---

## Where to go next

- **Help** — the Help tab in the navigation bar: this guide's material as pages, a generated
  page for every drug, the models and methods, and loadable teaching scenarios.
- `docs/architecture.md` — how the program is put together.
- `docs/adding-a-drug.md` — adding a drug or a pharmacokinetic model.
- `docs/weight-adjustment.md` — how patient weight, height, age and sex scale the models.
- `README.md` — installation and local setup.

---

## Notes for the author of this draft

Written by scanning the source, so it describes what the code does rather than
what was intended. Places worth a second look:

- The **Suggest Dosing** flow is described from the dialog text and `suggest.R`.
  It would be worth walking through a real case to check the description matches
  the experience.
- **Normalization** is described from the input label. The exact behaviour when
  several drugs are shown at once could use confirming.
- The **MEAC panel** description is inferred from the drug library column and the
  plot code; someone who uses it should check the wording.
- No screenshots. The guide would be much better with four or five.
- The **model source table** was extracted from the `reference` field in each
  `R/drugs_*.R`.
- Better still, the table should be GENERATED from the drug files rather than
  hand-maintained here, so it cannot drift. It drifted once already.
- Nothing here covers the vignettes (`stanpumpR-single-PK`, `stanpumpR-multi-PK`)
  which document the scripting interface for people who want to drive the engine
  from R rather than the app.
