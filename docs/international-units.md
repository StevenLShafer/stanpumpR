# Units used outside the United States

Steven L. Shafer, 2026-12-16:

> Do a review of units that are used globally. Some countries express
> concentration as moles (or a fraction of moles) / unit volume, while others
> use grams (or fractions of grams) per unit of volume. Similarly, some
> countries use mmHg as measures of partial pressure, while other use pascals,
> or fractions of pascals, as measures of partial pressure. Please look at the
> units in stanpumpR, and identifying where alternative units might be
> preferred outside of the USA. We need to add a checkbox to the graph options
> for units that are used outside of the United States. Those units need to
> propagate to the Gas Engine and to the TDM engine.

This document is the review. It is in three parts: what stanpumpR shows today
and what is used elsewhere (the inventory, by area); what the checkbox does and
what it deliberately leaves alone; and the decisions still open for Shafer.

The code is `R/internationalUnits.R`, the registry of molecular weights is
`inst/extdata/internationalUnits.csv` (written by
`data-raw/internationalUnits.R`), the Visualizer's half is
`tools/viewer/src/units.js`, and the tests are
`tests/testthat/test-international-units.R`.

---

## 1. The principle

The box is a **display conversion and nothing else**, exactly as the pH-stat
display is (`R/gasDrugEntries.R`). No engine, no model, no parameter, no
stored value and no bookmark changes:

- the gas engine keeps its tensions in per cent of an atmosphere and reads them
  in mmHg at `GAS_ALVEOLAR_TORR` (713) per 100%;
- the drug engines keep their amounts in the drug's own mass units (mg for a
  drug plotted in mcg/mL, mcg for ng/mL, ng for pg/mL, mU for an insulin);
- a saved Visualizer run file keeps mmHg and g/dL, so a run made with the box
  ticked opens correctly in a page that has it unticked, and the other way
  round;
- a patient field whose label the box changes has the number already typed in
  it converted at the same moment, so **ticking the box does not change the
  patient**.

Every conversion happens at the instant a number is drawn, or at the instant
one is typed in, where a typed number is converted back into the library's own
unit before anything reads it. A factor from this file must never reach a
simulation.

That rules out the obvious alternative — carrying a unit system through the
engines — which would have touched every model, every registry and every test,
and which would have made a bookmark's meaning depend on the box.

## 2. Three kinds of change

In rising order of how much they can mislead.

**1. A relabelling, with the number unchanged.** 1 mcg/mL *is* 1 mg/L and
1 ng/mL *is* 1 µg/L, so a plot relabelled from `mcg/ml` to `mg/L` shows the
same curve against the same axis. Outside the United States mg/L and µg/L are
the usual spellings, and "mc" for micro is a US convention that laboratories
elsewhere do not use at all. Nothing typed anywhere needs converting, which is
what makes these safe.

| stanpumpR today | Outside the US | Factor |
|---|---|---|
| mcg/mL | mg/L | 1 |
| ng/mL | µg/L | 1 |
| pg/mL | ng/L | 1 |
| mcU/mL | mU/L | 1 |
| mOsm/kg | mmol/kg | 1 |
| mEq/L (bicarbonate) | mmol/L | 1 |

mEq/L and mmol/L are the same number only for a univalent ion, which
bicarbonate is; magnesium and calcium are already plotted in mmol/L, so they
need nothing.

**2. An arithmetic conversion of a quantity whose SI unit is settled.**

| Quantity | stanpumpR today | Outside the US | Factor |
|---|---|---|---|
| Partial pressure | mmHg | kPa | 0.133322387415 |
| Serum creatinine | mg/dL | µmol/L | 88.4 |
| Serum albumin | g/dL | g/L | 10 |
| Hemoglobin | g/dL | g/L | 10 |
| Fibrinogen | mg/dL | g/L | 0.01 |

`KPA_PER_MMHG` is exact by definition: 1 mmHg = 133.322387415 Pa (BIPM, *The
International System of Units*, 9th edition, 2019, Table 8). 88.4 is
`SCR_UMOL_PER_MG_DL`, which `R/renalFunction.R` already holds, because several
models' own creatinine terms are printed in µmol/L.

**3. A molar drug concentration (µmol/L, nmol/L).** This needs the drug's
molecular weight *and* the moiety that weight belongs to, which is where the
work is: see section 4.

## 3. The inventory, by area

### 3.1 Patient Profile (`R/app_ui.R`, `R/patient-fields.R`)

| Field | Today | Elsewhere | What the box does |
|---|---|---|---|
| Age | years / months | the same | nothing |
| Weight | kg / lb | kg | nothing; the lb toggle already exists |
| Height | cm / in | cm | nothing; the in toggle already exists |
| Serum creatinine | mg/dL | µmol/L | label, limits (18 to 1326), step 1, and the typed value |
| Serum albumin | g/dL | g/L | label, limits (5 to 60), step 1, and the typed value |
| Serum AST | U/L | U/L | nothing: U/L is universal |
| Fibrinogen baseline | mg/dL | g/L | label, limits (0 to 15), step 0.1, and the typed value |
| Baseline serum osmolality | mOsm/kg | mmol/kg | relabelled only |
| Gestational age | weeks | weeks | nothing |
| The genotypes, Infection, Race | categorical | the same | nothing |

The creatinine placeholder changes with the box: "0.9 assumed" becomes
"80 assumed" (`creatininePlaceholder()`).

Weight in pounds and height in inches are US customary units and already have
their own toggles, which is the right place for them: a clinician who wants kg
and cm simply leaves those toggles alone. The box does not touch them, because
it would then be doing two different jobs.

### 3.2 Physiology panel (`R/physiologyApply.R`)

| Control | Today | Elsewhere | What the box does |
|---|---|---|---|
| Hemoglobin | 4 to 20 g/dL | 40 to 200 g/L | label, limits, step 5, and the slider's value |
| Bicarbonate | 20 to 32 mEq/L | mmol/L | relabelled only |
| Altitude | metres | metres | nothing |
| Body temperature | °C | °C | nothing: stanpumpR has never offered °F |
| Dead space, shunt, metabolism, RQ, the four multiples | per cent or a multiple | the same | nothing |
| I:E ratio | a ratio | the same | nothing |

Hemoglobin has **two** conventions outside the United States: g/L nearly
everywhere (the UK, most of Europe, Australia, Canada), and **mmol/L** in the
Netherlands, Denmark and Sweden (divide g/dL by 1.611, the weight of one
monomer; 15 g/dL is 9.3 mmol/L). g/L was chosen because it is far the more
common and because it is a pure relabelling of the same digits times ten,
where mmol/L is a third convention that would disagree with both. Recorded as
a decision for Shafer (section 6).

### 3.3 The gas panels (`R/gasDrugEntries.R`)

| Panel | Today | Elsewhere | What the box does |
|---|---|---|---|
| Each agent, MAC | per cent of an atmosphere | the same | nothing |
| Inspired oxygen (FiO2) | per cent of the dry gas | the same | nothing |
| SpO2 | per cent | the same | nothing |
| Arterial oxygen (PaO2) | mmHg | kPa | converts the axis, the band (10 to 13.3 kPa) and the hover |
| Carbon dioxide | mmHg | kPa | converts both lines, the band (4.7 to 6.7 kPa) and the hover |
| Arterial pH | pH | the same | nothing |
| Ventilation, the flowmeters | L/min | the same | nothing |

A per cent of an atmosphere is already dimensionless and is what every
anesthesia machine in the world displays for a volatile agent, so the agents do
not move. The blood gases do: a European or Australian blood gas report is in
kPa, and 40 mmHg reads as 5.3 kPa.

The stored `arterialOxygen` and `bloodGases` frames keep mmHg, and
`bloodGasHover()` converts; so a run passed to R, the Visualizer or the machine
screen carries one unit and each surface shows what it is asked for.

Pressures are shown to one decimal in kPa below 150 mmHg (`PRESSURE_KPA_WHOLE`)
and to none above, so 40 mmHg is "5.3 kPa" and 500 mmHg is "67 kPa" — the
decimal matters at a PaCO2 and does not at a PaO2 on oxygen.

Altitude's barometric pressure, shown in the Visualizer's physiology line, is
converted too (760 mmHg is 101 kPa).

### 3.4 The Visualizer (`tools/viewer/src/`)

`units.js` is new: `Units.of(run)` reads the run's new `display` block and
returns the pressure unit, its digits, a converter and the hemoglobin and
bicarbonate units. A run file with no `display` block reads as mmHg and g/dL,
which is what every run saved before today is.

| Where | Today | What the box does |
|---|---|---|
| The oxygen and CO2 trend panels (`trends.js`) | mmHg | the axis, the band and the readings |
| The graphs window (`graphs.js`) | mmHg | the same |
| The machine screen (`machine.js`) | mmHg for etCO2, inCO2, PaO2 | the labels and the readings; the capnogram's own grid, and the alarm limits, stay in mmHg internally |
| The physiology line and the status line (`player.js`) | mmHg, g/dL, mEq/L | the barometric pressure, the hemoglobin and the bicarbonate |
| A drug run's concentrations | the drug's own unit | the scale and the label, molar where the drug has a verified weight |
| Litres of vapour, flows, MAC | litres, L/min, MAC | nothing |

### 3.5 GasEngineR (`R/gasEngineApp.R`, `R/gasEngineLive.R`)

The checkbox is in a **Units** section of GasEngineR's own panel, since
GasEngineR has no Graph Options. Ticking it:

- relabels and rescales the hemoglobin slider (through the panel's existing
  `scale` mechanism, which already converts both ways);
- relabels bicarbonate;
- re-runs the Visualizer's view of the case from the time shown
  (`gasLiveUnits()`), **without rewinding**: the saved engine states are kept,
  so the case does not restart, and nothing about the simulation changes.

`"international"` is a field of `GAS_LIVE_FIELDS`, the fields put back when a
run fails, so a failed run leaves the units as they were. The box does **not**
travel with a case: the link between GasEngineR and stanpumpR
(`R/gasEngineLink.R`) writes the patient, the time settings, the dose table
and the events, and a case opened from it starts with the box unticked. That
is a choice for Shafer (section 6).

### 3.6 TDMEngineR and the TDM workflow

| Where | Today | What the box does |
|---|---|---|
| The levels grid's header (`R/tdmEngineApp.R`, `R/bayesian-server.R`) | the drug's unit | the unit shown, and a typed level is converted back |
| The plot | the drug's unit | as for any plot |
| Suggest a schedule's target and band (`R/tdm-schedule-server.R`) | the drug's unit | the unit shown; a typed target is converted back, and the result's curve, metric points, levels and target are scaled |
| Suggest Dosing's targets (`app_server()`, `suggestTargetsEntered()`) | the drug's unit, unlabelled | the dialog names the unit ("Targets in nmol/L"), which follows the drug chosen, and a typed target is converted back before `suggest()` reads it (2026-12-17; until then the column carried no unit and was read in the drug's own whatever the plot showed) |
| TDMEngineR's creatinine and albumin | mg/dL, g/dL | as in the Patient Profile |
| Warfarin's INR, heparinCPB's ACT | INR, seconds | nothing: both are dimensionless or already SI |

Ticking the box while measured levels are in the table rescales them through
the existing `bayes$canRescale()` / `bayes$rescale()` machinery, with a warning
if a level would exceed the table's ceiling. A level typed under one unit
therefore means the same concentration under the other.

A **Drug Library unit switch** uses the same two functions, and its factors are
not the same ones. The library's factor (1000 for mcg to ng) is what the range,
the MEAC, the threshold and the TCI target rows take, those being in the
library's own unit; the measured levels are held in the unit SHOWN, so they
take that factor times the change in the factor shown
(`internationalLevelFactors()`). For a relabelled drug the shown unit follows
the library's (mg/L to µg/L) and the two come to the same thing; for a molar
drug the shown unit is the same nmol/L either way, so its levels do not move at
all. Devin's review of PR 1354 found that they were moved anyway: a midazolam
level of 300 nmol/L became 300,000 nmol/L and the fit received a concentration
a thousandfold too high.

### 3.7 What is NOT converted, and why

| Surface | Why |
|---|---|
| The dose table | A dose is prescribed in mass everywhere — 2 mg of midazolam is 2 mg in Oslo. Only its **TCI target** rows are concentrations, and those are a decision (section 6). Until they are converted, **no drug that takes a target is on the molar list** (ketamine and oxycodone are held for this alone; a test keeps it so). |
| The Drug Library dialog | It edits the library's own rows, whose units are the library's. |
| The Drug Thresholds dialog | A threshold is stored in the library's unit and is read back by the engine. While the box is ticked the dialog says so (`INTERNATIONAL_THRESHOLDS_NOTE`). |
| The workbook and the slide deck | An export is a record of the simulation, in the units it ran in. |
| The Simulation API and the TCI API | A contract: `/tci/v1` and `inst/apidocs/api.md` fix the unit tokens, and changing what a field means would break every integrator. |
| The help pages' tables | Documentation of the library, not of a session. |

**The hover reads what its panel draws.** `xy_str()` in `app_server()` takes the
unit from the panel's title, which `internationalizePanels()` converted, but
interpolates the drug's own simulated series, which is in the drug's own unit.
So it converts the number by the same factor, and only where the title carries
the unit the conversion would have written (`internationalHoverFactor()`): a
normalized panel, a depot's amount and a pressure panel converted earlier
elsewhere keep their numbers. The drug's own panel, a companion model drawn in
it, the V2 and V3 compartment panels, the tolerance panel's "works like" and
the % effect panel's driving concentration all take it. Devin's review of PR
1354 found the first of these: a morphine level of 0.01 mcg/mL was drawn at
35 nmol/L and read out under the pointer as "0.01 nmol/L", 3,505-fold low.

For every drug in kind (1) — which is most of them — those surfaces agree with
the plot anyway, the number being the same. For a molar drug they do not, and
the help page says so.

## 4. The molar tier, and the salt trap

A molar concentration needs a molecular weight, and **the weight a label states
is very often the salt's, not the plotted analyte's**. Measured while writing
this, over the 455 FDA labels in `papers/labels/`:

- every phenytoin label that states a weight states **fosphenytoin's** 406.24
  (CEREBYX), and phenytoin sodium is itself a salt of the plotted analyte;
- quetiapine's states the **fumarate's** 883.11 (`R/antipsychotics.R` already
  holds the free base's 383.5, for exactly this reason);
- eslicarbazepine's states the **acetate's** 296.32, while the plotted analyte
  is the active metabolite;
- metoprolol's states the **tartrate's** 684.82 and the **succinate's** 652.8,
  and the plotted analyte is metoprolol;
- venlafaxine's states the **hydrochloride's** 313.87;
- valproate's injection label states the **sodium salt's** 166.2, where the
  oral label states valproic acid's 144.

So a weight harvested from a label is a **lead, never a value**, in exactly the
sense the AGENTS.md rule on other libraries' transcriptions means. A harvest
over all 455 local labels (`pdftotext -layout` plus a regex) read 470 documents
and found 339 that state a weight; that list is the queue, and nothing from it
is applied without reading the moiety.

A drug therefore reaches `status = "applied"` only when **both** gates pass:

1. **The weight and its moiety were read in a source that names them**, and the
   moiety is the analyte the panel draws.
2. **There is evidence the drug is actually reported in molar units
   somewhere** — its own label printing both, a laboratory reference range in
   µmol/L, an exposure measure stated molar, or a guideline saying that
   laboratories report it so.

**The rule is per drug, never per category** (Steven L. Shafer, 2026-12-16:
"only if molar units are used somewhere", and "Why ask about any drug
category? The math is the same, so I don't understand why this would be drug
specific"). The conversion is the same for every drug; what is drug-specific is
the weight of the moiety plotted and whether anyone reports that drug molar.
Two guidelines answer the second question for a whole table of drugs at once:

- **The ILAE position paper** (Patsalos 2008, *Epilepsia* 49:1239-76, PMID
  18397299): its reference ranges are printed in mg/L and µmol/L, "laboratories
  quoting preferentially molar units" are named (p. 1241), and Table 1 gives
  each antiseizure drug's factor (µmol/L = F × mg/L).
- **The AGNP consensus update** (Hart 2026, *Pharmacopsychiatry* 59:166-295,
  PMID 42392224): a drug "and its active metabolites" are reported "either in
  mass or molar units", "Laboratories vary in the presentation of their
  results" (ng/mL, µg/L, µmol/L or nmol/L; pp. 247-248), and Table 5 gives
  each drug's factor (nmol/L = ng/mL × CF).

Both are in the paper archive with digest cards, and both were read for this on
2026-12-16. **This corrects what this document said before**: that the
antipsychotics and antidepressants are reported in ng/mL worldwide. Hart 2026
recommends mass units, but says plainly that laboratories report both, which is
what the rule asks.

**A printed factor is a cross-check, never the weight.** The weight is the
moiety's own, from ChEMBL's record of the parent compound (salt-free) or from
a label that states the base's weight; `tests/testthat/test-international-units.R`
holds every applied weight to its own molecular formula within 0.1%. Table 5's
factors are wrong for eleven of the library's drugs, each read on the page
image:

| Row | Printed | The weight gives | What happened |
|---|---|---|---|
| lacosamide | 2.66 | 4.00 | the same figure as tiagabine's |
| buprenorphine | 2.38 | 2.14 | |
| fluoxetine | 3.32 | 3.23 | the digits transposed |
| temazepam | 3.19 | 3.33 | |
| trazodone | 3.39 | 2.69 | |
| norketamine | 3.84 | 4.47 | |
| amantadine | 5.98 | 6.61 | matches neither the base nor the hydrochloride (5.33) |
| amitriptyline | 3.80 / 3.60 | 3.60 / 3.80 | the amitriptyline and nortriptyline factors swapped |
| lorazepam | 3.2 | 3.11 | |
| morphine sulfate | 1.50 | 3.50 for morphine | the salt's, two morphines to the formula (668.8 gives 1.495) |
| eslicarbazepine acetate | 3.37 | 3.93 for eslicarbazepine | the prodrug's; the panel plots the active metabolite |

ILAE's Table 1 agrees with every weight within 1%. The test pins each misprint
at its printed value, so a weight cannot be bent to match one.

**The molar prefix.** An antiseizure drug takes µmol/L, ILAE's unit, even one
plotted in ng/mL (tiagabine, clonazepam). Any other drug takes the prefix of
the mass unit its AGNP range is printed in: ng/mL to nmol/L, µg/mL to µmol/L.
So levodopa is in µmol/L, and midazolam, ketamine's enantiomer, methadone,
modafinil and morphine, plotted in mcg/mL, are in nmol/L, the unit their
guideline uses.

### Applied today (70 drugs)

The seven applied first, each settled by a source that prints the drug in both
units:

| Drug | Analyte | g/mol | Unit | What settles it |
|---|---|---|---|---|
| carbamazepine | carbamazepine | 236.27 | µmol/L | the non-US Tegretol product information prints "4 to 12 mcg/mL (17 to 50 µmol/L)"; this gives 16.93 to 50.79 |
| gabapentin | gabapentin | 171.24 | µmol/L | Johannessen Landmark 2015: the Oslo range is 70 to 120 µmol/L (12 to 20.5 mg/L); this gives 70.08 to 119.7 |
| pregabalin | pregabalin | 159.23 | µmol/L | the same paper: 10 to 30 µmol/L (1.6 to 4.8 mg/L); this gives 10.05 to 30.15 |
| methotrexate | methotrexate | 454.44 | µmol/L | the US label itself states the glucarpidase criterion in µmol/L; the one drug whose concentration is molar in US practice too |
| paclitaxel | paclitaxel | 853.9 | µmol/L | its exposure measure is the time above 0.05 or 0.1 µmol/L |
| quinidine | quinidine | 324.43 | µmol/L | the US label prints both: "2 to 6 mg/L (6.2 to 18.5 µmol/L)"; this gives 6.16 to 18.49 |
| chloroquine | chloroquine | 319.8 | µmol/L | Abd-Rahman 2020's whole-blood EC50 is 0.28 µmol/L (about 90 ng/mL) |

And 63 added on 2026-12-17 from the two guidelines, every drug of the library
either one names, metabolites included:

- **µmol/L**: the antiseizure drugs phenytoin, valproate, phenobarbital,
  ethosuximide, lamotrigine, levetiracetam, topiramate, zonisamide, tiagabine,
  clonazepam, eslicarbazepine, cenobamate and lacosamide; levodopa and its
  three other models.
- **nmol/L**: amantadine (ER), pimavanserin; aripiprazole, dehydroaripiprazole,
  clozapine, norclozapine, haloperidol (and IV), olanzapine, quetiapine,
  risperidone, 9-hydroxyrisperidone; amitriptyline, nortriptyline, bupropion,
  hydroxybupropion, citalopram, escitalopram, desvenlafaxine (and ER),
  venlafaxine, duloxetine, fluoxetine, norfluoxetine, mirtazapine, paroxetine,
  sertraline, trazodone; alprazolam, diazepam, lorazepam, temazepam,
  midazolam, zolpidem, diphenhydramine; esketamine, noresketamine;
  methylphenidate (and pediatric), modafinil, the amphetamines
  (mixedAmphetamineSalts and lisdexamfetamine, both d-amphetamine);
  buprenorphine, methadone, morphine and diamorphine.

Each row of `inst/extdata/internationalUnits.csv` names the ChEMBL record or
label its weight was read in, the guideline page and factor as printed, and
whether the two agree. No summed range is drawn on any of these panels (the
sums, risperidone with 9-hydroxyrisperidone and the like, are
`sum_not_drawn`), so converting each panel by its own moiety's weight is exact.

Every one was checked against its own source's printed figures, and
`tests/testthat/test-international-units.R` pins each of those comparisons.

Note that the prefix is the **registry's**, not the plot's: chloroquine is
plotted in ng/mL and is shown in µmol/L, because µmol/L is the unit its own
source states. Keying the prefix off the mass unit would have shown busulfan
in nmol/L where its exposure is stated in µmol·min/L.

A drug with no applied row keeps its mass unit, relabelled as in kind (1).
**That is a correct answer, not a gap**: mg/L is what a laboratory outside the
United States reports for propofol.

### Pending (12 rows)

`inst/extdata/internationalUnits.csv` records each with its candidate weight,
where that weight was read, and what is still missing:

- **Held for the dose table**: ketamine and oxycodone. Both are reported
  molar (AGNP Table 5) and both take a TCI target row, which is typed in the
  drug's own unit and not converted (section 3.7).
- **The weight is verified and the convention is not**: sirolimus,
  everolimus, digoxin (nmol/L is used in some countries; the LANOXIN label
  gives ng/mL only), busulfan, acetaminophen and the azoles (voriconazole,
  fluconazole, posaconazole). Each needs a source read for that drug reported
  molar.
- **The weight itself is not settled**: metoprolol (the labels state only
  salts) and allopurinol, where `therapeuticRanges.csv` records the row's
  analyte as **oxypurinol** (Stamp 2011's 100 µmol/L) while the model's name
  is allopurinol.

Every other drug of the library has not been searched for molar reporting.
That is the queue, drug by drug, and the likeliest next are the ones a
clinical chemistry laboratory reports molar outside the United States:
digoxin (nmol/L), theophylline and caffeine (µmol/L), paracetamol and
salicylate (µmol/L, mmol/L), and the insulins (pmol/L). The insulins are a
different conversion, per unit of activity rather than per gram, and each
analogue has its own (`therapeuticRanges.csv` records insulin degludec's
source as 1 mcU/mL = 6 pmol/L); the molar path converts mass units only.

No row of `papers/pending-work.csv` was written for these, deliberately: that
register is keyed by `(pmid, drug)` and names a paper to obtain, and here no
particular paper is identified — what each pending row needs is a literature
search for how that drug is reported, which its own `missing` column states.
Every molecular weight applied or recorded was read in a document already in
the repository (`papers/labels/`, indexed by `inst/extdata/fdaLabels.csv`) or
already held in the library's own code, so nothing was read from outside the
archive either.

## 5. Where it is wired

| File | What changed |
|---|---|
| `R/internationalUnits.R` | new: the option, the pressure and laboratory conversions, the registry reader, `internationalizePanels()` |
| `inst/extdata/internationalUnits.csv` | new: the registry, written by `data-raw/internationalUnits.R` |
| `R/app_ui.R` | the checkbox, first in Graph Options, with a tip |
| `R/simulationPlot.R` | `international =`; one conversion at Step B5/D8, before the factors are built, so the plot, the bands, the observations, the physiology ribbon and the hover all read the converted values |
| `R/app_server.R` | the `unitsOutsideUS()` reactive; the patient fields, the hemoglobin slider, the Bayesian levels and every caller |
| `R/gasDrugEntries.R` | the PaO2 and CO2 panels, their bands and `bloodGasHover()` |
| `R/patient-fields.R`, `R/factorBaselines.R`, `R/physiologyApply.R` | the fields a typed value has to be converted back from |
| `R/bayesian-server.R`, `R/tdm-schedule-server.R` | the levels, the target and the schedule's result |
| `R/viewerRun.R` | the run's new `display` block, and a drug run's concentration scale |
| `R/gasEngineApp.R`, `R/gasEngineLive.R`, `inst/www/gas-engine.js` | GasEngineR's box and its re-run |
| `R/tdmEngineApp.R` | TDMEngineR's box, its covariate fields and its levels |
| `tools/viewer/src/units.js` and the four views | the Visualizer's half |

The single conversion point in `simulationPlot()` is what makes the plot
consistent: the app's hover reads the `plotResults` that function returns
(values *and* units, the unit parsed from the panel title), so one conversion
serves the curve, the band, the threshold line, the measured levels and the
hover together.

## 5a. A field's number and its unit

A field whose unit the box changes has its number converted too, by a message
to the browser, and the browser sends the converted number back. That round
trip is where it can go wrong, and it went wrong twice while this was built:

- **During the round trip** the server still holds the old number in the old
  unit. Reading every field by the box alone read a creatinine of 1 mg/dL as
  1 µmol/L for that moment.
- **A link made with the box ticked** holds its numbers in that unit. On a host
  that builds the page from the link (shinyapps.io) the box is ticked from the
  start; on one that pushes the link's inputs after building the page (Posit
  Connect Cloud, `restoredInputValues()`) the box arrives together with the
  numbers, and an observer that took every change of the box for a fresh tick
  converted them a second time: 88 µmol/L became 7779.

So each converted field is tracked (`internationalFieldTracker()`): the unit of
the number the browser last sent, and the numbers the server has sent it
since, each recognised by its value when it comes back. Every reader asks the
tracker which unit the number it holds is in. `app_server()` also records the
unit the server-held measured concentrations are in (`unitsShown()`), which a
link sets before anything is written (`unitsRestore()`, called from
`onRestored()`), and which a teaching scenario and the Physiology panel write
their numbers in (`internationalFromSession()`, `internationalFieldWritten()`).
A link carries the measured concentrations in each drug's own unit whatever the
panel shows, so a link's levels mean one thing.

TDMEngineR draws its fields and its levels grid once per drug and converts them
where they are, rather than drawing them again for the new unit, which emptied
them; its levels grid carries the unit it was drawn in as its tag, so a level
is read in that unit until the grid drawn in the other has reached the browser.

GasEngineR's hemoglobin slider is converted by the box's own observer and is
read through the panel's scale; it is not tracked, so for the round trip after
a tick (a fraction of a second) Apply would read it in the new unit. Apply in
that moment is not a case the panel meets in use, and the panel's own
outline of a moved control is what the reading affects.

## 6. Decisions for Shafer

1. **Hemoglobin: g/L or mmol/L?** g/L was chosen (section 3.2). mmol/L is used
   in the Netherlands, Denmark and Sweden. A third option — a separate choice
   for hemoglobin — would be the honest answer and is one more control.
2. **TCI target rows in the dose table.** A target is a concentration typed in
   the drug's unit. Today the box leaves the dose table alone, so with a molar
   drug the target column and the plot disagree. Converting it means
   converting what the user typed, which is the one place where a wrong factor
   changes a dose.
3. **The Drug Thresholds and Drug Library dialogs.** Both edit numbers in the
   library's units. Converting them is defensible and would need the same
   both-ways handling the Bayesian levels now have.
4. **The workbook and the Simulation API.** An export and an API response are
   records, and the API's unit tokens are a published contract. Should an
   export carry the units the session was showing?
5. **Should a teaching scenario reset the box?** Today it does not: the box is
   a user preference, like Log Y. A scenario whose page quotes mmHg would then
   be read in kPa.
6. **How far should the molar tier go?** Settled by Shafer on 2026-12-16:
   every drug reported molar somewhere, drug by drug. 70 drugs today
   (section 4); the rest are a queue, each needing a source.
7. **Should the box be remembered between sessions?** It is in the bookmark,
   so a link carries it, but a new session starts unticked. The illicit-drugs
   checkbox is persistent; this one could be.
8. **Should a case moved between GasEngineR and stanpumpR carry the box?**
   stanpumpR's own link carries it; the link between the two apps does not
   (section 3.5).

9. **A future update: international units throughout** (Steven L. Shafer,
   2026-12-16: "we stay with the units that we started with. We are only
   talking unit changes that will serve clinicians outside of the US. You can
   mark as a future update to convert entirely to using international units in
   the future, with graphs and doses adopting to local units. But this is a
   nice-to-have for the future, not something to break stanpumpR while we are
   still building it"). Today the library, the engines, the dose table, the
   bookmarks and the APIs keep the units they started with, and the box
   changes only what is shown. A later version could let the graphs and the
   doses (µg for mcg, the TCI target rows, the Drug Library and Drug
   Thresholds dialogs, the exports) adopt the local units. Not to be started
   while stanpumpR is still being built.

## 7. What was looked at and left alone

- **Dose units.** A dose is mass everywhere. mcg is spelled µg outside the
  United States, which is a relabelling of every dose unit in the library and
  of every `Units` entry in `drugDefaults_global.csv`; it would reach the dose
  grid, the Drug Library, the scheduled-unit suffixes, the API's unit tokens
  and every drug page, for a cosmetic gain. Not done, and not proposed.
- **Time.** Minutes, hours, days and weeks are universal; `HH:MM` is already
  offered beside elapsed time.
- **Volumes and clearances.** Litres and litres per minute on the drug pages.
  L/h is commoner in the literature and the pages already note each paper's own
  convention.
- **Temperature.** °C only, which is correct everywhere but the United States,
  and Shafer has never asked for °F.
- **Altitude.** Metres, which is what the model atmosphere is in; feet is a US
  and aviation convention. The barometric pressure derived from it *is*
  converted.
- **The IU, U and mcU activity units.** International units by name and by
  definition.
- **MAC, per cent of an atmosphere, pH, the INR, the ACT.** Dimensionless or
  already SI.
