# Physiology rows for the metabolite-forming models PR 1357 admits

Reconnaissance, 2026-12-17. **This document commits no physiology row and changes no model.**
Its purpose is to say, drug by drug, whether a row in `inst/extdata/physiologyParameters.csv`
can honestly be written, so that each row that *can* be written is a short follow-up pull
request with its own tests and help-page entry.

Steven L. Shafer's instruction of 2026-12-17 was "Lift it narrowly", and PR 1357
(branch `claude/wonderful-cannon-4gs80c`) did that: `metaboliteScalable()` in `R/physiology.R`
admits a metabolite link whose formation rate constant is the parent's **whole** `k10`, and
`applyPhysiology()` then scales `kFormation` by `clearance / v1` so the formation flux stays
exactly what the parent eliminates. Amiodarone got three rows out of it. Eleven other models
were admitted and none of them has a row, so for them the lift is inert.

**PR 1357 had not merged when this was written** (checked against `origin/master` at `adf42a7`;
`metaboliteScalable` is in neither the working tree nor master). Nothing here depends on it
having merged: the predicate was reproduced from the pull request's own diff and run over the
library, and the one option this survey recommends most (a metabolite-only row, below) works on
master as it stands.

## Preflight

Per *Several sessions run at once* in `AGENTS.md`, before any edit: `git log -i -G "<name>"
origin/master -8` for each of the eleven drug names, and the **changed files and diff content**
of all nine open pull requests through `gh api` (GraphQL is refused in this session, so
`gh pr list`/`gh pr diff` are not available). Result: only PR 1357 touches `R/physiology.R`,
`inst/extdata/physiologyParameters.csv` or `tests/testthat/test-physiology.R`. PR 1337 adds an
aripiprazole digest card (Koue 2007) and PR 1341 an atazanavir card mentioning tenofovir DF;
neither asserts a physiology row. No other session is writing in this area.

## The twelve, derived rather than taken on trust

`metaboliteScalable()` was reimplemented from PR 1357's diff and run over every drug in
`drugDefaults_global.csv` plus every model candidate, at the reference man. Twelve models are
admitted and the eleven below are those without a row. Nothing else in the library is admitted,
and **no admitted model is refused by any other clause of `physiologyUnsupported()`** — not
parallel systems, Michaelis-Menten, course steps, dose dependence, an INR or ACT, dose phases,
a transit-chain metabolite or hepatic compartment, or a biliary store — at any of seven test
patients (reference man, woman, pregnant woman, child, infant, 85-year-old, 150 kg). So the
third wrinkle in the brief resolves cleanly: the metabolite clause is the only one in play.

| parent | metabolite | parent CL1 at the reference man |
|---|---|---|
| aripiprazole | dehydroaripiprazole | 3.678 L/h (CL/F) |
| capecitabine | capecitabine5FU | 78.945 L/h (CL/F) |
| cisplatin | cisplatinBound | 42.372 L/h |
| doxorubicin (group) | doxorubicinol | 66.392 L/h |
| doxorubicinJoerger (candidate) | doxorubicinolJoerger | 66.392 L/h |
| fluoxetine | norfluoxetine | 3.645 L/h (CL/F) |
| irinotecan | irinotecanSN38 | 25.171 L/h |
| oseltamivir | oseltamivirCarboxylate | 519.0 L/h (CL/F) |
| pethidine | norpethidine | 45.755 L/h |
| risperidone | hydroxyrisperidone | 50.145 L/h (CL/F) |
| tenofovirAlafenamide | tenofovir | 208.547 L/h (CL/F) |

## What governs every verdict below

Three things decide these cases, and they are worth stating before the per-drug sections
because together they settle most of them.

### 1. `metaboliteScalable()` guarantees the arithmetic, not the pharmacology

Read the models' headers and a pattern appears that the predicate cannot see. In **seven** of
the eleven, `kFormation = cl1 / v1` is an **accounting convention**, not a statement that the
parent's whole clearance really forms the metabolite. The fraction metabolised is not
identifiable from concentration data, so it is divided out of the metabolite's volume and
clearance instead, and the parent's whole `k10` is handed over to compensate. The headers say so
in those words:

- `R/drugs_aripiprazole.R`: "The metabolite parameters are divided by fm, and the whole of the parent's apparent clearance forms the scaled metabolite".
- `R/drugs_risperidone.R`: "F and fmet are not identifiable, so the metabolite parameters are divided by F x fmet and the whole of the parent's apparent clearance forms the scaled metabolite".
- `R/drugs_irinotecan.R`: "kFormation is irinotecan's own k10 (all of the elimination, Fmsn-scaled, as for aripiprazole)".
- `R/drugs_doxorubicinJoerger.R`: "kFormation is the parent's own k10 (all of the clearance, fm-scaled, as for aripiprazole)".
- `R/drugs_cisplatin.R`: the bound compartment is estimated as `fm/Vm`, one lumped parameter.

The algebra survives this. Writing the true system as `dAm/dt = fm·CL·C1 - CLm·Cm` and the
library's as `dAm'/dt = (CL/V1)·A1 - (CLm/Vm)·Am'` with `Vm' = Vm/fm`, the two give the same
metabolite **concentration**, and they still do after `applyPhysiology()` scales `cl1` and
`kFormation` together — *provided `fm` does not change*.

That proviso is the whole question. `fm` is constant only when every route of the parent's
elimination forms the metabolite. PR 1357's own docstring says as much: "no assumption about
WHICH route forms the metabolite is needed, **because every route does**." For amiodarone that
is true (`fraction_renal` 0, all elimination is N-dealkylation). Where the parent also has a
renal route, or a parallel metabolic route to something else, lowering the liver moves the
blended clearance factor and therefore moves formation — including the renal part of it, which
forms nothing. **So `fraction_renal` is not merely a column to fill in: for these models it is
the test of whether the row may exist at all.** A row is defensible where
`fraction_renal` is near zero: then the whole clearance takes the single hepatic factor, every
route scales alike, and the formation fraction is constant whatever share of the metabolic
clearance the metabolite takes. Exclusive formation is *sufficient* for that, not necessary
(CodeRabbit on this pull request, 2026-12-22, correcting the stricter rule first written here);
what is necessary is that every other route of the parent's elimination scales by the same
factor as the metabolite's. A route outside `fraction_hepatic` scales only with temperature, so
it breaks the constancy — which is why `fraction_renal` remains the test.

### 2. A row with `fraction_hepatic > 0` must have a numeric extraction ratio, and several cannot have one

`physiologyClearanceFactor()` reads `hepatic <- if (fh > 0) hepaticClearanceFactor(E, ...)`.
With `fh > 0` and `E` blank the factor is `NA`, the clearance becomes `NaN` and
`checkDispositionFinite()` stops the drug. And `computedExtractionRatio()` returns `NA` whenever
the hepatic blood clearance would exceed hepatic blood flow, `PHYSIOLOGY_HEPATIC_BLOOD_FLOW`
= 1.675 L/min = 100.5 L/h.

Four of these models are above that ceiling at the reference man, every one of them because its
clearance is apparent (`/F` or `/fm`) and the divisor has not been taken out:

| model | CL1 | E at `fh` = 1 |
|---|---|---|
| oseltamivir | 519.0 L/h (CL/F) | not computable |
| tenofovirAlafenamide | 208.5 L/h (CL/F) | not computable |
| capecitabine5FU | 1239.4 L/h (CL/F) | not computable |
| doxorubicinol | 130.4 L/h (CL/fm) | not computable |
| irinotecanSN38 | 1174.3 L/h (CL/Fmsn) | not computable |

The amiodarone precedent does not rescue these. Oral amiodarone's row records an apparent E of
0.097 and says in its notes that the true value is lower (about 0.048 at the label's F of 0.5);
that works because the apparent E is *computable and low*. Here the apparent E exceeds 1, so
there is no value to write and no honest way to leave the column blank while `fh > 0`.

For `doxorubicinol` and `irinotecanSN38` **no paper can fix this**, because the divisor is `fm`
or `Fmsn`, which the source declares unidentifiable by construction. The only remedies are a
measured absolute bioavailability or fraction metabolised from elsewhere, or withholding the row.

### 3. A metabolite-only row works, needs no lift, and is the right answer for some of them

The invariant PR 1357 adds to `test-physiology.R` runs one way: *a scaled parent needs its
metabolite to have a row*. It does not require a metabolite with a row to have a scaled parent.
So a row may be written for the metabolite alone.

This was tested end to end **on master as it stands**, with the current
`physiologyUnsupported()` that refuses every metabolite-forming model — a test row for
`tenofovir` with `fraction_renal` 1, `fraction_hepatic` 0 and no extraction ratio:

- the row applies (`physiologyRow("tenofovir")` is non-NULL) while the parent has none;
- tenofovir's own clearance halves exactly at renal x0.5 (0.83049 → 0.41525 L/min) and does not
  move at all at liver x0.5;
- the parent TAF's `cl1` is untouched (3.475785 L/min either way), and the metabolite eigenvalue
  the parent carries halves with it (0.000344334 → 0.000172167 /min), so the drawn tenofovir
  curve accumulates as it should.

That is exactly the physiology of a prodrug hydrolysed intracellularly to a renally cleared
moiety, it needs no extraction ratio for the parent, and **PR 1357's lift is not required for
it**. Three of the eleven have renally cleared metabolites that carry most of the exposure, and
for those this is the honest row.

**Decided, 2026-12-23.** A metabolite-only row means the Physiology panel listed the *dosed*
drug among those the sliders do not change (`physiologyNote()`) while its metabolite's curve
moved. Steven L. Shafer took option (b), "Fix the panel note": the panel counts such a drug, on
a line of its own, **Changed through its metabolite**, which names the metabolite, rather than
under **Changed**, which would send the clinician to a parent panel that does not move
(`physiologyMetaboliteRows()` in `R/physiology.R`).

**The overstatement behind both lines, settled 2026-12-24.** Devin's second finding on PR
1382 was that a liver-only change claimed oseltamivir and tenofovir alafenamide had moved when
their renal-only metabolites had not. It was real and PRE-EXISTING: the panel's `Changed` line
was `intersect(drugs, physiologyDrugs())`, row availability with no check that the settings
reach the drug, so vancomycin at liver x0.5 was listed as changed with its clearance measured
unchanged at x1.0000, as were 35 other dosable drugs with renal-only rows. It was left out of
that pull request because fixing only the metabolite line would have left the two lines meaning
different things; Steven L. Shafer then asked for it ("Fix the pre-existing changed
overstatement"), and both are settings-aware together.

There is nothing to estimate: `applyPhysiology()` already records what it multiplied by, so
`physiologyMovedDrugs()` reads `X$physiology` and a drug is moved exactly when one of
`PHYSIOLOGY_APPLIED_FACTORS` is not 1. A drug with no row has no block, which keeps "no
physiology data yet" meaning what it says, and a drug with a row the settings do not reach gets
a muted line of its own, **Not changed by these settings**. Three things the fix turned up: the
inhaled agents' branch was ALREADY settings-aware (`gasMoved`) and needed nothing;
`slidersSkipped` has to be judged on having a row, since such a model is built alike at every
state and records no differing factor, or it would vanish from the panel altogether; and a pair
whose metabolite the EVENTS hold is keyed by parent while `metaboliteHeld` names metabolites,
so the first attempt put those parents under the settings heading, blaming the sliders for what
the events did -- caught by the test the paragraph below describes, which is why it was written.

**The events case, from Devin's review of PR 1382.** With a physiology event after time 0
the event engine cannot switch a metabolite-forming parent (`physiologyEventsBlocked()`), so
`recalculatePK()` holds that parent at normal physiology and resolves the metabolite without
the events. The metabolite's own PK set is then built at the settings in force, so its `cl1`
moves, but the curve the plot draws is what the held parent formed, so it does not: for a
codeine dose with liver x0.5 at time 0 and a return to normal at 60 minutes, morphine's `cl1`
reads 1.02134 (x0.78) while its drawn curve is identical to normal physiology to the last
digit. The line therefore follows the metabolite entry's `physiologyStepsSkipped`
(`physiologyNote(metaboliteHeld = )`), which over both pairs is set when and only when the
drawn curve does not move; a held pair is left off the line and kept out of the no-data list,
the events note's "not changed by the events" being what explains it. Reading `cl1` instead
would have claimed a change the panel denies two paragraphs further down. Devin's example
reproduced exactly; its stated mechanism, that `physiologyEventPK()` builds the metabolite at
normal physiology, did not -- the metabolite is resolved on its own path, and it is the
parent's run that the drawn curve comes from.

Two things the fix turned up that this section did not anticipate. The oddity was **not new**:
`codeine` and `hydrocodone` have formed a metabolite with an applied row since the panel was
built, so dosing codeine with the liver slider at x0.5 read "not changed (no physiology data
yet): codeine" while morphine's clearance fell to 0.78 of normal and hydromorphone's to 0.71.
And **body temperature alone reaches it**, the metabolite's clearance taking
`physiologyTemperatureFactor()`, so the line appears with every slider at 1 and the temperature
off 37. Four pairs qualify today; a fifth joins by itself when a metabolite takes a row, the map
being `METABOLITE_FORMATION_BASIS`.

## The three wrinkles in the brief

### Cisplatin — worse than the pregnancy wrinkle, and blocked on a stronger ground

The pregnancy wrinkle is real and sharper than stated. `metaboliteScalable()` is FALSE only when
`pregnant = TRUE` **and the serum creatinine is blank**, because `pregnancyGfrFactor()` applies
the 1.5x filtration rise only then. Measured: `kFormation` 0.02710 against `cl1/v1` 0.03136, a
ratio of 0.864; with a creatinine entered the two agree exactly. And because `cisplatin` is not
a model group, `X$modelChosen` is NULL, so `slidersSkipped` does **not** rescue it —
`getDrugPK()` reaches `stop("Internal error: ...")`. A row accepted for everyone else would make
the app error out for a pregnant patient with a blank creatinine, which is the default.

But cisplatin should be withheld for a reason that does not depend on pregnancy at all. In
Urien 2004 the parent's `CL` carries `(CLCr/81)^0.36` and the bound compartment's `fm/Vm`
carries `(CLCr/81)^-0.36`, so the **rate of protein binding is independent of renal function by
construction**. Verified in the built model: `(fm/Vm)·CL` is 0.010058 /min at serum creatinines
of 0.5, 0.9, 2.0 and 4.0 mg/dL, identical to six figures. A physiology row would scale
`kFormation` by the same clearance factor as `CL`, making irreversible protein binding follow
the kidney slider — the opposite of what the source's structure says. The "metabolite" here is
not a metabolite: it is a chemical sink in plasma, and no slider models it.

### The doxorubicin group — a row belongs to the group, and applies at 29 to 81 years

`getDrugPK()` calls `physiologyRow(drug)` with the name it was given, which for a group is the
**group's** name. `modelGroup("doxorubicin")` is registered as `doxorubicin`, the candidates have
no `Category` and so are never dosed, and `restoredDoseTable()` reads a link's candidate as an
unknown drug. **So a row under `doxorubicinJoerger` would be inert and must not be written**; the
row, if any, is `doxorubicin`, and its metabolite's is `doxorubicinol` (the metabolite group,
whose name `modelGroup()` rewrites `X$metabolite$name` to), not `doxorubicinolJoerger`.

A group row does not have to suit every candidate. Where the chosen candidate is unsupported,
`X$modelChosen` is non-NULL and `getDrugPK()` sets `slidersSkipped`, the panel saying "Not
changed for this patient" — the existing vincristine and cyclophosphamide precedent. Measured,
at 70 kg:

| age | candidate chosen | admitted? |
|---|---|---|
| 1 to 18 | doxorubicinPediatric (Voller 2015, fM 0.5) | no — sliders skipped |
| 25 to 28 | doxorubicinPerezBlanco (Fm 0.22) | no — sliders skipped |
| **29 to 81** | **doxorubicinJoerger** | **yes** |
| 82 and over | doxorubicinPerezBlanco | no — sliders skipped |

Every candidate of the `doxorubicinol` group is itself supported, so the metabolite row is not
the obstacle there. The extraction ratio is.

### The other clauses of `physiologyUnsupported()`

None of the eleven is refused by any other clause, at any of the seven test patients. See the
derivation above.

## Per-drug verdicts

Reference patient throughout: 70 kg, 170 cm, 35-year-old man. `Q_H` = 1.675 L/min.
`E = fraction_hepatic x CL / (Q_H x B:P)`.

### aripiprazole + dehydroaripiprazole — **a decision for Shafer**, not ready

*Revised 2026-12-17, while writing the rows.* The first version of this section called the pair
**ready**. It rested on the label's *Excretion* paragraph, which is text, and did not read the
label's intrinsic-factor figures, which are forest plots: `pdftotext` prints their captions and
drops their contents. Read on the PDF pages themselves (Figures 4 and 5, pages 47 and 48), and
with Mallikaarjun 2008 beside them, they reverse the verdict. Recorded here rather than quietly
dropped, because the error is instructive: **a label's PK figures are evidence, and reading the
extracted text is not reading the label.** The caption was in the extraction all along; what was
missing was the step of noticing it.

The renal side is firmer than it was. Mallikaarjun 2008 measured aripiprazole's renal clearance
directly: 0.04 mL/h/kg in controls and 0.19 mL/h/kg in severe hepatic impairment, which with the
label's "less than 1% of unchanged aripiprazole was excreted in the urine" settles
`fraction_renal` at 0.01 or below. Severe renal impairment changed neither moiety's exposure
(Figures 4 and 5, AUC about 0.95 and 1.1).

The hepatic side is where it fails, in two separate ways.

**1. The parent's unbound clearance does not fall in liver disease.** Mallikaarjun S, Shoaf SE,
Boulton DW, Bramer SL. *Effects of hepatic or renal impairment on the pharmacokinetics of
aripiprazole.* Clin Pharmacokinet 2008;47(8):533-42, PMID 18611062,
doi 10.2165/00003088-200847080-00003 — a single 15 mg dose to 6 subjects with normal hepatic
function and 8 Child-Pugh A, 8 B, 3 C. Read as its PubMed abstract, not yet as the paper:
"There were no meaningful differences in either the Cmax of unbound aripiprazole or CL/Fu between
groups." What did change was binding — total Cmax significantly lower in severe impairment
(p = 0.04), unbound fraction significantly higher in mild (p = 0.02) and severe (p < 0.01).
Figure 4 says the same for exposure: AUC against normal about 1.3 (mild), 1.05 (moderate), 0.8
(severe), non-monotonic, every interval crossing 1.

A row with `fraction_hepatic` 0.99 and E 0.036 asserts that the liver slider moves nearly all of
aripiprazole's clearance in proportion. The only study that tested it found no change across
Child-Pugh A to C. That is an underpowered negative — n = 3 in severe — and cirrhosis is a
syndrome rather than a one-slider experiment, which is the same ground on which the amiodarone row
records Vadiei 1996's negative without withdrawing. But amiodarone's human data are *silent*;
these are *contrary*, and they name the mechanism the model lacks: aripiprazole is more than 99%
protein bound, so its total clearance is fu x CLint, and a fall in CLint offset by a rise in fu
leaves the measured total clearance where it was.

**2. The metabolite's exposure falls where the model can only raise it.** Figure 5 gives
dehydro-aripiprazole AUC against normal of about 0.8 (mild), 0.7 (moderate), 0.55 (severe) —
monotonic, unlike the parent's. The model cannot produce that in any setting of the sliders. With
fm lumped at 1 (§1 above), at steady state under a constant dose rate R the metabolite's
concentration is R x mwRatio / CLm, which does not contain the parent's clearance at all: a
hepatic row on the metabolite can only *raise* it as the liver slider falls. The measured
direction is down, which says the real fm falls in liver disease — precisely the quantity the
lumping divided out.

So the arithmetic is admissible and the pharmacology is not, which is what §1 warned of in
general and what this pair demonstrates in particular. **[decision]** for Steven L. Shafer:

- **Write both rows**, with notes recording that the only human measurement disagrees. That
  carries the amiodarone precedent further than it has been carried: there the data were silent.
- **Write neither**, leaving aripiprazole as it was before PR 1357 admitted it.
- **Write the parent's row only.** The slider would then move aripiprazole's curve and leave
  dehydro-aripiprazole where the population model puts it **at steady state only**. Its time
  course would still move: `applyPhysiology()` scales `kFormation` by `clFactor / v1Factor`
  whenever the parent model carries a metabolite, whether or not the metabolite has a row of its
  own (`R/physiology.R:1019`), so formation would follow the parent's scaled clearance while the
  metabolite's own elimination stayed put. With `fm` lumped at 1 the steady-state concentration
  is the dose rate over the metabolite's own clearance and so contains no parent clearance,
  which is all the steady-state argument above establishes (CodeRabbit on this pull request,
  2026-12-22, verified in the code). That is still the lesser of the two disagreements, the
  metabolite's measured direction being the unambiguous one. It is also barred as the table
  stands: `test-physiology.R:280` asserts, for every APPLIED row, that a parent whose model
  carries a metabolite has a row for that metabolite too — "half a change is worse than none" —
  so taking this option means reopening an invariant that amiodarone's row depends on.

Underneath all three is a question about what the sliders mean that only he can answer: **Liver
function** scales hepatocellular capacity, so for a highly bound drug it is a statement about
CLint, while every measurement in cirrhosis is of total clearance with binding moved as well. If
the slider is CLint, option one is right and the note should say so plainly. If the slider is
meant to predict what a clinician would measure, aripiprazole should have no row.

**Recommendation (Claude, 2026-12-24, asked for one after PR 1392 merged; not a decision).**
Option one, both rows, with the notes. The choice is only ever both or neither, option three
being barred above. The slider is a capacity multiplier and not a cirrhosis predictor —
`hepaticClearanceFactor()` (`R/physiology.R:914`) is the well-stirred model with `liver`
multiplying fu x CLint, and the comment inside `physiologyClearanceFactor()` says as much of
body temperature ("scales every organ's capacity, not its blood flow") — so under a
uniform halving of capacity both rows are directionally right: formation at steady state is the
dose rate, the metabolite's own clearance halves with the parent's, and both concentrations
roughly double. Figure 5's monotonic fall is then cirrhosis failing to be a uniform reduction in
capacity, which is the amiodarone position exactly. The arithmetic is insensitive here as well:
E is 0.037 and 0.093, so at liver x0.5 the factors are 0.509 and 0.524, near-proportional
whatever the lumped 1/fm does to E. What would overturn it is the second reading of the slider
in the paragraph above; on that reading neither row should be written, and fluoxetine's pair
(E 0.036 and 0.039, the same lumping) would want re-reading with it.

Not decided here either way, and no row is written in PR 1368.

### fluoxetine + norfluoxetine — **ready**, and the label supports the direction

The PROZAC label (NDA 018936, `papers/labels/NJ_label-prozac_018936_2023-08-22.pdf`, read on the
PDF): "The primary route of elimination appears to be hepatic metabolism to inactive metabolites
excreted by the kidney." Nothing unchanged is reported in urine. Better, the label states both
directions the pair would predict:

- *Liver Disease*: "The elimination half-life of fluoxetine was prolonged in a study of cirrhotic
  patients, with a mean of 7.6 days compared with the range of 2 to 3 days seen in subjects
  without liver disease; norfluoxetine elimination was also delayed, with a mean duration of 12
  days for cirrhotic patients compared with the range of 7 to 9 days in normal subjects."
  **Both moieties are prolonged**, which is what a parent row plus a metabolite row give.
- *Renal Disease*: on dialysis, "steady-state fluoxetine and norfluoxetine plasma concentrations
  comparable with those seen in patients with normal renal function" — `fraction_renal` 0
  reproduces that exactly.

- `fluoxetine`: `fraction_renal` 0, `fraction_hepatic` 1, E = 1 x 0.06075 / 1.675 = **0.0363**.
- `norfluoxetine`: `fraction_renal` 0, `fraction_hepatic` 1, E = 1 x 0.06614 / 1.675 = **0.0395**.

Two caveats for the notes, neither disqualifying. Han 2025 was fitted to steady-state troughs
only, so the model's time course is not physiological and its help page says so; and the label
records that fluoxetine's own metabolism is not dose-proportional, while the library model is
linear. The liver slider therefore shows the well-stirred prediction on a linear model of a drug
whose real metabolism saturates — the same kind of statement the amiodarone row makes about a
prediction rather than a measurement.

### risperidone + hydroxyrisperidone — **needs a paper** (PMID 7507814), then ready

The RISPERDAL label (NDA 020272, read on the PDF) gives the mass balance only as total
radioactivity — "total recovery of radioactivity at 1 week was 84%, including 70% in the urine
and 14% in the feces" — which is not the parent's unchanged fraction and cannot be used for
`fraction_renal` (the rule: never a model's or a total's share). What the label does give is
both impairment findings:

- *Renal Impairment*: "clearance of the sum of risperidone and its active metabolite decreased by
  60%" in Clcr 59 to 15 mL/min.
- *Hepatic Impairment*: "the pharmacokinetics of risperidone in subjects with liver disease were
  comparable to those in young healthy subjects", with the free fraction up about 35%.

A parent row (hepatic) plus a metabolite row (renal) reproduces both, and for a reason worth
recording: because the parent's whole apparent clearance forms 9-OH-risperidone, the
metabolite's steady-state concentration does not depend on the parent's clearance at all, so the
liver slider moves the parent alone and the active moiety — which 9-OH dominates — barely moves.

What is missing is the parent's own unchanged urinary fraction. **Mannens 1993** (PMID 7507814,
*Drug Metab Dispos* 21:1134-41, "Absorption, metabolism, and excretion of risperidone in humans")
has it in the abstract: unchanged risperidone in urine was "30, 11, and 4% of the administered
dose in the poor, intermediate, and extensive metabolizer". There is no digest card for it.

With the extensive metaboliser's 4%, **divided by F**: Mannens reports 4% of the ORAL dose as
unchanged risperidone, and after an oral dose the fraction recovered unchanged is
`F x CL_R/CL`, while `fraction_renal` scales an apparent `cl1` (CL/F). So the renal share of
`cl1` is 0.04 / 0.70 = **0.057**, not 0.04: `fraction_renal` 0.057, `fraction_hepatic` 0.943,
E = 0.943 x 0.83574 / 1.675 = **0.4704** (apparent; the label's absolute F of 70% gives a true
CL of 35.1 L/h and E 0.3293). Moderate extraction, so the cardiac slider matters here in a way
it does not for the aripiprazole and fluoxetine pairs. The first version of this section wrote
0.04 straight into the row and gave the absolute E as 0.349, both wrong (CodeRabbit on this pull
request, 2026-12-22; the absolute figure is 0.3353 even at the uncorrected 0.96). **An
unchanged-drug fraction measured after an oral dose is divided by F before it becomes
`fraction_renal`**; measured after an intravenous dose it is not.

`[decision]` for Shafer: the renal fraction is **CYP2D6-dependent** — 4% in the extensive
metaboliser, 11% intermediate, 30% poor — and `physiologyParameters.csv` has one row per drug
with no phenotype dimension. A row at 0.04 is right at `CYP2D6_DEFAULT` and wrong for a poor
metaboliser, for whom nearly a third of the clearance is renal and forms no metabolite, which is
exactly the §1 failure. Mannens studied **three subjects, one per phenotype**, so these are
n = 1 values. The options are to write 0.04 and say in the notes that it holds for the default
phenotype only, to write a value between, or to withhold.

**Recommendation (Claude, 2026-12-24; not a decision).** None of the three as framed: write
`hydroxyrisperidone`'s renal row once Mannens is read, and hold the parent's indefinitely. The
invariant runs one way (`R/physiology.R:1722`), so a metabolite row needs no parent row; the
metabolite is `fraction_hepatic` 0, so it needs no extraction ratio and §1 does not reach it;
and at the default phenotype it is the moiety that carries the exposure — 86% of the active
moiety at `normal` and 77% at `intermediate`, but only 34% at `poor`, where the parent dominates
(CL/F 50.14, 27.15 and 4.16 L/h against the metabolite's 8.00, and `mwRatio` is 1, so the moiety
is a straight sum). So the row reaches the label's measured 60% fall in the sum's clearance at
Clcr 59 to 15 only in part, and falls short by the same phenotype dependence that argues for
holding the parent: a 60% fall in the metabolite's own clearance takes the sum's clearance down
by 56% at `normal` and by 34% at `poor` (CodeRabbit on PR 1414, 2026-12-24, each figure
reproduced from the models). That is still the largest part of the effect the sliders can carry
for this pair, and the part that rests on a clearance of the metabolite's own. Holding the
parent avoids the phenotype problem rather than noting it away: risperidone's model READS
`cyp2d6` (`formals(risperidone)`) while the table has no phenotype column, so a row at
`CYP2D6_DEFAULT` would be silently wrong for exactly the patient the app has been told about. It
is also the pair where the apparent clearance distorts the slider most — E 0.499 on CL/F against
0.329 true, about 10% in the liver factor at x0.5 — so it is the row most worth holding until the
table can carry F or a phenotype. "A value between" is the one option to rule out outright: it
would appear in no source.

`hydroxyrisperidone`: renally cleared, `fraction_hepatic` 0, so no extraction ratio is needed.
The size of `fraction_renal` still wants a source — Mannens gives 32% of the dose recovered in
urine as 9-OH in the extensive metaboliser, which is a share of the *dose*, not of the
metabolite's clearance. The card for PMID 36655374 in the archive records a paliperidone
"fraction excreted in urine" of 59%, but that is from a pregnancy PBPK paper and may be a model's
value rather than a measurement; it should be read before it is used.

### pethidine + norpethidine — **needs a paper** (PMID 359212), and then a decision

The DEMEROL injection label (NDA 021171, read on the PDF) says only "Meperidine and
normeperidine are excreted by kidneys" — **no fraction at all**, which is the position the
`daunorubicin` row records as `pending_verification` ("Not found"). It does give
*Hepatic Impairment*: "The elimination half-life is 3 to 8 hours in healthy volunteers and is
1.3 to 2 times greater in post-operative or cirrhotic patients", which supports a liver effect.

Wanted: **Mather and Meffin 1978** (PMID 359212, *Clin Pharmacokinet* 3:352-68, "Clinical
pharmacokinetics of pethidine"), the standard review, whose abstract already notes that "In
renal disease, metabolites may accumulate and cause side effects". No digest card.

If it supplies the fraction, the parent's row is straightforward — at an illustrative
`fraction_renal` 0.05 and `fraction_hepatic` 0.95, E = 0.95 x 0.76258 / 1.675 = **0.4325**,
moderate extraction, on an absolute intravenous clearance with no `/F` caveat.

`[decision]` for Shafer, independent of the paper: `R/drugs_norpethidine.R` says norpethidine
"has never been given to people, so its own volume and clearance have never been measured" and
the model is **derived**, with `fm = 1` a stated assumption rather than a measurement (pethidine
is also hydrolysed to meperidinic acid, so the real `fm` is well below 1). A physiology row for
norpethidine would put an extraction ratio on a clearance that was back-calculated from a
half-life. Whether that is worth having is his call; the parent's row does not depend on it,
except that the PR 1357 invariant requires the metabolite to have one if the parent is scaled.
Note also that the pethidine renal fraction is urine-pH dependent, which no slider models.

**Recommendation (Claude, 2026-12-24; not a decision).** Withhold both, and do not expect
PMID 359212 to unblock the pair. The binding constraint is this paragraph rather than the
missing renal fraction: norpethidine's clearance was back-calculated from a half-life with
`fm = 1` assumed, so `extraction_basis` "computed" would be computing from a derived number, and
unlike the aripiprazole pair that matters, E being 0.368 at `fraction_hepatic` 1 where the
well-stirred factor is still sensitive to it. Set against that, the gain is a slider response on
a panel that exists as a toxicity warning (`TOXIC_METABOLITES`). It is the closest of the four
calls: amiodarone's row is also a computed E on an apparent CL/F and its header says so, the
difference being that amiodarone's clearance was measured and norpethidine's was not. Mather
1978 is still worth carding for the parent's renal fraction and the urine-pH dependence.

### irinotecan + irinotecanSN38 — **blocked on the metabolite**; the parent also needs a paper

Two problems, the first fatal.

`irinotecanSN38`'s clearance is 1174.3 L/h, eleven times hepatic blood flow, because it is
`CL/Fmsn` and `Fmsn` is unidentifiable by construction (`R/drugs_irinotecan.R`: "scaled by the
unknown fraction Fmsn"). SN-38 is cleared hepatically, by UGT1A1 glucuronidation, so
`fraction_hepatic` cannot be set to 0 to dodge the extraction ratio, and no paper can supply
`Fmsn`. **Blocked.**

The parent would also fail the §1 test. The CAMPTOSAR label (NDA 020571, read on the PDF) gives
"The urinary excretion of irinotecan is 11% to 20%", so `fraction_renal` is about 0.155 — a
sixth of the elimination that forms no SN-38 — and the label adds that irinotecan "can also
undergo CYP3A4-mediated oxidative metabolism to several inactive metabolites". At
`fraction_hepatic` 0.845 the parent's E would be 0.845 x 0.41952 / 1.675 = 0.2116, computable,
but the renal slider would move SN-38 formation through a route that does not form it.

If it is ever revisited, the mass balance is **Slatter 2000** (PMID 10725311, *Drug Metab Dispos*
28:423-33), which reports urinary excretion of 32.1 ± 6.9% of the dose with "CPT-11 the major
excretion product in urine, bile, and feces" — the parent's own share needs the tables. No
digest card.

### capecitabine + capecitabine5FU — **blocked**

`capecitabine5FU`'s apparent clearance is 1239.4 L/h, twelve times hepatic blood flow; 5-FU is
cleared by dihydropyrimidine dehydrogenase, which is hepatic, so `fraction_hepatic` 0 is not
available. **Blocked** on the metabolite, as irinotecan is.

The parent is doubtful on its own account. The XELODA label (NDA 020896, read on the PDF) gives
"96% of the administered capecitabine dose was recovered in urine (3% unchanged and 57% as
metabolite FBAL)", so `fraction_renal` 0.03 and the §1 premise nearly holds; but capecitabine is
cleared by **carboxylesterase hydrolysis**, which is not a flow-limited hepatic clearance (the
`bendamustine` row already records the same difficulty as "Best judgement: hydrolysis (not
hepatic) dominates"). At `fraction_hepatic` 0.97 the apparent E is 0.7620 — high extraction,
which would make the cardiac slider dominate a route blood flow does not gate. And the label's
own hepatic-impairment finding is awkward for the pair: capecitabine AUC rose 60% while
fluorouracil was "not affected", whereas a scaled pair moves the metabolite too unless its own
row happens to cancel it.

### doxorubicin + doxorubicinol — **blocked on the metabolite**

`doxorubicinol`'s clearance is 130.4 L/h at the reference man, above hepatic blood flow, because
it is `CL_DOL/fm` and Joerger 2007 declares `fm` unidentifiable. The doxorubicin label records
"In urine, <3% of the dose was recovered as doxorubicinol over 7 days" and the Pfizer label
attributes metabolism to "cytoplasmic aldo-keto reductases", so the metabolite is not renally
cleared and `fraction_hepatic` 0 is not available. **Blocked**, and no paper fixes it.
(Doxorubicinol's clearance does fall below the ceiling at an impaired creatinine — 162.3, 111.6
and 76.8 L/h at serum creatinines of 0.6, 1.2 and 2.4 mg/dL — but the row's E is computed at the
reference patient, where it is not.)

The parent needs a source of its own before it is writable, and the label does not give one:
"Approximately 40% of the dose appears in the bile in 5 days, while only 5% to 12% of the drug
**and its metabolites** appear in the urine during the same time period" is a COMBINED recovery,
so it puts an upper bound of 0.12 on the parent's own renal fraction and does not set it. The
first version of this section read 0.06 off it and computed `fraction_hepatic` 0.94 and
E = 0.6210; both are withdrawn (CodeRabbit on this pull request, 2026-12-22). The words that
refute the derivation are inside the sentence this survey had already transcribed — the same
error as the aripiprazole figures below, in the opposite direction: there the evidence was in an
image nobody opened, here it was in the quotation itself. Even with a parent-specific fraction
it is the metabolite that stops the pair. The related `epirubicin` and `daunorubicin` rows
are a useful comparison and not a source: `daunorubicin` is itself `pending_verification` because
its renal fraction was not found and its clearance exceeds hepatic blood flow.

### oseltamivir + oseltamivirCarboxylate — **metabolite-only row is ready; the parent is blocked**

The parent's apparent clearance is 519 L/h, five times hepatic blood flow, so its E is not
computable. The TAMIFLU label (NDA 021087, read on the PDF) bounds it rather than giving it:
"less than 5% of the oral dose reaches the systemic circulation as oseltamivir", which with
CL/F 519 L/h puts the true CL below 26 L/h and E below 0.26 — a bound, not a value.
`extraction_basis` "computed" cannot be written from a bound.

The metabolite is clean, and `fraction_hepatic` 0 means it needs no extraction ratio at all:
"Oseltamivir carboxylate is eliminated entirely (>99%) by renal excretion. Renal clearance
(18.8 L/h) exceeds glomerular filtration rate (7.5 L/h), indicating that tubular secretion (via
organic anion transporter) occurs in addition to glomerular filtration." The model's
`oseltamivirCarboxylate` CL1 is 21.4 L/h, consistent with the label's 18.8.

So the honest row here is **`oseltamivirCarboxylate` alone**, `fraction_renal` 0.99,
`fraction_hepatic` 0, no extraction ratio — per §3. Two things make it worth having: the
carboxylate carries essentially all the antiviral exposure, and the parent model has **no
creatinine covariate at all** (`formals(oseltamivir)` has none), so today the app cannot express
renal impairment for this drug in any way, although the label's Table 7 shows the carboxylate
accumulating steeply.

`[decision]` for Shafer: the carboxylate's renal clearance is 2.5 times GFR, so most of it is
**tubular secretion**, and the slider would scale secretion in proportion to "renal function".
That is a reasonable reading of a slider labelled renal function rather than GFR, but it is an
assumption and the row should say so. A `renal_extraction_ratio` would be the alternative, and
no source gives one.

**Recommendation (Claude, 2026-12-24; not a decision).** Leave the row as PR 1366 wrote it. The
slider is labelled renal function rather than GFR, and filtration and secretion fall together in
renal disease, so scaling secretion in proportion is the ordinary clinical reading;
`renal_extraction_ratio` is the well-stirred form for renal METABOLISM (propofol's, E 0.58,
Takizawa 2005) and would be the wrong instrument even if a source gave a number. The note
already says it is an assumption, which is the right disposition.

Also worth recording: the archive already holds **Pillai 2015** (PMID 26040405, card present),
whose card states "fm fixed at 0.945 (urinary recovery of OS as OC ~94.5%); OC and remaining OS
cleared renally" — so if the parent's row is ever revisited, `fraction_hepatic` 0.945 and
`fraction_renal` 0.055 are already readable; only the extraction ratio is missing.

### tenofovirAlafenamide + tenofovir — **metabolite-only row is ready; the parent is blocked**

The parent's apparent clearance is 208.5 L/h, twice hepatic blood flow, so its E is not
computable. Worse for a row, the VEMLIDY label (NDA 208464, read on the PDF) says the conversion
is **not hepatic in the flow-limited sense at all**: "TAF is metabolized to tenofovir by CES1 in
hepatocytes, and by cathepsin A in PBMCs and macrophages", with "Major route of elimination:
Metabolism (>80% of oral dose)" and "% Of dose excreted in urine: <1". Intracellular hydrolysis
in lymphoid cells is not something the liver slider models, and scaling the whole conversion by
it would be a claim the label contradicts in part.

The metabolite is clean: "tenofovir is primarily excreted by the kidneys by a combination of
glomerular filtration and active tubular secretion". `fraction_renal` 1, `fraction_hepatic` 0,
no extraction ratio.

This is the case §3 was tested on, and it works today on master: the row applies, tenofovir's
clearance halves exactly at renal x0.5 and does not move at liver x0.5, and the parent is
untouched. Since tenofovir is the active moiety and TAF's own curve is a brief prodrug spike,
this gives the clinically meaningful behaviour.

Note for the notes: `tenofovir()` already names `creatinine`, so the slider sits on top of the
patient's measured renal function, as the `digoxin` and `dofetilide` rows record ("The model's
creatinine term already carries the patient's measured renal function; the slider explores renal
function beyond it"). The tubular-secretion caveat is the same as the carboxylate's.

### cisplatin + cisplatinBound — **blocked**

See *The three wrinkles* above. Blocked structurally, and separately a hard `stop()` for a
pregnant patient with a blank creatinine.

## Summary

Each of the four blocks that still carries a `[decision]` — aripiprazole, risperidone, pethidine
and the oseltamivir carboxylate row's secretion assumption — now also carries a **Recommendation**
paragraph (Claude, 2026-12-24, written at Steven L. Shafer's request after PR 1392 merged). Those
are recommendations and not decisions: the `[decision]` stands open until he answers it, and no
row was written or changed for them.

| drug | verdict |
|---|---|
| aripiprazole + dehydroaripiprazole | **a decision for Shafer** — the arithmetic is fine (E 0.0362 / 0.0932) but the label's Figures 4 and 5 and Mallikaarjun 2008 both disagree with what the rows would predict |
| fluoxetine + norfluoxetine | **written, PR 1368** — label gives everything and measures both directions; E 0.036 / 0.039 |
| oseltamivirCarboxylate (metabolite only) | **written, PR 1366** — renal >99%, no E needed |
| tenofovir (metabolite only) | **written, PR 1366** — renal, no E needed; needs no lift |
| risperidone + hydroxyrisperidone | **needs a paper** — PMID 7507814 for the parent's unchanged fraction; then a `[decision]` on the CYP2D6 dependence |
| pethidine + norpethidine | **needs a paper** — PMID 359212 for the renal fraction; then a `[decision]` on a row for derived metabolite parameters |
| oseltamivir (parent) | **blocked** — CL/F 519 L/h, E not computable; F only bounded (<0.05) |
| tenofovirAlafenamide (parent) | **blocked** — CL/F 208.5 L/h, E not computable; conversion partly extrahepatic |
| irinotecan + irinotecanSN38 | **blocked** — metabolite CL/Fmsn 1174 L/h, `Fmsn` unidentifiable; parent has a 15% renal share that forms no SN-38 |
| capecitabine + capecitabine5FU | **blocked** — metabolite CL/F 1239 L/h; parent cleared by carboxylesterase, apparent E 0.76 |
| doxorubicin + doxorubicinol | **blocked** — metabolite CL/fm 130 L/h, `fm` unidentifiable; group row would apply only at 29-81 years |
| doxorubicinJoerger | **must not be written** — a candidate is never dosed, so the row would be inert |
| cisplatin + cisplatinBound | **blocked** — binding is independent of renal function by construction; and a hard `stop()` in pregnancy |

Three rows of the four this survey first called writable have been written: the two
metabolite-only rows in PR 1366 and the fluoxetine pair in PR 1368. The fourth, aripiprazole,
became a decision once the label's figures were read. Two more wait on one paper each. Five are
blocked, four of them by an apparent clearance above hepatic blood flow with an unidentifiable
divisor.

## Papers wanted

Added to `papers/pending-work.csv`, the first four here and Schenker in PR 1368 with the
rows it bears on:

| pmid | drug | what it would settle |
|---|---|---|
| 7507814 | risperidone | Mannens 1993: unchanged risperidone in urine, 4 / 11 / 30% of the dose by CYP2D6 phenotype, and 9-OH's own share |
| 359212 | pethidine | Mather and Meffin 1978: the fraction of pethidine excreted unchanged, and normeperidine's |
| 10725311 | irinotecan | Slatter 2000: the parent's own share of the 32.1% urinary recovery, from the tables |
| 18611062 | aripiprazole | Mallikaarjun 2008: the hepatic- and renal-impairment study behind the label's Figures 4 and 5, so the decision above rests on printed numbers rather than on an abstract and a forest plot read by eye |
| 3262026 | fluoxetine | Schenker 1988: the cirrhosis study behind the Prozac label's Liver Disease paragraph, so the pair's notes can quote a measured clearance (the abstract gives 4.2 against 9.6 mL/min/kg) instead of a half-life |

Not requested, because no paper would help: `doxorubicinol`, `irinotecanSN38` and
`capecitabine5FU` are blocked by a divisor their sources declare unidentifiable, and
`cisplatinBound` by the structure of the source model.

## What a follow-up pull request has to do

Each row is its own pull request, with its tests and its help-page entry. Beyond the row:

- `tests/testthat/test-physiology.R`'s "the physiology table is well formed" test builds every
  row's drug at `(70, 170, 40, "male")` and runs it at `PHYSIOLOGY_MIN` and `PHYSIOLOGY_MAX`, so
  a metabolite-only row needs its metabolite model to take those four arguments positionally
  (all of these do).
- PR 1357's invariant requires a **scaled parent's** metabolite to have an applied row
  (`verification` `read_full_text` or `read_abstract`). A metabolite-only row does not trigger it.
- The help page `inst/app-help/models/physiology.md` carries the generated `physiology-table`
  block, which is built from the table, and the drug's own page renders its row.
- A row whose clearance is apparent must say so in `notes`, as oral amiodarone's does.
- PR 1357's own test, *the lift admits only the whole-k10 structure*, asserted that **none** of
  the twelve has a row. Each row written has to add its drug to the list there, or that test
  fails; PR 1368 changed it to compare against the list rather than exempt one name.
- Read the label's **figures**, not only its text. The modern label puts the intrinsic-factor
  effects in forest plots, whose contents `pdftotext` drops, and in aripiprazole's case they
  carried the whole verdict. The check is cheap and does not mean reading every page: the
  caption *is* extracted, so `grep -i figure` on the text says whether a figure exists at all,
  and `pdfimages -list` gives the pages that carry images, which can be compared with the pages
  carrying the text the verdict rests on. Where an image sits on one of those pages, open it.
  Done that way for the three labels behind PR 1366's rows (Tamiflu, Vemlidy, Biktarvy): no
  figure captions at all, and every image is either a structural formula at the section 11/12
  boundary or a carton image past HOW SUPPLIED, with none on a renal-impairment page. Those two
  rows rest on text because text is all those labels have on the point.
