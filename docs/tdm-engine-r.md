# TDMEngineR: design

*Written 2026-12-15 at Steven L. Shafer's request:*

> "I want to create a stand alone program called TDMEngineR. It will be like GasEngineR, in that it is completely aligned with stanpumpR, but can be run as a stand alone program. It will be accessed through https://TDMEngineR.io."

*Every choice that is his is marked `[decision]` and collected at the end. Phase 1 (the app and the fit) is built, 2026-12-15, and phase 2 (Suggest a schedule on the page) 2026-12-16; `R/tdmEngineApp.R`, `inst/tdmengine/app.R`, tests `test-tdm-engine-app.R`. Phase 2's remaining half -- rounding to discrete tablet strengths from `inst/extdata/doseStrengths.csv` (decision 6), generalized in `R/tdm-schedule.R` for both apps -- is not yet built; the schedule rounds to a step, as stanpumpR's dialog does today. Phase 4 is built: the page is a Posit Connect Cloud content item that answers at `tdmenginer.io` (stood up 2026-12-22), and the API is the Cloud Run router at `api.TDMEngineR.io`, which has served `POST /tdm/v1/fit` since 2026-12-25 and gains `POST /tdm/v1/attainment` and `POST /tdm/v1/schedule` at its next deploy (*The API*, below). Phases 3 and 5 are not built.*

## What it is

TDMEngineR is the monitoring workflow of stanpumpR on a page of its own: one patient, one drug, the doses given, the levels measured, the patient's own pharmacokinetics, and the schedule that holds the target. stanpumpR does all of this already, across its Simulator, the Bayesian Updating panel and the Suggest a schedule dialog. TDMEngineR puts it in the order a clinician works in, with nothing else on the page.

**It is a second app of the package**, as GasEngineR is:
- `run_tdm_app()`, in `R/tdmEngineApp.R`;
- deployed from `inst/tdmengine/app.R` by a step of its own in the production workflow, only while an Actions variable (`TDMENGINE_APP_NAME`) names it;
- reached at https://TDMEngineR.io. Registering and pointing the domain is Shafer's.

**It is completely aligned with stanpumpR** because it has no pharmacokinetics of its own. It calls the same functions:
- `recalculatePK()` and `getDrugPK()` for the model and the patient's covariates;
- `processdoseTable()` for the curve;
- `bayesianUpdateDrugs()` for the patient's own clearance and volume;
- `tdmSchedule()` for the schedule.

A change to any of these reaches both apps at once. Its tests hold the two to the same numbers: a case opened in both gives the same estimate, the same curve and the same schedule.

## Editions

*Added 2026-12-30.* The page comes in editions. `tdmEngineEdition()` (`R/tdmEngineApp.R`) is a list of what differs between TDMEngineR and an app for one drug: the name, the drug, the time units, the plot lengths, the sliders' starting values, the plot's band, the schedule's defaults, examples to load and a summary under the estimate. `tdmEngineUI()` and `tdmEngineServer()` take one.

- TDMEngineR is the default edition. Every field's default is what TDMEngineR did before the mechanism existed, and its page was compared byte for byte before and after. Three things about TDMEngineR were then changed on purpose, the same day: *The band and the level's unit* and *The year in weeks*, below.
- **AmiodaroneR** is the first edition for one drug (`R/amiodaroneApp.R`, `docs/amiodarone-r.md`). It is this page with the drug fixed to amiodarone, and a case there may run for five years.
- **Every drug the page offers has an edition made from data** since 2026-12-31 (`tdmEngineDrugEdition()`), which a drug link opens: *The drug link*, below.
- A change to this page reaches every edition. A new field takes TDMEngineR's present behavior as its default.
- An edition that names its own plot lengths ends them, in every unit, at its longest time. `tdmEngineEdition()` refuses one that does not: a unit that ends sooner shows less of a case than another and sets aside a level the other fits (Devin's review of PR 1483). TDMEngineR's own lengths are held to the same rule since 2026-12-30: stanpumpR's (`MAX_TIMES`), ending in days and in weeks at its year (*The year in weeks*, below).
- The grids write a time with `minutesToDisplayTime()` and read it with `minutesInUnit()` (`tdmEngineGridMinutes()`), so a time shown in another unit comes back as it was kept.

## The drug link

*Added 2026-12-31.* Steven L. Shafer, that day: "Would it be possible to call TDM engine with a drug name, and have it create something that looks like the bespoke amiodarone TDM we built? I envision the drug name, and perhaps the dosing history, incorporated in the URL, e.g., `https://TDMEngineR?drug=cefazolim`. ... If a drug was listed, TDM engine would ... start with that drug. If the drug was not listed, then there would be a message to the user." Asked whether such a page would take up a drug's own variability as it is read, without new code: "Build it that way."

**What it does.** `?drug=<name>` in TDMEngineR's address opens the page as that drug's edition:

- The name is the drug's name in stanpumpR's library, in any capitals: `https://tdmenginer.io/?drug=tacrolimus`.
- The drug is fixed, with no menu that chooses it. The heading and the browser's tab read `TDMEngineR: tacrolimus`.
- The three variability sliders start at the drug's own values where the variability registry has rows for it, and a sentence under them says which are its own, where they were read, and which are the general ones (*The starting priors*, below).
- The drug's teaching cases, the scenarios of that drug alone that carry measured levels, are offered as examples. Seven of the 77 drugs had one when the link was built; since 2027-01-01 ten of 78 do, with warfarin's second case, phenytoin's and cenobamate's written that day and vancomycin offered with its own (*Teaching cases and vancomycin*, below).
- The page opens in the time unit its first teaching case needs (days for a case that runs a week), and in hours with no case, as TDMEngineR does.
- A link under the model's name goes to the drug's stanpumpR help page, and another back to the page that offers every drug.
- Everything else is TDMEngineR's own, so the fit and the schedule are TDMEngineR's at the same sliders.

For amiodarone the link opens AmiodaroneR's own page, the edition written by hand (`tdmEngineDrugEditions()`). A drug that deserves more than the data give it (its own time units, a longer case, a dose step, a summary) gets its edition there. The page that offers every drug shows the link for the drug chosen, under its menu: *A page for tacrolimus alone*.

**A name the page has not is said, and never replaced.** The page then opens as it always does, with a notice at its top:

- A misspelling of a drug the page offers is said with the nearest names as links: "Did you mean tacrolimus?". The drug is not opened. A page for another drug than the one asked for is the failure a link must not have.
- A drug of stanpumpR's library that TDMEngineR does not offer is said to be one, with the reason, that no therapeutic range is drawn and no dosing target is recorded for it, and a pointer to stanpumpR, whose own panel fits measured levels of any drug. Shafer's own example is this case twice over: `cefazolim` is one letter from cefazolin, and cefazolin is not among the 77 drugs the page offers (*Which drugs*, decision 2).
- A name that cannot be read (given twice, not valid text, in an address longer than the page reads, or not the shape of a library name) is said to be unreadable, and nothing of it is shown.

**How it works.** The page a browser is served is always TDMEngineR's own. Posit Connect Cloud, where TDMEngineR is published, does not give the page build its query string (measured on the soak, 2026-12-11), so the page cannot be built for the drug. The server, which the browser tells its address as it connects, reads the name (`tdmEngineLinkAsked()`), finds the drug (`tdmEngineLinkMatch()`), makes its edition (`tdmEngineLinkEdition()`), and puts that edition's shell in the place of the page's own (`tdmEngineShowEdition()`, `tdmEngineShell()`). The rest of the session runs as that edition, exactly as AmiodaroneR's does. Where its address names a drug, the page hides its shell until the server has answered, so TDMEngineR's own page is not seen first; it shows it after ten seconds whatever happens (`tdmEngineLinkHead()`). An edition served as an app of its own (AmiodaroneR) reads no link and has none of this in its page.

The name is untrusted, like every value from a browser: `docs/security-hardening.md`, 2.10.

**The starting priors.** `tdmEnginePriors()` reads a drug's rows of the variability registry (`inst/extdata/pkVariability.csv`, through `pkVariabilityPrior()`), so a drug whose variability is read into the registry opens with it at the next publish, with no change to the code. AmiodaroneR reads its own starting values the same way: they were a constant in its file until this change, and are now amiodarone's rows. Three choices are in it. Each was Claude's proposal, which Shafer accepted with "Build it that way", and each is his to overrule:

1. **The volume factor starts from one parameter** `[decision]`. The registry is per parameter; the update has one volume factor, which multiplies every volume and every intercompartmental clearance. It takes the central volume's, which nearly every source reports and many report alone. Where a source estimated none on the central volume, it takes the first it did report, in the order V1, V2, V3, CL2, CL3 (`PK_PRIOR_VOLUME_ORDER`). Amiodarone is the second case: its data support no variability on V1, and its volume prior is V2/F's, 105%, shown as 100, where the slider stops.
2. **The within-patient slider starts from the source's proportional residual** `[decision]`. An additive part, where a source has one, is not carried: the update's residual is log-normal.
3. **A re-estimate has its own label** `[decision]`. Amiodarone's values are this project's re-estimate on the paper's 76 patients (`docs/bayesian-tdm-review/amiodarone.md`), which no source prints. Their rows are marked `reestimated`. They start a monitoring page's sliders and are not used for the probability of target attainment, which takes only what was read in a published source.

A registry value is rounded to a whole per cent and held between 1 and 100, what a slider shows, and the page says where the top held it.

**What this does not change, and what is open.**

- **The overlap is small today.** The registry's five drugs read on the PDF (cefazolin, cefepime, tobramycin, amikacin, gentamicin) are antibiotics, and none is among the 77 drugs TDMEngineR offers. So the only page with priors of its own today is amiodarone's. Each drug read into the registry after this, of the 77, gets its own by that alone.
- **Only a drug's page starts at the registry's values.** TDMEngineR without a drug link, stanpumpR's own panel and the HTTP API (`/tdm/v1/fit`) still start at the general values. So the same case gives a different estimate on a drug's page than on the plain page until the sliders are set alike; each page shows its sliders, and the drug's page says where its values came from. `[decision]`: whether the plain page should move its sliders when a drug with rows is chosen, and whether the API's defaults should follow (which would change what an existing request returns).
- **Which drugs can be opened** is the list the page offers, the drugs with a therapeutic range drawn. New variability sharpens a drug's page and does not add a drug. `[decision]`: whether a link may open a drug outside that list, as the HTTP fit already accepts any drug that can be dosed.
- **The dosing history in the address** is not built. It is phase 3 (*Links, reload and the record*), and would use stanpumpR's own link format, so that a case moves between the two.
- **A drug's page is not indexed by search engines**: `www/robots.txt` keeps crawlers from every address with a query string. `[decision]`: whether drug pages should be an exception.
- **An example's laboratory numbers.** A teaching case whose patient has a creatinine or an albumin is not offered as an example: the page's field is in whichever units the page is showing, and writing the number there is not built (`tdmEngineExampleCovariates()`). A case's genotype, pregnancy and other choices are set with it. No drug the page offers has such a case today; mycophenolate's is the one that exists.
- **The unit a page opens in** `[decision]`: the unit its first teaching case needs, Claude's choice. Loading any case moves the page to a unit whose plot holds it (`tdmEngineExampleUnit()`): TDMEngineR opens in hours, whose plot ends at a day, and a case of a week loaded there had its level set aside.

Tests: `tests/testthat/test-tdm-drug-link.R`, `test-pk-variability.R`, `test-amiodarone-app.R`, `test-security-app-hardening.R`; in a browser, `tests/playwright/tdm-drug-link.test.js`, which reads every frame from the first and allows none to show TDMEngineR's own page on the way to a drug's.

## Teaching cases and vancomycin

*Built 2027-01-01, at the request of Steven L. Shafer: "Create an teaching case for warfarin, phenytoin, vancomycin, and cenobamate."* A drug's page offers its teaching cases as examples, so a case written in `R/help-scenarios.R` is at once a page of stanpumpR's help and an example on the drug's TDMEngineR page. Two of the four drugs already had a case with measured levels. Asked about each, he chose a second warfarin case ("Add a high-INR case") and, for vancomycin, "Offer it in TDMEngineR".

| Drug | Case | What it teaches | Schedule |
|---|---|---|---|
| warfarin | `warfarin-bayesian-inr` (2026-11-14) | INRs below the model's prediction; no change of dose | not offered (an INR) |
| warfarin | `warfarin-rising-inr` (new) | An INR inside the target on day 10 that is still rising; the update is cautious; a lower dose tried by hand | not offered (an INR) |
| phenytoin | `phenytoin-level-guided` (new) | A level below the range read as a larger Vmax; a third more drug nearly doubles the level, slowly | not offered (saturable) |
| vancomycin | `vancomycin-auc-guided` (2026-12-24) | Two levels, an area over 24 hours above the target, the dose lowered | to the recorded AUC24 target |
| cenobamate | `cenobamate-trough-guided` (new) | A trough above the range after the label's titration, in mild hepatic impairment; the dose lowered in one step | to the drawn range, read 24 hours after each dose |

**How each new case was made.**

- **Warfarin.** The five INRs are the ones Xue 2017's own model gives this patient when he takes amiodarone, which is a covariate of the source (S-warfarin clearance x0.760, R-warfarin x0.872) that the Patient Profile has no field for, rounded to one decimal. So the page can say what the update is reaching for: that model settles at an INR of 3.7, the model without amiodarone at 2.4, and the update from five INRs at 3.2. The cause here is clearance, which is what the update changes; the page says that a difference in sensitivity would be misread.
- **Phenytoin.** One level, 8 mg/L on 300 mg a day, is fitted as a Vmax 1.15 times the model's. The dose step is entered by hand. The page says why no schedule is offered and that the update holds Km at the model's value.
- **Cenobamate.** The label's titration, then a trough of 27 mg/L four weeks into 200 mg a day. The patient has mild hepatic impairment, which the model does not carry and in which the European assessment report found exposure 1.9 times normal; the fit's 0.61 is most of the way to the 0.53 that implies.

Every number on the three pages is pinned (`test-bayesian.R`, `test-tdm-schedule-scenarios.R`).

**Vancomycin in TDMEngineR.** Vancomycin has no therapeutic range drawn, since it is dosed to an area and a band is a concentration, so the page did not offer it and `?drug=vancomycin` opened nothing. It is offered now through a target recorded in a range's place (`inst/extdata/tdmTargets.csv`, `R/tdmTargets.R`), which is `[decision 1]` of `docs/tdm-dose-schedule.md` taken for this drug:

- Suggest a schedule opens with the recorded target, in stanpumpR's dialog, TDMEngineR's and the schedule endpoint alike (`tdmScheduleTargetDefault()`), and the line under the numbers says that it is a recorded target and not a therapeutic range.
- The page shades no range on the drug's panel (`tdmEngineBand()`). The band the Drug Library holds for vancomycin is free drug at the MBC of the common pathogens, and on a monitoring page a shaded band reads as the range to keep a level in.
- Under the estimate the page says what the drug is dosed to, with its source (`tdmEngineTargetNote()`).
- **The numbers stay with their reading.** A default target is a number and what it is read as, together. Changing *Target read as* to another kind of quantity (a concentration, an area over 24 hours, a course's area) empties the three fields in both dialogs, and Suggest refuses a default's number under a reading of another kind whatever the page did (`tdmScheduleTargetOnMetric()`, `tdmScheduleCarriedTarget()`). Devin's review of the pull request found why: with vancomycin's 500 left in place and the reading changed to a trough, the tool wrote 36,750 mg twice a day. The mirror, a trough range left as an area, was there before for every drug with a range and is closed by the same rule.
- **The endpoint's recorded target answers only a request that gives no `value`.** A request that gives its own is read as it was before the table existed, so that no answer changes: the first version made `{"value": 20}` an area of 20 and gave `{"metric": "auc24", "value": 350}` a band that refused it (Devin's and CodeRabbit's reviews, reproduced against master).
- A row is used only where its target was read in its source, as the therapeutic ranges and the variability registry gate theirs. Vancomycin's was read in the paper's text layer (digest card `PMID_32191793`), which was not read line by line; the row says so.

**Open, each Claude's choice and Shafer's to overrule** `[decision]`:

- **The target inside vancomycin's band.** The guideline gives 400 to 600 and no number inside it. 500, the middle, is the default target.
- **No band for a drug offered through a recorded target.** The alternative is to shade the Drug Library's band as stanpumpR's own plot does.
- **The page does not state the patient's present AUC24.** The teaching case quotes it (about 680 mg·h/L), and the schedule's result gives the AUC24 on the new dose, but nothing on the page gives it for the doses entered. AmiodaroneR's summary under the estimate is the pattern; it is not built for vancomycin.
- **The schedule tool will cut an antiseizure drug sharply.** Left at the dialog's own *Maintenance from*, the tool answers cenobamate's high trough with 75 mg a day for two weeks and then 175 mg: the fastest way down to the target, and not what a clinician would do with a drug whose abrupt reduction risks seizures. (While the case was being designed on a shorter plot, with doses rounded to 50 mg, it held the drug outright for two weeks, as it holds amiodarone in that drug's case.) The cenobamate page asks for one dose from the start and says why. Whether the tool should refuse a hold, or limit the size of a cut, for a drug whose withdrawal is dangerous is not decided, and nothing in the tool knows which drugs those are.
- **Which other drugs get a recorded target.** Busulfan and the aminoglycosides' peak are named in the schedule's design; neither has a row.

## The band and the level's unit

*Changed 2026-12-30* (Steven L. Shafer: "Fix TDMEngineR's plot band and level label"). Both were found while AmiodaroneR was built on this page.

**The plot shades the therapeutic range.** It shaded 5% either side of the range's typical value, `simulationPlot(typical = "Mid")`, under an introduction that says the plot shows the therapeutic range. For amiodarone that was a band from 1.425 to 1.575 mg/L where the range is 1.0 to 2.5. The default edition's `band` is now `"Range"`, which is also what stanpumpR's own plot opens with.

Before the change every one of the 77 drugs the page offers was drawn both ways, with one dose in its default unit:

- With the range, each draws a band above zero on the panel that carries its range, with no error and no warning. For bupropion that panel is hydroxybupropion's, 850 to 1,500 ng/mL, the range being the metabolite's. A metabolite with no range of its own (desethylamiodarone, norclozapine) is shaded nowhere.
- With 5% about the typical value, three drugs were shaded partly outside the range the band stood for, because their typical value is the range's edge:

| Drug | Range | What was shaded |
|---|---|---|
| heparinCPB (ACT) | 480 to 600 s | 456 to 504 s |
| humateP | 50 to 100 IU/dL | 95 to 105 IU/dL |
| vonicogAlfa | 50 to 100 IU/dL | 95 to 105 IU/dL |

An edition can still ask for `"Mid"` or `"none"`.

**The levels column names a unit.** It read "Level (mcg)" for a level in mcg/mL. `tdmEngineConcentrationUnit()` returned the library's `Concentration.Units`, which is a code for the unit and not the unit. It now returns the unit the drug's panel is titled in, from the function that titles it (`plottedUnitText()`, reached through `internationalConcentration()`), so the column and the panel cannot disagree:

| Library code | The column read | It reads now | Drugs offered |
|---|---|---|---|
| `mcg` | Level (mcg) | Level (mcg/ml) | 29 |
| `ng` | Level (ng) | Level (ng/ml) | 35 |
| `IUdL` | Level (IUdL) | Level (IU/dL) | 7 |
| `INR` | Level (INR) | Level (INR) | 3 |
| `ACT` | Level (ACT) | Level (ACT (s)) | 1 |
| `mgdL` | Level (mgdL) | Level (mg/dL) | 1 |
| `mmol` | Level (mmol) | Level (mmol/L) | 1 |

With the units used outside the United States the column was already right ("mg/L", or µmol/L and nmol/L for a drug reported in molar units) and has not changed. The schedule dialog already named its target this way.

The number a level is entered as did not change, and neither did any fit: only the words in the column's heading and the band behind the curve.

The plot's length in weeks was set right later the same day: *The year in weeks*, next.

Tests: `test-tdm-engine-app.R` (the band's edges read off the built plot for amiodarone, warfarin, heparinCPB, humateP and bupropion; the column's heading through the server, in both unit systems; every offered drug's label against the panel's own function).

## The year in weeks

*Changed 2026-12-30* (Steven L. Shafer: "Fix three TDMEngineR display and plot-length flaws"; the third of the three, the other two being the section above).

**In weeks the plot ended at day 364.** The page took its plot lengths from stanpumpR (`MAX_TIMES`). In days the longest is 365 days. In weeks it is 52 weeks, which is 364 days. The update keeps a level up to day 365 (`BAYES_MAX_TIME`). So one case gave two answers:

| The page is in | Plot ends at | Levels at days 90, 200 and 365 | Target held to day 365 |
|---|---|---|---|
| days | day 365 | three fitted | accepted |
| weeks, before | day 364 | two fitted; "1 measurement after the end of the plot (52 weeks) is not used" | refused: "In weeks the plot ends at 52 weeks" |
| weeks, now | day 365 | three fitted | accepted |

It is the flaw Devin's review of PR 1483 found in AmiodaroneR, five days wide there and one day wide here.

**What changed.** `tdmEngineOwnLengths()` gives the page's own lengths: stanpumpR's, and in the units that plot days and weeks one that ends at the edition's longest time.

- In weeks the lengths are 4, 8, 13, 26, 39 and 52 weeks, then 365 days.
- In days nothing changed: the lengths already ended at 365 days.
- In minutes and hours nothing changed. The plot is a day at most there, on purpose, and the page says to set the times to days.
- The plot is still the shortest length that holds the last dose or level with a tenth over. So a case whose last entry is on or before day 330 is drawn on the 52 weeks exactly as it was. A later one is drawn to day 365.
- The year in weeks is ticked every four weeks to week 52, as the 52 weeks are (`tdmEngineAxisStep()`: a plot less than one tick longer than stanpumpR's longest keeps that plot's ticks). Without that rule it was ticked every eight weeks.
- An edition that names a longer time and no lengths of its own is drawn to that time. None does today.

**Not changed.** stanpumpR's own plot keeps `MAX_TIMES`: its Max time slider in weeks still ends at 52 weeks, and a level after the end of the plot is set aside there as before. AmiodaroneR has lengths of its own and did not change. The API's fit takes its own `duration` and did not change.

Tests: `test-tdm-engine-app.R` (the lengths in each unit; the plot length for a last entry from day 1 to day 365 in both units; the same case fitted in days and in weeks to three levels and one estimate; the ticks; the page set to weeks through the server; the schedule form's hold-to time at day 365 and day 366). Each fails with its part of the change undone.

## Decided

1. **One drug per case** `[decision]` (Shafer, 2026-12-15). What follows from it:
   - The level is the drug's own plotted concentration. A drug measured as the metabolite of a dosed parent (morphine after codeine) is not a case, and neither is a metabolite-only drug.
   - The antiseizure interactions do not arise.
   - A combination product, one dose-table drug drawn as several moieties (Coartem), is not offered at first: which moiety a level measures needs deciding, as Suggest a schedule already found for a product's components.
   - A stanpumpR case with several drugs opens in TDMEngineR on the drug the user chooses. The other drugs are kept aside and written back when the case returns to stanpumpR, as GasEngineR keeps the intravenous drugs of a gas case.
2. **The doses are those that can be given** (decision 6 of `docs/tdm-dose-schedule.md`, Shafer, 2026-12-15):
   - An intravenous dose is continuous, rounded to a step.
   - Any other dose is a sum of whole units of the strengths the clinician ticks. A scored tablet counts in the parts its score gives (quarters where it is quarter-scored), one dose may combine several strengths (immediate and extended release together where that has a role), an oral liquid is measured to 5 mL in an adult and 0.5 mL in a child, and a multi-dose pen gives any multiple of its dial step up to its label maximum (Shafer, 2026-12-15; his words are under decision 6 of `docs/tdm-dose-schedule.md`). The pens' dial steps and maxima are not yet in the file.
   - The strengths come from `inst/extdata/doseStrengths.csv`, which New Paper Management built from the labels (PR #1331, merged 2026-12-15).
   - The rounding is generalized in `R/tdm-schedule.R`, so stanpumpR's dialog gets the same choice.
3. **Physiology does not reach monitoring** `[decision]` (Shafer, 2026-12-15).
   - In his words: "the physiology do not influence TDM. The measured levels reflect the patients physiology. A physician can twiddle the sliders to see how physiology affects the prediction. However, the prior is the PK model only adjusted for patient covariates"; then "physiology sliders"; and "That applies to all functions, not just renal clearance".
   - So the prior is the model adjusted only for the patient's covariates. The fit and the schedule are made at normal physiology, as stanpumpR's already are (`scheduleDrugs()` in `app_server()`).
   - Reduced renal function, or any other function, is already in the levels and so in the estimate. A slider applied on top would count it twice.

## The page (a proposal)

A panel down the left, and the plot and the results on the right. In the order a clinician works:

1. **The drug.** One, chosen first, so that the page asks only for what its model reads.
2. **The patient.** Only the fields the drug's model reads: weight, height, age and sex always, then serum creatinine for vancomycin, the genotypes where a model has them, and so on. stanpumpR already decides which fields a drug reads (`relevantFields()`).
3. **The doses given.** A table of time, dose and unit, as stanpumpR's, in the drug's own units (scheduled units such as `mg PO bid` repeat by themselves).
4. **The levels.** Time and concentration, in the units the drug's plot uses.
5. **The fit.** The plot: the model's curve, the patient's, the levels, and the therapeutic range. Under it, the estimate in words ("clearance x 0.81, volume x 0.78") and the three variability sliders.
6. **The schedule.** These inputs:
   - the target, by default the drug's therapeutic range;
   - the time between levels;
   - the strengths ticked;
   - fewer changes or closer to the target.

   **Suggest** gives the schedule as a prescription, the curve it predicts and, if asked, when to take the next level.
7. **The record.** A print-styled page summarizing the case for the chart (decision 8), *Open in stanpumpR*, and a link to the case.

## Shared with stanpumpR, both ways

As GasEngineR does (`R/gasEngineLink.R`), a case moves through stanpumpR's own bookmark query string. It carries:
- the dose table (`DT`) and its format;
- the event table;
- the measured levels (`bayes`);
- the patient.

Every link is untrusted input on both sides.
- **From TDMEngineR**, *Open in stanpumpR* writes the case as a stanpumpR link.
- **From stanpumpR**, the Export panel shows *Continue in TDMEngineR* where `config.yml` names `tdm_engine_url`, as it does GasEngineR's.

**TDMEngineR reads its link itself**, from the page's address, rather than through Shiny's bookmark restore. That is how GasEngineR reads its own (`gasLiveFromAddress()`). It matters because Posit Connect Cloud does not hand the page its query string, so a restore that relies on Shiny there loses the patient (AGENTS.md, *The Connect Cloud soak audit, round 1*).

**The case survives a reload**, kept in the tab's `sessionStorage`, as GasEngineR keeps its own. Nothing is kept on the server.

## Phases

1. **The app and the fit.** *Built 2026-12-15* (`R/tdmEngineApp.R`). The page, one drug, the patient, the doses, the levels, the update and its plot. `run_tdm_app()`; `tdmEngineDrugChoices()` is the drawn-range eligible set (decision 2, 77 drugs; vancomycin and methotrexate are out, their targets being AUC-based); `tdmEngineFit()` is the Shiny-free core (recalculatePK + bayesianUpdateDrugs), which the tests hold equal to a direct Bayesian update for `amiodarone-level-taper` and `warfarin-bayesian-inr` -- the same numbers as stanpumpR, since it calls the same functions. Only the covariate fields the drug's model reads are shown (`helpDrugDeclares()`). Tests `test-tdm-engine-app.R`.
2. **The schedule.** Suggest a schedule on the page. *Built 2026-12-16* (`R/tdmEngineApp.R`): a **Suggest a schedule...** button in the left panel opens a modal with the schedule form, seeded from `tdmScheduleDefaults()` (start, dose unit, time between levels, maintenance, target read-as, the target and band from the drawn range, reach-by, hold-to, a course, round-to/largest, fewer-changes-or-closer), and **Suggest** computes it with stanpumpR's own `tdmSchedule()` and shows the prescription, its in-band/AUC summary, the next level (if asked) and the predicted curve, reusing `tdmScheduleRowText()`, `tdmScheduleAucText()`, `tdmScheduleNextLevel[Text]()` and `tdmSchedulePlot()` -- the same engine and helpers, so the two apps give the same schedule. Warfarin and phenytoin are greyed with the step-2 pointer (`tdmEngineScheduleEligibility()`, decision 4). It shows the prescription; it does not write back into the doses grid (phase 3's *Open in stanpumpR* / record). The time-between-levels and fewer-changes-or-closer controls are plain selects, since TDMEngineR does not load stanpumpR's `app.js`, which labels those sliders. **Remaining:** once `doseStrengths.csv`'s strengths are wired in, add the strengths to tick and the rounding generalized to them, in both apps (the engine change); until then both apps round to a step.

   *Review fixes (Devin and CodeRabbit on the PR, 2026-12-16; Shafer: "Yes, fix those"):* (a) the form's fit status is read from the fit (`entry$bayesian$n`), not the number of levels entered, so a schedule that fell back to the population model (every level set aside, e.g. one at or before the first dose) is not labelled "individualized"; (b) the fit and the schedule pass the antiseizure interactions **on**, to match stanpumpR -- a no-op for a drug with no interacting partner (the pinned amiodarone and warfarin fits are unchanged), and for carbamazepine the fit applies its autoinduction as the app does and the schedule is refused as nonlinear rather than shipped uninduced. This **refines decision 1**: "one drug per case" removes interacting PAIRS but not carbamazepine's self-induction, which the original "no antiseizure interactions" overlooked; (c) the two grids are the single source of truth, stamped with their drug (`keptDoses`/`keptLevels`), holding Time in MINUTES and the levels' Concentration in the drug's OWN units, so a change of the time unit or of the "units outside the United States" box (the international-units feature that landed on master, which this PR unifies with) only re-expresses the entered doses and levels (`tdmEngineGridData()`, `tdmEngineLevelsGridData()`) instead of rebuilding the grids from blank and losing the case, and neither re-fits; (d) a page-local working cover (`#tdm-busy`) covers the page and blocks repeat clicks during a slow Suggest.
3. **Links, reload and the record.** Both directions, the reload store, a link of its own, and the printable summary.
4. **Deployment, and an API.** Two halves, both done.

   *The API half is built, on Google Cloud Run.* `apiRouter()` (`R/api-engines.R`) and the repository's root `plumber.R` mount five APIs in one router -- the Simulation API at `/`, `/tci/v1`, `/gas/v1`, `/tdm/v1` and `/digests/v1` -- and `deploy/cloudrun/` builds and deploys the container (service `stanpumpr-api`, project `stanpumpr-api`, `us-central1`). `api.TDMEngineR.io` serves the whole router and has done since 2026-12-25, with `api.stanpumpR.io` and `api.GasEngineR.io`. **`POST /tdm/v1/fit` already exposes the Bayesian update** (`tdmEngineFit()`, the function this app's own page calls), with `GET /tdm/v1/drugs` and `/health`. Within `/tdm/v1`, only add, never change a meaning. See `docs/api-hosting.md`.

   *The app half is deployed, on Posit Connect Cloud, and needs no workflow step.* TDMEngineR is a content item there, selected by `STANPUMPR_APP=tdmengine` (`R/standalone-apps.R`), stood up on 2026-12-22 and republished from git nightly at 11:30 PM Pacific by the platform's own scheduler (`docs/deploy-without-disconnecting.md`, which has its content ID and the three traps met standing it up). There is no `TDMENGINE_APP_NAME` step in `.github/`, where GasEngineR has one gated on its own Actions variable (`shiny-deploy-production.yaml`), and none is wanted: that step is for shinyapps.io. A deployment is verified by **which app answers**, never by a 200, and it was, from a cloud session on 2026-12-28 (UTC): `https://tdmenginer.io/` answers with `<title>TDMEngineR</title>`. **The first request to an idle content item is no test**: it returned 200 with the title `Posit Connect Cloud`, Connect Cloud's own "Loading..." page while the worker starts, and only the request after it was the app, so read the title once the page has loaded. *This entry said "the app half is not built" for a day* (#1467, written the same day as the false premise recorded below): it looked for a workflow step, found none, and concluded from `.github/` alone, where the deployment's record is in `docs/deploy-without-disconnecting.md` and AGENTS.md's Deploy rule.

   *What the API lacked, and has had since 2026-12-27*: `targetAttainment()` and `tdmSchedule()`, which a caller would otherwise have rebuilt by hand, are `POST /tdm/v1/attainment` and `POST /tdm/v1/schedule` (*The API*, below; live once the Cloud Run service is deployed again). The attainment endpoint refuses any drug `pkVariabilityOmega()` returns nothing for, and says why, rather than falling back on a generic prior; it refuses by that predicate (`targetAttainmentProblem()`) and not by a drug list, cefazolin no longer being the only drug with published variability (cefepime, tobramycin, amikacin and gentamicin followed it onto `inst/extdata/pkVariability.csv`), and `GET /tdm/v1/drugs` marks the drugs it takes.

   *Cost shapes the design*, and is bounded by the service. `apiTimeLimited()` runs every Simulation, gas and TDM POST under R's elapsed time limit, `STANPUMPR_API_MAX_SECONDS` (55 in the container's image), answering 422 with how to ask for less, so the work has to be bounded before simulating as `apiGasRunSteps()` bounds the gas API's. AGENTS.md measured one attainment sample at 0.067 s for cefazolin over an 8-hour plot at 200 output times, which put `TARGET_ATTAINMENT_SAMPLES` (400) at about 27 s. Profiling a sample before designing around that found 83% of it in `antibioticMbcTable()`, a constant table rebuilt on every model build, and with the table kept a sample is 0.012 to 0.022 s (an 8-hour run with two doses to a 30-day run with ninety; the number of output times hardly moves it), so the default 400 are 5 to 9 s and the request is answered in line, with no job and no cache. What bounds the work is samples x the doses given (`TDM_ATTAINMENT_MAX_WORK`), checked before a patient is sampled: the heaviest requests it lets through took 13 to 25 s here, inside the service's 55. The app's own panel cost more per drug than the endpoint that day (about 6 to 8 s here, and each drug drawn pays its own), and costs the same since 2026-12-28, when the `tidyr::gather()` on every simulation's path was replaced (3 to 7 s for the 400 either way); `R/targetAttainment.R`, *WHAT IT COSTS*, has the measurements.

   *Four facts the response carries*, because a caller acting on the number needs them: attainment is a priori and does not combine with an individualized fit (which is why `targetAttainmentDrugs()` refuses one, and is phase 5's gap); every probability is a little optimistic for want of between-occasion variability (a 20% between-occasion CV on clearance takes the cefazolin example's pre-redose trough from 87% to 82%); **each parameter is sampled on its own unless the drug's source prints a covariance**, `pkVariability.csv` recording a marginal CV per parameter and, for gentamicin alone so far, a covariance between two of them, so that for every other drug part of the width is the independence assumption and not the drug (a clearance-volume correlation of plus or minus 0.7 moves that same trough to 93% or to 82%, five or six points either way, by its sign), and the response says which was done for the drug asked about (`correlations`, `attainment.parameterCorrelation`, the third caveat); and the crossing time is far noisier than the probability, so it is rounded down to 5 minutes and never reported to the minute. All four are already stated caveats on `inst/app-help/models/antibiotics.md`, and the endpoint carries each as a field and as a sentence of `caveats`, held by a test, so that it cannot drop one the panel carries.

   *Written 2026-12-27 on a false premise, and corrected the same day.* The first version of this entry, and the prompt the building session was launched from, said the API did not exist and made its first task establishing whether Posit Connect Cloud could serve plumber under a custom subdomain, on the strength of Shafer's rule of 2026-11-02 that no OpenAPI schema is written until a host can serve an API. That question had been answered two days earlier: Connect Cloud cannot host plumber, and Shafer chose Cloud Run on 2026-12-25 ("Go with Cloud Run"). The error came of reading `R/api.R`, finding it returns only `meta`/`patient`/`drugs`/`doses`/`timeseries`/`warnings`, and concluding from that one file without looking for a second router -- the same shape as the repository's standing warning about concluding from a single grep.
5. **Uncertainty.** The Laplace band (decided, decision 3), with its help page.

Shafer will then ask for an audit of both user interfaces (2026-12-15).

## The API

*Added 2026-12-27.* TDMEngineR's calculations are also served over HTTP, under `/tdm/v1` of the one router every API of the package shares (`apiRouter()`, `R/api-engines.R`; guide `inst/apidocs/api.md`), at `https://api.TDMEngineR.io`. The page is a Shiny app on Posit Connect Cloud, which publishes no R content but Shiny apps, so the API is not there: it is the container on Google Cloud Run that `docs/api-hosting.md` describes, and a new endpoint is live only once that service is deployed again.

- `POST /tdm/v1/fit` is `tdmEngineFit()`, the page's own update (2026-12-25).
- `POST /tdm/v1/attainment` is `targetAttainment()`, the probability of target attainment (2026-12-27). It is not on TDMEngineR's page: it is an a priori calculation, made before any level exists, and it refuses a request that carries levels.
- `POST /tdm/v1/schedule` is this page's Suggest a schedule in one request (Shafer, 2026-12-27: "Build schedule endpoint"): `tdmEngineFit()`, then `tdmSchedule()` as the page calls it, the request's `schedule` object holding the dialog's entries, each of which defaults as `tdmScheduleDefaults()` seeds the dialog. Three things it had to settle:
  - *A contract on provisional rules.* A path under `/tdm/v1` may only add, while the schedule's rules are the provisional ones of `docs/tdm-dose-schedule.md` (*Phase 1 as built*) and its rounding is to change from a step to tablet strengths (decision 2 above). So what is fixed is the request's and the response's shape and what each field means, not the schedule a request returns, and the guide says so; `step` stays a field when the strengths arrive beside it.
  - *The defaults follow what the request gives.* The dialog's user sees every entry and changes it; a caller sees no form. `tdmScheduleDefaults(given =)` therefore takes the `start`, `units` and time between levels a request names and works the other defaults out from them. The dialogs pass none, and are unchanged.
  - *Two time limits in one request.* The fit and the search are each allowed 30 seconds, against the service's 55, so the search is given what the service's limit leaves after the fit.
  - Warfarin and phenytoin are refused, with the page's own reason, until step 2 of the Bayesian review.

## Decisions for Shafer

All eight were settled on 2026-12-15; this section is the record. Implementation (phases 1-5) can begin.

1. **One drug per case.** Decided, 2026-12-15, as is that physiology does not reach monitoring (both under *Decided*).
2. **Which drugs?** Decided, 2026-12-15: (a), the drugs with a therapeutic range drawn (`inst/extdata/therapeuticRanges.csv`). A drawn range is the schedule's **default** target, so these work end to end with nothing typed; a drug without a drawn range is reachable when the target is **supplied explicitly** (a typed concentration, trough or AUC), which is the "others in later" path. The methotrexate course (decision 6) is the first instance of it: methotrexate's rows are `not_applicable` in `therapeuticRanges.csv` (no drawn range), and its teaching case aims at an **AUC** target (Evans 1998, 800 uM.hour), supplied by the scenario, not at a range. So the drawn-range rule governs the default target, not a hard gate on the drug. Shafer chose (a) over (b) the monitoring inventory (`docs/bayesian-tdm-review/tdm-variability-inventory.md`) and (c) every drug a level could be entered for. **Vancomycin is offered since 2027-01-01** (Shafer, told that the page did not offer it: "Offer it in TDMEngineR"), by that explicit-target path made concrete: a target recorded in a range's place (`inst/extdata/tdmTargets.csv`, `R/tdmTargets.R`; its area under the curve over 24 hours, 500 in 400 to 600 mg·h/L, Rybak 2020), which Suggest a schedule opens with. The page shades no range for such a drug (`tdmEngineBand()`: vancomycin's library band is free drug at the MBC of the common pathogens) and says under the estimate what the drug is dosed to (`tdmEngineTargetNote()`). Methotrexate's course stays out: its area is the clinician's to type.
3. **Uncertainty.** Decided, 2026-12-15: show a credible band around the patient's forecast, from the **Laplace approximation** -- the curvature of the Bayesian objective at the estimate gives the clearance/volume covariance, propagated to the curve. It reuses what the search already computes, so it is quick and adds no new fitting (the update itself gives only the most probable clearance and volume, step 4 of `docs/bayesian-tdm-review.md`). Its tails are approximate because it assumes the posterior is locally Gaussian in the log-parameters. **A help page must explain the band** (Shafer, 2026-12-15: "Be sure the Laplace Band is explained in the documentation"): what it is, that it comes from the curvature at the estimate, what it assumes, and that a narrow band is confidence in the forecast rather than in the patient. Shafer chose it over a sampled posterior (more faithful tails, slower) and over no band.
4. **Warfarin and phenytoin.** Decided, 2026-12-15: offer them in TDMEngineR for the update now, schedulable after step 2 of `docs/bayesian-tdm-review.md` (the `select_eta` parameterization: warfarin fits clearance and EC50, phenytoin fits Vmax and Km). Their update works today -- warfarin's through the INR, phenytoin's through its saturable elimination -- so they appear in the measurement table with an updated curve and its Laplace band; **Suggest a schedule stays greyed for them**, with a one-line note pointing at step 2, until the parameterization lands, because the current clearance/volume fit forecasts the wrong response to a dose change in exactly the two drugs. Shafer: "I accept your decision on warfarin and phenytoin. We will revisit after step 2 is done." This agrees with decision 6: warfarin is a teaching case, which needs its update offered.
5. **Hosting.** Decided, 2026-12-15: **Posit Connect Cloud**. Shafer: "Everything will move to Connect Cloud over the next week or so. This will start on Connect Cloud." So TDMEngineR is not framed and an ordinary reload works, unlike GasEngineR on shinyapps.io's custom-domain wrapper. It inherits Connect Cloud's two known caveats, both already handled for stanpumpR: the page build is not given the query string, so a shared link's inputs are restored by `restoredInputValues()` (`R/bookmark-restore.R`) rather than by the page; and a republish destroys live sessions, so the "deploy without disconnecting" work (`docs/deploy-without-disconnecting.md`) covers it too. tdmenginer.io points at Connect Cloud.
6. **Teaching cases.** Decided, 2026-12-15: yes. "We will also want teaching scenarios for this. Warfarin is a good choice. Amiodarone is another." Draw them from stanpumpR's teaching scenarios that carry measurements, as GasEngineR draws its cases from the gas scenarios: `warfarin-bayesian-inr` (the INR update), `amiodarone-level-taper` (the loading taper, a full schedule) and `methotrexate-individualized-course` (a course). Warfarin as a teaching case means warfarin is offered in TDMEngineR at least for the update, which points decision 4 at "offer, update only". Methotrexate has no drawn range (`not_applicable` in `therapeuticRanges.csv`); its course aims at an AUC target, so it is the explicit-target case under decision 2, not a counterexample to the drawn-range default.
7. **A physiology what-if?** Decided, 2026-12-15: no physiology sliders on the TDMEngineR page. Shafer: "Yes, leave the sliders out of the TDMEngineR page. The physiology sliders are fine in stanpumpR, which is for graphical exploration. However, nobody thinks about such things when doing TDM. It will be massively confusing for clinicians in the TDMEngineR page." The what-if stays in stanpumpR, which a case reaches through *Open in stanpumpR*. This is consistent with the *Decided* rule that physiology does not reach monitoring: a slider that moved the plot but not the schedule would invite the double-counting that rule rules out, and the monitoring page keeps to one honest job.
8. **The record for the chart.** Decided, 2026-12-15: yes, a **print-styled page**. Shafer: "Yes, a print styled page." An HTML view styled for print, as the help and scenario pages already are, carrying the levels, the estimate, the schedule and the next level, with the program's intended-use statement; the clinician gets a PDF from it through the browser's Print / Save as PDF. No PDF writer or Word dependency is added. On Connect Cloud it is another route of the app.
