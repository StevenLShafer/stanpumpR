# Amiodarone: therapeutic drug monitoring, and the variability its model lacked

Dated 2026-12-09.

Steven L. Shafer asked that amiodarone be added to the drugs that need therapeutic drug monitoring, and said the data of Pollak, Bouillon and Shafer were likely on his Google Drive. Amiodarone was already in this review's inventory, in Tier 2, with assay class C. This page records three things:

- its move to Tier 1;
- what the authors' own files hold;
- the variability re-estimated from their data, including the residual error Pollak 2000 never printed.

It also lists the other published models with variability.

## Why amiodarone belongs in Tier 1

The library's oral model is Pollak 2000 (PMID 10872646, card `PMID_10872646`). Its terminal half-life is 55 days, so a patient is not at steady state for many months. A level drawn before then cannot be compared with a fixed therapeutic range, because the level is still rising. What a level can do early is show, through a model, where the patient is headed.

That was Pollak's own argument for monitoring in the authors' 1999 drafts. It is the case Bayesian updating is built for: a prior from the population, sharpened by each level as the dosing history accumulates.

The class stays C. No FDA-cleared assay exists, and levels are sent out to a reference laboratory (`hospital-drug-assays.md`). A level that takes days to return still serves a drug whose concentrations change over weeks.

## What the paper prints, and what it does not

The card holds every variability term the paper prints:

- **Between-subject variability (IIV)**, exponential, expressed as %CV in the log domain. The parent has V2/F 58.4%, CL1/F 31.2% and CL2/F 56.2%; V1/F could not be estimated. The metabolite has V1 21.2%, V2 108.6%, CL1 30.4% and CL2 44.4%.
- **Residual error model.**
  - The parent's is combined: Cobs = Cpred (1 + eps1) + eps2.
  - The metabolite's is proportional.
  - Neither variance is printed.

The paper was re-read on 2026-12-09 from the page images of Table II and the Methods, and its whole text was searched. Neither residual variance is anywhere in it (the card's `source_read`).

## What the authors' files hold

Shafer's Drive was searched on 2026-12-09 through the Google Drive connector, read only. Nothing from it is in this repository except the summary numbers below. The files are unpublished and include patient data.

- **The 1999 drafts** of the manuscript (June 30, July 2, August 9). They describe the same model and error structure as the paper, and print no residual value.
- **The Table II spreadsheet** (`AmioNonmem_Table2.xls`). It is the published table: typical values, %SE and %CV, with no residual.
- **A NONMEM control stream adapted for a course** (`control.amiodarone.txt`). Its own header says it "is NOT the control file used in the paper". It fits a proportional error to both moieties, from an initial sigma squared of 0.5, and holds no estimate.
- **A 2018-2019 dosing-nomogram project** (`Individuals.xlsx` and its R scripts). It holds post hoc individual parameters for 77 patients. Their clearances have a geometric mean of 229 L/day, Table II's value, and a log-domain SD of 0.30, against the published omega of 0.31.
  - Its V1 and CL2 are the same in every patient (1021 L and 516 L/day), not the paper's 882 and 588.
  - So they come from a different run, whose output was not found. The same values are in a 1999 spreadsheet (next), so that run is from 1999.
- **The paper's own patients** (`Last_concentrations1.xls`, saved 1999-07-02, in the folder "CPT Amio NONMEM Paper"). Found later on 2026-12-09.
  - Its sheets list the 77 patients by their original patient numbers, which are the dataset's IDs. 76 of the 77 are in `amiodarone.csv` (patient 4024 is not), with 623 levels of each moiety. Of those, 610 amiodarone and 612 desethylamiodarone levels are above 0. The paper reports 605 amiodarone levels; the difference is not explained.
  - Its sheet "Time=0" holds each patient's post hoc parameters from the published run: V1 is 882.18 L in every patient, Table II's value, and the geometric mean CL1 is 227.8 L/day (Table II: 229).
  - So the paper's cohort can be singled out, which this page first said it could not, because the match was tried on the nomogram file's own sequence numbers.
- **The dataset** (`amiodarone.csv`, also `amiodarone.txt`). It has dosing histories as daily infusions in mg/day, time in days, and serum levels of amiodarone and desethylamiodarone in mg/L.
  - 109 patients, 811 amiodarone and 813 desethylamiodarone levels above zero.
  - That is more than the paper's 77 patients and 605 levels, so it is a later or larger extract of the same Halifax clinic. The paper's patients are 76 of them (above).
- **NONMEM output files.** Those found belong to the later liver (ALT) and corneal models, not to this one. No output for the published model was found.

## The variability, re-estimated with NONMEM

Shafer, a co-author, decided on 2026-12-09: "Ask the Paper Management session to estimate the priors from the original data, which you found. NONMEM is accessible to Claude. Also, the Bouillon work was done 27 years ago. NONMEM has advanced considerably, so the estimates will likely be better. As long as the card explains where the numbers came from, I'm perfectly happy with new estimates and a digest that gives new numbers."

That session ran it the same day on Shafer's computer and recorded it on the card `PMID_10872646`, in its section on the re-estimate (PR #1257, merged on 2026-12-10). The card gives the method, every fit's numbers and which omegas the data support. This page gives a summary.

- **The method, as Shafer set it.** Every typical value FIXED at Table II; only the IIV and the residual estimated.
  - NONMEM 7.5.1, FOCE with interaction.
  - Both moieties fitted together, the metabolite formed from all of the parent's clearance. The paper fitted the metabolite afterwards, from each patient's post hoc parent.
  - The omegas were added one at a time, starting with all of them at 0.
- **Only the omegas and sigmas are new.** Shafer, 2026-12-09: "Use the THETA estimates that we published. The new models fixed the structural parameters to those reported by Bouillon. The only new parameters should be OMEGA and SIGMA."
  - The library's `amiodarone` and `desethylamiodarone` already run on Table II's typical values (`R/drugs_amiodarone.R`, `R/drugs_desethylamiodarone.R`), so the re-estimate changes nothing in them.
  - The full fits tried before this method, which also estimated the typical values, are not used. The card mentions them only to say so.
- **Four fits.** The paper's 76 patients and all 109, each with two residual models:
  - log-transformed, the form stanpumpR's update uses;
  - the paper's own: proportional plus additive for the parent, proportional for the metabolite.
- **Which omegas the data support.** Four, in every fit: CL1/F, V2/F, CL2/F and the metabolite's clearance. The metabolite's volume and peripheral terms are not supported, nor is the parent's V1, which the paper also could not estimate.

The log-transformed fits, as log-domain SDs, with the CV the slider would show:

| | Table II | Paper's 76 patients | All 109 patients |
|---|---|---|---|
| CL1/F | 0.312 | 0.32 (33%) | 0.39 (40%) |
| V2/F | 0.584 | 0.86 (105%) | 0.95 (121%) |
| CL2/F | 0.562 | 0.82 (98%) | 1.08 (149%) |
| Desethylamiodarone CL | 0.304 | 0.27 (28%) | 0.29 (29%) |
| Residual, amiodarone | not printed | 0.28 (29%) | 0.31 (31%) |
| Residual, desethylamiodarone | not printed | 0.24 (25%) | 0.23 (24%) |

The paper's error model on the 76 gives similar omegas (0.31, 0.86, 0.71 and 0.30). Its residual is 19.4% proportional plus 0.17 mg/L additive for amiodarone, and 21.9% for desethylamiodarone.

How to read these figures:

- **On the paper's own patients the clearances reproduce Table II.** V2/F and CL2/F come out wider. The card offers a reading it did not test: with every typical value fixed, the peripheral omegas take up what the paper's own estimated typical values and its sequential fit of the metabolite absorbed.
- **The peripheral omegas are poorly determined.** Shafer, 2026-12-09, on the card: "V2 and CL2 are typically poorly known. Early concentrations speak to V1. Late concentrations so speak to CL1. Peripheral compartments are usually less well known. Their estimates may include fitting a lot of noise."
  - These data are troughs over months, with 11 levels in the first week. They inform CL1/F well, since the steady-state level is the dose rate over CL1/F.
  - They inform V2/F and CL2/F only through the slow approach to steady state and the washout. CL2/F's omega has the most shrinkage (31-37%).
  - So V2/F's and CL2/F's omegas are partly noise, and the well-determined terms for the update are CL1/F's and desethylamiodarone's clearance's.
- **The 33 patients outside the paper's cohort widen every omega.**
- **Standard errors exist only for the fits with the paper's error model.** They come from NONMEM's covariance step, which Shafer then dropped: "It is **very** slow, and not very accurate. Bootstrap is better, if needed". A MAP update such as stanpumpR's uses omega and sigma as point values.
- **It agrees with the first estimate in R** (next section) where the two overlap. On all 109 patients the log-transformed residual is 0.31, against 0.316 in R with the published IIV.

Which of the four fits the update would use is a `[decision]` for Shafer, on the card.

## The first estimate, in R

Before the NONMEM re-estimate, the residual was estimated in R from the dataset, with the published model held fixed. It is kept as a record and as a check:

- Table II's typical values: V1/F 882 L, V2/F 12,700 L, CL1/F 229 L/day, CL2/F 588 L/day.
- Its IIV, taken as log-domain SDs as the authors describe them: V2 0.584, CL1 0.312, CL2 0.562, none on V1.

The method:

- Each daily dose enters as a constant 24-hour rate, as in the paper.
- The marginal likelihood is integrated over each patient's random effects by the Laplace approximation, which is the objective NONMEM's FOCE with interaction approximates.
- The 13 amiodarone levels recorded as 0 are left out.
- The metabolite follows the paper's sequential method. Each patient's parent is held at its post hoc estimate, and the metabolite is formed from all of the parent's clearance.
- The scripts were run in a scratch directory and are not committed.

| Model of the residual | Amiodarone (109 patients, 811 levels) | -2 log-likelihood |
|---|---|---|
| Proportional plus additive (the paper's structure) | 26.0% proportional, plus 0.087 mg/L additive | 1317.2 |
| Proportional | 27.4% | 1323.9 |
| Log-normal (the form stanpumpR's update uses) | log-domain SD 0.316, a CV of 32% | 1400.1 |

| Model of the residual | Desethylamiodarone (109 patients, 813 levels) |
|---|---|
| Log-normal, by the paper's sequential method | log-domain SD 0.242, a CV of 25% |

How to read these figures:

- **The likelihoods are on one scale.** The log-normal's includes the Jacobian of the log transform.
- **The paper's structure is supported.** The additive term improves the proportional fit by 6.7 points for one parameter (p about 0.01). Its size is close to the assay's limit of quantitation, 0.1 mg/L, which is what the paper said it was there for.
- **The tails are heavy.** At the log-normal fit, each patient's post hoc residuals have an SD of 0.28 on the log scale. Their robust SD (from the median absolute deviation) is only 0.21, and 1% of levels lie more than 2.5-fold from the individual's curve. Heavy tails are why the proportional model fits better than the log-normal: the log scale stretches the occasional very low level.
- **The residual is not early-phase misfit.** Levels drawn after day 180, near steady state, have the same post hoc SD (0.29; robust 0.24).
- **For comparison, the spread around the typical curve** (the population prediction, no individual fit) is 0.58 on the log scale. That is what a level must correct.

**A check of the IIV.** With the typical values still fixed, the between-patient variability was re-estimated as well, with a proportional residual:

| | Published | Re-estimated on this dataset |
|---|---|---|
| CL1/F | 0.31 | 0.50 |
| V2/F | 0.58 | 0.87 |
| CL2/F | 0.56 | 0.70 |

The figures are log-domain SDs. The objective improved by 69.6 points for three parameters.

The residual barely moved: 26.2%, against 27.4% with the published IIV. So the residual is robust to that choice, and the wider IIV is this larger cohort's. Part of it may be the typical values: they were held at the 77-patient estimates, and any difference between the two cohorts' typical patients is pushed into the IIV.

What these numbers are, and are not:

- **Not the paper's estimate.** They come from a larger extract of the same clinic's data, fitted before the paper's own 76 patients were identified. The paper's typical values are held fixed throughout, and its IIV is held fixed too except in the check above. Any misfit of those values to the larger cohort is absorbed into the residual, so the residual is, if anything, an overestimate of the paper's own. The wider IIV of the check was fitted on all 109 patients, not the paper's 76. The NONMEM re-estimate (above) separates the two: on the 76 the clearances' omegas reproduce Table II, and V2/F and CL2/F come out wider there too.
- **The residual carries more than assay error.** The levels were drawn in clinic during long-term outpatient therapy. The residual also carries missed or extra doses, timing, and the 24-hour-infusion approximation of a daily tablet. That is the right residual for monitoring outpatients, which is what Bayesian updating of amiodarone would do.

## Other published models with variability

A PubMed search on 2026-12-09 found three population models besides Pollak 2000. Only one of them, Korth-Bradley's, has its variability on record, on its card; the other two abstracts print none. The search was stopped early, so it is not exhaustive:
- "amiodarone population pharmacokinetics": the first 40 of 85 hits.
- "amiodarone NONMEM": all hits.
- "desethylamiodarone population pharmacokinetic": all hits.

The searches for children, Japanese cohorts and Bayesian TDM, and the related-article lookups, were not run.

- **Hirai 2022** (PMID 35786602, *Biol Pharm Bull* 45:948-954).
  - The cohort: 81 Japanese adults, at one Tokyo hospital from 2015 to 2019, followed for a median of 446 days. They had 408 trough levels each of amiodarone and desethylamiodarone, collected retrospectively from routine TDM.
  - The model: one compartment for each moiety. Amiodarone clearance is 7.9 L/h (190 L/day, near Pollak's 229 L/day; the abstract does not give the route, and the troughs were drawn during maintenance) and desethylamiodarone's apparent clearance 10.3 L/h. Median troughs were 0.49 mcg/mL for amiodarone and 0.43 for desethylamiodarone. Glucocorticoids lower desethylamiodarone's clearance by 35%.
  - It is the only model besides Pollak's fitted to long-term troughs of both moieties, which is the setting monitoring would serve. Its abstract gives no variability.
  - Not in the archive; a register row asks for it.
- **Korth-Bradley 1996** (PMID 8877675, card `PMID_8877675`). This is the source of the library's `amiodaroneIV` (`R/drugs_amiodaroneIV.R`).
  - The cohort: 245 patients given intravenous amiodarone for acute ventricular arrhythmia; two compartments.
  - The card was written from the full text. Its Table I gives the intersubject variances (omega) as 1.52 for clearance, 0.37 for V1, 0.37 for V2 and 0.44 for Q. As variances of proportional random effects these are CVs of roughly 120%, 60%, 60% and 65%. The bracketed percentages beside them are the estimates' precision.
  - The residual variance is 0.53, with an additive-proportional mixing parameter of 0.48. It cannot be turned into a CV without the model's own definition of that mixture.
  - These describe acute intravenous therapy, sampled for a mean of 6 days. They do not transfer to long-term oral dosing.
- **Vadiei 1997** (PMID 9243354, *J Clin Pharmacol* 37:610-7).
  - A single intravenous dose of 5 mg/kg, in patients from three studies of the same sponsor's programme. Four compartments; no covariate kept.
  - Its abstract gives no typical values and no variability.
  - Not in the archive; a register row asks for it, at lower priority, since it is intravenous.

Related but not population PK models of amiodarone:
- **Pollak and Shafer 2004** (PMID 15060512): serum amiodarone against ALT, a hepatotoxicity model.
- **Kashima 2005** (PMID 16204949): 345 Japanese inpatients on long-term oral therapy, not a population model. Its abstract calls the individual variation in amiodarone's pharmacokinetics comparatively small.
- **Hirai 2025** (PMID 40289268, carded): a digoxin model with desethylamiodarone as a covariate.

## What it means for stanpumpR's Bayesian update

The update fits two factors: a clearance factor and a volume factor. The volume factor moves every volume and intercompartmental clearance. Both factors take one between-patient variability, and the residual is log-normal (`R/bayesian.R`). The defaults since 2026-12-09 are 35% and 23%, the library's medians.

For amiodarone, the NONMEM re-estimate's log-transformed fits (above) give each of them:

- **Between-patient variability on clearance.** CL1/F's log-domain SD is 0.32 on the paper's 76 patients (the slider's 33%) and 0.39 on all 109 (40%). The default of 35% lies between.
- **Between-patient variability on volume.** The volume factor also carries CL2/F, so it would want V2/F's 0.86 and CL2/F's 0.82, about 100%. That is far wider than one slider value allows for both factors, and those two omegas are partly noise (above). It matters only in the first months: at steady state the level is the dose rate over CL1/F alone.
- **Residual.** The log-domain SD is 0.28 on the 76 (29%) and 0.31 on the 109 (31%), against the default of 23%.

So with amiodarone's own numbers, one level weighs 1.3 times the prior on clearance: (0.319/0.280)^2 on the paper's 76 patients, 1.6 on all 109. At the defaults it weighs 2.2 times. The heavy tails add a caution: one discordant level can move the estimate further than the population warrants, and a second level is what shows whether it was real.

## How uncertain a drug's own prior is

Shafer asked on 2026-12-09 whether amiodarone should carry its own priors, weighted by their own uncertainty: "EVERY statistic from a data set has uncertainty, unless the statistic has sampled the entire population."

A drug's omega is uncertain in two ways:

- **Sampling error.** With about 77 patients, the standard error of log omega is about 1/sqrt(2(n - 1)), or 0.08. Shrinkage and a model with many parameters make it larger. The NONMEM re-estimate's covariance step, on the paper's 76 patients with the paper's error model, gives 0.15 for CL1/F, 0.12 for V2/F, 0.26 for CL2/F and 0.11 for desethylamiodarone's clearance. Those are worked from each variance's standard error by the delta method, and Shafer counts the covariance step as not very accurate. All are larger than 0.08, and all are below the spread between studies (next).
- **Transfer to another setting.** One study's omega describes its own patients, under its own covariate model, assay and sampling. The archive's cards measure this. The first-pass extraction behind the 2026-12-09 defaults (one value per card) was split into the spread between studies of the same drug and the spread between drugs:

| Log-domain SD of the variability across cards | Between studies of one drug | Between drugs | All cards |
|---|---|---|---|
| Between-patient, clearance (60 drugs with two or more cards, 149 cards) | 0.36 (robust 0.31) | 0.28 | 0.46 |
| Between-patient, central or total volume (34 drugs, 74 cards) | 0.45 (robust 0.44) | 0.38 | 0.59 |
| Proportional residual (51 drugs, 121 cards) | 0.50 (robust 0.41) | 0.24 | 0.56 |

How to read the table:

- Studies of the same drug disagree more than drugs do. For clearance, 15% of pairs of studies of one drug differ more than twofold; for the residual, 30%.
- The extraction is a first pass. A misread scale (a variance taken as an SD, or the reverse) adds to the spread between studies, but the robust estimates, which such errors barely move, say the same.
- Part of the spread between studies is the covariate model: a study that explains more has a smaller omega. That part is not error when a model's omega is used with that model's own covariates, which is how stanpumpR would use it.
- As a hierarchical model with these figures, one study's omega would get about 37% of the weight against the library's median, and the omega for a new clinic would remain uncertain by about 0.42 on the log scale, most of the whole spread.

Integrating that uncertainty out gives a Student-t distribution in place of the normal:

- An omega uncertain by 0.42 on the log scale behaves like an inverse-gamma prior on its square with about 4 degrees of freedom. A residual uncertain by about 0.5 behaves like one with about 3.
- In the update's objective, eta^2/omega^2 becomes (nu + 1) log(1 + eta^2/(nu omega^2)). A heavy-tailed prior lets two or more levels that agree show a patient who is truly unusual.
- The residual has two cases, which differ:
  - An uncertain sigma is shared by all of one patient's levels. Integrated out, it gives a multivariate t: every level is trusted a little less, and no single level is singled out.
  - A heavy-tailed error in each level, with its own t, discounts one level that disagrees with the rest. Amiodarone's own residuals have such tails (above), from missed doses, timing and the like. This is the form that guards against one wrong level.
- The estimate then depends on omega and sigma themselves, not only on their ratio. The objective is no longer convex, so a search that starts at the population may stop at the wrong one of two modes when one level conflicts with the prior. A grid or quadrature over the two factors finds both.

**[decision] for Shafer.** Three questions:

- Should amiodarone carry its own values once per-drug values are adopted? Settled in principle: the card carries them, with where they came from (PR #1257). The typical values are the published ones, and only the omegas and sigmas are new (Shafer, 2026-12-09, above). Every one of the four fits is on that footing. Which of them the update would use (the paper's 76 patients or all 109, a log-transformed residual or the paper's error model) is a `[decision]` on the card.
- Should a drug's omega and sigma be used as fixed values, or with their uncertainty, as Student-t forms? If with their uncertainty, should the degrees of freedom come from the library-wide spread between studies (the table) or be set per drug?
- For a drug with several published models, should the spread between them set its degrees of freedom?

Nothing in the code changed. How a drug's own published variability should replace the defaults is still undecided (`../bayesian-tdm-review.md`, the update of 2026-12-09).
