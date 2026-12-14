# stanpumpR against nlmixr2lib

## Acknowledgement

The data in this directory come from **nlmixr2lib**, *A Model Library for 'nlmixr2'*, by Richard Hooijmaijers, Matthew Fidler, Bill Denney and Kiranmayi Vedantham (R package, GPL ≥ 2, https://github.com/nlmixr2/nlmixr2lib). It is a library of several thousand published population pharmacokinetic and pharmacodynamic models. Each model is transcribed with:
- its paper's reference;
- the population the model was fitted to;
- its parameter estimates.

The numbers themselves belong to the **authors of each paper**, who are named in the `reference` column. We thank the nlmixr2lib authors for assembling them and making them public.

It is also credited where users and readers of the repository will see it: in the project's `README.md` and on the in-app help page *Testing and validation* (`inst/app-help/validation.md`). When the library expansion is mostly done, Steven L. Shafer will write to each of the four maintainers individually to thank them and to say what their library did for stanpumpR: the models it led to and the corrections the comparison made. Their library is meant to make published models usable, and stanpumpR is one place where that happens at the bedside (Shafer, 2026-12-01).

**stanpumpR uses nlmixr2lib's data only, never its code.** `data-raw/nlmixr2libCrossCheck.R` parses the model files as text: it reads only literal values, refuses any other expression, and never sources or runs a file. No nlmixr2lib code is copied into stanpumpR. A number nlmixr2lib transcribed never enters a stanpumpR model directly. It is a lead, and it is read in the paper itself before anything changes (`AGENTS.md`). Where nlmixr2lib leads to a paper that becomes a stanpumpR model, that model's header names nlmixr2lib as how the paper was found.

**nlmixr2lib never enters the paper archive** (Steven L. Shafer, 2026-11-28). Its package, model files and any extract of them are never uploaded into `stanpumpRPapers`, filed or digested, by the Paper Management session or the pipeline. A drug or a reference of interest found here is handled as a new drug or a new manuscript by the usual route: the paper is obtained from its publisher under its own PMID and goes through the pipeline like any other (`papers/README.md`, *nlmixr2lib never gets here*).

## What it is for

There are five questions. The first three are the cross-check's:

1. **Did both libraries read the same numbers?** For each paper that both libraries transcribed (matched by DOI or PMID to a stanpumpR digest card, or, since 2026-11-23, cited by DOI in stanpumpR's R code with no card, when the numbers are compared with the citing files alone), the script asks whether each estimate nlmixr2lib took from the paper is also among the numbers in stanpumpR's card or model code.
   - **A number found in neither is a lead to check in the PDF.** One transcription may be wrong, or the two may parameterise the model differently.
   - **Agreement is weaker evidence than it looks.** Both libraries are AI-assisted (stanpumpR's by Claude, much of nlmixr2lib's by an extraction tool), so they can share a misreading. A disagreement is the strong signal.
2. **Which papers did stanpumpR not consider?** For each drug stanpumpR already has, the script lists the nlmixr2lib papers with no digest card. Each one is a candidate source, comparison model or alternative model for the drug's model selector.
3. **Which drugs does stanpumpR not have?** The script lists the drugs nlmixr2lib models in humans that stanpumpR's Drug Library does not hold. For each, it gives the number of models and the largest study, and whether the drug is mentioned in any stanpumpR registry. A mention there is often only as an interacting drug, so it does not mean the drug is catalogued.
4. **What variability did each paper report?** A second script, `data-raw/nlmixr2libVariabilityInteractions.R`, lists the between-subject, between-occasion and residual variability nlmixr2lib transcribed for each model of a library drug, and whether stanpumpR's card for the paper records the paper's own (the rule of 2026-12-09).
5. **Which drug interactions do the models carry?** The same script lists every covariate that is another drug given with the modelled one, the estimates applied to it, and whether stanpumpR already applies the pair.

`review-2026-12-13.md` reads all five for Shafer's request of that day.

## Files

| File | One row per | Columns worth knowing |
|---|---|---|
| `summary.md` | n/a | The counts and the lead tables. Read this first. |
| `missing-drugs.md` | n/a | Every drug nlmixr2lib models in humans that stanpumpR lacks, largest study first, with the components given only in a combination product (`docs/library-expansion/combination-only.csv`) listed apart. |
| `audit.md` | n/a | Written by hand: the audit of stanpumpR's models that these tables support (2026-11-23), what each kind of unmatched number turned out to be, the findings that need action, and the larger models stanpumpR has not considered. |
| `shared-papers.csv` | nlmixr2lib model of a shared paper | `estimates`, `foundInCard`, `foundInCode` and `foundInNeither` count non-residual estimates. `notFound` names the leads. `closestModelOfPaper` marks the model of each paper whose numbers stanpumpR prints most of; a paper often holds several models (a reference fit, a pooled fit, one per formulation), and stanpumpR implements at most one. `implementedDrug` is true when the card, or the citing code, names a `R/drugs_` file. A paper with no card has an empty `card` and its DOI in `citation`. |
| `shared-parameters.csv` | estimate | `printed` is the number as nlmixr2lib wrote it (inside `log()` where it was written that way). `source` is nlmixr2lib's own note of where in the paper it came from. `inCard` and `inCode` say how the number was found: `exact`; a unit factor such as `/60`, `x1000` or `/100`; `exp ...` for a bare log-scale value; or `fraction ...` for a logit read as the fraction it stands for. Blank means not found. `residual` marks residual-error terms, which are never leads. |
| `candidate-papers.csv` | nlmixr2lib model, of a library drug, whose paper has no card (including papers the code cites, which are also compared in `shared-papers.csv`) | Sorted by drug, then by study size. Gives the population (n, age and weight ranges, disease) the model selector needs. |
| `candidate-drugs.csv` | drug not in the Drug Library | `models`, `largestStudyN`, `largestStudy`, `mentionedIn`, and every model (`allModels`). |
| `variability-interactions.md` | n/a | Written by `data-raw/nlmixr2libVariabilityInteractions.R`: counts, the variability of the models stanpumpR runs that their cards do not yet record, and the interactions where both drugs are in the Drug Library. |
| `variability.csv` | variability term of a model of a Drug Library drug | `kind` (IIV, IOV or residual), `value` as printed (a variance, `omega^2`, or a residual SD), `cvPercent` (`100 sqrt(exp(omega^2) - 1)`, which assumes the eta enters exponentially), `fixed`, `block` (the covariance block it belongs to), `inUse` (the model of a paper behind a model stanpumpR runs) and `cardRecordsVariability` (the card has its `### Variability` section). |
| `interactions.csv` | co-medication covariate of a model | `victim`, `perpetratorInLibrary`, `covariate` and its `description`, `effects` (the estimates applied to it, as printed), `appliedAs` (the `model()` line), `inStanpumpR` (the pair is in `inst/extdata/antiseizureInteractions.csv`, and whether this paper is its source) and `bothInLibrary`. |
| `larger-studies.csv` | paper with no card | A paper on a library drug that studied at least twice as many subjects (and at least 100) as the largest paper the drug's card or code names; mechanistic, meta-analytic, animal, simulated and response-only models left out. |
| `pd-interactions.csv` | pharmacodynamic interaction | Written by `data-raw/nlmixr2libVariabilityInteractions.R` (2026-12-14). `form` "two drugs in one effect model" (a response surface or the like: a potency parameter per drug, or an interaction term such as Greco's, with a second drug named) or "co-medication covariate on a pharmacodynamic parameter"; `potency`, `interaction` the estimates as printed; `libraryDrugs` the Drug Library drugs named. Fits in other species and in vitro are left out. |
| `genetic-covariates.csv` | genetic covariate of a model | Written by the same script (2026-12-14). Every covariate that names a gene, a variant or a metaboliser phenotype (CYP3A5 expresser, CYP2C9*3 count, SLCO1B1 rs4149056, NAT2 acetylator...) and is not a co-medication, with the estimates applied to it and the `model()` line; `inLibrary` (a Drug Library drug) and `inUse` (a paper the drug's code names). A "genotype not measured" indicator is left out. |
| `covariates-not-applied.csv` | covariate effect | Written by the same script (2026-12-14). Every `e_` estimate nlmixr2lib transcribed from a paper an implemented drug names (its source or a cross-check) whose number is not in the drug's code: `recorded on the card, not in the code` (the model holds the covariate at its reference, or the paper is only a check, or the code writes the effect another way) or `in neither card nor code`. |
| `qt-herg.csv` | model of the QT interval or hERG | Written by the same script (2026-12-14). Every human model whose text names the QT interval or hERG (QTc, dQTc, hERG, IKr, torsades; not the PBPK models' tissue flow `Qt`): `form` says whether the QT interval or hERG is its endpoint (a concentration-QTc model, a thorough QT study) or its description only reports a QT finding (`said`, the sentence), with the slope and related estimates, the Drug Library drugs it names and the digest card. A lead for the paper; the card records what the paper says (`papers/digests/README.md`, *QT and hERG*). |
| `autoinduction.csv` | model whose clearance changes with exposure or time | Written by the same script (2026-12-14, Shafer: autoinduction "is exactly what needs to be in the model" of the pharmacokinetic interaction engine). Found by its text, then classed by what its own equations do (Devin on PR 1328): a clearance followed through the variables it is built from, and the elimination terms of the central compartment's equation, changes when it reaches a state that is not a pharmacokinetic compartment (an enzyme pool, an inhibition compartment), time, the dose, or a covariate named for the mechanism. `kind` is then `enzyme induction (autoinduction)`, `inhibition of its own clearance` (auto-inhibition, inhibited enzyme synthesis, inactivation), `induction and inhibition`, `dose-dependent clearance`, `time-dependent clearance` (mostly antibodies), `in vitro enzyme kinetics`, or `mentioned, not in the model's equations` (an extraction that left the mechanism out, Freyer's ifosfamide, or a kinact that is target binding, Demin's). The direction is read from the description where no negation stands just before it. With the estimates involved, the Drug Library drugs it names and the digest card; the handoff's reason `autoinduction` covers every kind for a Drug Library drug. |
| `paper-management-handoff.csv` | paper to obtain or card to re-read | Written 2026-12-13 for the Paper Management session at Shafer's request. `action` `download` (obtain if the archive lacks it, then digest) or `reread` (an existing card); `reason` `source_of_a_stanpumpR_model_no_card`, `larger_study_than_the_drug_s_own`, `interaction_covariate` or `variability`; `detail` what nlmixr2lib saw. Written by `data-raw/nlmixr2libVariabilityInteractions.R`. |
| `review-2026-12-13.md` | n/a | Written by hand: the reading of these tables for Shafer's four questions of 2026-12-13 (drugs, papers, variability, interactions). |

## How a number is matched, and what that cannot tell you

The script collects every number written in stanpumpR's digest card for the paper. It does the same for the model files the card names, and then looks for nlmixr2lib's value among them:
- **Exactly:** equal to the printed digits.
- **Under a unit factor:** minutes against hours, mass prefixes, or percent against a fraction, to within 0.5%.
- **As exp() of the value:** for a bare log-scale number.
- **As the fraction a logit stands for:** for a parameter named `logit...`, which nlmixr2lib writes as `log(p/(1-p))` (the script reads the odds) or as a bare log-odds, and stanpumpR prints as the fraction `p` (added 2026-11-23).

A match means the number was transcribed, not that it sits in the right place: a small integer or 0.75 can match by coincidence. A miss can come from:
- a different parameterisation: a rate constant where stanpumpR has a clearance, or a different reference patient;
- a conversion the script does not try;
- a covariate stanpumpR deliberately does not apply.

So every row is a lead for a person to read, never an automatic correction.

## Rerunning

Base R only. From the repository:

```bash
git clone --depth 1 https://github.com/nlmixr2/nlmixr2lib /tmp/nlmixr2lib
```

```bash
LC_ALL=C Rscript --vanilla data-raw/nlmixr2libCrossCheck.R /tmp/nlmixr2lib .
```

It takes about two minutes and rewrites every file here, `summary.md` included. Then, for the variability and interaction tables (about a minute; it reads the first script's outputs):

```bash
LC_ALL=C Rscript --vanilla data-raw/nlmixr2libVariabilityInteractions.R /tmp/nlmixr2lib .
```

The hand-written files (`audit.md`, `review-2026-12-13.md`) are not rewritten. `summary.md` records the nlmixr2lib version and commit, and stanpumpR's commit. The first run was against nlmixr2lib 0.3.2.9000 (e2b902f, 2026-11-06).
