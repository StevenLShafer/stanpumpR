# Adding a drug to stanpumpR

stanpumpR is designed so that adding a drug is a small, self-contained change — the goal is to
let outside investigators contribute and maintain the pharmacokinetics for individual drugs.
A new drug touches **seven** things: the model, its row in the defaults CSV, its test, its help page, its
pregnancy registry row, its therapeutic-range row and its FDA package insert. For every drug in the CSV, the
tests fail without its help page (`test-help-drugs.R`); a drug with a `Category` also needs its pregnancy row
(`test-pregnancy.R`), its therapeutic-range row (`test-therapeutic-ranges.R`) and its FDA label (the PDF in
`papers/labels/` and its row in `inst/extdata/fdaLabels.csv`, or a row saying why there is none:
`test-fda-labels.R`, and in CI `checkFdaLabels()`; see `papers/labels/README.md`), as does a
metabolite of one (a therapeutic-range row only), while the carrier gases and ventilation, with no
`Category`, need none of them. Nothing detects a missing test file, so that one is on you. None of the engine code needs to change.

> Every model must handle body size the stanpumpR way — see
> [weight-adjustment.md](weight-adjustment.md) and step 1 below. This is a requirement, not an option.

> Every model must also carry its **therapeutic reference range** as the band, wherever one is
> established for the analyte it plots, and its help page must say where the range came from —
> or, when there is none, why. See *The therapeutic range* in step 2. This too is a requirement.

> **Step zero: look for the drug before you start, in the open PRs' CHANGED FILES.** Several
> Claude sessions run at once on different threads, and they collide. Before ANY edit for the
> drug — the model, the CSV row, the test, the help page, the pregnancy or therapeutic-range
> row, a registry row — check master's recent commits and every open pull request:
>
> ```bash
> name=<name>
> git fetch origin master -q || { echo "PREFLIGHT FAILED: cannot fetch master"; exit 1; }
> git log --oneline -i -G "$name" origin/master -15                 # merged recently
> prs=$(gh pr list --state open --json number --jq '.[].number') ||
>   { echo "PREFLIGHT FAILED: cannot list open PRs"; exit 1; }
> for n in $prs; do                                                 # in flight
>   d=$(gh pr diff "$n") || { echo "PR $n: COULD NOT READ -- check by hand"; continue; }
>   printf '%s' "$d" | grep -qi "$name" && echo "PR $n mentions $name"
> done
> ```
>
> Every step fails LOUDLY on purpose. `gh pr diff` writing nothing because it errored looks
> exactly like a PR that does not mention the drug, and a `gh pr list` that fails gives an
> empty loop that looks exactly like "no open PRs" — so an unchecked PR would read as a clean
> result. A safety check that passes silently when it could not run is worse than no check,
> because it manufactures confidence. Chain the fetch too: a stale `origin/master` searched
> successfully is the same trap.
>
> Search the **diff content**, and search master as well as the open PRs. Titles and branch
> names are no good: a branch may be called anything, and the PR that added ephedrine was
> `claude/magical-faraday-0ol951`. Changed *paths* are not enough either — of the 18 files
> that PR touched, only four had "ephedrine" in the path, while `drugDefaults_global.csv`,
> `therapeuticRanges.csv`, `pregnancyRegistry.csv` and the vasoactive registry each carried a
> row for it under a name that matches nothing. A drug that is only a row in shared files is
> invisible to a path search. And master matters as much as the open PRs: the ephedrine drug
> was *merged* while the PR removing it was open.
>
> Use `-G`, not the `-S` pickaxe: `-S` reports only commits that change the NUMBER of
> occurrences, so a commit that edits an existing row leaves no trace in it. On this repository
> `-G 'ephedrine'` returns 12 commits and `-S` returns 7, and the five it misses include two
> that corrected an existing ephedrine line — exactly the "someone is working on this right
> now" signal the check exists to catch. Twice in October 2026 two sessions did the same work in parallel and one PR
> had to be closed as superseded; once, two sessions added and removed the same drug on the
> same day. See the concurrency rules in `AGENTS.md`.

> Prerequisite: read the [architecture map](architecture.md) first if you haven't. You only
> need to understand the *drug library* pattern, not the closed-form solver.

## Where candidates come from

Papers reach the library two ways: a contributor brings one, or the weekly
[literature watch](literature-watch.md) finds it. The watch is a scheduled Claude Code
routine that searches PubMed for new pharmacokinetic studies of every drug already in the
CSV and emails the maintainer the promising ones with an assessment. Either way the work
below is the same, and it starts from the full paper, never from an abstract.

## Arterial pharmacokinetics are preferred

Where a source fits arterial and venous samples, or several sources differ in sampling
site, use the arterial parameters (Steven L. Shafer, 2026-11-26). The brain sees the
arterial concentration, and so do the other organs that act on the drug, such as the
liver and the kidneys. A venous sample has passed through the tissues of the limb and
leads or lags the arterial concentration depending on whether drug is entering or leaving
them, most of all in the first minutes after a bolus. A model fitted with a sampling-site
covariate is therefore evaluated at its arterial setting. A venous-only source is still
used where it is the best available, and its header and help page say that it is venous.
Ciprofol (Liu 2024) was the first case: arterial sampling is the reference of its
equations.

## A two-stage source: do not trust its summary parameters

Where a paper fitted each subject separately and then averaged the parameters -- the two-stage
approach -- **the printed means may not describe the data at all**, and must not be transcribed into
a model as though they did (Steven L. Shafer, 2026-11-27). Simulate the subjects, pool them on a
reasonable grid of points, and refit a single model to that.

The failure is not sampling noise, so a standard error does not capture it. Averaging a parameter
over subjects is an operation with no pharmacokinetic meaning, and it is worst for whichever
parameter is most skewed across them -- usually a rate constant or a half-life, because one slow
subject drags an arithmetic mean a long way. The surviving parameters can look perfectly healthy
while one is badly wrong, which is what makes this hard to spot.

**The worked case is de Groot 1994** (methylergometrine, six men; `papers/digests/DOI_10.1007_bf03257449.md`,
section *What this paper actually supports*, which carries every number below).

### The procedure

1. **Close each subject.** A two-compartment model needs four non-redundant quantities per subject;
   CL, Vss and both half-lives are the common case, and
   `V1 = CL / ((alpha+beta) - alpha*beta*Vss/CL)`, which is linear in 1/V1 and so has a unique root.
   Before writing that a model cannot be closed, count the non-redundant parameters.
   **Unique is not the same as physical: check the result before simulating it.** Four quantities
   that each look reasonable can close to a model that is not, because nothing in the arithmetic
   constrains the denominator. Require V1 > 0, V2 = Vss - V1 > 0 and k10, k12, k21 all positive, and
   round-trip the eigenvalues back to the printed half-lives. CL = 1, Vss = 1.2, alpha = 2, beta = 1
   gives V1 = 1.667 against a Vss of 1.2, so V2 is negative; a source whose printed values do that
   is inconsistent with a two-compartment model and must be reported, not simulated. (All six of
   de Groot's men and the 1995 women's mean set are admissible; the check costs nothing and the
   failure is silent.)
2. **Simulate each subject** on his own closed model, in the form the study actually used -- a short
   infusion is not a bolus when the distribution half-life is minutes.
3. **Take the MEDIAN at each time**, not the mean and not the whole cloud. Least squares over the
   pooled cloud lets one outlying subject torque the model off its centre; the median demotes him to
   one of n. With simulated data there are equal numbers at each time, so no n-weighting is needed.
4. **Fit the medians by OLS on the LOG concentrations.** That is scale-free, has no variance model to
   misidentify, and is in the same currency as the goodness-of-fit criteria below. Extended least
   squares is not the answer here: its variance power is unidentifiable from noise-free medians (the
   objective falls monotonically with theta and has no interior minimum), so it would have to be
   fixed at 1 on physical grounds anyway. Weighting still matters -- unweighted least squares on the
   medians fixes the outlier and leaves the heteroscedasticity, and on de Groot it put Vss 11% and
   t1/2beta 20% low.
5. **Score with MDPE and MDAPE** (Varvel, Donoho and Shafer 1992, PMID 1588504;
   `papers/digests/PMID_1588504.md`), PE = 100 (measured - predicted) / predicted, the denominator
   being the PREDICTED concentration. Expect **MDPE to discriminate and MDAPE not to**: MDAPE floors
   at the between-subject spread rather than the estimator's quality, and its ranking can change with
   the pooling. Do not minimise MDAPE directly -- it buys the criterion with bias, by writing the
   outlying subject off.

### Where the grid starts is the largest single choice

**Include the model's own concentration at time zero, where it is not zero.** For an intravenous
bolus that is `dose / V1`, the intercept the curve extrapolates back to. It is not a physical
concentration -- at time zero the drug has not left the injection site -- but it is intrinsic to the
mammillary model with injection into the central compartment, which is the model being fitted, and it
is where V1 lives. Including it anchors the fit to the median of the subjects' own intercepts and
makes the grid's start almost irrelevant. On de Groot, over starts of 1 to 10 minutes:

| grid start | V1 without t = 0 | V1 with t = 0 |
|---|---|---|
| 1 min | 16.57 | 16.33 |
| 3 min | 18.98 | 16.88 |
| 5 min | 21.71 | 16.77 |
| 10 min | 21.12 | 16.03 |
| **spread** | **31%** | **5%** |

and the anchored answer sits on 16.35 L, the median of the six subjects' individual V1, which is what
anchoring to the median intercept must give.

**Where the intercept is zero, the start matters and must be chosen.** Every model has an intercept;
for an absorption input it is exactly zero, by the equations as much as by logic. Oral into one
compartment is `A exp(-alpha t) - A exp(-beta t)`, and at t = 0 both exponentials are 1, so the
intercept is A - A = 0 (Steven L. Shafer, 2026-11-27). A zero intercept carries no information in a
log fit, and `log(0)` would stop step 4 outright, so it cannot serve as the anchor. Then **begin at
the study's first POSITIVE post-dose observation**, exclude any non-positive median, and record which
times were dropped. Where the drug has an **endogenous baseline** -- so that C(0) is that baseline
rather than zero -- the baseline is the intercept and can anchor the fit as a bolus intercept does.
Earlier
than that, the individual models are extrapolated into a region where the study has no data, which is
exactly where subjects differ most. On de Groot, moving the start from 1 to 5 minutes moved V1 by 32%
and t1/2alpha by 25%, while Vss moved 5% and CL 2% -- the same two quantities the averaging had
damaged. Record the start in the header, and say what the refit does and does not determine.

The reason is worth understanding, because it is not a numerical accident. **The grid's start is the
first sample time of the simulated study**, and V1 is fixed by the first sample after a bolus. So
moving the start is running a different experiment, and the refit will report the V1 that experiment
would have found. Choosing the real study's first observation is choosing to reproduce the design that
actually produced the data.

### Why V1 is where the damage lands, and clearance is not

**V1 is a fiction; clearance is real** (Steven L. Shafer, 2026-11-27). By its definition V1 is the
dose over the concentration at time zero -- but at time zero the drug has not left the injection site,
so the true concentration is zero and the true V1 infinite. What a study reports is where its own
curve, measured from the first sample onward, extrapolates back to an intercept that does not exist.
That extrapolation depends on **when the first sample was drawn**: a study sampling at one minute
extrapolates to a higher intercept, and so a smaller V1, than one sampling at ten. Clearance has no
such dependence. It is the dose over the AUC, it measures a real physiological process, and any
reasonable sampling scheme captures it. This is the mechanism behind *Comparing sources: only
clearance is real* in `AGENTS.md`, and behind the observation there that central volumes fall with
publication date as sampling got earlier.

Three consequences for a two-stage refit:

- **Expect V1 to carry more variability than CL**, between subjects and between methods. In de
  Groot's six men, individual V1 spans 3.7-fold and CL 2.8-fold; across every candidate set and
  fitting method tried, CL stayed within 32.3-32.9 L/h while V1 ranged 16 to 33.
- **Do not claim a direction for a bias in V1.** A mean-closure's V1 can be compared with a refit of
  the same subjects, which is an estimator-against-population statement; it is not a prediction about
  any individual, and a single subject cannot establish it -- five of de Groot's six men fall below
  the mean-closure and one sits well above. Where a direction is asserted for a cohort, it needs a
  population refit of that cohort, not one patient.
- **Stand behind clearance.** When a header must say what the model does and does not determine, CL
  is the quantity to quote with confidence and V1 the one to qualify.

None of that makes V1 dispensable. A mammillary model with injection into the central compartment is
a deliberate simplification -- its time-zero intercept is a construct, and the price of it is paid in
the first minutes after a bolus -- but the simplicity is worth the model error for the dosing
questions stanpumpR answers, and the intercept is how the model is fitted and visualised. The
practical consequence is the one above: give the refit that intercept so the number it reports is the
subjects' own, not an artifact of where you chose to start sampling them.

### What de Groot's numbers looked like

| | V1 | Vss | CL | t1/2alpha | t1/2beta |
|---|---|---|---|---|---|
| printed means, closed | 32.60 | 71.50 | 32.20 | 11.4 min | 1.85 h |
| mean of the six individual closures | 20.34 | 71.52 | 32.16 | 5.5 min | 1.84 h |
| refit, grid from the first observation | 18.32 | 76.88 | 32.45 | 4.05 min | 1.903 h |
| refit anchored at t = 0 | 16.88 | 75.75 | 32.28 | 3.70 min | 1.886 h |

Against the geometric mean of the six, the printed means sit -30% at 3 min and +28% at 20 min. CL,
Vss and t1/2beta survived averaging to within 3, 3.5 and 4%; t1/2alpha did not, and took V1 with it.
That is the usual shape of the damage, and it is why **clearance is the parameter to compare across
sources** (see *Comparing sources* in `AGENTS.md`).

### When no individual parameters are printed

Then no refit of this kind is possible -- but that is a statement about *parameters*, not about data.
Look for a published **MEAN or median concentration-time curve**, one that stands for the group, and
fit the polyexponential to that instead (log-residual weighting).

**A figure of one subject is not a population curve.** Fitting it gives that subject's model, and a
single subject says nothing about where the population sits: in de Groot's six men the individual
central volumes span 3.7-fold. Where the only figure plots one patient, RECORD it -- do not fit it
and call the result a model. (The point was raised by the methylergonovine session on 2026-11-27
against this rule as first written, and it was right: de Groot 1995 plots one woman, and PR 993
records that figure rather than fitting it.)

What a single-subject figure IS good for is narrower and still worth having: checking a closure
against the data its own authors fitted, and identifying that subject's input function once the
disposition is fixed. de Groot 1994's Figure 1 did both -- the closed model reproduced subject 1's
own intravenous points at a median ratio of 1.044, and his seven oral points then selected an input
shape among the four candidates tried. Neither step produced a population parameter set, and the
card says so.

Never invent pseudo-subjects from mean +/- SD: the correlations are unknown, which is the very
problem.

If nothing can be fitted, use the means and **say in the drug's header and help page that they are a
two-stage average, and which parameter is most likely distorted**. Be careful with direction: a
magnitude borrowed from a comparable cohort is an illustration of how large the error can be, not a
prediction for this one, and for V1 it is not even a stable quantity to have a direction about (see
above). Saying "the mean-closure can be badly wrong, and the volume is the parameter it falls on" is
honest; "the volume is overestimated" usually is not. A model carrying its own caveats is better than
no model: a clinician with neither has only the label.

### The same fault corrupts the input function

A paper that fitted the wrong disposition structure will have absorbed the error into its absorption
parameters, so **its ka, lag or absorption half-life are not measurements either**. Once a unit
disposition function is in hand, the input can be estimated separately instead of being entangled
with the disposition. Say what that estimate rests on: with sparse samples the input is **not
identified uniquely** -- infinitely many input profiles reproduce a finite set of concentrations --
so the recovery is only as good as the family it is drawn from. Fit a small set of candidate input
shapes with the disposition held fixed, choose between them on a criterion that charges for
parameters, and report the winner as conditional on that family and sampling.

On de Groot the published absorption half-lives imply first-order ka of 3.0 to 69.3 /h, one of them
a 36-second absorption half-life for a tablet taken after breakfast. Deconvolving the closed UDF out
of seven digitised oral points from one subject, with four candidate shapes (first-order,
zero-order, Weibull, two parallel first-order), **selected a zero-order input** released over 55
minutes after a 15-minute lag: it won on AIC by 12 points over first-order at equal parameter count,
the Weibull was no better for its extra parameter, and the two parallel paths collapsed to one. That
is strong evidence against the published first-order ka among the shapes tried; it is not a proof
that no other shape fits, and seven points from one subject cannot make it one. The bioavailability,
which is model-independent, was right; what the comparison puts in doubt is the input's KIND, which
the published fit reports as first-order and these data do not support. Check whether a published
absorption rate is a measurement or a compensation before carrying it into a model.

## Combining several sources: re-estimate, never average

Where one model is built from several trials of the same drug in the same population, **never
average their parameters** (Steven L. Shafer, 2026-12-13). Averaging volumes, clearances or rate
constants across studies is Lewis Sheiner's standard two-stage analysis, one level up. It has the
same fault as the two-stage source above: an average of parameters is not the parameters of an
average curve, and it is worst for the most skewed parameter. Averaging each study's published
summary quantities (its CL, Vss, half-life) before solving is no better founded.

Instead, **re-estimate the pharmacokinetics from simulations that reproduce the original trials**:

1. **Close each study's own model** from what it prints (a printed model as it stands; otherwise its
   summary quantities, as in the two-stage procedure above).
2. **Simulate each study as it was run**: its own doses, its own infusion or absorption, at its own
   sampling times, and never past its last sample. A study's model says nothing about times it did
   not observe, at either end: an infusion's first minutes, or a terminal phase past the last
   sample, are extrapolation.
3. **Fit one model to the whole cloud of points**, on the log scale (proportional error).
4. **Weight each study by the strength of its data**: the number of subjects unless there is a
   better surrogate (an inverse variance the source prints, for example). Count subjects, not
   arms: two arms given to the same subjects carry half each. The weight multiplies the squared
   residuals, which is what duplicating a study N times does. That is the inverse-variance weight
   while the studies differ only by sampling. Where they genuinely differ, the right weight
   flattens toward equal, so refit with equal weights as the check and say how far the answer
   moves.

This is pseudo-Bayesian: each published paper is a prior, an estimate with an uncertainty, and the
pooled model is what those priors jointly support, the way a population analysis of all the
subjects would. It applies to sources describing one population. Where sources describe different
populations, the program chooses among them by the patient instead (`R/modelSelection.R`, *The
program chooses the model, never the physician* in AGENTS.md).

**The worked case is losartan and EXP3174** (`R/drugs_losartan.R`, `data-raw/losartanDerivation.R`,
`docs/antihypertensives.md` section 23). Three intravenous losartan arms and four EXP3174 arms, each
closed from Lo 1995 and the FDA review's end-of-infusion concentrations, were pooled this way.
Study 013's two arms are the same six men and study 017's 10 and 40 mg arms one panel, so each of
those carries 3. Weighting equally or by the square root of the subjects moved V1 by under 5% and
clearance by under 1%.

## 1. The model — `R/drugs_<name>.R`

Create a file named after the drug (lowercase, matching the CSV `Drug` value). Export one
function `<name>(weight, height, age, sex, adjustToFFM = TRUE)` that returns a list. Keep the
full signature even if the model ignores some arguments.

Minimal example (`alfentanil`, whose published parameters are fixed values for a 70 kg adult):

```r
alfentanil <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # Units: time in minutes, volumes in liters

  # Size scaling: the published parameters describe a 70 kg adult and formerly
  # did not scale at all (hence legacyVolume = 1).
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1)

  default <- list(
    v1 = 2.1853    * size$volume,  v2 = 6.698864 * size$volume,  v3 = 14.52582 * size$volume,
    cl1 = 0.1988623 * size$clearance, cl2 = 1.433557 * size$clearance, cl3 = 0.2469389 * size$clearance
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  tPeak <- 1.4         # minutes to peak effect (drives ke0)
  MEAC  <- 39          # minimum effective analgesic/anesthetic concentration
  typical      <- MEAC * 1.2
  lowerTypical <- MEAC * 0.8
  upperTypical <- MEAC * 2.0
  reference    <- "Scott JC, Stanski DR. J Pharmacol Exp Ther 1987;240(1):159-166. https://pubmed.ncbi.nlm.nih.gov/3100765/"

  list(
    PK = PK, tPeak = tPeak, MEAC = MEAC,
    typical = typical, upperTypical = upperTypical, lowerTypical = lowerTypical,
    reference = reference
  )
}
```

Covariate-driven models simply compute `v1..v3` / `cl1..cl3` from the arguments before
building `default` — see `R/drugs_remifentanil.R` (branches on BMI between the Eleveld and Kim
models) or `R/drugs_propofol.R`.

### Variability (record it in the header)

Record the source's between-subject variability (with any covariance), its between-occasion variability and
its residual error model in the drug's header, as printed and with their scale. Read the paper's supplements and
control stream before writing "not reported" (Steven L. Shafer, 2026-12-09; what to record is in
`papers/digests/README.md`, under *Record the variability*). Nothing reads these values yet: the Bayesian update uses
one generic prior and residual for every drug, and how a model's own values will enter it is undecided
(`docs/bayesian-tdm-review.md`). They are recorded now so that the paper need not be read again when that is decided.

### Body size scaling (required)

Every model must do one of two things, and say which in a comment:

1. **Carry its own size covariate**, as the Eleveld models do (`R/drugs_propofol.R`). Accept
   `adjustToFFM` and ignore it; note in the comment that the model has its own covariate.
2. **Inherit the library's fat-free-mass scaling.** Write the published parameters for the
   70 kg reference adult, call `pkSizeFactors(weight, height, age, sex, adjustToFFM, ...)`, and
   multiply every volume by `size$volume` and every clearance by `size$clearance`. The
   `legacyVolume` / `legacyClearance` arguments say what the model does when the user turns the
   switch off, and must reproduce the published scaling: `legacyVolume = 1` for fixed
   parameters, the default `weight / 70` for a per-kilogram V1 with fixed rate constants, or
   `legacyClearance = (weight / 70)^0.75` for a model published with allometric clearance.
   The factors are on fat-free mass unless the call passes a fat share, `ffatVolume` or
   `ffatClearance` (normal fat mass, FFM + Ffat × (weight − FFM); `docs/weight-adjustment.md`,
   *The normal-fat-mass form*). Leave both at 0 unless a source estimated the value for this
   drug and Steven L. Shafer has decided to use it; then pass the same values to
   `cohortSizeFactors()`, name the source in the header, and add the drug to the list in
   `tests/testthat/test-normal-fat-mass.R`.

A published model that was fitted on total body weight is **still** scaled to fat-free mass
(remimazolam is an example); only a model with its own fat-free-mass covariate is exempt.
Placeholders for a missing compartment (`v3 = 1`, `cl3 = 0`) are left unscaled.

**A model with its own weight or renal covariate** (vancomycin, gentamicin, sugammadex,
cefazolin, gabapentin, pregabalin) evaluates the published equations at the pharmacokinetic weight with the switch
on (`size$pkWeight`, which is 70 kg × FFM / FFM<sub>ref</sub>) and at total body weight with it
off, and scales any size-free parameter by the library factors. Write that choice out:
`if (isTRUE(adjustToFFM)) size$pkWeight else weight`, as `R/drugs_cefazolin.R` does. Do not
derive the weight from `70 * size$volume` unless the model's `legacyVolume` is `weight / 70`;
with `legacyVolume = 1` that expression is 70 kg for everyone when the switch is off. Renal
function comes from `R/renalFunction.R` (`creatinineClearanceCG()`, `egfrDeindexed()`).
Add `creatinine = NULL` to the model's signature and pass
`adultEquivalentCreatinine(creatinine, age, sex)` as the creatinine: that is the patient's
serum creatinine from the Patient Profile, or an **assumed normal creatinine** for the
patient's age and sex when the field is blank, and for a child it is put on the adult scale
(divided by the normal for age, times the adult value), because Cockcroft-Gault and CKD-EPI
overestimate a child's renal function from the child's own creatinine. Pass
`patientCreatinine(creatinine, age, sex)` instead only when the source applied its renal
equation to children's own creatinine, as pregabalin's did. Say so in the model's header
and in its `reference` string. See `R/drugs_vancomycin.R` and `R/renalFunction.R`.

**Pregnancy (required for every model).** Every drug in the library has a row in
`inst/extdata/pregnancyRegistry.csv`, built by `data-raw/pregnancyRegistry.R`, and
`test-pregnancy.R` fails for a drug without one. So a new model comes with a search of the
literature on its pharmacokinetics in pregnancy (PubMed and PubMed Central: "`<drug>` pregnancy
pharmacokinetics", "`<drug>` postpartum", "`<drug>` third trimester", "`<drug>` parturients"),
preferring, in order, a population model with a pregnancy or gestational-age covariate, a paired
study of the same women during pregnancy and after it, a comparison with nonpregnant women, a
therapeutic-drug-monitoring series, and only then a PBPK prediction or a review. Record what was
found in the row: the `group` (below), the `finding` with its numbers, design, n, trimester and
comparator, the `source` and `source_url`, what was actually read (`evidence_read`: full text,
abstract, memory or none) and, in `to_obtain`, any paper whose full text would firm up the number
(the list `docs/pregnancy.md` collects for the library).

- **applied**: a change MEASURED in women with useful strength, or derived from one by documented
  arithmetic. The model adds `pregnant = FALSE` as its last argument and applies the factor under
  `isTRUE(pregnant)`, with a named constant (`LAMOTRIGINE_PREGNANCY_CL_FACTOR`), a `PREGNANCY`
  section in its header giving the source, the numbers and the arithmetic, and
  `pregnancyReference(applied, source)` appended to its `reference` only when the flag is on. The
  row's `cl_factor`, `v_factor` and `f_factor` are the ratios `test-pregnancy.R` measures from the
  model (cl1, v1, bioavailability_PO) at a 30-year-old 70 kg woman. A drug cleared mostly unchanged
  by filtration whose model reads renal function applies the 50% rise in glomerular filtration
  through `pregnancyGfrFactor(pregnant, creatinine)` (`gfr_factor` 1.5), which applies it only
  when the serum creatinine is blank, because a measured pregnant creatinine already carries the
  rise. The drug's own test pins the flag-on values.
- **unquantified**: a direction only, or a measurement too weak to apply (a handful of women, no
  comparison group, a PBPK prediction alone); the finding says which. Not applied.
- **unchanged**, **unknown**: studied and unchanged, or no human data found. Not applied.
- **source_pregnant**: the model was fitted in pregnant women (calcium, magnesium sulfate), so
  the flag does nothing.
- **not_applicable**: a pediatric model, a drug contraindicated in pregnancy with nothing to
  apply, or a gas (whose change, a lower MAC, is pharmacodynamic).

The flag describes late pregnancy (third trimester and term): apply the third-trimester value. The
library plots total concentration; for a highly bound drug say what the fall in albumin does to
the total and to the unbound concentration. Each drug's help page renders its row
(`helpDrugPregnancyHTML()` in `R/help-drugs.R`), so a narrative `### Pregnancy` section in
`inst/app-help/drugs/<name>.md` is optional, for what the row cannot say.

**What the engine cannot represent.** The closed-form engine is linear and mammillary, with
first-order extravascular absorption. A source model with saturable protein binding
(cefazolin, hydrocortisone), reversible interconversion (prednisone and prednisolone) or an
apparent oral scale has to be reduced to that form, and the reduction must be written down
in the header: which part is exact, which is approximate, and what is plotted
(`R/drugs_cefazolin.R`, `R/drugs_hydrocortisone.R`, `R/drugs_prednisolone.R`).
The one exception is oral or sublingual bioavailability that falls with the size of the
dose: the engine applies that itself, dose by dose (see *saturable oral absorption* below).

### Return-value contract

| Field | Meaning |
|---|---|
| `PK` | named list of PK sets, one per event; each has `v1,v2,v3,cl1,cl2,cl3` (liters, L/min). A single-model drug uses one set named `default`. |
| `tPeak` | time (min) to peak effect site; `getDrugPK()` back-solves `ke0` from it. `0` means no effect-site model. |
| `ke0` | optional (1/min), for a source that measured the equilibration rate rather than a time to peak effect. Supply it *instead* of `tPeak`, leaving `tPeak` out altogether, and `getDrugPK()` solves the true time to peak effect from this `ke0` and the disposition (`R/drugs_etomidate.R`). |
| `MEAC` | reference effect concentration used for the MEAC plot / normalization (`0` if not applicable). |
| `typical`, `upperTypical`, `lowerTypical` | the shaded "typical range" band on the plot. |
| `reference` | literature citation (string). |
| `prodrug` | optional; `FALSE` marks an active parent that has a metabolite but no effect site, so the help does not call it a prodrug (see "An active parent with no effect-site model" below). |

**Optional — extravascular routes.** To support oral/sublingual/IM/intranasal dosing, or
regional anesthesia (RA, a local anesthetic injected into tissue), add absorption fields to
a PK set: `ka_PO`, `bioavailability_PO`, `tlag_PO` (and the `_SL` / `_IM` / `_IN` / `_RA`
equivalents).
An RA drug may add a slow second tissue depot absorbing in parallel: `ka_RA_slow` (1/min) and
`fraction_RA_slow`, the share of the absorbed dose that goes through it (`R/drugs_mepivacaine.R`). `getDrugPK()` builds the matching absorption coefficients and `simCpCe()` routes
those doses through `advanceClosedFormPO_IM_IN()`. Omit them for an IV-only drug.
The route is the suffix of the unit (`mg PO`, `mg SL`, `mg IM`, `mg IN`, `mg RA`; `doseRoute()` in `R/routes.R`),
so list those units in the drug's `Units` field; the dropdowns group them by route automatically.

**Optional — subcutaneous injection.** An SC drug writes `ka_SC`, `bioavailability_SC` and
`tlag_SC` (and optionally `ka_SC_slow`, `fraction_SC_slow` and `tlag_SC_slow` for a second,
slower depot with a lag of its own), and lists `mg SC` / `mg SC qwk`, or for an insulin `U SC`
and, only if the product's label permits pump use, `U/hr SC`. `getDrugPK()` moves the fields onto
the RA tissue depot, so a drug may offer SC or RA but not both. An insulin uses `mcU` as its
`Concentration.Units` (doses in U, concentrations in mcU/mL). A source with zero-order
absorption returns a `zeroOrderSC` block, `list(fraction, duration, into)`: `into = "central"`
for a share of each dose entering the circulation at a constant rate beside the depot (Tham's
insulin lispro and glargine), `into = "depot"` with `fraction = 1` for a sequential release into
the depot. See `R/subcutaneous.R` and `R/insulinTham.R`.

**Optional — a second oral depot.** A formulation absorbed through two parallel first-order
paths, each with its own lag, adds `ka_PO2` (1/min), `fraction_PO2` (the share of the
**absorbed** oral dose that takes the second path) and optionally `tlag_PO2` (min; the oral lag
if absent) beside `ka_PO`, `bioavailability_PO` and `tlag_PO`. `bioavailability_PO` stays the
absolute bioavailability of the whole dose, applied once; `getDrugPK()` splits it between the
depots, and `simCpCe()` duplicates each oral dose row into the internal route `PO2`, as it
does for the slow RA depot. Diclofenac is the example (`R/drugs_diclofenac.R`); meloxicam uses
it with apparent parameters and `bioavailability_PO = 1`. With an active metabolite the
metabolite engine carries both depots, splitting the first-pass fraction between them in
proportion to their bioavailabilities (aspirin, `R/drugs_aspirin.R`). Not available with several
oral formulations, or a `tPeak` measured after an oral dose.

**Optional — one transit compartment.** A source whose dose passes through one transit
compartment before the central compartment, both emptied at the same rate (NONMEM's "depot
and one transit compartment", levodopa and opicapone), declares a transit chain of two,
`transitChain = list(n = 2L, ktr = <ka_PO>, kMetabolic = 0)` beside `ka_PO`, which the
matrix-exponential engine solves exactly (`R/advanceTransitChain.R`; `R/drugs_levodopa.R`).
A drug infused into the gut adds `enteralInfusion = TRUE` and offers `mg/hr PO`
(`enteralRateUnits`, `R/enteral.R`): with a transit chain the rate enters the head of the
chain (`R/drugs_levodopaIntestinalGel.R`); without one its gut absorption is carried on the
tissue depot and the rate runs through it (`R/drugs_levodopaEntacaponeIntestinalGel.R`).

**Optional — a zero-order share of an oral dose.** `zeroOrderPO = list(duration, into =
"central", fraction)` gives that fraction of each oral dose into the circulation at a constant
rate over the duration, beside the first-order depot that takes the rest (NONMEM's F1 into the
depot and a modelled duration D2 into the central compartment: extended-release amantadine,
`R/drugs_amantadineER.R`). Without `into`, the whole dose is released into the gut
(canagliflozin).

**Optional — parallel systems.** A drug whose plotted concentration is the sum of independent
linear systems sharing its doses (ketorolac: the S and R enantiomers, fitted separately)
returns `parallelSystems`, a list of `list(name, doseFraction, PK)` entries whose `PK` has the
same shape and event names as the drug's own, plus its own `doseFraction` (the share of each
dose its own system receives; a salt or racemate conversion goes here). `getDrugPK()` builds
each system's coefficients on the drug's effect site, and `simCpCe()` runs every system on the
same doses and adds the results, which is exact. Target-controlled infusion is refused for
such a drug, and it cannot have a metabolite, several oral formulations, saturable absorption
or an osmotic block. The help page lists the systems under *Parallel systems*. See
`R/drugs_ketorolac.R`.

A system can also be limited to some routes: `routes` (values of `DOSE_ROUTES`) on a
`parallelSystems` entry, and on the drug's own list for its own system. A system then gets the
other routes' doses as zero, so it stays on the same time line. Give every system the same
absorption parameters (the same lags) even where it receives none of those doses. Meloxicam
uses this to send oral doses to its apparent oral fit (`routes = "PO"`) and intravenous doses to
the separate ANJESO fit (`routes = "IV"`) (`R/drugs_meloxicam.R`). This is a way to offer a
route from a separate study without inventing a bioavailability that links the two fits.

**Optional — oral input as a constant daily rate.** A model fitted with each day's oral dose
spread evenly over the day, rather than absorbed first-order, offers the unit `mg/day PO`
(`poRateUnits` in `R/constants.R`). It is oral by route, so the help and the dropdowns call it
oral, but a rate by kind (`isRateUnit()` in `R/routes.R`): `simCpCe()` converts it to mg/min and
runs each row as the drug's running input rate, as it does an infusion, until the drug's next
rate row; `0 mg/day PO` stops it. It is applied to the model's parameters directly, with no
absorption rate constant and no bioavailability, so it suits **apparent** oral parameters (see
below) and the model needs no `ka_PO` at all. Amiodarone is the example: Pollak and colleagues
modelled a 400 mg/day dose as 16.7 mg/h for 24 hours. A source reporting clearances per day is
converted with `MINS_PER_DAY` in the drug file.

**Optional — time-varying PK.** Provide more than one named PK set (e.g. `default`,
`"CPB Start"`) to switch kinetics on a clinical event; `advanceClosedForm1()` handles the
transitions. Event names must exist in `inst/extdata/eventDefaults.csv`.

**Optional — a pharmacogenetic covariate.** A model whose kinetics depend on CYP2D6 adds
`cyp2d6` to its signature, with a default:

```r
codeine <- function(weight, height, age, sex, cyp2d6 = CYP2D6_DEFAULT)
```

`getDrugPK()` passes the phenotype only to models that name the argument, so no other drug
file changes. Valid values are in `CYP2D6_VALUES`: `poor`, `intermediate`, `normal`,
`ultrarapid`. Validate it and fail loudly on anything else.

CYP2C19 works the same way: a model adds `cyp2c19 = CYP2C19_DEFAULT` to its signature, and
gets the Patient Profile's **CYP 2C19** field. Valid values are in `CYP2C19_VALUES`, the five
CPIC terms (`poor`, `intermediate`, `normal`, `rapid`, `ultrarapid`). A source that estimated
fewer groups says in the drug file which group each of the five is given (escitalopram,
citalopram). The drug's help page tabulates its clearance by phenotype automatically.

So do `cyp2b6 = CYP2B6_DEFAULT` (`CYP2B6_VALUES`, the same five CPIC terms; read by methadone,
whose help page gets a generated clearance-by-phenotype table) and `cyp2c9 = CYP2C9_DEFAULT`
(`CYP2C9_VALUES`, the six common diplotypes rather than phenotypes; read by phenytoin,
meloxicam, warfarin, fluindione and acenocoumarol). A phenotype or diplotype a source did not estimate is given the reference group's parameters
and the drug file says so: never interpolate silently.

**Optional — an osmotic agent.** A drug reported as the serum osmolality it produces, rather
than as its own concentration, adds `osmolality` to its signature (the patient's baseline,
mOsm/kg, passed only to models that name it) and returns an `osmotic` block:

```r
osmotic = list(baseline = osmolality, fraction = 0.555, molecularWeight = 182.17)
```

Its CSV row uses `mOsm` as `Concentration.Units`, so doses in g or mg are converted to mOsm
with the molecular weight, and `simCpCe()` plots `baseline + fraction * Cp`. The panel is
labelled mOsm/kg and its y-axis is not anchored at zero. `R/drugs_mannitol.R` is the example,
and [mannitol.md](mannitol.md) explains where its fraction comes from.

**Optional — a drug reported in millimoles.** A drug whose source reports it in mmol/L
(intravenous calcium, modelled as the change in ionized calcium) uses `mmol` as its CSV
`Concentration.Units` and returns a `molar` block:

```r
molar = list(molecularWeight = 147.01)   # grams of the product as dosed per mole of what is plotted
```

`simCpCe()` converts a dose in g, mg, mcg or ng to millimoles with it, so dividing by the
volumes in litres gives mmol/L; the panel is labelled mmol/L and starts at zero as usual.
The weight is "grams of the product as dosed per mole of what is plotted", which need not be
a true molecular weight. A drug given as more than one product returns one weight per
product, named by a word its units carry:

```r
molar = list(molecularWeight = c(chloride = 147.01, gluconate = 147.01 * 3.11))
```

Intravenous calcium (`R/drugs_calcium.R`) is one drug for both salts, because both raise the
same ionized calcium: its units are `g chloride`, `mg/min gluconate` and so on
(`calciumUnits` in `R/constants.R`, built from `CALCIUM_SALTS`; there is no bare `g`),
`doseProduct()` in `R/routes.R` reads the word, and `molarWeightOfDoses()` in
`R/getDrugPK.R` gives `simCpCe()` the weight for each dose row, refusing a unit that names
no product rather than guessing. Calcium gluconate's weight is calcium chloride's 147.01
times the fitted dose ratio of 3.11, so a dose of either salt becomes millimoles of calcium
chloride equivalent and runs through the one model. `validateMolar()` requires the block
when the units are `mmol` and refuses it otherwise.

**Optional — an active metabolite.** A drug whose effect is carried by a metabolite returns
a `metabolite` block alongside the usual fields:

```r
metabolite = list(
  name              = "morphine",   # must be a drug in the CSV
  kFormation        = 1.24e-4,      # 1/min, first-order out of the central compartment
  firstPassFraction = 0.0015,       # of an oral dose, converted before reaching systemic
  mwRatio           = 285.34 / 299.36
)
```

`getDrugPK()` resolves the metabolite's own disposition and convolves the parent through it
(`metaboliteCoefficients()`); `simCpCe()` routes the drug through
`advanceClosedFormMetabolite()`; and `foldMetabolites()` adds the formed contribution to the
metabolite drug's own row after every drug has been simulated, creating that row if the
metabolite was never given directly. See `R/drugs_codeine.R` for a worked example.

The parent must agree with the library's model of its metabolite (AGENTS.md, *Parents and their
metabolites must agree*). The metabolite curve is drawn with that model, and only the ratio of
formation to metabolite clearance is identifiable, so a formation fraction calibrated against a
metabolite clearance must use the library's: read it with `libraryReferenceClearance("<metabolite>")`
or by calling the model, never retype it. Add the pair to `METABOLITE_FORMATION_BASIS` in
`R/metaboliteCoefficients.R` as `reads`, `shared` or `joint`; `test-metabolite-consistency.R` fails
until you do. Revising a metabolite's model means checking every parent listed against it there.

Four things to know before using it:

- `kFormation` is **not** a share of the parent's elimination. The parent's published
  clearance already subsumes the metabolic loss, so formation is added on top of a
  disposition model that stands unchanged. Subtracting it again would double-count.
- A parent and its metabolite need not report in the same units. `getDrugPK()` applies
  `metaboliteUnitScale()` automatically from the two `Concentration.Units`; getting this
  wrong is a silent thousandfold error.
- Only one level is resolved. A cascade (codeine → morphine → M6G) would need a two-stage
  convolution and is not supported.
- Only the intravenous and oral routes carry metabolite coefficients. SL, IM and IN doses raise
  rather than silently dropping the metabolite, and a metabolite drug cannot also switch
  kinetics on a clinical event.

**A pure prodrug** sets `tPeak = 0`, so `ke0` is zero and the drug has no effect site. Its
plotted effect-site column is `NA`, which `simulationPlot()` drops, and the derived scalars
fall back to zero. The effect appears on the metabolite's row — including its "time until
threshold", which `foldMetabolites()` solves from the formed contribution's effect-site states
together with any of the metabolite drug that was given directly (`recoveryStates.R`). Nothing
in a drug model has to arrange that; `endCe` on the metabolite drug's defaults row is the
threshold it is measured against.

**An active parent with no effect-site model** looks the same to the engine (`tPeak = 0` and a
`metabolite` block), but is not a prodrug, and the generated help page would otherwise say
that its effect is the metabolite's. Such a model returns `prodrug = FALSE` alongside the
usual fields. The field is optional and read only by the help (`R/help-drugs.R`); leaving it
out keeps the prodrug description. Amiodarone, which is active itself and has no published
human ke0, is the example (`R/drugs_amiodarone.R`).

**A drug whose potency is not yet known** uses the same mechanism, but should say so. Put
`tPeak` and `MEAC` in named constants at the top of the file with a comment explaining what
is missing, and add a test asserting that the constant matches the CSV's `MEAC` column —
the plot and the opioid total read the CSV, not the drug function, so changing one without
the other fails silently. `R/drugs_hydrocodone.R` and `R/drugs_oxymorphone.R` are the
worked examples.

**Apparent parameters restrict the route.** A model fitted to oral data alone gives
clearance and volume divided by an unmeasured bioavailability. Those predict oral
concentrations correctly, because the unknown factor cancels, and intravenous ones wrong by
`1/F`. Such a drug must offer oral units only and carry `bioavailability_PO = 1`, since the
apparent scale already contains it. Hydrocodone is the example. A drug offered only as the
constant-rate oral unit `mg/day PO` (amiodarone) carries no absorption fields at all: the rate
is applied to the apparent parameters as it stands.

**Optional — a pulsed extended-release product.** A product designed as fixed
fractions released at fixed delays (Adderall XR: two bead populations, half at once and
half 4 h later) returns an `oralPulses` block naming the formulation word that selects it:

```r
oralPulses = list(XR = list(fraction = c(0.5, 0.5), delay = c(0, 240)))   # delay in minutes
```

and lists `mg PO XR` (and `mg PO XR qd`) in its CSV `Units`. `simCpCe()` replaces each
dose of that formulation by its pulses before anything else happens to it
(`expandOralPulses()`, `R/oral-pulses.R`; after the scheduled repeats are expanded): plain
`mg PO` doses of `fraction[i]` of it at its time plus `delay[i]`, each absorbed with the
drug's default `ka_PO`, `bioavailability_PO` and `tlag_PO`. The fractions must sum to one,
so the amount given is unchanged (`validateOralPulses()`). This describes release, not
absorption, and suits a product shown to be bioequivalent to its immediate-release form
given in split doses; a continuous release (an osmotic pump) is not represented this way.
The drug's help page must say how the pulses were chosen. `R/drugs_mixedAmphetamineSalts.R`
is the example.

**Optional — discretising an input shape the engine lacks.** The same block keyed to
`ORAL_PULSE_DEFAULT_FORM` (the reserved name `"default"`) instead applies to every plain
oral row — `mg PO`, `mg/kg PO` and their scheduled repeats — and leaves the unit exactly as
entered:

```r
oralPulses = stats::setNames(list(list(fraction = f, delay = d)), ORAL_PULSE_DEFAULT_FORM)
```

Use this, and only this, when the source's own absorption is a shape no constant `ka` can
represent and the pulses stand in for it. Hydrochlorothiazide is the case: Van Wart 2013
fits a Weibull input whose depot rate constant rises with time, so
`R/drugs_hydrochlorothiazide.R` gives each dose as eight lagged fractions at a rate constant
of 1.0 /h — the Weibull's own asymptotic value, not a fitted number.

The two uses are not interchangeable, and a reviewer will ask which one a block is. A
formulation's pulses are a **model of a product**, evidenced by the product; the default
form's are a **numerical approximation**, evidenced by the published curve they
approximate. So a drug using the default form owes its header two things that a formulation
does not: the input shape being stood in for, written out, and the **measured** cost of
standing in for it — against a numerical integration of the exact system, across the
covariate range, reported as a number. The standard is the pair MDMA's zero-order depot met:
**0.53% of the peak concentration over the whole curve, and 0.01% at the peak**. Hold both,
each against its own limit, or a fit will buy one with the other — minimising curve error
alone let a seven-pulse hydrochlorothiazide reach 0.34% on the curve while drifting to six
times MDMA's figure at the peak.

**Measure that error AT THE PULSE TIMES.** Each lagged depot starts abruptly, so the
approximation kinks at every pulse time and deviates most there, while the exact curve it
approximates is smooth. `simulationTimeGrid()` puts a point at every dose time, so those
kinks are what a user actually sees. A uniform grid steps over them and flatters the
approximation: on hydrochlorothiazide a 0.02 h grid reported 0.45% where the truth was
0.64%, and the six-pulse set it appeared to validate was outside the standard. If you fit
the delays, the grid must be rebuilt per candidate, because a grid laid out from the
starting delays goes stale as they move.

The test must check the curve against that integration, not the fractions, so that a later
change to either is caught by the thing worth protecting — and **its bounds must be the
documented standard, not a loose fence around whatever the fit achieved.** A bound three
times the claim is how the 0.64% above survived into review
(`tests/testthat/test-drugs-hydrochlorothiazide.R`).

A block may not name the default form and a formulation at once: an `mg PO XR` row is also
an oral row, so which pulses applied would depend on the order the block was written in.
`validateOralPulses()` refuses it.

**Optional — saturable oral absorption.** A drug absorbed by a carrier that saturates, so
that the fraction of an oral dose absorbed falls as the dose rises, returns an
`oralSaturation` block alongside the usual fields:

```r
oralSaturation = list(Imax = 0.906, ID50 = 571)   # ID50 in mg per administration
```

`simCpCe()` scales every oral dose by `1 - Imax * D / (ID50 + D)`, with D its dose in mg,
before it reaches the engine, and `bioavailability_PO` becomes the fraction absorbed in the
limit of a small dose. The hyperbolic `Dmax / (D50 + D)` form is the case `Imax = 1` with
`bioavailability_PO = Dmax / D50`. Each dose is then an ordinary input, so superposition
holds; what is not represented is saturation shared between doses taken together or close
in time. `Imax` must lie between 0 and 1 (`validateOralSaturation()`), and the drug's help
page tabulates the fraction at several doses. `R/drugs_gabapentin.R` is the example.

The block has two further forms, chosen with a `form` field (the one above is
`form = "saturable"`, the default):

- `list(form = "rising", D50 = 15.5)`: the fraction is `D / (D50 + D)`, so bioavailability
  **rises** with the dose towards `bioavailability_PO`, which is then its maximum. Sertraline
  (`R/drugs_sertraline.R`).
- `list(form = "power", exponent = 0.363, Dref = 25)`: the fraction is `(D / Dref)^exponent`.
  This carries an empirical power of the dose on **apparent clearance**,
  `CL/F × (D / Dref)^-exponent`, which a linear engine cannot hold: write the clearance at
  `Dref`, and the steady-state exposure `D / CL(D)` is reproduced by scaling the dose. The
  half-life stays that of the reference dose, and each administration is read as the day's dose.
  Paroxetine (`R/drugs_paroxetine.R`). A source whose power of the dose is on the
  bioavailability itself (F1 × (D / Dref)^exponent, with `bioavailability_PO` its value at
  `Dref`) adds `on = "bioavailability"`, which only changes what the help page says
  (opicapone, mirabegron); a negative exponent is less than proportional.

Any form may carry `exampleDoses`, the oral doses in mg the help page tabulates.

A **sublingual** bioavailability that falls with the dose is declared the same way, as a
`sublingualSaturation` block with the same two fields; `simCpCe()` scales every SL dose by
the same expression and `bioavailability_SL` becomes the small-dose limit. A source that
reports the dependence in another form (buprenorphine's power law) is fitted to this one
over the dose range the source covers, and the fit is documented in the drug header
(`R/drugs_buprenorphine.R`).

### Saturable elimination — the `michaelisMenten` block

A drug whose elimination saturates at the concentrations it is used at cannot use any
closed-form engine, because superposition fails: the second dose is cleared more slowly
because the first is still there. Such a drug returns a `michaelisMenten` block and is
dispatched to `R/advanceMichaelisMenten.R`, which integrates the whole dose table at once.

```r
michaelisMenten = list(
  vmax = vmax,                 # mass per minute, at this patient's size
  km = km,                     # concentration at half vmax, plot units
  k23 = ..., k32 = ...,        # optional: ONE peripheral compartment, both or neither
  saltFactor = list(default = ...)   # mass of the modelled moiety per unit dosed
)
```

`k23`/`k32` add one linear peripheral compartment; elimination still saturates on the
**central** concentration only, and a drug that declares neither is bit-for-bit unchanged.
Set `v2`, `v3` to 1 and `cl2`, `cl3` to 0 in the PK list, and `cl1` to `vmax / km`, the
low-concentration limit, which the generated help tables read. Two compartments plus
saturable elimination is GHB (`R/drugs_GHB.R`); one compartment is phenytoin.

Because superposition fails, nothing upstream may split such a drug's dose table into
parts that are simulated separately and added: `simCpCe()` dispatches here *before* it
splits oral formulations, and `getDrugPK()` refuses `parallelSystems` alongside it.

### When the dose basis is not the plotted analyte

**When the paper does not say** (Steven L. Shafer, 2026-11-10): the drug's units reflect the
FDA-approved product, and the parameters are read in that product's units. If the approved
product is the base, the PK are in units of the base; if it is a salt (the usual case), they
are in units of the salt, and a dose is entered as labelled with no conversion. Convert only
where the paper states a basis that differs from the product, and say so in the header.

A model's parameters are fitted on a particular mass, which is not always the one the
plot reports. Three patterns, in increasing order of how loudly they must be said:

- The factor is **stoichiometry and the gap is unavoidable**: psilocybin is swallowed and
  psilocin is measured, so both apparent parameters are rescaled by the molecular weight
  ratio and the header derives it (`R/drugs_psilocybin.R`).
- The source uses **one basis throughout and the other is plausible**: MDMA's source doses
  the hydrochloride, so the header, help page and registry all say the dose is the salt
  (`R/drugs_MDMA.R`).
- **Both bases are in common use and the gap is large**: then the *unit itself* names the
  basis. GHB is dosed in `g PO oxybate` rather than a bare `g PO`, because its source
  doses and reports sodium oxybate while the independent literature reports the free acid,
  21% apart. Add the units to `allUnits` in `R/constants.R` — a unit missing from it
  simulates correctly in every scripted test and then fails in the app with "Dose table
  contains unknown dose units", since `simulateDrugsWithCovariates()` does not go through
  `validateDoseTableInput()`. A product word is safe in an oral unit as long as it is not
  in `ORAL_FORMULATIONS`, which `doseFormulation()` matches against.

Rescaling `vmax` and `km` by the same factor as the dose is exact, not an approximation,
and should be pinned as such. Where independent human data exist, validate against a study
the model was **not** fitted to: that is what catches a basis error, which otherwise makes
a model wrong by a constant factor while every internal check still passes.

## 2. The metadata — `inst/extdata/drugDefaults_global.csv`

Add one row. Columns:

```
Drug,Concentration.Units,Bolus.Units,Infusion.Units,Default.Units,Units,Color,Lower,Upper,Typical,MEAC,endCe,Class,Category
```

- `Drug` — must exactly match the R function name (this CSV is the source of the drug list).
- `Concentration.Units` — `mcg`, `ng` or `pg` per mL (sets the internal unit scaling in `simCpCe`),
  `mOsm` for an osmotic agent, `mmol` for a drug reported in mmol/L (see above), `IU` for an activity
  in IU/mL (heparin and enoxaparin; `heparinCPB` is plotted as `ACT`), `mcU` for insulin and vasopressin (mcU/mL), `INR` or `ACT` for a drug
  plotted as a clotting output (`R/inr.R`, `R/act.R`), and `%` or `L/min` for the inhaled agents and
  ventilation. AGENTS.md describes each.
- `Bolus.Units` / `Infusion.Units` / `Default.Units` — units offered in the dose grid.
- `Units` — quoted comma-separated list of all selectable units, e.g. `"mcg,mcg/kg,mcg/kg/min"`.
  **Some unit strings enrol the drug in machinery elsewhere, so this column reaches
  further than the dose grid.** `Plasma target` / `Effect site target` put the drug in the
  TCI API's drug list, which `docs/tci-api.md` publishes, `TCI_DRUGS` in `test-tci-api.R`
  pins and [FauxTCI](https://github.com/StevenLShafer/FauxTCI) is built against: adding
  them means updating that roster and the API documentation, and it is a change to a
  published contract rather than a local one. A `qd`/`bid`/`tid`/`qid`/`q4h`/`qwk` suffix opts
  into `scheduled.R`'s repeats, an `SC` suffix into the tissue depot, and a unit naming a
  salt or product into `doseProduct()`. Offer only what the drug's evidence supports: an
  investigational or research model usually wants a bare mass unit and nothing else.
- `Color` — hex color for this drug's curves (e.g. `#0000C0`).
- `Lower,Upper,Typical,MEAC,endCe` — plot band bounds, MEAC, and the "time until threshold"
  level: the effect-site concentration for a drug with an effect site, the plasma concentration
  for one without, and `0` for none. A drug with no established range, or none that applies
  to its model, sets all three band columns to `0`: no band is drawn, and its help page says so
  (desethylamiodarone; amiodaroneIV, whose chronic trough window does not describe intravenous
  loading). For an antibiotic, `endCe` is the plotted concentration at
  which **free** drug equals the MIC: the MIC itself if the model plots unbound drug, the MIC
  divided by the free fraction if it plots total drug. Add the antibiotic to
  `antibioticMicTable()` in `R/antibioticThresholds.R`, which records the organism, MIC, free
  fraction and sources, feeds the drug's help page, and is checked against this column by
  `test-antibiotic-thresholds.R`. An antibiotic's band (`Lower`, `Typical`, `Upper`) is free drug at the
  expected MBC of the common pathogens, placed on the plotted curve: add its pathogens to
  `antibioticMbcTable()` in `R/antibioticMbc.R` (one `principal`, the `core` pathogens it kills,
  and `excluded` ones with a reason), have the model function read `antibioticMbcBand()`, and
  copy the band into this row; `test-antibiotic-mbc.R` checks them against each other.
- `Class` — `IV` for an injected or swallowed drug, `gas` for an inhaled agent. The gases
  take a separate simulation path and have no `drugs_*.R` covariate function, so a new drug
  added by this procedure is `IV`.
- `Category` — the group the drug is listed under in the menu the app opens with: one of
  `DRUG_CATEGORIES` in `R/constants.R`, whose order is the menu's (`Hypnotics and sedatives`,
  `Opioids`, `Oral analgesics`, `Neuromuscular blockade`, `Inhaled anesthetics`, `Antibiotics`,
  `Corticosteroids`, `Antidepressants`, `Stimulants`, `Local anesthetics`, `Antiemetics`,
  `Antiseizure`, `Antipsychotics`, `Antidiabetic`, `Anticoagulants`, `Antihypertensives`,
  `Vasoactive and resuscitation`, `Parkinson disease`, `Other`, `Illicit drugs`; the constant is the
  authority). Left blank, the drug is not offered there; only a metabolite with no units of its
  own, and the carrier gases and ventilation, are blank. A new category goes into
  `DRUG_CATEGORIES`, and its checkbox id (`startupDrugs_<n>`) into `bookmarksToExclude` in
  `R/app_globals.R`. `test-startup-drugs.R` fails until both are done.
  `Illicit drugs` (`ILLICIT_DRUG_CATEGORY`) is special: it is the category of the
  opt-in drug-of-abuse research models (`R/illicit-drugs.R`). Those drugs are hidden
  unless the user turns on **Show illicit drugs** (off by default), are shown in red in
  the dose table, and are never offered in the startup menu. Give a drug this category
  only if it is such a research model; diamorphine is the first (`R/drugs_diamorphine.R`).
  Such a drug needs one more file than any other: a row in
  `inst/extdata/illicitRouteRegistry.csv` for **every** route the literature describes,
  offered or not, carrying its analyte, matrix, input and parameter dose bases, population,
  `route_status` (calibrated / anchored / observed / unsupported), `parameter_status`
  (published fit / measured summary / derived approximation / not identified) and source.
  `test-illicit-registry.R` then holds the line: a route may carry dose units only if its
  row says `offered` with an identified input model, and a route the engine cannot
  represent (anything pulmonary) must be recorded and refused rather than aliased to `IN`.
  These models are plasma only: `tPeak` 0, `MEAC` 0 and no band, as the sources support no
  effect site. See `inst/app-help/models/illicit-drugs.md`.

### The therapeutic range (required where one exists)

The band is how a user compares a curve with the concentrations that work, so **a drug model is
not finished until its band is either set or its absence is explained**. Before writing the
row, look for a therapeutic reference range, in this order:

1. **A consensus guideline for the drug's class**: for psychiatric and antiseizure drugs,
   Table 5 of the AGNP-TDM consensus guideline's update 2026 (Hart 2026, *Pharmacopsychiatry*
   59:166-295, doi 10.1055/a-2860-7861; open access, 160 drugs, each with its sampling time,
   laboratory alert level and level of recommendation; it supersedes the update 2017, Hiemke
   2018, and builds on the AGNP task force's drug-by-drug systematic reviews); for an
   antiseizure drug it omits, the ILAE position paper (Patsalos 2008, *Epilepsia*
   49:1239-1276) and its 2018 update (Patsalos 2018, *Ther Drug Monit* 40:526-548), with
   national harmonizations such as Reimers 2018 (*Drug Des Devel Ther* 12:271-280);
   for antibiotics the MIC (`antibioticMicTable()`, above); for anaesthetics and analgesics
   the effect-site concentrations of the clinical literature.
2. **The product monograph**: the FDA label (Drugs@FDA, DailyMed) and the EMA SmPC. Older
   drugs often state a range (phenytoin, carbamazepine, valproate, ethosuximide, digoxin);
   most newer ones say none is established, which is itself worth recording.
3. **Exposure-response analyses** of the source or the regulatory review, as for gabapentin.

Then check that the range describes **what the row plots**: the same analyte (a parent, not a
parent plus metabolite; total or unbound), the same matrix (serum, plasma, whole blood) and the
same use (a chronic trough window does not describe intravenous loading). Draw it only when it
does. A range for a parent plus a metabolite is drawn on the row carrying most of the sum only
when that share is stable (bupropion on hydroxybupropion); otherwise neither row carries it.
Set `Typical` inside the band (its midpoint unless the source names a target), and say on the
help page that it is not a target.

Every drug with a `Category`, and every metabolite of one, has a row in
`inst/extdata/therapeuticRanges.csv` (`R/therapeuticRanges.R`; `THERAPEUTIC_RANGE_CATEGORIES`
in `R/constants.R` is every category): the analyte, matrix,
sampling time, limits in the plotted units (`mg/L` for a `mcg` drug, `ng/mL` for `ng`,
`IU/mL`, `INR`, `s` for an ACT, and so on), the
laboratory alert level and level of recommendation where the guideline gives them, the
source and DOI, **how far the source was read** (`verification`: full text, label, abstract,
or a secondary quotation — never a number from memory), the range it replaced, what the FDA or
EMA product information says, and a `band_status` from `THERAPEUTIC_RANGE_STATUSES`: `drawn`,
`drawn_on_metabolite`, `sum_not_drawn`, `pending_verification`, `not_applicable`,
`band_differs` (the guideline's range is for another use or analyte, and the band is the
library's own for what the row plots, which the notes name), `library_band` (no range is
established, and the band is the library's own: an effect-site target, an MBC band, what
ordinary doses reach, which the notes name) or `none_established`.
`test-therapeutic-ranges.R` fails until every such drug has a row and the
band columns agree with it, and the drug's help page prints the row.

Example row (remifentanil):

```
remifentanil,ng,mcg,mcg/kg/min,mcg/kg/min,"mcg,mcg/kg,mcg/kg/min,Plasma target,Effect site target",#0000C0,0.8,2,1.2,1,1,IV,Opioids
```

A prodrug sets `MEAC` to zero and uses the band columns for its own plasma concentration,
since it has no effect site to band. Codeine's row is the example:

```
codeine,ng,mg,mg/hr,mg PO,"mg,mg/kg,mg/hr,mg PO,mg qd,mg bid,mg tid,mg qid,mg q4h,mg/kg qd,mg/kg bid,mg/kg tid,mg/kg qid,mg/kg q4h,mg PO qd,mg PO bid,mg PO tid,mg PO qid,mg PO q4h",#4A6FE3,50,150,100,0,0,IV,Opioids
```

## 3. The test — `tests/testthat/test-drugs-<name>.R`

Pin the returned values at a reference patient so future edits are intentional, with the
switch off (so the published parameters are what is pinned) and a second test with it on for
a non-reference patient. Mirror the existing drug tests:

```r
test_that("returns the correct calculations", {
  weight <- 70; height <- 171; age <- 50; sex <- "male"
  actual <- <name>(weight, height, age, sex, adjustToFFM = FALSE)

  expected <- list(
    PK = list(default = list(
      v1 = ..., v2 = ..., v3 = ...,
      cl1 = ..., cl2 = ..., cl3 = ...
    )),
    tPeak = ..., MEAC = ...,
    typical = ..., upperTypical = ..., lowerTypical = ...,
    reference = "..."
  )

  expect_equal_rounded(actual, expected)
})

test_that("scales to fat-free mass for a 120 kg man", {
  # 120 kg, 170 cm, 50 y male: volumes x 1.3049067, clearances x 1.2209126
  actual <- <name>(120, 170, 50, "male")
  expected <- list(v1 = ..., v2 = ..., v3 = ..., cl1 = ..., cl2 = ..., cl3 = ...)
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
})
```

`expect_equal_rounded` is defined in `tests/testthat/helpers.R`. Its third argument is a
RELATIVE tolerance (default 1.5e-6), not a number of decimal places, and it refuses one of 0.1
or more: to pin a value to the digits a source printed, write `expect_equal(round(x, 2), 1.17)`.
Work the scaled pins out from the published numbers and the factors above, not by running the
code under test.

## 4. The help page — `inst/app-help/drugs/<name>.md`

The in-app help (the **Help** tab) generates a page for every drug in the CSV: its parameters
at six reference patients, its citation, its units and typical range, all computed from the
files above so they cannot drift. What it cannot generate is the narrative — the population
the model was fitted in, which covariates it uses and how, where it is extrapolated, who did
the work, and **where the band comes from**: the range, its source with a DOI, the analyte and
sampling time it applies to, and the range it replaced if it was revised — or, when no band is
drawn, why not (no range established, a range for a parent plus metabolite, a range for a
different use). That goes in `inst/app-help/drugs/<name>.md`, starting at `###` headings (it is appended
under an "About this model" heading). `tests/testthat/test-help-drugs.R` fails if the file is
missing. See `inst/app-help/README.md` for the Markdown conventions and `inst/app-help/drugs/fentanyl.md`
for a short example.

Optionally, add a teaching scenario that uses the drug: a `helpScenario()` entry in
`R/help-scenarios.R` and its narrative in `inst/app-help/scenarios/<id>.md`.

## Verify

**Run the whole suite before you push, not a filtered selection.**

```r
devtools::load_all(".")
devtools::test()                           # all of it
run_app()                                  # confirm it appears in the dose-grid dropdown and plots
```

A filter chosen from "which files did I edit" is the wrong shape for this change, because
a new drug reaches shared state that names neither the drug nor the files you touched.
Two such misses cost CI cycles on 2026-10-18 alone (PR #534), and neither would have been
caught by any filter derived from the diff.

### What else a new drug touches

Beyond the seven items above, a new drug may need registering in places that enumerate the
library by hand. These are **deliberately** hardcoded — `test-drugs-tramadol.R` says so:
"because the count has been got wrong by hand more than once" — so adding yours to them is
the intended maintenance step, not a weakening of the test.

| If the drug … | Register it in |
|---|---|
| has no effect site (`tPeak` 0 / `ke0` 0) | **three** rosters: the `plasmaOnly` vector in `test-help-drugs.R`, and the pinned lists in `test-drugs-tramadol.R` and `test-recovery-engines.R` |
| offers `Plasma target` / `Effect site target` | `TCI_DRUGS` in `test-tci-api.R`, and `docs/tci-api.md` — a published contract |
| is in the `Illicit drugs` category | `inst/extdata/illicitRouteRegistry.csv`, one row per route, offered or not |
| reads a CYP or creatinine covariate | it joins the Patient Profile hover tip by itself, but `PATIENT_FIELD_READER_NOTES` in `R/patient-fields.R` may need a note; a creatinine reader also goes in `renalDrugs` in `test-renal-creatinine.R`, and in `renalOnBioavailability` there if its renal term is on bioavailability rather than a clearance (mirabegron) |
| has an oral absorption lag (`tlag_PO` and the like) | the pinned list in `test-recovery-lag.R` |
| is an antibiotic with an `endCe` | `antibioticMicTable()` in `R/antibioticThresholds.R`, and its pathogens in `antibioticMbcTable()` in `R/antibioticMbc.R` |
| needs a new `Category` | `DRUG_CATEGORIES` in `R/constants.R` **and** `bookmarksToExclude` in `R/app_globals.R` |
| is a long-acting weekly product | `LONG_TERM_DRUGS` |
| has a `Category` | its FDA label: the PDF in `papers/labels/` and its row in `inst/extdata/fdaLabels.csv` (status `label`), or, where no US label exists, a `no_us_label` row saying why (a new drug may not use `not_obtained`, which is kept only for an existing row whose label is still to be downloaded); `test-fda-labels.R` fails without a row, and `papers/labels/README.md` says how to add one |

A quick way to find any roster you might owe, before CI does: search the suite for a drug
**already in the same situation as yours** — another plasma-only drug, another TCI drug,
another illicit one — since every list that names it will need yours too. Substitute that
drug for `codeine` below, which is plasma-only and in all three of its rosters:

```sh
grep -rln 'expect_setequal' tests/testthat/ | xargs grep -ln '"codeine"'
```

That returns the three rosters plus a few files that merely mention the drug, so read the
hits rather than trusting the count.

### One more trap

**Do not edit test files while a suite is running against them.** testthat reads each file
as it reaches it, against a package image loaded at the start, so a run spanning your edit
can report a failure that corresponds to no actual state of the tree. One did exactly that
on 2026-10-18 and cost an hour of investigation before it turned out not to be
reproducible. Let the run finish, or stop it, then edit.
