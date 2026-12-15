# Audit: the Bayesian update and Suggest a schedule (the code, the statistics and the mathematics)

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. **The pinned commit** is `99a5e360b22fd82dfe27aefafcdf599e0c8b586a`. Check that none of the audited files has changed on master since:
>    `git log --oneline 99a5e36..origin/master -- R/bayesian.R R/bayesian-server.R R/tdm-schedule.R R/tdm-schedule-server.R R/simulationTimeGrid.R R/drug-pipeline.R`
>    If one has, change the commit below everywhere it appears, and rebuild the bundle with `STANPUMPR_COMMIT=<sha>`.
> 2. **Devin** works from the public repository at that commit and needs no attachment.
> 3. **Gemini (Antigravity) and ChatGPT** need the bundle. Make it with `docs/audits/bayesian-schedule-audit/make-bundle.sh OUTDIR` and attach the one zip, which holds fewer than 100 files.
>    - The bundle holds only files from the public repository. It has no paper, no digest card and no patient data, so the retention check that AGENTS.md requires for archive content does not arise.
>    - Do not add anything else to it.

You are one of several independent auditors. The others are different AI systems, and none of you will see another's report. Steven L. Shafer maintains stanpumpR, an R package and Shiny app for pharmacokinetic simulation. On 2026-12-15 he asked for an adversarial audit of two connected features, built between 2026-11-13 and 2026-12-14:
- **The Bayesian update** estimates a patient's clearance and volume from measured drug concentrations.
- **Suggest a schedule** writes the dose schedule that holds a target concentration for the patient the update estimated.

This prompt is the same for every auditor. Some of you can run R and some can only read. Do what your environment allows, and say in your report what it did not allow.

Your report will be uploaded to Claude, which wrote this code. Claude will reproduce every claim you make before anything is changed. A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 5 matter more than the number of findings.

**Your task is to find what is wrong.** That covers three things:
- **The code:** it does not compute what it says.
- **The statistics:** the estimator, its prior, its likelihood, or what is concluded from them is unsound or misstated.
- **The mathematics:** a formula, a bound, a proof, a quadrature or an algorithm is wrong, or holds under conditions the code does not ensure.

**Not the UI.** Layout, wording, the browser's behavior and the dialogs' JavaScript are out of scope. The server code that reads the dialogs (`R/bayesian-server.R`, `R/tdm-schedule-server.R`) is in scope only where it changes what the mathematics receives or returns.

---

## 1. What the two features do

All times inside the code are minutes. The PK sets hold clearances in L/min and rate constants in /min. A concentration is in the units the drug's plot uses: mcg/mL or ng/mL for most drugs, the INR for warfarin, the activated clotting time for `heparinCPB`.

### 1.1 The Bayesian update (`R/bayesian.R`)

**What is estimated.** Two numbers per measured drug: the patient's clearance and volume, each a multiple of the model's (the factors). This is the original STANPUMP's update (BAYES.C, Maitre and Shafer), restated for every model in the library by `individualizeModel()`:
- The volume factor multiplies every volume and every intercompartmental clearance, so k12, k21, k13 and k31 are the model's.
- The clearance factor multiplies the elimination clearance. That includes Vmax and any linear clearance of a saturable drug (Km is unchanged) and an autoinduced clearance.
- A metabolite's rate of formation (`kFormation`, a transit chain's `kMetabolic`) moves by clearance/volume.
- A parallel system (warfarin's R- and S-enantiomers) takes both factors.
- A target capacity held as an amount moves with the volume.
- A hepatic compartment's flow and intrinsic clearance take the clearance factor.

`getDrugPK(individual =)` applies this to the model's own parameters before anything is derived from them. So a model that gives a time to peak effect has its ke0 solved again on the individual's disposition, and a model that gives its own ke0 keeps it. Absorption, bioavailability, lag and the INR and ACT links are the model's.

**The objective.** With `eta = log(factor)`, the code minimizes

```
(eta_CL / omega_CL)^2 + (eta_V / omega_V)^2 + sum((log measured - log predicted)^2) / sigma^2
```

- A coefficient of variation `c` (the sliders, in percent) enters as `sqrt(log(1 + c^2))` (`bayesianSD()`).
- The defaults are 35% for clearance, 35% for volume and 23% within-patient.
- The two factors are independent in the prior.

**The search.** `bayesianSearch()` is Gauss-Newton with Levenberg-Marquardt damping (Nielsen's rule) and NL2SOL's secant term (Dennis, Gay and Welsch 1981). The Jacobian is taken by forward differences. Bounds are handled by an active set. The search starts from `eta = 0` and stays within `log(BAYES_FACTOR_LIMIT)` (20-fold) either way.

**The prediction.** Each prediction is what the plot draws: `processdoseTable()` on the relevant doses, with the measured times added to the time line (`withOutputTimes()`), read from the plasma series.
- **What counts as the drug.** A metabolite's prediction includes what its dosed parents form; the parents are rebuilt with the metabolite's estimate (`bayesianParentEntry()`). With the antiseizure interactions on, the prediction is the drug as the interactions change it, and the drugs are refitted in rounds until no estimate moves (`BAYES_JOINT_PASSES`, `BAYES_JOINT_TOLERANCE`).
- **Levels set aside.** These levels are not used, and the app says so: a level at or before the first dose above 0, one after the end of the plot, and one where the model predicts no drug.
- **A dose at a level's own time** is counted in the level.
- **Target-controlled infusions.** A drug given by target-controlled infusion keeps the pump rates the library's model computes (`tciModel`). The update changes the patient, never what the pump delivered.
- **Physiology sliders.** The fit is made at normal physiology, and the sliders are applied to the fitted patient afterwards, on the plot only (`bayesianAtPhysiology()`). The measured levels already reflect the patient's physiology, so a slider applied in the fit would count it twice.
- **Reuse.** Fits are keyed (`bayesianFitTables()`, the `key` in `bayesianUpdateDrugs()`) and reused while the inputs are unchanged.

### 1.2 Suggest a schedule (`R/tdm-schedule.R`, `tdmSchedule()`)

**The schedule.** From a start at or after the drug's last level, the schedule is K segments (at most 16), each one dose-table row in one unit:
- A rate unit (`mg/day PO`) sets a rate.
- A scheduled unit (`mg PO bid`) repeats until it is replaced.

The dose may change only where a level is drawn: at the start, then once per time between levels, then at the maintenance (`tdmScheduleSegments()`). The maintenance runs on past the horizon, except in a course (`course = TRUE`), which stops at the hold-to time.

**The metric.** The target is read as one of these, each a weighted sum of concentrations at a set of times (`tdmScheduleMetricRows()`, `tdmScheduleAucRows()`):
- the concentration across the window;
- the trough one minute before each dose;
- the value a stated time after each dose;
- the average over each dosing interval (8-point midpoint rule);
- for a course, the area under the curve (trapezoid on 960 points plus a terminal tail).

**Superposition.** The concentration is taken to be `h + sum_k d_k u_k`. `h` is the history alone, and `u_k` is segment k's response, simulated at a reference dose with every segment's row present: K + 1 simulations in all.
- `tdmScheduleNonlinear()` refuses drugs with saturable elimination, an INR or ACT, or dose-dependent absorption before anything is simulated.
- The rounded schedule is simulated once more and refused if it differs from the sum by more than `TDM_SCHEDULE_LINEAR_TOLERANCE` (0.1%) of the target at the readings' times.

**The objective.** With `m_i = (metric_i - T) / T` for target T, `top = (U - T)/T` and `bottom = (L - T)/T` for the band (L, U), the fit minimizes the sum of these terms:

| Term | Formula | Weight |
|---|---|---|
| the window | `m_i^2` | `1/nWin` |
| before the reach-by time | `max(m_i, 0)^2` | `1/nWin` |
| above the band's top, everywhere (including each dose's peak) | `max(m_i - top, 0)^2` | `BAND_WEIGHT/nBand` |
| below the band's bottom, from the reach-by time | `max(bottom - m_i, 0)^2` | `BAND_WEIGHT/nBand` |
| the maintenance at its steady state | `m_ss^2` | `STEADY_WEIGHT` |
| changes between neighboring doses, the continuous fit only | `(Delta d / doseScale)^2` | `CHANGE_WEIGHT/K` |

- The steady state is read five terminal half-lives after the maintenance starts.
- The rounding replaces the last term with `changeCost` times the number of changes. `changeCost` is the dialog's slider, the square of a steady miss from 20% to 1%, default 5%.

**The fit and the rounding.** The continuous fit is `bayesianSearch()` on the doses, bounded by 0 and the largest dose, started from a ridge least-squares solution. `tdmScheduleRoundClosest()` then rounds the doses to the dose step in three passes:
1. It tries every combination of the steps either side (while there are at most 2^16) and local moves.
2. It runs a Schnorr-Euchner sphere search on the QR of a quadratic lower bound of the objective. The cost of the changes is added as segments are placed. A cap limits each dose by an argument from the doses' non-negative responses.
3. A search that stops at its node limit (200,000) is marked unproven. It is then run again, seeded with the schedules found at each larger slider cost.

**When to take the next level.** `tdmScheduleNextLevel()` suggests it by a stated sample rule.

**The patient.** The schedule is computed for the patient the levels found (with none, the model's patient for the covariates), at normal physiology, whatever the physiology sliders say (`scheduleDrugs()` in `app_server()`).

### 1.3 The documents

- **AGENTS.md.** At the repository's root, it records the decisions with their dates. Read its paragraphs **Bayesian updating** and **Suggest a schedule** before you start.
- **The designs.** `docs/tdm-dose-schedule.md` (the schedule's design, *Phase 1 as built*, and the decisions still open) and `docs/bayesian-tdm-review.md` (how the update compares with the field).
- **The help pages.** `inst/app-help/models/bayesian.md` and `inst/app-help/models/tdm-schedule.md`.
- **The scenario pages.** `inst/app-help/scenarios/warfarin-bayesian-inr.md`, `amiodarone-level-taper.md` and `methotrexate-individualized-course.md`.

---

## 2. The files

The source is public: https://github.com/StevenLShafer/stanpumpR/tree/99a5e360b22fd82dfe27aefafcdf599e0c8b586a. **Every line number you cite must refer to that commit.** The bundle has the same files, each line numbered, in `CORE-NUMBERED.txt` and `SUPPLEMENT-NUMBERED.txt`; `INDEX.md` gives every function's line.

| File | What it holds |
|---|---|
| `R/bayesian.R` | `validateIndividual()`, `individualizeModel()`, `bayesianSD()`, `bayesianObjective()`, `bayesianObservations()`, `bayesianSearch()`, `bayesianFitTables()`, `bayesianFitDrug()`, `bayesianUpdateDrugs()`, `bayesianAtPhysiology()` |
| `R/tdm-schedule.R` | `tdmScheduleNonlinear()`, `tdmScheduleHalfLife()`, `tdmSchedulePeakDelay()`, `tdmScheduleSegments()`, `tdmScheduleMetricRows()`, `tdmScheduleAucRows()`, `tdmScheduleChanges()`, `tdmScheduleRoundClosest()`, `tdmSchedule()`, `tdmScheduleNextLevel()`, the defaults (`tdmScheduleDefaults()`, `tdmScheduleStep()`, `tdmScheduleTargetDefault()`, `tdmScheduleLevelsDefault()`) |
| `R/bayesian-server.R`, `R/tdm-schedule-server.R` | what the dialogs pass in: time conversion, the untrusted slider positions (`tdmScheduleMissCost()`, `tdmScheduleLevelMinutes()` in `tdm-schedule.R`), Apply's rows |
| `R/simulationTimeGrid.R` | `withOutputTimes()` |
| `R/drug-pipeline.R` | `processdoseTable()`, `recalculatePK()` |
| `R/getDrugPK.R` | where `individual` is applied (about lines 379-400) |
| `R/simCpCe.R`, `R/scheduled.R`, `R/stop-administration.R` | the simulation's entry point, the scheduled doses' repeats and replacement rules, the stops |
| `R/app_server.R` | `bayesUpdate()` (from about line 2395), `scheduleDrugs()` (about line 2521: the patient the schedule is computed for) and the call to `tdmScheduleServer()` |
| `R/constants.R` | `BAYES_*` (about line 1300) and `TDM_SCHEDULE_*` (about lines 1370-1495) |
| `tests/testthat/test-bayesian.R`, `test-tdm-schedule*.R`, `helpers.R` | the tests, including `mammillaryReference()`, an independent closed-form solution |

---

## 3. The audit

The parts are in three groups:
- **B**, the update;
- **S**, the schedule;
- **X**, both.

They are questions, not conclusions: several have no defect behind them. If your time is short, do B2, B5, S1, S3 and S5 first, and say so.

### B. The Bayesian update

**B1. The objective.** Does the code minimize minus twice the log posterior of the model stated in 1.1? Check `bayesianSD()`, how omega and sigma enter the residuals in `bayesianFitDrug()` (`residuals <- function(eta)`), and two claims:
- only the ratios of the three variabilities move the estimate;
- each measurement "weighs about 2.2 times as much as the prior" at 35% and 23% (help page).

**B2. The search.** Read `bayesianSearch()` line by line.
- Is the secant update of S the published NL2SOL one? Is it safe when it makes `M = J'J + S` indefinite?
- Is the predicted decrease used by the damping rule the decrease of the model being solved?
- Is the forward difference handled at both bounds?
- Is each return marked `converged = TRUE` at a minimum, or at a bound that the gradient pushes against?
- Construct a problem with a known minimum (a one-compartment model in closed form is enough) where the search returns a wrong answer or reports convergence where there is none. The schedule reuses this search on a non-smooth objective (S4).

**B3. The scaling.** For each structure `individualizeModel()` touches, is anything that is a clearance or a volume missed, or scaled twice, or scaled by the wrong factor? Is ke0 handled as 1.1 states? Do the help page's statements of what moves match the code?

**B4. What a level is compared with.**
- A measured time is placed on the time line by `withOutputTimes()`, or interpolated (`approx()`, `rule = 1`).
- A dose at a level's own time is counted in the level.
- Levels are set aside before the first dose, after the plot and before absorption.

Is each rule applied where the code says, and what does each do to the estimate statistically? A level set aside changes the posterior: say when that biases the estimate and by how much, on a case you construct.

**B5. Several measured drugs.**
- **The order.** Drugs are fitted in dose-table order, parents before the metabolites they form. Does the order change the answer?
- **A metabolite's parent.** The parent is rebuilt with the metabolite's factors. Is information in a metabolite's levels about its parent ever used? Should it be?
- **The antiseizure rounds.** With the antiseizure interactions on, each drug is fitted to its own levels with the others' estimates held, round after round, until no estimate moves. Is that fixed point the maximum of a joint posterior? If not, which objective does it optimize, and how far from the joint MAP estimate can it be? Show it on an interacting pair.

**B6. Reuse.** A fit is keyed on the rows at or before its last level and reused while the key is unchanged.
- Find an input that changes a prediction at a measured time and leaves the key unchanged (a stale fit).
- Or find one that changes the key and no prediction (a wasted refit).

**B7. Target-controlled infusions and physiology.** Do the physiology sliders reach the fit or the schedule by any path (a physiology event, a rebuilt parent, the population companion, the TCI model, the schedule's patient), or do they stay on the plot? Are the pump's rates the library model's everywhere they should be:
- in the fit;
- in the drawn drug;
- in a parent rebuilt for its metabolite;
- after `bayesianAtPhysiology()`?

**B8. Failure.**
- What is returned, cached and drawn when a fit is cut short by `BAYES_MAX_SECONDS`, fails, or reaches the 20-fold limit?
- Can a failed or unconverged fit be drawn as if it were a good one?
- Can a failure cached for one input be reused for another?

**B9. Units.** Is a measurement ever compared with a prediction in other units? Places to check:
- the server's time conversions;
- the Drug Library's unit switch;
- a metabolite's units;
- the INR and the ACT.

### S. Suggest a schedule

**S1. Superposition.** Find a drug and dose table for which `h + sum d_k u_k` is wrong and the final check still passes, or for which the check is wrong between the readings it compares. Candidates to try:
- clinical or physiology events;
- course steps (busulfan's clearance steps after the first dose);
- dose phases;
- a transit chain;
- the antiseizure interactions;
- the replacement rules of scheduled doses (`R/scheduled.R`);
- another drug's TCI;
- the stop rows `stopsFor()` writes.

Is the choice of reference dose numerically safe for every dose scale?

**S2. Quadrature.** Quantify, for drugs in the library, the error of each metric's rule against an exact integral or an exact reading:
- the 8-point midpoint average per interval, after a bolus into a model with fast distribution;
- the AUC's trapezoid and its tail `C(end) t1/2 / log 2`;
- the trough one minute before a dose;
- the curve read on 240 points plus each dose's peak.

Is the peak `tdmSchedulePeakDelay()` finds (one dose alone, with no events) the peak of the schedule's doses?

**S3. The objective.** Write the objective out from `residuals()` and `objectiveFor()` in `tdmSchedule()`, and compare it term by term with section 1.2, `docs/tdm-dose-schedule.md` and the help page.
- Are the weights and normalizations what the documents say?
- Is the steady state read where the code says? `tdmScheduleHalfLife()` takes the slowest of `lambda_1..3` over the drug's PK sets. What is that half-life, and how wrong can the steady state's reading be, for:
  - a drug whose terminal phase is its absorption (flip-flop);
  - a metabolite;
  - a transit chain;
  - a drug whose PK sets change with events?

**S4. The continuous fit.** `bayesianSearch()` runs on a piecewise-quadratic objective, with bounds 0 and the largest dose, from a ridge least-squares start. Does it reach the minimum? A counterexample is a schedule whose objective is lower than the one it returns.

**S5. The rounding's proof.** The claim: a search that finishes (`attr(, "proven")`) returns the schedule on the dose step's lattice, within 0 and the largest dose, with the smallest objective, the changes' cost included. Check each piece:
- **(a) The bound.** Is `||M d - y||^2 <= objective(d)` for every d, with `quadratic$M` and `quadratic$y`?
- **(b) The partial cost.** Is `here + changeCost * now` a lower bound on every completion of a partial schedule? Changes are counted only between neighbors already placed.
- **(c) The cap.** `quadratic$limit()` assumes that every reading's response to every dose is non-negative. Is that true for every drug the tool accepts? What does the search do when a column of `mA` has a negative entry, even one of rounding size?
- **(d) The flat branch.** Check the branch for a segment the bound does not see (`abs(R[k, k]) <= flat`).
- **(e) Truncation.** The values tried at a node are cut to the nodes left. Can that end a search marked proven?
- **(f) The factorization.** Check `qr(..., tol = 0)` and the use of `decomposition$pivot`.

A counterexample is a small problem (K at most 6) where a brute-force search over the lattice finds a lower objective than a result marked proven. `tests/testthat/test-tdm-schedule.R` compares with brute force: say whether its problems are hard enough to catch a defect.

**S6. The slider.**
- **The claim in the documents.** As the cost falls, the number of changes never falls and the miss never rises, "on every case tried". For results that are proven optimal, is that a theorem? Prove it or give a counterexample.
- **The seeded rerun.** When the search is unproven it is rerun, seeded with the schedules found at the larger costs. Does that guarantee anything?
- **A failure.** Find a case where the results across the slider are not monotone.

**S7. Segments, times and rows.** These decide which rows Apply writes:
- `tdmScheduleSegments()`;
- `tdmScheduleChangeMinutes()` (a scheduled unit's grid);
- a level left out within half a time between levels of the maintenance;
- the rule that refuses a schedule that would change a dose given at the last level (`doseThen`);
- `stopsFor()` and the lanes of scheduled units.

Find a dose table where the rows the result writes (`s$rows`), simulated by you, do not give the schedule that was optimized.

**S8. Courses and the area under the curve.** A course stops at the hold-to time, and the area counts doses from `target$from`.
- Check the area against total dose over clearance for a linear drug.
- Check it against an independent solution with doses before the start.
- Quantify the tail's error at `TDM_SCHEDULE_AUC_TAIL_COURSES`.

**S9. The next level.** Does `tdmScheduleNextLevel()` return a time and value consistent with the rule its header states, for each metric?

**S10. Defaults that reach the mathematics.** Look for a wrong unit, a wrong dose basis, a target taken from the wrong row, or a step that cannot be given. The functions are `tdmScheduleDefaults()`, `tdmScheduleStep()`, `tdmScheduleTargetDefault()`, `tdmScheduleMetricFromSampling()` and `tdmScheduleLevelsDefault()`.

### X. Both

**X1. Numerical robustness.** Look for `Inf`, `NaN`, a silent `NA`, a loop that does not end, or an R error where a message belongs. Inputs to try:
- zero, tiny and enormous doses and concentrations;
- a level at time 0;
- one level, and `MAX_BAYES_OBSERVATIONS` levels;
- times at their limits;
- the longest plot.

**X2. Work bounds.** Find an input that runs past `BAYES_MAX_SECONDS` or `TDM_SCHEDULE_MAX_SECONDS`, or builds an object far larger than the limits intend. It may come from R, or from what the browser can send to the two server files. Measure it on your own copy, never on a deployed app.

**X3. The tests.** For each test file, say whether its assertions would fail if the code they guard were wrong. A mutation that every test survives is a finding: name the mutation and its line. Examples are changing a weight, dropping a term, flipping a sign, moving a bound, or removing a guard.

**X4. The documents.** Find every statement the code contradicts about the mathematics, a number or a behavior. The documents are:
- `docs/tdm-dose-schedule.md`;
- `docs/bayesian-tdm-review.md`;
- the two help pages;
- the three scenario pages;
- AGENTS.md's two paragraphs.

---

## 4. Running it, and numbers to reproduce

From a clone at the pinned commit, with R 4.3 or later:

```r
# renv::restore()  # or install the Imports of DESCRIPTION
devtools::load_all(".")
devtools::test(filter = "bayesian|tdm-schedule")  # the suites this audit is about

noEvents <- data.frame(Time = numeric(0), Event = character(0))
pk <- function(DT, individual = NULL)
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 50, weight = 70, height = 170,
                sex = "male", individual = individual)

# A Bayesian update: vancomycin 1 g over an hour every 12 hours, three levels
DT <- data.frame(Drug = "vancomycin", Time = c(0, 60, 720, 780, 1440, 1500, 2160, 2220),
                 Dose = rep(c(1000, 0), 4), Units = "mg/hr", stringsAsFactors = FALSE)
rebuild <- function(drug, individual) pk(DT[DT$Drug == drug, ], individual)[[drug]]
obs <- data.frame(Drug = "vancomycin", Time = c(11.5, 13, 35.5) * 60,
                  Concentration = c(9, 32, 14))
res <- bayesianUpdateDrugs(pk(DT), DT, noEvents, obs, 25, 5, rebuild = rebuild)
res$fits$vancomycin[c("clearance", "volume", "objective", "converged", "observations")]

# A schedule: vancomycin by infusion, a level a day, held at 20 mg/L (15 to 25)
DT0 <- data.frame(Drug = "vancomycin", Time = 0, Dose = 0, Units = "mg/hr",
                  stringsAsFactors = FALSE)
s <- tdmSchedule("vancomycin", pk(DT0), DT0, noEvents, start = 0, units = "mg/hr",
                 change = 1440, maintenance = 1440,
                 target = list(metric = "curve", value = 20, lower = 15, upper = 25),
                 reachBy = 720, holdTo = 4 * 1440, step = 50)
s$rows; s$value; s$linearGap
s$objective(cbind(s$segments$Dose, s$segments$Continuous))  # schedules as columns
attributes(tdmScheduleRoundClosest(s$segments$Continuous, 50, NA, s$objective, s$quadratic,
                                   changeCost = TDM_SCHEDULE_CHANGE_COST))
```

Numbers the project claims, which you can reproduce or refute:

| Claim | Where it is pinned |
|---|---|
| The update agrees with mapbayr 0.10.2 (Le Louedec 2021) on a two-compartment vancomycin case, with omega^2 = log(1 + 0.25^2) on both factors and sigma^2 = log(1 + 0.05^2): factors 0.6111885 and 0.7970002 from mapbayr, the same to 1e-5 here. That case uses the model as mapbayr ran it, `vancomycinAsMapbayrRan`. | `tests/testthat/test-bayesian.R`, about lines 205-290 |
| The amiodarone scenario's update gives clearance x 0.81 and volume x 0.78. Its schedule, with weekly levels and a step of 100 mg/day, gives a hold from day 28 and 300 mg/day from day 42. | `tests/testthat/test-tdm-schedule-scenarios.R` |
| A course's area agrees with total dose / clearance to 2e-4. | `tests/testthat/test-tdm-schedule-course.R` |
| A schedule's curve agrees with an independent solution of its rows to 1e-6. | `tests/testthat/test-tdm-schedule.R`, the first test |
| The linear check's discrepancy is 1e-15 to 2e-13 of the target on every linear case tried. | `docs/tdm-dose-schedule.md`, *Measured* |
| Across the slider, changes never fall and the miss never rises as the cost falls. | `tests/testthat/test-tdm-schedule.R`, *a slider sets the cost of a change* |
| A physiology event that halves renal function moves the plot but leaves the suggested schedule's rows identical, with levels and without. | `tests/testthat/test-tdm-schedule-physiology.R` |

---

## 5. Rules of evidence

Earlier external reviews of this project produced confident claims that were false: code quoted that was not in the file, numbers called an "exact match" that did not match, and mechanisms invented to explain a real symptom. So:

1. **Anchor every code finding.** Give the file path and line numbers at the pinned commit, for example `R/tdm-schedule.R:479-485`. Quote the exact lines, copied, not retyped. A finding without a quoted line is not a finding.
2. **Show every numerical claim.** If you can run R, give a script Claude can run from a clean `devtools::load_all(".")`, with its output pasted. If you cannot, give the calculation step by step, with every input stated and its source named.
3. **Prove or refute every mathematical claim.** Give a derivation, or a counterexample small enough to check by hand or by brute force. "This may not hold" is not a finding: say under which conditions it fails, and show one.
4. **Back every statistical claim** with a simulation, a derivation, or a citation with its DOI and the page. Say which.
5. **Keep observation and explanation apart.** Say what you saw, then, labeled as a hypothesis, why you think it happened.
6. **Never write "verified", "exact match" or "identical"** unless you compared the two values digit by digit, and show both.
7. **Quantify every finding:** how wrong, for which drug, patient, doses and levels, and how often a clinician would meet it.
8. **Say what you could not do**, and which findings came from reading alone.

---

## 6. Settled: do not report these as defects

These are Dr Shafer's decisions or recorded design choices, each in AGENTS.md or the documents of 1.3. Report one only if the code does not do what was decided. **Their implementation is not settled.** A weight or limit that is a stated choice is still a finding if the code applies it other than as stated.

If you believe a settled choice is wrong, put the argument in a separate section C of your report, with quantitative evidence. It goes to Dr Shafer as a question, not as a defect.

- Two factors per drug, clearance and volume, scaled as in 1.1. Absorption, bioavailability, lag, ke0's link and the INR and ACT links are not estimated. A model declaring what it updates is a later step (`docs/bayesian-tdm-review.md`).
- One generic prior for every drug: 35% on clearance, 35% on volume and 23% within-patient. All are log-normal; the factors are independent; the residual is proportional, with no additive part. Drug-specific priors are a recorded gap.
- A MAP point estimate, with no posterior spread shown.
- The search starts from the model (`eta = 0`), within 20-fold either way, with 30 seconds for all drugs together.
- The physiology sliders reach neither the fit nor the schedule: the fit and the schedule are made at normal physiology, and the sliders are applied afterwards to the plot only, as a what-if. The levels already reflect the patient's physiology, every function of it, so a slider in the fit or the schedule would count it twice (Shafer, 2026-12-15). A TCI pump runs on the library's model.
- These levels are set aside, and the app says so: at or before the first dose above 0, after the plot's end, and where the model predicts no drug. A dose at a level's own time is in the level.
- Phase 1 refuses nonlinear drugs. Phenytoin and warfarin wait.
- Overdose and underdose are equally bad (a symmetric band). Loading is judged one-sided before the reach-by time.
- The rounding charges a fixed cost per change. The slider's positions are 20% to 1% with a 5% default, and there is no 0%. The continuous fit's squared change penalty only shapes the starting point.
- The default time between levels is 12 hours for an intravenous unit and a week for an oral or sublingual one. Other routes use a half-life rule.
- A trough is read one minute before a dose. The steady state is read at five terminal half-lives. The weights are band 10, steady 1 and change 0.3. The limits are 16 segments, 2^16 combinations, 200,000 nodes and 30 seconds.
- The next-level rule is a sample rule awaiting Dr Shafer's decision.
- The original STANPUMP's omega acted as a variance. That is recorded, not reproduced.
- Out of scope:
  - the UI;
  - each drug model's parameters and sources;
  - the simulation engines (the closed forms, `cube()`, the Michaelis-Menten integrator, the transit chain, the gas engine), except whether they are linear where the schedule assumes it;
  - the antiseizure interaction model itself, except how the update uses it;
  - the Simulation API, except the shared `validateIndividual()` and `individualizeModel()` path.

---

## 7. Your report

Number the findings by group (B-01, S-01, X-01, ...), most consequential first. For each give:
1. **A title** of one line.
2. **Its severity:**
   - **A** if it gives a wrong estimate, schedule or number a clinician would act on, for input a clinician would plausibly enter;
   - **B** if it is wrong only for unusual but legal input, or a stated guarantee or statistical property does not hold;
   - **C** for robustness, work bounds, a test that does not test what it says, or documentation.
3. **The location**, with the quoted lines (rule 1).
4. **The claim**, then **the evidence** (rule 2, 3 or 4), then **the magnitude** (rule 7).
5. **Optionally, a fix**, kept short and secondary.

Then three short sections:
- **Checked and found sound:** what you examined and found right, so the coverage is known.
- **C. Challenges to settled choices:** see section 6.
- **What I could not do.**
