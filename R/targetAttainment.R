# -----------------------------------------------------------------------------
# The probability of target attainment
# -----------------------------------------------------------------------------
# Built 2026-12-17 at the request of Steven L. Shafer: "show the probability of
# target attainment and prompt for redoses", for the goal he stated the same
# day -- "not so much to add TDM as it is to have a 95% probability of
# continuously remaining above the MIC for Staph Aureus".  Step 4 of
# docs/bayesian-tdm-review.md.
#
# WHAT IT COMPUTES
# ================
# Given a patient, a regimen and a target concentration, the share of patients
# like this one whose concentration is at or above the target, at each time.
# It is an A PRIORI calculation: the patient's covariates and the drug's
# published between-patient variability go in, and no measured concentration
# does.  That is the whole point.  A clinician choosing a prophylactic redose
# interval has no level to fit, and will not have one; what they have is a
# patient and a published model.
#
# WHY THE RESIDUAL ERROR IS DELIBERATELY LEFT OUT
# ===============================================
# inst/extdata/pkVariability.csv records each model's proportional residual
# error, and this function ignores it.  That is not an omission.  A residual is
# the error of a MEASUREMENT about the model's prediction -- assay, sampling
# time, model misspecification.  It does not widen the distribution of the
# patient's TRUE concentration, so it cannot change whether that concentration
# is above the MIC.  Adding it would inflate every probability's spread by an
# error that the bacteria never see.  The residual is needed to FIT a level
# (R/bayesian.R), and only there.
#
# Between-occasion variability is a different matter: it is real parameter
# variability and belongs in this calculation.  It is left out only because
# almost no source publishes it (of the perioperative antibiotics, only
# ciprofloxacin: Guo 2022, 13.6% on clearance).  So a probability from this
# function is a little OPTIMISTIC, and a caller that reports one should say so.
# The cost was measured (2026-12-24): a 20% between-occasion CV added to
# clearance lowers the reference regimen below (2 g of cefazolin at induction
# and at four hours, a 70 kg, 170 cm, 40-year-old man, creatinine 0.9 mg/dL)
# from 87% to 82% at the pre-redose trough, about five points.
#
# HOW IT SAMPLES THE PARAMETERS, AND WHERE A CORRELATION IS MISSING
# =================================================================
# Real disposition parameters are not independent -- clearance and central
# volume co-vary -- and the correlation moves the share: measured here on
# 2026-12-24 for that same regimen, imposing a clearance-central-volume
# correlation of +/-0.7 on cefazolin's published marginals moves the pre-redose
# trough from 87% to 93% at +0.7 and to 82% at -0.7, about +6/-5 points.  So the
# draw must carry the correlation WHERE A SOURCE PUBLISHES ONE.  It does:
# pkVariabilityOmegaMatrix() assembles the log-scale covariance matrix Omega --
# the squared per-parameter omegas on the diagonal, and any "omega_covariance"
# rows on the off-diagonal -- and the draw below (z %*% chol(corr), then scale
# by the SDs) gives etas with that covariance.  Gentamicin is the first and only
# drug with a published off-diagonal (Smit 2020, cl1-v1 covariance 0.074,
# correlation about 0.67); its share is drawn correlated.
#
# Every OTHER drug has only the diagonal, because most sources print the
# diagonal alone (cefazolin, cefepime, tobramycin, amikacin).  There the matrix
# is diagonal, corr is the identity, and the draw reduces EXACTLY to the
# independent per-parameter sweep it always was -- so for them the spread this
# reports is still partly an artefact of the independence assumption, and the
# help page says so, exactly as it does for the residual and the
# between-occasion variability.  A covariance is NEVER invented to close that:
# a guessed off-diagonal is the same hazard as a guessed scale
# (R/pkVariability.R), so a drug gets a correlated draw only once its own source
# has been read for the off-diagonal.
#
# WHY IT SAMPLES RATHER THAN SOLVING
# ==================================
# P(C(t) >= target) has no closed form: C(t) is a sum of exponentials whose
# rates and amplitudes are all functions of the sampled parameters, so the
# distribution of C at a fixed t is not log-normal even when every parameter
# is.  (For a one-compartment model after a bolus it is, which is why the test
# file checks this function against that exact case.)  So it samples, through
# the engine, with no new arithmetic of its own: every sample is an ordinary
# stanpumpR simulation of the same patient with the parameters scaled by
# individualizeModel(), the path the Simulation API's pkMultipliers already
# uses.  Nothing here re-derives a concentration.
#
# WHAT IT COSTS
# =============
# One sample is a PK rebuild and a simulation: 0.007 to 0.018 s here since
# 2026-12-28 (cefazolin, cefepime, tobramycin and amikacin, from an 8-hour run
# with two doses to a 30-day run with ninety; the number of output times
# hardly moves it), so TARGET_ATTAINMENT_SAMPLES (400) is 3 to 7 s from a
# script or the HTTP endpoint (cefazolin's reference regimen 4.3 s, from a
# script as from the endpoint, called directly or through the router; a tenth
# to a seventh less for a model that reads its band, since the MIC table too
# is built once, and a fifth to a quarter less again since 2026-12-29, the
# population model no longer being built beside each sampled patient's own,
# both below).  That is still why no reactive output calls this on
# every redraw.  A caller that
# wants it on the plot must cache it on a key, as processdoseTable() caches a
# simulation; the app does (targetAttainmentRuns() in app_server.R), and the
# page's Working cover carries the wait.
#
# THE APP'S OWN PATH NOW COSTS NO MORE THAN A SCRIPT'S, and each drug drawn
# still pays its own: through drugPK() and processdoseTable() under the
# reactive stack, 400 samples are 3.2 s for cefazolin, 2.6 s for cefepime and
# 3.4 s for gentamicin with all three drawn, 9.2 s together (2026-12-28,
# under shiny::testServer; two doses of each cephalosporin and one of
# gentamicin over 8 hours; cefazolin drawn alone 3.2 s).
#
# IT COST ABOUT TWICE THAT UNTIL THEN, FOR ONE LINE.  finishDrugSeries()
# (R/simCpCe.R) made each simulated drug's series long with
# tidyr::gather(results, "Site", "Y", -Time), whose column selection
# (tidyselect) walks the call stack, so the same call cost more the deeper its
# caller stood: about 2 ms from a script, a fifth of a sample, and about 7 ms
# where the plot's reactive asks for the panel, 303 frames down under
# shiny::testServer, which was 44% of a profile of cefazolin's run
# (sys.calls() and sys.frames() a quarter of that profile by themselves; 30%
# at the 159 frames of the redose notice, which asks first in some sessions).
# It was measured as 36% on 2026-12-27 and recorded here as where the next
# saving was.  stackSeries() stands there now: base R, the identical data
# frame (test-stack-series.R holds it to gather() on the frames simulations
# really pass, and what a simulation returns to a run with gather() put
# back), about 0.015 ms, and no look at the stack.  Measured in one container
# before and after, on the same code but for that line: the three drugs above
# 5.9, 5.3 and 6.1 s, 17.3 s together, and cefazolin alone 6.0 s (in
# another container the day before, 7.8, 5.6 and 7.1 s); cefazolin's reference
# regimen 5.3 s from a script, and from the endpoint 5.5 s called
# directly and 5.7 s through the router, whose own frames gather() paid
# for.  Every simulation passed that line, so whatever repeats simulations
# fell with it: for the amiodarone teaching scenario POST /tdm/v1/fit went
# from 0.40 s to 0.34 s and POST /tdm/v1/schedule from 0.99 s to 0.82 s.
#
# Measured again on master once both changes had merged (408a185, in a later
# container the same day, with gather() put back in stackSeries()'s place for
# the comparison): cefazolin's reference regimen 4.7 s to 3.5 s from a script
# and 6.0 s to 2.9 s on the app's path, the three drugs together 8.2 s.  That
# container ran the same code a tenth to a fifth faster than the one every
# other figure here was measured in, so READ A TIMING HERE AGAINST THE ONE
# MEASURED BESIDE IT, NEVER AGAINST ANOTHER DAY'S.
#
# ON SHINYAPPS.IO a redraw that recomputes all three has been timed three
# times, by Devin's browser QA of a pull request's preview: about 30 s on PR
# 1469's (the table built once, gather() still there), 57 to 58 s on PR
# 1474's (gather() gone, and the table still rebuilt, that preview being
# built on master), and 18 to 19 s on PR 1475's, the first with both changes
# (18.4 s when the panels were first drawn and 19.1 s after a change of
# serum creatinine, from the input to the plot in the browser).  Here those
# three builds take 17.3 s, 33.0 s and 9.2 s (master with neither, 40.5 s),
# so that host was about 1.7 times this container the first two times and
# about twice it the third: 16 s was the estimate made from the first two
# before the third was timed.  What the browser times is the whole redraw,
# the plot's own drawing and the round trip with it, which the figures here
# leave out.  The 57 s was no regression: A NUMBER FROM A PREVIEW IS A NUMBER
# FOR THE BRANCH THE PREVIEW WAS BUILT FROM.
#
# A profile of cefazolin's run on the app's path then: the model build 46% and
# the simulation 44%, and no one line of either stood out as that one had.
# What was left to save was smaller and of one kind, a data frame built where
# none is needed: antibioticMicTable() was 11% of the whole, a constant table
# rebuilt on every getDrugPK() of an antibiotic whose model reads its band
# (antibioticMbcBand(), 16% with it), as antibioticMbcTable() was until
# 2026-12-27; and data.frame() is another 13%, in the engine's result
# (advanceClosedForm0(), 7%) and in finishDrugSeries()'s equiSpace and max
# (6%), which is not changed.
#
# THE MIC TABLE IS BUILT ONCE PER PROCESS TOO, since later that day
# (antibioticMicTableOnce in R/antibioticThresholds.R).  One build is 0.5 to
# 0.9 ms, and a sampled patient asked for one on the app's path and for two
# from a script or the endpoint, where simulateDrugsWithCovariates() builds a
# patient with multipliers of their own twice: the patient's model, and the
# population's for a TCI pump to plan on (PK$tciModel), whether or not the
# dose table holds a target (until 2026-12-29, next paragraph).  Measured in
# one process with the two by turns,
# medians of eight runs of 400 samples: on the app's path with three drugs
# drawn, cefazolin 2.83 s to 2.55 s and gentamicin 2.96 s to 2.77 s, and
# cefepime, whose model does not read the table, 2.29 s and 2.35 s, so 8.1 s
# to 7.7 s together; cefazolin's reference regimen from a script 4.44 s to
# 3.77 s.  The tables the two give are identical.  By turns, because that
# container's speed wandered by up to a second from one run to the next, and
# three runs of each side by side could not see a third of a second through
# it: A SAVING SMALLER THAN THE RUN-TO-RUN SPREAD IS MEASURED BY TURNS IN ONE
# PROCESS.  The figures above this paragraph are from before it and were not
# measured again.  Shipping the built table as a data file instead was
# weighed and not done (R/antibioticThresholds.R says why).
#
# THE POPULATION MODEL IS BUILT ONLY WHERE A PUMP RUNS, since 2026-12-29
# (pumpPlansOnPopulation() in R/simulateDrugsWithCovariates.R).  From a script
# or the endpoint a sampled patient is a patient with pkMultipliers, and for
# such a patient simulateDrugsWithCovariates() built the model twice: the
# patient's own, and the population's for a TCI pump to plan on
# (PK$tciModel), whether or not the dose table held a target row.  simCpCe()
# reads that second model in one place, inside its own test for a target row,
# so it is now built only where the drug has one, and a sampled patient is
# built once, as on the app's path.  Nothing a simulation returns moved
# (test-pump-population-model.R holds it with the old rule put back).
# Measured in one process with the two rules by turns, medians of eight runs
# of 400 samples, from a script: cefazolin's reference regimen 2.92 s to
# 2.40 s, gentamicin 350 mg over 30 minutes across a day 3.15 s to 2.55 s,
# cefepime 2.53 s to 2.17 s, a seventh to a fifth; through the endpoint
# (apiTdmAttainment(), called directly) cefazolin 3.02 s to 2.26 s, a quarter
# (2.63 s to 1.88 s in a run just before; and in a third, medians of five,
# 0.61 s to 0.48 s for 100 samples, 1.21 s to 0.93 s for 200 and 5.96 s to
# 4.58 s for 1,000).  The build is a smaller share of a longer simulation:
# ninety doses over thirty days, 100 samples, 1.45 s to 1.32 s, a tenth.
# The estimate made the day before, from the gap between the script's path
# and the app's, was 1.2 s of 3.8 s, about twice what one build turned out
# to cost: AN ESTIMATE FROM A GAP BETWEEN TWO PATHS IS NOT A MEASUREMENT OF
# THE THING REMOVED.  That container took about a third less time for this
# code than the one the 4.3 s above was measured in, so the figures here are
# read against each other and not against those; the round figures in the
# guides (inst/apidocs/api.md, inst/app-help/scripting.md) are the earlier
# ones times the ratios measured here.  One Simulation API request with
# pkMultipliers and no target saves one build, about a millisecond of
# sixteen.  The app's path was already one build a sample and did not move.
#
# Until 2026-12-27 it was 0.067 s a sample and 27 s for the 400, as measured on
# 2026-12-17 for cefazolin, and five sixths of it was not this calculation at
# all: the model reads its band from antibioticMbcTable(), as twelve
# antibiotics' models do, which rebuilt its constant table of some ninety rows
# on every call (R/antibioticMbc.R, where it is now built once per process;
# on the app's path cefazolin fell from 20.7 s to 7.8 s and gentamicin from
# 15.6 s to 7.1 s, and cefepime, whose model does not read the table, did not
# move).  Found by profiling a sample while the HTTP endpoint was designed
# (apiTdmAttainment() in R/api-engines.R), whose first question was how to
# live with 27 s.  MEASURE WHERE A COST LIES BEFORE DESIGNING AROUND IT.
#
# The crossing time is much noisier than the probability, because near the
# crossing the probability curve is nearly flat: at n = 50, 100, 200 and 400 the
# same cefazolin regimen gave 183, 215, 191 and 193 minutes.  So a caller
# reports it rounded, not to the minute.
#
# `simulate` IS THE HOOK THE APP USES
# ===================================
# By default this function builds the patient's drug itself, through
# simulateDrugsWithCovariates(), which is what a script wants: give it a dose
# table and a patient and it answers.  The app already holds the drug's PK --
# with its covariates, its physiology and, where the antiseizure interactions
# are on, its interactions -- and must not re-derive it, because a panel whose
# median disagreed with the curve above it would read as a defect.  So it passes
# `simulate`, a function of the multipliers that returns the drug's
# concentration at `times` through its own path.  Whatever builds it, the
# multipliers go through individualizeModel(), the Simulation API's
# pkMultipliers path, and nothing here re-derives a concentration.
# -----------------------------------------------------------------------------

#' Why a drug cannot have its target attainment computed
#'
#' @param drug a drug name
#' @param X the drug's PK, from \code{getDrugPK()}; built here when not given
#' @param verified passed to \code{pkVariabilityOmega()}
#' @returns a reason, as a clause that follows "because", or NULL where the
#'   drug can be computed
#' @keywords internal
targetAttainmentProblem <- function(drug, X = NULL, verified = TRUE)
{
  if (is.null(pkVariabilityOmega(drug, verified)))
    return(if (pkVariabilityPending(drug))
             "its published between-patient variability has not yet been read in its source"
           # a re-estimate is used for a monitoring page's starting priors
           # (pkVariabilityPrior()), never here: nobody published the number
           else if (pkVariabilityReestimated(drug))
             paste("its between-patient variability is this project's own re-estimate,",
                   "not a value read in a published source")
           else "no between-patient variability has been recorded for it")
  if (!is.null(X)) {
    problem <- pkParameterProblem(X)
    if (!is.null(problem)) return(problem)
    # A drug whose measured levels have moved its parameters is no longer a
    # draw from the population: its posterior is narrower than omega, so
    # sampling the published between-patient variability about it would
    # overstate the spread.  The credible band of an individualized drug is
    # step 5 of docs/bayesian-tdm-review.md (the Laplace approximation to the
    # Bayesian objective's curvature), not this.
    if (!is.null(X[["individual", exact = TRUE]]))
      return("its parameters have been individualized from measured concentrations, which this a priori calculation cannot use")
    if (!isTRUE(X$endCe > 0))
      return("it has no threshold to stay above")
  }
  NULL
}

#' The threshold a drug's target attainment is computed against
#'
#' The drug's own threshold (`endCe`), the one the time-until-threshold line
#' uses, in the drug's plotted units: for an antibiotic, free drug at the MIC
#' of its main organism (\code{antibioticMicTable()}), which is what the
#' clinician edits in the Drug Thresholds dialog.  There is deliberately no
#' target of its own: one threshold, one dialog.
#'
#' @param X the drug's PK entry
#' @returns the threshold, or NULL where the drug has none
#' @keywords internal
targetAttainmentTarget <- function(X)
{
  if (is.null(X) || !isTRUE(X$endCe > 0)) return(NULL)
  as.numeric(X$endCe)
}

#' The probability of target attainment over a regimen
#'
#' The share of patients like this one whose concentration is at or above
#' `target` at each time, sampling the drug's published between-patient
#' variability.  See the header of this file for what it does and does not
#' include; in particular it uses no residual error and, for want of published
#' values, no between-occasion variability, so it is a little optimistic.
#'
#' @param dose a dose table, as \code{simulateDrugsWithCovariates()} takes it
#' @param events an event table, likewise
#' @param weight,height,age,sex the patient
#' @param maximum the length of the simulation, minutes
#' @param drug the drug to compute, which must be in `dose`
#' @param target the concentration to stay at or above, in the drug's own
#'   plotted units
#' @param times the times to report, minutes; by default 200 even steps and,
#'   so that the share just before a redose is among them, each dose's own
#'   time and the instant before it (a dose's own time is read after the dose)
#' @param n how many patients to sample
#' @param site the series to read, "Plasma" (the default) or "Effect Site"
#' @param seed the random seed, fixed so that a redraw does not move the answer
#' @param verified whether to insist the variability was read in its source
#' @param simulate how to get the drug's concentration at `times` for a named
#'   vector of parameter multipliers; by default built here from
#'   \code{simulateDrugsWithCovariates()}.  The app passes its own, so that the
#'   panel is computed from the same PK the plot draws (see the file header).
#' @param ... further covariates, passed to
#'   \code{simulateDrugsWithCovariates()}
#' @returns a data frame of Time, probability, and the 5th, 50th and 95th
#'   percentiles of the concentration, with the drug, target, samples and the
#'   variability used in its attributes; or NULL where
#'   \code{targetAttainmentProblem()} gives a reason
#' @export
targetAttainment <- function(dose, events, weight, height, age, sex, maximum,
                             drug, target, times = NULL,
                             n = TARGET_ATTAINMENT_SAMPLES, site = "Plasma",
                             seed = TARGET_ATTAINMENT_SEED, verified = TRUE,
                             simulate = NULL, ...)
{
  if (!is.numeric(target) || length(target) != 1 || !is.finite(target) || target <= 0)
    stop("targetAttainment() needs one positive finite target concentration.")
  if (is.null(simulate) && !drug %in% dose$Drug)
    stop("targetAttainment(): ", drug, " is not in the dose table.")
  omega <- pkVariabilityOmega(drug, verified)
  if (is.null(omega)) return(NULL)
  # The default times hold each dose's own time and the instant before it,
  # beside the even steps: a table on the even steps alone does not hold the
  # share a redose ends (targetAttainmentTimes(), below)
  if (is.null(times))
    times <- targetAttainmentTimes(
      if (is.data.frame(dose)) dose[dose$Drug %in% drug, , drop = FALSE], maximum)
  times <- sort(unique(as.numeric(times)))

  if (is.null(simulate)) {
    simulate <- function(multipliers) {
      s <- withOutputTimes(times, simulateDrugsWithCovariates(
        dose = dose, events = events, weight = weight, height = height,
        age = age, sex = sex, maximum = maximum, plotRecovery = FALSE,
        pkMultipliers = if (is.null(multipliers)) NULL
                        else stats::setNames(list(multipliers), drug), ...))
      entry <- s[[drug]]
      if (is.null(entry)) stop("targetAttainment(): ", drug, " was not simulated.")
      if (!site %in% colnames(entry$wide))
        stop("targetAttainment(): ", drug, " has no ", site, " series.")
      i <- match(times, entry$wide$Time)
      if (anyNA(i))
        stop("targetAttainment(): the simulation did not return every output time.")
      entry$wide[[site]][i]
    }

    # Whether the drug's structure can take per-parameter multipliers at all.
    # getDrugPK() refuses them itself for an ineligible drug, with the same
    # reason; this asks first so that a caller gets NULL and a sentence rather
    # than an error.  The structural blocks pkParameterProblem() looks at (a
    # transit chain, saturable elimination, a metabolite, parallel systems) are
    # properties of the model, not of the patient, so the covariates are left
    # at their defaults here deliberately: the answer does not depend on them,
    # and passing `...` through would require this function's covariate
    # arguments to track getDrugPK()'s rather than
    # simulateDrugsWithCovariates()'.  A caller that supplies `simulate` has
    # the built PK itself and asks targetAttainmentProblem() with it.
    problem <- targetAttainmentProblem(
      drug, getDrugPK(drug, weight, height, age, sex, getDrugDefaults(drug)),
      verified)
    if (!is.null(problem)) return(NULL)
  }

  # A fixed seed, so that two identical redraws cannot give two different
  # probabilities, but the caller's own random stream is put back: an exported
  # function that silently reseeds the session would make every later
  # simulate() or sample() in the caller's script reproduce this one's.
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    state <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", state, envir = globalenv()), add = TRUE)
  } else {
    on.exit(suppressWarnings(rm(".Random.seed", envir = globalenv())), add = TRUE)
  }
  set.seed(seed)
  # Correlated between-patient draw.  Omega is the log-scale covariance matrix;
  # corr is its correlation matrix with an EXACT unit diagonal, so a drug with
  # no published off-diagonal (every registry drug but gentamicin) has corr = I,
  # chol(I) = I, and `z %*% chol(corr)` is z, leaving `sweep(z, 2, omega, "*")`
  # -- the independent draw this replaced, bit for bit, same rnorm and same
  # seed -- so no such drug's attainment moves.  Where a source prints a
  # covariance (gentamicin, cl1-v1), the rows of `z %*% chol(corr)` have that
  # correlation, and scaling each column by its SD gives etas with covariance
  # Omega.
  Omega <- pkVariabilityOmegaMatrix(drug, verified)[names(omega), names(omega), drop = FALSE]
  corr <- Omega / outer(omega, omega)
  diag(corr) <- 1
  z <- matrix(stats::rnorm(n * length(omega), 0, 1), nrow = n,
              dimnames = list(NULL, names(omega)))
  eta <- z %*% chol(corr)
  eta <- sweep(eta, 2, omega, "*")
  colnames(eta) <- names(omega)
  conc <- matrix(NA_real_, nrow = length(times), ncol = n)
  for (i in seq_len(n))
    conc[, i] <- simulate(stats::setNames(exp(eta[i, ]), names(omega)))

  out <- data.frame(
    Time = times,
    probability = rowMeans(conc >= target),
    p05 = apply(conc, 1, stats::quantile, probs = 0.05, names = FALSE),
    p50 = apply(conc, 1, stats::median),
    p95 = apply(conc, 1, stats::quantile, probs = 0.95, names = FALSE))
  attr(out, "drug") <- drug
  attr(out, "target") <- target
  attr(out, "samples") <- n
  attr(out, "omega") <- omega
  attr(out, "omegaMatrix") <- Omega
  attr(out, "site") <- site
  out
}

#' The first time a regimen's target attainment falls below a probability
#'
#' What a redose prompt fires on: the earliest time at which fewer than
#' `probability` of patients are still at or above the target.  The rise to the
#' first peak is skipped, because every regimen starts below its target before
#' any drug has been given.
#'
#' It reads only the times the table holds.  A dose's own time is read after
#' the dose, so the share just before a redose is in the table only if that
#' instant was asked for: \code{targetAttainment()}'s default times include
#' it, and a table computed at times of the caller's own may not.
#'
#' @param pta the result of \code{targetAttainment()}
#' @param probability the share of patients to hold, 0.95 by default
#' @returns the time in minutes, or NA where the regimen never falls below it
#'   after first reaching it
#' @export
targetAttainmentShortfall <- function(pta, probability = TARGET_ATTAINMENT_PROBABILITY)
{
  if (is.null(pta) || nrow(pta) == 0) return(NA_real_)
  reached <- which(pta$probability >= probability)
  if (length(reached) == 0) return(pta$Time[1])
  after <- which(pta$probability < probability & seq_len(nrow(pta)) > reached[1])
  if (length(after) == 0) return(NA_real_)
  pta$Time[after[1]]
}

# ── The times a regimen is read at ───────────────────────────────────────
#
# A PROBABILITY CURVE IS NOT SMOOTH AT A DOSE, AND AN EVEN GRID DOES NOT SEE
# WHAT A REDOSE ENDS.  The concentration jumps at a bolus, so the share above
# the target jumps with it, and a dose's own time is read AFTER the dose (the
# engine's time line has a point PRE_DOSE_OFFSET before a bolus and one at
# it).  The lowest share of a regimen of boluses is therefore the one just
# before each redose, which is at none of an even grid's times unless one
# happens to fall there.  If the share first falls below the probability held
# to between the grid's last time before a redose and the redose itself, a
# table on the even grid alone shows no dip at all, and
# targetAttainmentShortfall() reads the target as held through that redose.
#
# Measured 2026-12-28 (70 kg, 170 cm, 40 years, male, creatinine 0.9 mg/dL;
# cefazolin 2000 mg at 0, target 2 mg/L, 400 samples, the default seed): the
# share is first below 0.95 at 191.75 minutes.  With a second 2000 mg at
# 192.25 minutes on a plot of 0 to 480 minutes, the panel's 120 even steps put
# 189.58 and 193.61 about the redose, where the share is 0.95 and 1; at 192.24
# it is 0.9475.  The shortfall was reported at 403 minutes, the fall after the
# SECOND dose, and nothing said the first had been missed.  It is a narrow
# case -- the redose has to come within one even step, 4 minutes on an 8-hour
# plot, of the crossing -- but when it happens the panel says the target was
# held when it was not.
#
# So every table is also read at each dose's own time and at the instant
# before it, TARGET_ATTAINMENT_BEFORE_DOSE.  Each dose row's time, not only a
# bolus's: an infusion's or an oral dose's share is continuous, but its lowest
# point is still AT the next dose (a kink), which an even grid straddles, and
# asking which rows are boluses here would be a second copy of what the
# engines decide.  The two times cost a continuous regimen two rows a dose and
# nothing else.  (The gap was first found in the crossing grid of the HTTP
# endpoint for this calculation, by Devin's review of PR 1469, and closed
# there the same way.)
#
# A caller that passes its own `times` to targetAttainment() is read at those
# times and no others, as before (the tests that compare this function with an
# independent solution choose theirs).  Such a caller who then asks
# targetAttainmentShortfall() owes the table these two times a dose, which is
# what targetAttainmentTimes() is for.

#' The times a regimen's doses are given at
#'
#' The rows' own times and what the scheduled rows repeat to
#' (\code{scheduledSequences()}, \code{sequenceRepeats()}: the repeats the
#' simulation itself gives), within the window read.
#'
#' @param dose ONE drug's rows of a dose table, Time in minutes: the rules by
#'   which one scheduled row ends another are within a drug
#' @param maximum the end of the simulation, minutes
#' @param minimum the start of the window read, minutes
#' @returns sorted unique times, minutes
#' @keywords internal
targetAttainmentDoseTimes <- function(dose, maximum, minimum = 0)
{
  if (is.null(dose) || nrow(dose) == 0) return(numeric(0))
  dose$Units <- as.character(dose$Units)
  times <- suppressWarnings(as.numeric(dose$Time))
  sequences <- scheduledSequences(dose)$sequences
  for (i in seq_len(nrow(sequences)))
    times <- c(times, sequenceRepeats(sequences$start[i], sequences$stop[i],
                                      sequences$interval[i], maximum))
  sort(unique(times[is.finite(times) & times >= minimum & times <= maximum]))
}

#' The times a regimen's target attainment is read at
#'
#' `n` even steps over the window, and each dose's own time and the instant
#' before it (\code{TARGET_ATTAINMENT_BEFORE_DOSE}), so that the share a
#' redose ends is in the table and not only the share it restores.  The case
#' that was missed without them is in the comment above this function in
#' \code{R/targetAttainment.R}.
#'
#' @param dose one drug's rows of a dose table, Time in minutes
#' @param maximum the end of the simulation, minutes
#' @param minimum the start of the window read, minutes
#' @param n how many even steps
#' @returns sorted unique times, minutes
#' @keywords internal
targetAttainmentTimes <- function(dose, maximum, minimum = 0,
                                  n = TARGET_ATTAINMENT_TIMES)
{
  even <- seq(minimum, maximum, length.out = n)
  given <- targetAttainmentDoseTimes(dose, maximum, minimum)
  before <- given - TARGET_ATTAINMENT_BEFORE_DOSE
  sort(unique(c(even, given, before[before >= minimum])))
}

# ── The panel and the redose prompt ──────────────────────────────────────
#
# Graph Options -> "Probability of target attainment" adds, under each drawn
# drug that can be computed, a panel "<drug> target attainment" in
# TARGET_ATTAINMENT_UNITS, 0 to 100%, with a band from
# TARGET_ATTAINMENT_PROBABILITY to 100% (the "where you want to be" band, as
# the SpO2 panel's is).  Unlike % MEAC, the tolerance panel and % effect, this
# one is NOT read off the drug's own simulated curve: it needs a simulation per
# sampled patient, which is why it is cached on a key in app_server.R and why it
# is off by default.
#
# The redose prompt is a notice above the plot at targetAttainmentShortfall(),
# the first time the share falls below the probability after reaching it.

#' The panel's series name for a drug
#' @param drug a drug name
#' @keywords internal
targetAttainmentName <- function(drug)
{
  paste(drug, TARGET_ATTAINMENT_PANEL)
}

#' The drugs whose target attainment could be computed
#'
#' Those whose published between-patient variability has been read in its
#' source.  Whether a drug's STRUCTURE takes per-parameter multipliers needs
#' its built PK (\code{targetAttainmentProblem()}), so this is the test for a
#' control's relevance, not for drawing a panel.
#'
#' @param drugs drug names
#' @keywords internal
targetAttainmentCandidates <- function(drugs)
{
  drugs <- unique(as.character(drugs))
  drugs <- drugs[!is.na(drugs) & nzchar(drugs)]
  drugs[vapply(drugs, function(d) !is.null(pkVariabilityOmega(d)), logical(1))]
}

#' The drug behind a target attainment panel's series name
#'
#' Matched against the drugs given, so a drug whose own name happens to end in
#' the panel's words is not mistaken for a panel.
#'
#' @param series series names, e.g. "cefazolin target attainment"
#' @param drugs the drug names to match against
#' @returns the drug for each, NA where the name is not such a panel's
#' @keywords internal
targetAttainmentSeriesDrug <- function(series, drugs)
{
  drugs <- unique(as.character(drugs))
  drugs <- drugs[!is.na(drugs) & nzchar(drugs)]
  if (length(drugs) == 0) return(rep(NA_character_, length(series)))
  drugs[match(as.character(series), targetAttainmentName(drugs))]
}

#' What the app says when a regimen stops holding the target
#'
#' The redose prompt (Steven L. Shafer, 2026-12-17: "show the probability of
#' target attainment and prompt for redoses").  It says the share, the
#' threshold and its units, so the clinician can see what is being held and in
#' what, and it says that the figure leaves between-occasion variability out,
#' because almost no source publishes one and the probability is therefore a
#' little optimistic (see this file's header).
#'
#' @param drug the drug
#' @param time the crossing, as the plot shows time (text), or NULL at time 0
#' @param target the threshold
#' @param units the drug's concentration units, as the panel shows them
#' @param probability the share held to
#' @keywords internal
targetAttainmentMessage <- function(drug, time = NULL, target, units,
                                    probability = TARGET_ATTAINMENT_PROBABILITY)
{
  when <- if (is.null(time)) "from the start" else paste("by", time)
  paste0(
    "Redose ", drug, ": ", when, " fewer than ", round(100 * probability),
    "% of patients like this one are still at or above ", signif(target, 3), " ",
    units, ". The share is computed from the published between-patient ",
    "variability of this drug's own model, with no measured concentration and ",
    "no between-occasion variability, so it is a little optimistic."
  )
}

#' A crossing time rounded as the prompt reports it
#'
#' TARGET_ATTAINMENT_ROUNDING minutes, down, so the prompt never names a time
#' at which the share is still being held.  The crossing is a Monte-Carlo
#' estimate and much noisier than the probability itself.
#'
#' @param time minutes, or NA
#' @keywords internal
targetAttainmentRoundedTime <- function(time)
{
  if (length(time) != 1 || !is.finite(time)) return(time)
  max(0, floor(time / TARGET_ATTAINMENT_ROUNDING) * TARGET_ATTAINMENT_ROUNDING)
}
