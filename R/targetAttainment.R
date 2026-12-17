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
# One sample is a PK rebuild and a simulation, about 0.15 s for a two-
# compartment drug, three quarters of which is assembling the PK data frame
# rather than solving the model.  TARGET_ATTAINMENT_SAMPLES (400) is therefore
# about a minute, which is why no reactive output calls this on every redraw.
# A caller that wants it on the plot must cache it on a key, as
# processdoseTable() caches a simulation.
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
           else "no between-patient variability has been recorded for it")
  if (!is.null(X)) {
    problem <- pkParameterProblem(X)
    if (!is.null(problem)) return(problem)
  }
  NULL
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
#' @param times the times to report, minutes; by default 200 even steps
#' @param n how many patients to sample
#' @param site the series to read, "Plasma" (the default) or "Effect Site"
#' @param seed the random seed, fixed so that a redraw does not move the answer
#' @param verified whether to insist the variability was read in its source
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
                             seed = TARGET_ATTAINMENT_SEED, verified = TRUE, ...)
{
  if (!is.numeric(target) || length(target) != 1 || !is.finite(target) || target <= 0)
    stop("targetAttainment() needs one positive finite target concentration.")
  if (!drug %in% dose$Drug)
    stop("targetAttainment(): ", drug, " is not in the dose table.")
  omega <- pkVariabilityOmega(drug, verified)
  if (is.null(omega)) return(NULL)
  if (is.null(times))
    times <- seq(0, maximum, length.out = TARGET_ATTAINMENT_TIMES)
  times <- sort(unique(as.numeric(times)))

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
  # properties of the model, not of the patient, so the covariates are left at
  # their defaults here deliberately: the answer does not depend on them, and
  # passing `...` through would require this function's covariate arguments to
  # track getDrugPK()'s rather than simulateDrugsWithCovariates()'.
  problem <- targetAttainmentProblem(
    drug, getDrugPK(drug, weight, height, age, sex, getDrugDefaults(drug)),
    verified)
  if (!is.null(problem)) return(NULL)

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
  eta <- matrix(stats::rnorm(n * length(omega), 0, 1), nrow = n,
                dimnames = list(NULL, names(omega)))
  eta <- sweep(eta, 2, omega, "*")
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
