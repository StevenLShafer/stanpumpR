# -----------------------------------------------------------------------------
# Exact linear engine: transit-chain absorption, by matrix exponential
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code, 2026-10-20, at the request of Steven L. Shafer, for
# enalapril (R/drugs_enalapril.R; Faisal 2019), whose absorption is a chain of
# eight identical transit compartments and whose active metabolite,
# enalaprilat, is formed behind two more.  Verified by
# tests/testthat/test-transit-chain.R.
#
# WHY A SEPARATE ENGINE, AND WHY NOT A NUMERICAL ONE
# ==================================================
# This system is linear and superposable, so by the library's usual test
# (docs/antihypertensives.md section 6) it does not need a numerical solver at
# all.  What it needs is exact handling of a REPEATED eigenvalue.
#
# A chain of N identical compartments, each emptying at ktr, has the single
# eigenvalue -ktr repeated N times.  Every closed-form coefficient in this
# library divides by a difference of two rate constants, which is why
# separateEigenvalues() exists: it nudges ties apart by a relative 1e-8.  That
# is the right answer for an accidental tie between two unrelated constants.
# It is the wrong answer for a tie that is structural and N deep, because the
# partial-fraction coefficients then scale as 1 / nudge^(N-1) -- for N = 8,
# about 1e56 -- and the curve would be the difference of enormous nearly equal
# numbers.  That is precisely the catastrophic cancellation that
# docs/antihypertensives.md section 3.3 rejected esmolol's decomposition for,
# so the library's own standard forbids the nudge here.
#
# The exact solution of a linear system with a defective matrix is the matrix
# exponential, which has no such difficulty: the Jordan structure is never
# formed, and the t^k exp(-ktr t) terms the repeated eigenvalue produces come
# out of the series by themselves.  So this engine is exact in the same sense
# the closed-form engines are -- to rounding, not to a step size -- and
# unlike advanceMichaelisMenten() it is not an approximation of anything.
#
# THE STATES
# ==========
# In order, so that the indices below read as the picture:
#
#   1 .. n      the chain.  Compartments 1 to n - 1 empty at the block's ktr;
#               the LAST empties at the PK set's ka_PO (ka_SC for a
#               subcutaneous chain; see below), into the central
#               compartment.  With n = 1 that is an ordinary oral depot.
#   n + 1       the parent's central compartment, volume v1
#   then        the parent's peripheral compartments, where it has them
#   then, when the drug forms an active metabolite:
#   .. 1 .. m   the metabolite's formation transit compartments, every one of
#               them at the metabolite block's ktr
#   ..          the metabolite's central compartment, volume v
#   ..          the metabolite's peripheral compartment, where it has one
#
#   ..          the effect site, where the drug has a ke0 (a concentration,
#               not an amount: dCe/dt = ke0 (Cp - Ce))
#
# and two further states, each held at 1, which carry a rate: one into the
# central compartment (an intravenous infusion) and one into the head of the
# chain (an oral or enteral infusion, multiplied by bioavailability_PO); see
# below.  An oral dose enters chain compartment 1, multiplied by
# bioavailability_PO, at its time plus tlag_PO, and an oral rate takes the same
# lag.  An intravenous bolus enters the central compartment.
#
# AN INTRAVENOUS PARENT (n = 0; 2026-11-27, Shafer's decision of that day, for
# levosimendan's OR-1896): no chain at all, the parent's central compartment
# state 1, and an oral dose refused.  It is here only for the metabolite it
# forms.  AND A SECOND MOIETY IN THE METABOLITE'S PERIPHERAL COMPARTMENT: with
# kelPeripheral the peripheral eliminates on its own, with vPeripheral it has
# the volume the source gives it rather than the one its rate constants
# imply, and with plotted = "peripheral" its concentration is the metabolite
# curve (CpMetabolite), times mwRatio, its molecular weight over the
# parent's; C2Metabolite is then 0.  Bertin 2026's chain is exactly that:
# levosimendan's metabolic loss through one transit to OR-1855 (the
# metabolite's central compartment, not drawn), acetylated to OR-1896 (the
# "peripheral") and converted back.  Every field defaults to what enalapril
# and artemether use, so their curves are unchanged.
#
# The two chains differ in their last step, and that asymmetry is the source's
# rather than this engine's: Faisal 2019 names a separate rate constant of
# absorption out of the last transit of the parent's chain and names no such
# constant for the metabolite's, where the drug simply passes on at ktr.  So
# the parent's chain takes ka_PO for its last step and the metabolite's does
# not.  A model needing the other arrangement should say so explicitly rather
# than have one inferred from the number of compartments.
#
# THE PARENT'S ELIMINATION SPLITS
# ===============================
# The PK set's k10 is the parent's TOTAL elimination, as for any drug, so
# getDrugPK() and the help tables see an ordinary clearance.  The block's
# kMetabolic is the part of it that forms the metabolite rather than leaving
# the body; k10 - kMetabolic is the rest.  A drug whose whole elimination
# forms the metabolite declares kMetabolic equal to k10; one that forms none
# declares no metabolite at all.  validateTransitChain() refuses a kMetabolic
# above k10, which would be an elimination rate the clearance does not cover.
#
# There is deliberately no molecular-weight ratio between the two moieties.
# The flux into the metabolite is kMetabolic times the parent's AMOUNT, and
# the metabolite's volume was fitted against its own measured concentrations
# with that same flux, so whatever molar bookkeeping the source used is
# already inside the fitted volume.  Applying a ratio on top would count it
# twice.  What a parent and metabolite reported in DIFFERENT units do need is
# the unit scale, which getDrugPK() computes with metaboliteUnitScale(); see
# R/metaboliteCoefficients.R for why its absence would be wrong by a
# thousandfold in a plausible-looking direction.
#
# HOW THE ADVANCE IS DONE, AND WHY IT IS CHEAP
# ============================================
# The matrix is constant between rate changes, so over a step of length dt the
# exact advance is
#
#     x(t + dt) = E(dt) x(t) + R g(dt),      E = exp(A dt),
#
# with g(dt) the integral of exp(A s) over the step applied to a unit input,
# and R the rate holding over it -- one such pair for the intravenous rate
# into the central compartment and one for the oral rate into the head of the
# chain.  All of it comes from ONE matrix exponential: augmenting A with a
# state held at 1 for each that feeds its compartment at a unit rate makes E
# the leading block of exp(Ahat dt) and the g's its last two columns.  Because
# the system is linear in R, the same g serves every rate -- it is scaled, not
# recomputed -- so the propagator depends on dt alone and is memoised on it.
#
# That matters because the library's time line is not uniform
# (simulationTimeGrid()): it fills every gap between dose times with the same
# geometric offsets, so the distinct step lengths number in the dozens where
# the points number in the thousands.  A drug's whole simulation therefore
# costs a few dozen matrix exponentials of a matrix a dozen or so states
# wide.
#
# exp(A dt) is formed by scaling and squaring: A dt is halved until its
# largest entry is at most EXPM_SCALED_NORM, the Taylor series is summed
# there, and the result is squared back.  A has non-negative off-diagonal
# entries, so exp(A dt) has non-negative entries exactly; rounding can leave
# one a hair below zero, and those are clipped rather than carried into an
# amount.
#
# THE EFFECT SITE
# ===============
# A parent with a ke0 (the PK set's, as getDrugPK() resolved it) gets an
# effect-site state, which is one more linear equation and so exact like the
# rest; Ce is NA for a drug without one, and always for the metabolite.  Added
# 2026-10-30 so that the Parkinson disease drugs of PR #548 (levodopa, with
# Mao 2013's motor effect site, behind one transit compartment) can run here
# instead of on the 1e-5 two-depot approximation of R/transit.R.
#
# A SUBCUTANEOUS CHAIN
# ====================
# Added 2026-11-18 for insulin aspart (R/insulinAspart.R; the FDA review of
# Fiasp, NDA 208751: a dose depot, then three transit compartments, then one
# central compartment), on Steven L. Shafer's request to build it.  A block
# with route = "SC" is fed by the tissue route instead of the oral one:
# subcutaneous doses ("U SC", "U/kg SC") enter the head of the chain,
# multiplied by bioavailability_SC, at their time plus tlag_SC, and a pump
# rate ("U/hr SC") is a rate into the head, as an enteral rate is for an oral
# chain.  The chain's last compartment empties at ka_SC.  getDrugPK() has
# moved the model's _SC fields onto the tissue depot's _RA names
# (R/subcutaneous.R), which is what transitChainField() reads.  Nothing else
# changes: the same matrix, the same propagators, the same time until
# threshold, so it is exact in the same sense.  Refused beside an oral depot,
# a slow second tissue depot or a zero-order subcutaneous share, which this
# engine would not carry (validateTransitChain(), getDrugPK()).
#
# CLEARANCE BY DOSE OCCASION
# ===========================
# Added 2026-11-24 for artemether (R/drugs_artemether.R; Ding 2026, Br J
# Clin Pharmacol 92:589-605, Table 2), on Steven L. Shafer's decision to draw
# both components of Coartem.  Ding's artemether clearance rises with each
# dose of the three-day course, an empirical stand-in for the autoinduction
# the Coartem label describes, written as CL x (1 + theta (OCC - 1)) with OCC
# the dose occasion, 1 to 6.  A block with
#
#     doseOccasionClearance = list(slope = theta, occasions = 6)
#
# multiplies the parent's whole elimination, kOut and kMetabolic alike, by
# 1 + slope (k - 1) from the k-th dose that feeds the chain (above 0, at its
# dose time, as NONMEM's occasion switches at the dose record) until the
# next, held at the last occasion from then on: Ding says the time
# dependence "is not suitable for extrapolation" past the standard three
# days, so a seventh dose, or a second course weeks later, is given the sixth
# occasion's clearance rather than a growing one.  Before the first dose the
# first occasion holds.  The system is still linear and constant between dose
# times, so the advance stays exact: one matrix per occasion, and the
# propagator memoised on the occasion and the step.  The metabolite formed
# rises with the parent's clearance, as it does in Ding's model, where the
# whole of artemether's elimination forms dihydroartemisinin.
#
# TIME UNTIL THRESHOLD, BY A ROOT-FIND ON THE PROPAGATOR
# ======================================================
# Built 2026-10-30 on Steven L. Shafer's decision (asked when R/transit.R was
# coalesced into this engine: levodopa has a threshold, endCe 0.81 mcg/mL,
# Mao 2013's EC50, and its time until threshold had to survive the move).
#
# The definition is the closed-form engines' (R/recoveryCalc.R): stop all
# delivery at time t -- every rate, intravenous or oral -- give nothing more,
# and find the LAST time the timed concentration comes down through the
# threshold within the horizon; the horizon itself if it is still above there,
# zero if it never rises above.  The effect site is timed where there is one,
# else the plasma, with the same horizons (a day; a week or the plot), and a
# dose given but still inside its lag reads NA, as pendingDoseTimes() makes it
# elsewhere.  Drug still in the chain is drug given, so it counts.
#
# The closed-form engines solve this from exponential amplitudes, which a
# defective system does not have.  What it does have is linearity: after
# delivery stops the timed concentration s minutes on is
#
#     y(s) = c' exp(A s) x(t) = r(s)' x(t),     r(s)' = c' exp(A s),
#
# and r(s) does not depend on t.  So r is computed ONCE, on a uniform grid of
# the horizon, by repeated multiplication by one propagator, and every plotted
# point's future curve on that grid is one matrix product, X R'.
#
# A grid alone would miss an excursion between two of its points (the defect
# finding F09 found in the old closed-form search), so the grid only screens,
# with a bound that is RIGOROUS.  A is a generator: its off-diagonal entries
# are non-negative, so with delta the largest |A_ii|, N = A + delta I is
# non-negative and exp(A h) = exp(-delta h) exp(N h).  Every entry of
# exp(N h) is convex in h (its second derivative is N^2 exp(N h) >= 0), so on
# an interval of width w it lies under its chord, and with c and x
# non-negative -- amounts and an effect-site concentration -- that gives, for
# u = h / w in [0, 1],
#
#     y(a + u w) <= exp(-beta u) ((1 - u) y(a) + u exp(beta) y(b)),
#     beta = delta w,
#
# whose maximum over u has a closed form (chordBound()).  It is tight to
# second order in beta, so near a crossing it closes in as fast as the
# interval shrinks.  An interval whose bound is at or below the threshold
# cannot contain a point above it.  The intervals left are searched from the
# right, each split in two by the same bound with the row's own covector
# r(a)' carried along by the memoised exp(A w / 2^k), until the last point
# above the threshold is pinned to RECOVERY_TOL (a crossing) or an interval
# with no point found above is narrower than RECOVERY_TOL_PEAK (an excursion,
# if any, smaller than the bound's slack there -- about delta^2 1e-18 of the
# threshold).  The same two tolerances as R/recoveryCalc.R.
#
# Cost.  The grid's step aims at delta times it equal to TRANSIT_RECOVERY_GRID_BETA
# (0.1); rounding the step count up makes the actual beta = delta * dt at most
# that, and only the TRANSIT_RECOVERY_MAX_STEPS cap can make it larger.  The
# bound's slack between grid points is then about beta^2 / 8 of the output,
# and the screen leaves each row one or two open intervals at its last
# crossing.  Rows whose crossing is clean -- at every split the right half
# either starts above the threshold or is cleared -- are bisected together,
# one matrix product per level for all of them; the rest take the full search.
# Measured 2026-10-30: two weeks of six-hourly oral doses (2016 points)
# 0.16 s, a three-day enteral infusion at ka 9.2 /h (645 points) 0.17 s,
# against about 0.2 s for the closed-form engines' own search on a run that
# size.  A coarser grid costs refinement, never accuracy.
#
# The metabolite's own time until threshold stays NA: its threshold is not
# this drug's, and foldMetabolites() already treats a missing set of
# metabolite recovery states as "not reported" rather than a partial answer.
#
# A HEPATIC COMPARTMENT, AND A NASAL SPRAY THAT IS PARTLY SWALLOWED
# =================================================================
# Added 2026-11-30 for esketamine (R/drugs_esketamine.R; Perez-Ruixo 2021,
# Clin Pharmacokinet 60:501-516), on Steven L. Shafer's decision of that day,
# "Use the transit-chain engine for Perez-Ruixo".  Its disposition is not
# mammillary: the central compartment exchanges with a hepato-portal
# compartment at the hepatic flow, and the drug is eliminated only there, so
# a bolus gives four exponentials where the closed forms stop at three.  The
# system is linear, so this engine carries it exactly.  Both parts are
# optional, and a block without them builds the matrix it always did.
#
# `hepatic = list(v, q, kel, kMetabolic)`: a compartment of volume v (L),
# exchanging with the central compartment at the flow q (L/min) both ways
# (q / v1 out of the central compartment, q / v back), and eliminating at
# kel + kMetabolic (/min), of which kMetabolic forms the metabolite.  Its
# intrinsic clearance is v (kel + kMetabolic), and the well-stirred plasma
# clearance q CLint / (q + CLint) emerges from the structure; the PK set's
# cl1 should be that clearance, for everything outside this engine that
# reads one (the help tables, the ke0 of a model that does not solve its
# own), but the engine does not use k10.  The block's own kMetabolic is then
# refused: elimination is the hepatic compartment's.
#
# `nasal = list(fraction, fractionLater, device, interval, ka, swallowed =
# list(duration, ka, bioavailability))`: an intranasal dose ("mg IN") is
# given as devices of `device` (in the engine's amount unit, mg for a drug
# reported in mcg/mL), `interval` minutes apart from the time entered, the
# last one taking what is left.  Of each device, `fraction` (the first) or
# `fractionLater` (each after it) enters a nasal depot that empties into the
# central compartment at `ka`; the rest is swallowed, released at a constant
# rate over `duration` minutes into a gut depot, of which `bioavailability`
# is absorbed at `swallowed$ka`, into the hepatic compartment where there is
# one (so first pass is the structure's, not a number), else into the
# central compartment.  The release is a third rate held at 1 in the
# augmented matrix, as an oral rate is.  The depot reported is the nasal and
# gut depots and what is still to be released; the time until threshold is
# NA from a nasal dose until its last release ends, because a release in
# progress is drug given that the homogeneous system cannot carry, as a dose
# inside its lag is.
# -----------------------------------------------------------------------------

#' Largest entry of a scaled matrix before the Taylor series is summed
#'
#' Scaling and squaring: `A` is halved until no entry exceeds this, which
#' keeps the series' terms falling fast enough that
#' `EXPM_TAYLOR_TERMS` reaches rounding.
#' @keywords internal
EXPM_SCALED_NORM <- 0.5

#' Terms of the Taylor series for the scaled matrix exponential
#'
#' At `EXPM_SCALED_NORM` the next term is below 0.5^18 / 18!, which is far
#' under double rounding.
#' @keywords internal
EXPM_TAYLOR_TERMS <- 18


#' Matrix exponential, by scaling and squaring a Taylor series
#'
#' Dependency-free, and accurate to rounding for the generator matrices this
#' engine builds (non-positive diagonal, non-negative off-diagonal).  It is
#' not offered as a general-purpose `expm()`: a matrix with a large departure
#' from normality needs a Pade approximant with a sharper error bound.
#'
#' @param M a square matrix
#' @returns `exp(M)`
#' @keywords internal
expmScaleSquare <- function(M)
{
  big <- max(abs(M))
  s <- if (big > EXPM_SCALED_NORM)
    as.integer(ceiling(log2(big / EXPM_SCALED_NORM))) else 0L
  A <- M / 2^s
  E <- term <- diag(nrow(M))
  for (k in seq_len(EXPM_TAYLOR_TERMS))
  {
    term <- term %*% A / k
    E <- E + term
  }
  for (i in seq_len(s)) E <- E %*% E
  E
}


#' ke0 for a time to peak effect after a bolus, on an exact linear system
#'
#' The closed-form engines solve ke0 from tPeak on three exponentials
#' (`ke0FromTPeakBolus()`); a disposition with more, such as a hepatic
#' compartment (see the header of R/advanceTransitChain.R), needs it solved
#' on its own matrix.  At the effect site's peak its derivative is zero, so
#' the plasma and effect-site concentrations are equal there: this finds the
#' ke0 at which, after a unit bolus into the central compartment, they are
#' equal at `tPeak`, by matrix exponential.  Too large a ke0 peaks early and
#' leaves the effect site above the plasma at `tPeak`; too small leaves it
#' below.
#'
#' @param A the disposition's rate matrix (per minute), amounts, with no
#'   input or effect-site state
#' @param iC the index of the central compartment
#' @param V the central volume
#' @param tPeak the time to peak effect after a bolus, minutes
#' @param range the ke0 searched (per minute)
#' @returns ke0, per minute
#' @keywords internal
linearKe0FromTPeak <- function(A, iC, V, tPeak, range = c(1e-4, 100))
{
  nA <- nrow(A)
  gap <- function(logKe0) {
    ke0 <- exp(logKe0)
    M <- matrix(0, nA + 1L, nA + 1L)
    M[seq_len(nA), seq_len(nA)] <- A
    M[nA + 1L, iC] <- ke0 / V
    M[nA + 1L, nA + 1L] <- -ke0
    x <- expmScaleSquare(M * tPeak)[, iC]   # the response to a unit bolus
    x[iC] / V - x[nA + 1L]
  }
  exp(stats::uniroot(gap, log(range), tol = 1e-12)$root)
}

#' The rate matrix of a three-compartment disposition with a hepatic compartment
#'
#' Central (1), the two peripheral compartments (2, 3) and the hepatic
#' compartment (4), as `advanceTransitChain()` builds them; for
#' `linearKe0FromTPeak()` and the tests.
#'
#' @param v1 the central volume, L
#' @param k12,k21,k13,k31 the intercompartmental rate constants, per minute
#' @param hepatic a transitChain block's `hepatic` list
#' @returns a 4 x 4 matrix
#' @keywords internal
hepaticDispositionMatrix <- function(v1, k12, k21, k13, k31, hepatic)
{
  kch <- hepatic$q / v1
  khc <- hepatic$q / hepatic$v
  matrix(c(-(k12 + k13 + kch), k12,  k13,  kch,
           k21,                -k21, 0,    0,
           k31,                0,    -k31, 0,
           khc,                0,    0,    -(khc + hepatic$kel + hepatic$kMetabolic)),
         4, 4)
}

#' The route whose doses feed a transit chain
#'
#' Oral by default.  A subcutaneous chain (`route = "SC"`; insulin aspart,
#' R/insulinAspart.R) is fed by the tissue route's doses and rates, whose
#' absorption fields getDrugPK() has moved onto the tissue depot's `_RA`
#' names (R/subcutaneous.R).
#'
#' @param tc a transitChain block
#' @returns `ROUTE_PO` or `ROUTE_SC`, or NULL for a route the engine does
#'   not carry
#' @keywords internal
transitChainRoute <- function(tc)
{
  route <- if (is.null(tc$route)) ROUTE_PO else tc$route
  if (!is.character(route) || length(route) != 1 ||
      !(route %in% c(ROUTE_PO, ROUTE_SC))) return(NULL)
  route
}

#' The PK-set field of a transit chain's absorption parameter
#'
#' @param what "ka", "bioavailability" or "tlag"
#' @param route the chain's route, from `transitChainRoute()`
#' @returns the field name: `<what>_PO`, or the tissue depot's `<what>_RA`
#'   for a subcutaneous chain
#' @keywords internal
transitChainField <- function(what, route)
{
  paste0(what, if (route == ROUTE_PO) "_PO" else "_RA")
}


#' Validate a model's transitChain block
#'
#' @param tc the block a drug model returned, or NULL
#' @param pkSet the drug's default PK set, for the elimination check
#' @param drug the drug's name, for the error message
#' @returns `tc`, unchanged, if valid
#' @keywords internal
validateTransitChain <- function(tc, pkSet, drug)
{
  if (is.null(tc)) return(NULL)
  whole <- function(v) is_valid_number(v) && v >= 0 && v == round(v)
  positive <- function(v) is_valid_number(v) && v > 0

  # n = 0: an intravenous parent with no absorption chain at all, carried here
  # for the metabolite it forms (levosimendan's OR-1896, Bertin 2026).
  if (!is.list(tc) || !whole(tc$n))
    stop("Invalid transitChain for ", drug, ": n must be a whole number of ",
         "chain compartments, zero (an intravenous parent) or more (the last ",
         "is the depot).")
  if (tc$n > 1 && !positive(tc$ktr))
    stop("Invalid transitChain for ", drug, ": ktr must be positive (per ",
         "minute) when n is above one.")
  route <- transitChainRoute(tc)
  if (is.null(route))
    stop("Invalid transitChain for ", drug, ": route must be \"", ROUTE_PO,
         "\" (the default) or \"", ROUTE_SC, "\".")
  if (tc$n >= 1 && !positive(pkSet[[transitChainField("ka", route)]]))
    stop("Invalid transitChain for ", drug, ": the chain's last compartment ",
         "empties at ", if (route == ROUTE_PO) "ka_PO" else "ka_SC",
         ", so the model must give a positive one.")
  # A subcutaneous chain is fed by subcutaneous doses alone: an oral depot
  # beside it would have nowhere to go in this engine, and the chain's one
  # depot is the whole tissue absorption, so a second, slow tissue depot
  # would be ignored.
  if (route != ROUTE_PO && (isTRUE(pkSet$ka_PO > 0) || isTRUE(pkSet$ka_RAslow > 0)))
    stop("Invalid transitChain for ", drug, ": a subcutaneous chain cannot ",
         "sit beside a first-order oral depot (ka_PO) or a second, slow ",
         "subcutaneous depot.")

  kMet <- if (is.null(tc$kMetabolic)) 0 else tc$kMetabolic
  if (!(is_valid_number(kMet) && kMet >= 0))
    stop("Invalid transitChain for ", drug, ": kMetabolic must be zero or ",
         "positive (per minute).")

  # A hepatic compartment does the eliminating (see the header), so the
  # metabolite is formed there and the block's own kMetabolic is refused.
  hep <- tc$hepatic
  if (!is.null(hep))
  {
    if (!is.list(hep) || !positive(hep$v) || !positive(hep$q))
      stop("Invalid transitChain for ", drug, ": hepatic needs a positive ",
           "volume v (L) and flow q (L/min).")
    hKel <- if (is.null(hep$kel)) 0 else hep$kel
    hMet <- if (is.null(hep$kMetabolic)) 0 else hep$kMetabolic
    if (!(is_valid_number(hKel) && hKel >= 0 && is_valid_number(hMet) && hMet >= 0) ||
        hKel + hMet <= 0)
      stop("Invalid transitChain for ", drug, ": hepatic kel and kMetabolic ",
           "must be zero or positive (per minute), and not both zero.")
    if (kMet > 0)
      stop("Invalid transitChain for ", drug, ": with a hepatic compartment ",
           "the metabolite is formed there (hepatic$kMetabolic), so the ",
           "block's own kMetabolic must be absent.")
    if (!is.null(tc$doseOccasionClearance))
      stop("Invalid transitChain for ", drug, ": doseOccasionClearance is not ",
           "available with a hepatic compartment.")
    kMet <- hMet
  }

  nas <- tc$nasal
  if (!is.null(nas))
  {
    unit <- function(v) is_valid_number(v) && v >= 0 && v <= 1
    sw <- nas$swallowed
    if (!is.list(nas) || !unit(nas$fraction) || !unit(nas$fractionLater) ||
        !positive(nas$device) || !(is_valid_number(nas$interval) && nas$interval >= 0) ||
        !positive(nas$ka) || !is.list(sw) ||
        !(is_valid_number(sw$duration) && sw$duration >= 0) ||
        !positive(sw$ka) || !unit(sw$bioavailability))
      stop("Invalid transitChain for ", drug, ": nasal needs fractions ",
           "between 0 and 1, a positive device size, an interval of 0 or ",
           "more, a positive ka, and a swallowed part with a duration of 0 ",
           "or more, a positive ka and a bioavailability between 0 and 1.")
  }

  # The total elimination the clearance pays for.  A rounding slack, because
  # k10 is cl1 / v1 and a model that means "all of it" writes the same
  # arithmetic twice.  (Not with a hepatic compartment, whose elimination is
  # its own and not k10.)
  if (is.null(hep) && kMet > pkSet$k10 * (1 + 1e-9))
    stop("Invalid transitChain for ", drug, ": kMetabolic (", signif(kMet, 6),
         "/min) exceeds the parent's total elimination rate constant k10 (",
         signif(pkSet$k10, 6), "/min), so the clearance does not cover it.")

  occ <- tc$doseOccasionClearance
  if (!is.null(occ))
  {
    if (!is.list(occ) || !is_valid_number(occ$slope) ||
        !(is_valid_number(occ$occasions) && occ$occasions >= 1 &&
            occ$occasions == round(occ$occasions)))
      stop("Invalid transitChain for ", drug, ": doseOccasionClearance needs ",
           "a slope and a whole number of occasions, one or more.")
    if (1 + occ$slope * (occ$occasions - 1) <= 0)
      stop("Invalid transitChain for ", drug, ": doseOccasionClearance would ",
           "make the clearance zero or negative by its last occasion.")
  }

  met <- tc$metabolite
  if (!is.null(met))
  {
    if (!is.list(met) || !is.character(met$name) || !nzchar(met$name))
      stop("Invalid transitChain for ", drug,
           ": metabolite needs the name of the drug that receives it.")
    if (!whole(met$n)) stop("Invalid transitChain for ", drug,
                            ": metabolite n must be a whole number.")
    # Every compartment of the metabolite's chain empties at ktr, its last
    # included, so one is needed as soon as there is a compartment at all.
    if (met$n > 0 && !positive(met$ktr))
      stop("Invalid transitChain for ", drug, ": metabolite ktr must be ",
           "positive when its n is above zero.")
    if (!positive(met$v) || !positive(met$kel))
      stop("Invalid transitChain for ", drug,
           ": metabolite needs a positive v (L) and kel (per minute).")
    k12 <- if (is.null(met$k12)) 0 else met$k12
    k21 <- if (is.null(met$k21)) 0 else met$k21
    if (!(is_valid_number(k12) && k12 >= 0 && is_valid_number(k21) && k21 >= 0))
      stop("Invalid transitChain for ", drug,
           ": metabolite k12 and k21 must be zero or positive.")
    if ((k12 > 0) != (k21 > 0))
      stop("Invalid transitChain for ", drug, ": a metabolite peripheral ",
           "compartment needs both k12 and k21, or neither.")
    # The metabolite's second compartment may be a moiety of its own, with
    # its own elimination and volume, and may be the one drawn (OR-1896,
    # formed from OR-1855 and converted back, Bertin 2026).
    kelP <- if (is.null(met$kelPeripheral)) 0 else met$kelPeripheral
    if (!(is_valid_number(kelP) && kelP >= 0))
      stop("Invalid transitChain for ", drug,
           ": metabolite kelPeripheral must be zero or positive (per minute).")
    if (!is.null(met$vPeripheral) && !positive(met$vPeripheral))
      stop("Invalid transitChain for ", drug,
           ": metabolite vPeripheral must be positive (L).")
    plotted <- if (is.null(met$plotted)) "central" else met$plotted
    if (!(is.character(plotted) && length(plotted) == 1 &&
          plotted %in% c("central", "peripheral")))
      stop("Invalid transitChain for ", drug, ": metabolite plotted must be ",
           "\"central\" or \"peripheral\".")
    if ((kelP > 0 || !is.null(met$vPeripheral) || plotted == "peripheral") &&
        k12 <= 0)
      stop("Invalid transitChain for ", drug, ": kelPeripheral, vPeripheral ",
           "and plotted = \"peripheral\" need a metabolite peripheral ",
           "compartment (k12 and k21).")
    if (!is.null(met$mwRatio) && !positive(met$mwRatio))
      stop("Invalid transitChain for ", drug,
           ": metabolite mwRatio must be positive.")
    if (kMet <= 0)
      stop("Invalid transitChain for ", drug, ": a metabolite is declared but ",
           "kMetabolic is zero, so none would ever be formed.")
  }
  tc
}


#' Advance a transit-chain drug, exactly, by matrix exponential
#'
#' @param dose the classified dose table `simCpCe()` builds, in the engine's
#'   amount unit
#' @param PK the whole resolved PK, for `PK$transitChain` and the default set
#' @param maximum the end of the plot, minutes
#' @param plotRecovery should the time until threshold be computed?  Zeros
#'   otherwise, as the closed-form engines give
#' @param emerge the threshold: on the effect site, or on the plasma for a
#'   drug without one
#' @returns a data frame of `Time`, `Cp`, `Ce` (NA without a ke0),
#'   `Recovery` (minutes; NA while a dose is inside its lag), `C2`,
#'   `C3` and `Depot`, and, for a drug that forms an active metabolite,
#'   `CpMetabolite`, `CeMetabolite` (NA), `C2Metabolite` and `C3Metabolite`,
#'   as the closed-form engines return
#' @keywords internal
advanceTransitChain <- function(dose, PK, maximum, plotRecovery = FALSE,
                                emerge = 0)
{
  tc <- PK$transitChain
  pkSet <- PK$PK[[PK_EVENT_DEFAULT]]
  met <- tc$metabolite

  orZero <- function(v, zero = 0) if (is.null(v) || is.na(v)) zero else v
  # The route whose doses feed the head of the chain, and its absorption
  # fields: oral, or the tissue depot's for a subcutaneous chain.
  headRoute <- transitChainRoute(tc)
  headRoutes <- if (headRoute == ROUTE_PO) ROUTE_PO else TISSUE_ROUTES
  # An intravenous parent (n = 0) has no chain for any dose to enter.
  if (as.integer(tc$n) == 0L) headRoutes <- character(0)
  headF   <- orZero(pkSet[[transitChainField("bioavailability", headRoute)]], 1)
  headLag <- orZero(pkSet[[transitChainField("tlag", headRoute)]])
  n    <- as.integer(tc$n)
  ktr  <- orZero(tc$ktr)
  ka   <- orZero(pkSet[[transitChainField("ka", headRoute)]])
  V    <- pkSet$v1
  # A hepatic compartment (see the header) eliminates in place of the central
  # one, and forms the metabolite.
  hep  <- tc$hepatic
  nas  <- tc$nasal
  kMet <- if (is.null(hep)) orZero(tc$kMetabolic) else orZero(hep$kMetabolic)
  # The parent's loss that does NOT form the metabolite.  max() only against
  # the rounding slack validateTransitChain() allows.
  kOut <- if (is.null(hep)) max(0, pkSet$k10 - kMet) else orZero(hep$kel)
  k12  <- orZero(pkSet$k12); k21 <- orZero(pkSet$k21)
  k13  <- orZero(pkSet$k13); k31 <- orZero(pkSet$k31)
  V2   <- orZero(pkSet$v2, 1); V3 <- orZero(pkSet$v3, 1)

  # ---- State layout ----
  # Only the compartments the drug actually has, so that the matrix is the
  # system and nothing more: a state nothing enters or leaves would stay zero
  # and cost an exponential anyway.
  iC <- n + 1L
  i2 <- if (k12 > 0) iC + 1L else NA_integer_
  i3 <- if (k13 > 0) iC + (k12 > 0) + 1L else NA_integer_
  nParent <- iC + (k12 > 0) + (k13 > 0)
  # Then the hepatic compartment, and the nasal and gut depots.
  iH <- iN <- iG <- NA_integer_
  if (!is.null(hep)) { nParent <- nParent + 1L; iH <- nParent }
  if (!is.null(nas)) { iN <- nParent + 1L; iG <- nParent + 2L; nParent <- nParent + 2L }
  # Where the parent's elimination, and so the metabolite's formation, is.
  iElim <- if (is.null(hep)) iC else iH
  m <- if (is.null(met)) 0L else as.integer(met$n)
  iM1  <- nParent + 1L            # the first formation transit, if any
  iMC  <- nParent + m + 1L
  iMP  <- iMC + 1L
  nS   <- if (is.null(met)) nParent else
    if (orZero(met$k12) > 0) iMP else iMC
  ke0  <- orZero(pkSet$ke0)
  iE   <- if (ke0 > 0) nS + 1L else NA_integer_
  if (ke0 > 0) nS <- nS + 1L
  iOne <- nS + 1L                 # held at 1; carries the intravenous rate
  iOneOral <- nS + 2L             # held at 1; carries the oral rate
  # held at 1; carries a nasal dose's swallowed release, where there is one
  iOneSw <- if (is.null(nas)) NA_integer_ else nS + 3L
  nAll <- if (is.null(nas)) iOneOral else iOneSw

  mKel <- if (is.null(met)) 0 else met$kel
  mK12 <- if (is.null(met)) 0 else orZero(met$k12)
  mK21 <- if (is.null(met)) 0 else orZero(met$k21)
  mKtr <- if (is.null(met)) 0 else orZero(met$ktr)
  mV   <- if (is.null(met)) 1 else met$v
  # The metabolite's peripheral volume is implied by its rate constants, the
  # same relation advanceMichaelisMenten() uses for GHB's k23/k32.
  mVP  <- if (mK21 > 0) mV * mK12 / mK21 else 1
  # Unless the peripheral is a moiety of its own, with a volume and an
  # elimination the source gives it (OR-1896, Bertin 2026: V4 = V1, keM2).
  if (!is.null(met$vPeripheral)) mVP <- met$vPeripheral
  mKelP <- if (is.null(met)) 0 else orZero(met$kelPeripheral)
  mPlotPeripheral <- !is.null(met) && identical(met$plotted, "peripheral")
  # The engine carries the parent's amount; a metabolite drawn by mass takes
  # its molecular weight over the parent's (formation is molar).
  mScale <- if (is.null(met)) 1 else orZero(met$unitScale, 1) * orZero(met$mwRatio, 1)

  # ---- The system matrix ----
  A <- matrix(0, nAll, nAll)
  # The chain: each compartment empties into the next, the last into the
  # central one.  All but the last at ktr; the last at ka_PO.
  chain <- c(rep(ktr, max(0L, n - 1L)), ka)
  for (j in seq_len(n))
  {
    A[j, j] <- -chain[j]
    A[j + 1L, j] <- chain[j]      # the last chain state feeds the central one
  }
  if (is.null(hep))
  {
    A[iC, iC] <- -(kOut + kMet + k12 + k13)
  } else {
    # The central compartment exchanges with the hepatic one at the flow,
    # and the hepatic one eliminates (see the header).
    kch <- hep$q / V
    khc <- hep$q / hep$v
    A[iC, iC] <- -(kch + k12 + k13)
    A[iH, iC] <- kch
    A[iC, iH] <- khc
    A[iH, iH] <- -(khc + kOut + kMet)
  }
  if (k12 > 0) { A[iC, i2] <- k21; A[i2, iC] <- k12; A[i2, i2] <- -k21 }
  if (k13 > 0) { A[iC, i3] <- k31; A[i3, iC] <- k13; A[i3, i3] <- -k31 }
  if (!is.null(nas))
  {
    # The nasal depot empties into the central compartment; the gut depot,
    # filled by the swallowed release (already times its bioavailability),
    # into the hepatic compartment where there is one.
    A[iN, iN] <- -nas$ka
    A[iC, iN] <- nas$ka
    A[iG, iG] <- -nas$swallowed$ka
    A[if (is.null(hep)) iC else iH, iG] <- nas$swallowed$ka
    A[iG, iOneSw] <- 1
  }
  # A unit intravenous rate into the central compartment, scaled by the rate
  # in force when the propagator is applied.
  A[iC, iOne] <- 1
  # And a unit oral rate into the head of the chain, bioavailability included.
  if (n > 0) A[1L, iOneOral] <- headF
  if (ke0 > 0) { A[iE, iC] <- ke0 / V; A[iE, iE] <- -ke0 }
  if (!is.null(met))
  {
    # The parent's metabolic loss enters the formation chain, or the
    # metabolite's central compartment directly when there is no chain; from
    # the hepatic compartment where the parent has one.
    A[if (m > 0) iM1 else iMC, iElim] <- kMet
    for (j in seq_len(m))
    {
      A[nParent + j, nParent + j] <- -mKtr
      A[nParent + j + 1L, nParent + j] <- mKtr
    }
    A[iMC, iMC] <- -(mKel + mK12)
    if (mK12 > 0)
    {
      A[iMC, iMP] <- mK21; A[iMP, iMC] <- mK12; A[iMP, iMP] <- -(mK21 + mKelP)
    }
  }

  # ---- The inputs ----
  units <- as.character(dose$Units)
  isRate <- isRateUnit(units)
  route <- doseRoute(units)
  t0 <- as.numeric(dose$Time)
  D  <- as.numeric(dose$Dose)

  jumps <- data.frame(time = numeric(0), state = integer(0), amount = numeric(0))
  addJump <- function(use, time, state, amount) {
    if (!any(use)) return(invisible())
    jumps <<- rbind(jumps, data.frame(time = time[use], state = state[use],
                                      amount = amount[use]))
  }
  # The doses that feed the chain: oral ones, or for a subcutaneous chain
  # the tissue route's ("isOral" and "oralRate" below mean the chain's own
  # route either way).
  isOral <- route %in% headRoutes & !isRate
  addJump(isOral, t0 + headLag, rep(1L, length(t0)), D * headF)
  ivBolus <- route == ROUTE_IV & !isRate
  addJump(ivBolus, t0, rep(iC, length(t0)), D)
  ivRate <- route == ROUTE_IV & isRate
  # An oral or enteral infusion (levodopa intestinal gel) runs through the
  # whole chain, lagged as an oral dose is.
  # An insulin pump's rate ("U/hr SC") feeds a subcutaneous chain the same
  # way.
  oralRate <- route %in% headRoutes & isRate
  tOralRate <- t0 + headLag

  # A nasal dose, device by device (see the header): the nasal share a jump
  # into the nasal depot, the swallowed share a constant release into the gut
  # depot over its duration (a jump when the duration is 0).
  isNasal <- if (is.null(nas)) rep(FALSE, length(t0)) else
    route == ROUTE_IN & !isRate & D > 0
  swStart <- swEnd <- swRate <- numeric(0)
  nasalEnd <- numeric(0)          # each nasal dose's last release, for NA
  for (k in which(isNasal))
  {
    nDev <- max(1L, as.integer(ceiling(D[k] / nas$device - 1e-9)))
    amount <- c(rep(nas$device, nDev - 1L), D[k] - nas$device * (nDev - 1L))
    frac <- c(nas$fraction, rep(nas$fractionLater, nDev - 1L))
    at <- t0[k] + (seq_len(nDev) - 1L) * nas$interval
    addJump(rep(TRUE, nDev), at, rep(iN, nDev), amount * frac)
    swallowed <- amount * (1 - frac) * nas$swallowed$bioavailability
    dur <- nas$swallowed$duration
    if (dur > 0)
    {
      swStart <- c(swStart, at)
      swEnd <- c(swEnd, at + dur)
      swRate <- c(swRate, swallowed / dur)
    } else {
      addJump(rep(TRUE, nDev), at, rep(iG, nDev), swallowed)
    }
    nasalEnd <- c(nasalEnd, max(at) + dur)
  }

  other <- !(isOral | ivBolus | ivRate | oralRate | isNasal)
  if (any(other & D != 0))
    stop("The transit-chain engine cannot simulate units: ",
         paste(unique(units[other & D != 0]), collapse = ", "))

  # ---- The time line ----
  # Every dose time and every arrival, and the instant before each, so that a
  # jump never lands inside a step.  Plasma only, so the grid starts at 0.
  knots <- unique(c(t0, jumps$time, tOralRate[oralRate], swStart, swEnd))
  timeLine <- simulationTimeGrid(c(knots, knots - PRE_DOSE_OFFSET), maximum,
                                 gridStart(0))
  timeLine <- timeLine[timeLine >= 0]
  L <- length(timeLine)

  # The intravenous rate in force at each point: the last such row at or
  # before it, zero before the first.
  rateIn <- function(use, at) {
    if (!any(use)) return(rep(0, L))
    o <- order(at[use])
    c(0, D[use][o])[findInterval(timeLine, at[use][o]) + 1]
  }
  rateLine <- rateIn(ivRate, t0)
  oralRateLine <- rateIn(oralRate, tOralRate)
  if (any(oralRate & tOralRate <= maximum & is.na(match(tOralRate, timeLine))))
    stop("Internal error: an oral rate change is missing from the time line.")

  jumpAt <- match(jumps$time, timeLine)
  if (anyNA(jumpAt[jumps$time <= maximum]))
    stop("Internal error: a dose time is missing from the time line.")

  # The swallowed release in force over each step: the sum of the releases
  # running at its start, each over [start, end).  Their starts and ends are
  # knots, so the rate is constant across every step.
  swRateLine <- numeric(L)
  for (j in seq_along(swStart))
  {
    on <- timeLine >= swStart[j] & timeLine < swEnd[j]
    swRateLine[on] <- swRateLine[on] + swRate[j]
  }
  edges <- c(swStart, swEnd)
  if (any(edges <= maximum & is.na(match(edges, timeLine))))
    stop("Internal error: a swallowed release is missing from the time line.")

  # ---- The advance ----
  # One propagator per distinct step length, memoised: E is the leading block
  # of exp(Ahat dt) and g its last column, the response to a unit rate.
  # The dose occasion in force at each point (see the header): the number of
  # doses above 0 that feed the chain, given at or before it, held between 1
  # and the block's last occasion.  Every point is occasion 1 without a block.
  occBlock <- tc$doseOccasionClearance
  occasionLine <- rep(1L, L)
  if (!is.null(occBlock))
  {
    occTimes <- sort(t0[isOral & D > 0])
    occasionLine <- as.integer(pmin(pmax(findInterval(timeLine, occTimes), 1L),
                                    as.integer(occBlock$occasions)))
  }
  # The system matrix of an occasion: the parent's elimination, and the
  # metabolite it forms, multiplied by 1 + slope (k - 1).
  occasionMatrix <- function(k) {
    if (is.null(occBlock) || k == 1L) return(A)
    mult <- 1 + occBlock$slope * (k - 1L)
    Ak <- A
    Ak[iC, iC] <- -(mult * (kOut + kMet) + k12 + k13)
    if (!is.null(met)) Ak[if (m > 0) iM1 else iMC, iC] <- mult * kMet
    Ak
  }
  occasionMatrices <- lapply(seq_len(max(occasionLine)), occasionMatrix)

  cache <- list()
  propagator <- function(dt, k = 1L) {
    key <- sprintf("%d:%.14e", k, dt)
    got <- cache[[key]]
    if (is.null(got))
    {
      E <- expmScaleSquare(occasionMatrices[[k]] * dt)
      E[E < 0] <- 0     # exact for a generator; rounding can dip below zero
      got <- list(E = E[seq_len(nS), seq_len(nS), drop = FALSE],
                  g = E[seq_len(nS), iOne], gOral = E[seq_len(nS), iOneOral],
                  gSw = if (is.na(iOneSw)) 0 else E[seq_len(nS), iOneSw])
      cache[[key]] <<- got
    }
    got
  }

  x <- numeric(nS)
  X <- matrix(0, L, nS)     # every point's state, for the time until threshold
  Cp <- C2 <- C3 <- depot <- numeric(L)
  Cm <- C2m <- numeric(L)
  Ce <- rep(NA_real_, L)
  # The amount still to be absorbed is the whole chain; the metabolite's
  # formation transits are not a depot -- that drug is already absorbed.  So
  # are the nasal and gut depots, and a swallowed release still to come.
  depotStates <- c(seq_len(n), if (!is.null(nas)) c(iN, iG))
  unreleased <- numeric(L)
  for (j in seq_along(swStart))
  {
    on <- timeLine >= swStart[j] & timeLine < swEnd[j]
    unreleased[on] <- unreleased[on] + swRate[j] * (swEnd[j] - timeLine[on])
  }
  for (i in seq_len(L))
  {
    if (i > 1)
    {
      p <- propagator(timeLine[i] - timeLine[i - 1], occasionLine[i - 1])
      x <- as.vector(p$E %*% x) + p$g * rateLine[i - 1] +
        p$gOral * oralRateLine[i - 1] + p$gSw * swRateLine[i - 1]
    }
    for (j in which(jumpAt == i)) x[jumps$state[j]] <- x[jumps$state[j]] + jumps$amount[j]
    X[i, ] <- x
    Cp[i] <- x[iC] / V
    if (k12 > 0) C2[i] <- x[i2] / V2
    if (k13 > 0) C3[i] <- x[i3] / V3
    if (ke0 > 0) Ce[i] <- x[iE]
    depot[i] <- sum(x[depotStates]) + unreleased[i]
    if (!is.null(met))
    {
      if (mPlotPeripheral)
      {
        # The second moiety is the curve; the first (OR-1855) is not drawn.
        Cm[i] <- x[iMP] * mScale / mVP
      } else {
        Cm[i] <- x[iMC] * mScale / mV
        if (mK12 > 0) C2m[i] <- x[iMP] * mScale / mVP
      }
    }
  }

  # ---- Time until threshold ----
  # Timed on the effect site where there is one, else on the plasma; see the
  # header.  Everything after delivery stops is the homogeneous system, the
  # leading block of A without the two unit-rate states.
  recovery <- rep(0, L)
  if (plotRecovery)
  {
    cvec <- numeric(nS)
    if (ke0 > 0) cvec[iE] <- 1 else cvec[iC] <- 1 / V
    horizon <- if (ke0 > 0) RECOVERY_HORIZON_EFFECT else
      recoveryHorizonPlasma(maximum)
    # Once delivery stops no dose follows, so each point's future runs on the
    # occasion in force there.
    for (k in unique(occasionLine))
    {
      rows <- which(occasionLine == k)
      recovery[rows] <- transitChainRecovery(
        X[rows, , drop = FALSE],
        occasionMatrices[[k]][seq_len(nS), seq_len(nS), drop = FALSE],
        cvec, emerge, horizon)
    }
    oralIn <- isOral | oralRate
    pending <- pendingDoseTimes(t0[oralIn], t0[oralIn] + headLag,
                                D[oralIn], timeLine)
    if (!is.null(pending)) recovery[pending] <- NA_real_
    # A nasal dose is still being given until its last swallowed release
    # ends (see the header).
    nasalStart <- t0[isNasal]
    for (k in seq_along(nasalEnd))
      recovery[timeLine >= nasalStart[k] & timeLine < nasalEnd[k]] <- NA_real_
  }

  out <- data.frame(
    Time = timeLine,
    Cp = Cp,
    Ce = Ce,
    Recovery = recovery,
    C2 = C2,
    C3 = C3,
    Depot = depot
  )
  if (!is.null(met))
  {
    out$CpMetabolite <- Cm
    out$CeMetabolite <- rep(NA_real_, L)
    out$C2Metabolite <- C2m
    out$C3Metabolite <- rep(0, L)
  }
  out
}


#' Steps of the uniform screening grid, at most
#'
#' The grid has `ceiling(horizon * delta / TRANSIT_RECOVERY_GRID_BETA)` steps
#' (at least one), so `delta` times its step is at most
#' `TRANSIT_RECOVERY_GRID_BETA`, but never more than this many steps: when the
#' cap binds, `delta` times the step exceeds `TRANSIT_RECOVERY_GRID_BETA`, and
#' the coarser grid costs more refinement, never accuracy.
#' @keywords internal
TRANSIT_RECOVERY_MAX_STEPS <- 20000L

#' The target screening-grid step, as a multiple of the fastest rate's time constant
#'
#' A ceiling on the step count makes the actual `delta * dt` at most this;
#' only the `TRANSIT_RECOVERY_MAX_STEPS` cap can make it larger.
#' @keywords internal
TRANSIT_RECOVERY_GRID_BETA <- 0.1

#' Rows of the screening product computed at once, as a number of cells
#' @keywords internal
TRANSIT_RECOVERY_CHUNK_CELLS <- 2e6


#' A rigorous upper bound on a generator system's output over an interval
#'
#' For `y(a + u w) = c' exp(A u w) z`, with `A` a generator, `c` and `z`
#' non-negative and `beta = delta w` (`delta` the largest |A_ii|), the
#' chord bound on the convex `exp(N h)` gives
#' `y <= exp(-beta u) ((1 - u) ya + u exp(beta) yb)`; this is its maximum over
#' `u` in `[0, 1]`.  See the header of R/advanceTransitChain.R.
#'
#' @param ya,yb the output at the two ends (vectors or matrices alike)
#' @param beta delta times the width
#' @returns the bound, the shape of `ya`
#' @keywords internal
chordBound <- function(ya, yb, beta)
{
  q <- exp(beta) * yb - ya
  out <- pmax(ya, yb)
  # The interior stationary point, a maximum where q > 0: u* = 1/beta - ya/q,
  # at which ya + q u* = q / beta.
  u <- 1 / beta - ya / q
  inside <- q > 0 & u > 0 & u < 1
  inside[is.na(inside)] <- FALSE
  out[inside] <- pmax(out[inside], exp(-beta * u[inside]) * q[inside] / beta)
  out
}


#' chordBound() for one interval, without the vector overhead
#' @param ya,yb the two endpoint values of one interval, each a single number
#'   (the function branches on `ya > yb`, so vectors are an error)
#' @inheritParams chordBound
#' @keywords internal
chordBoundScalar <- function(ya, yb, beta)
{
  q <- exp(beta) * yb - ya
  out <- if (ya > yb) ya else yb
  if (q > 0)
  {
    u <- 1 / beta - ya / q
    if (u > 0 && u < 1)
    {
      v <- exp(-beta * u) * q / beta
      if (v > out) out <- v
    }
  }
  out
}


#' Time until threshold for a transit-chain drug, exactly
#'
#' @param X the state at every point of the time line, one row each
#' @param A the homogeneous system matrix, a generator
#' @param cvec the timed output: `y = cvec' x`
#' @param target the threshold
#' @param horizon how far ahead to look, minutes
#' @returns minutes, one per row of `X`: zeros when there is no threshold or
#'   the output never rises above it, the horizon when it is still above it
#'   there
#' @keywords internal
transitChainRecovery <- function(X, A, cvec, target, horizon)
{
  L <- nrow(X)
  if (is.null(target) || length(target) != 1 || is.na(target) || target <= 0)
    return(rep(0, L))
  X[X < 0] <- 0               # rounding only; the bound needs x >= 0
  delta <- max(-diag(A))
  nF <- as.integer(min(TRANSIT_RECOVERY_MAX_STEPS,
                       max(1, ceiling(horizon * delta / TRANSIT_RECOVERY_GRID_BETA))))
  dt <- horizon / nF
  beta <- delta * dt

  # E(dt / 2^k), memoised by k: the grid step and every bisection of it.
  halves <- list()
  stepE <- function(k) {
    got <- if (k + 1 <= length(halves)) halves[[k + 1]]
    if (is.null(got))
    {
      got <- expmScaleSquare(A * (dt / 2^k))
      got[got < 0] <- 0
      halves[[k + 1]] <<- got
    }
    got
  }

  # r(s)' = c' exp(A s) on the grid, one row per grid point.
  R <- matrix(0, nF + 1L, length(cvec))
  r <- cvec
  E1 <- stepE(0)
  for (k in seq_len(nF + 1L)) { R[k, ] <- r; r <- as.vector(r %*% E1) }

  # The last point above the threshold in one grid interval, to tolerance, or
  # NULL if none is found: a right-first search in which a piece is kept only
  # while its chord bound exceeds the threshold.  Each piece carries the
  # covectors r' at both its ends and the outputs there, so splitting one costs
  # a single vector-matrix product.  The stack is preallocated: a depth-first
  # search holds at most two pieces per level.
  maxLevel <- ceiling(log2(dt / RECOVERY_TOL_PEAK)) + 2L
  size <- 2L * maxLevel + 2L
  nS <- length(cvec)
  refine <- function(k, x)
  {
    sOff <- numeric(size); sLev <- integer(size)
    sYl <- numeric(size); sYr <- numeric(size)
    sRl <- matrix(0, size, nS); sRr <- matrix(0, size, nS)
    top <- 1L
    sRl[1, ] <- R[k, ];     sYl[1] <- sum(R[k, ] * x)
    sRr[1, ] <- R[k + 1, ]; sYr[1] <- sum(R[k + 1, ] * x)
    while (top > 0L)
    {
      off <- sOff[top]; lev <- sLev[top]; yl <- sYl[top]; yr <- sYr[top]
      rl <- sRl[top, ]; rr <- sRr[top, ]
      top <- top - 1L
      w <- dt / 2^lev
      if (chordBoundScalar(yl, yr, delta * w) <= target) next
      confirmed <- yl > target
      if (confirmed && w <= RECOVERY_TOL) return((k - 1) * dt + off + w / 2)
      if (!confirmed && w <= RECOVERY_TOL_PEAK) next
      rm <- as.vector(rl %*% stepE(lev + 1L))
      ym <- sum(rm * x)
      # Left half pushed first, so the right half is searched first.
      top <- top + 1L
      sOff[top] <- off; sLev[top] <- lev + 1L
      sRl[top, ] <- rl; sYl[top] <- yl; sRr[top, ] <- rm; sYr[top] <- ym
      top <- top + 1L
      sOff[top] <- off + w / 2; sLev[top] <- lev + 1L
      sRl[top, ] <- rm; sYl[top] <- ym; sRr[top, ] <- rr; sYr[top] <- yr
    }
    NULL
  }

  # Most rows have a clean crossing: the last interval the screen leaves open
  # starts above the threshold, and at every split the right half either
  # starts above it too or is cleared by its bound.  Those rows are bisected
  # together, one matrix product per level for all of them; a row where a
  # right half is neither (it may hide a brief excursion) drops out to the
  # full search, refine(), which also takes every row whose last open interval
  # does not start above the threshold.
  lockstep <- function(rows, k, Xs)
  {
    m <- length(rows)
    res <- rep(NA_real_, m)
    Rl <- R[k, , drop = FALSE];     yl <- rowSums(Rl * Xs)
    Rr <- R[k + 1, , drop = FALSE]; yr <- rowSums(Rr * Xs)
    off <- numeric(m)
    live <- seq_len(m)
    lev <- 0L
    while (length(live))
    {
      w <- dt / 2^lev
      if (w <= RECOVERY_TOL)
      {
        res[live] <- (k[live] - 1) * dt + off[live] + w / 2
        break
      }
      Rm <- Rl[live, , drop = FALSE] %*% stepE(lev + 1L)
      ym <- rowSums(Rm * Xs[live, , drop = FALSE])
      right <- ym > target
      left <- !right & chordBound(ym, yr[live], delta * w / 2) <= target
      goR <- live[right]; goL <- live[left]
      Rl[goR, ] <- Rm[right, ]; yl[goR] <- ym[right]
      off[goR] <- off[goR] + w / 2
      Rr[goL, ] <- Rm[left, ]; yr[goL] <- ym[left]
      live <- live[right | left]     # the rest fall back to refine()
      lev <- lev + 1L
    }
    res
  }

  out <- numeric(L)
  chunk <- max(1L, floor(TRANSIT_RECOVERY_CHUNK_CELLS / (nF + 1)))
  for (rows in split(seq_len(L), (seq_len(L) - 1L) %/% chunk))
  {
    Y <- X[rows, , drop = FALSE] %*% t(R)
    above <- Y[, nF + 1L] > target
    out[rows[above]] <- horizon
    # Each row's last open interval.  The chord bound is at most
    # max(ya, exp(beta) yb), so no interval after the last grid point above
    # threshold / exp(beta) can be open: the search starts at that point and
    # walks left, with the exact bound, only until an interval stays open.
    nR <- length(rows)
    hi <- Y > target * exp(-beta)
    lastHi <- max.col(hi, ties.method = "last")
    lastHi[!hi[cbind(seq_len(nR), lastHi)]] <- 0L
    last <- integer(nR)
    for (j in which(!above & lastHi > 0L))
    {
      for (k in min(lastHi[j], nF):1)
      {
        if (chordBoundScalar(Y[j, k], Y[j, k + 1L], beta) > target) { last[j] <- k; break }
      }
    }
    has <- last > 0L
    clean <- has
    clean[has] <- Y[cbind(which(has), last[has])] > target
    done <- rep(FALSE, length(rows))
    if (any(clean))
    {
      j <- which(clean)
      got <- lockstep(rows[j], last[j], X[rows[j], , drop = FALSE])
      out[rows[j]] <- ifelse(is.na(got), 0, got)
      done[j] <- !is.na(got)
    }
    for (j in which(has & !done))
    {
      i <- rows[j]
      out[i] <- 0
      for (k in last[j]:1)
      {
        if (chordBoundScalar(Y[j, k], Y[j, k + 1L], beta) <= target) next
        t <- refine(k, X[i, ])
        if (!is.null(t)) { out[i] <- t; break }
      }
    }
  }
  out
}
