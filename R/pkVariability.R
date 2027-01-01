# -----------------------------------------------------------------------------
# Published between-patient variability, per drug and parameter
# -----------------------------------------------------------------------------
# Built 2026-12-17 at the request of Steven L. Shafer ("Let stanpumpR update the
# full model for cefazolin, and show the probability of target attainment and
# prompt for redoses"), for the goal he stated the same day: "not so much to add
# TDM as it is to have a 95% probability of continuously remaining above the MIC
# for Staph Aureus".  Step 3 of docs/bayesian-tdm-review.md.
#
# WHAT THIS IS, AND WHAT IT IS NOT
# ===============================
# stanpumpR's Bayesian update fits two factors, clearance and volume, against
# ONE generic prior shared by every drug (BAYES_PK_VARIABILITY_DEFAULT and its
# volume companion, 35% each since 2026-12-09).  That prior is a deliberate,
# documented choice (docs/bayesian-tdm-review.md), and this file does not
# replace it.  It records, for the drugs whose source paper publishes them, the
# model's OWN between-patient variability, parameter by parameter, so that a
# calculation which needs the real spread -- the probability of target
# attainment, R/targetAttainment.R -- can use it instead of a generic stand-in.
#
# A SECOND READER, SINCE 2026-12-31
# =================================
# The page a drug link opens in TDMEngineR (tdmEngineDrugEdition(),
# R/tdmEngineApp.R) starts its three variability sliders from the drug's own
# rows, where it has any, and AmiodaroneR reads its starting values from here
# too (Steven L. Shafer, 2026-12-31, asked whether such a page would expand by
# itself as variability is read: "Build it that way").  pkVariabilityPrior()
# is that reader.  So a drug whose rows are added here opens with them at the
# next publish, with no change to the code.
#
# What that does NOT change: the update still fits its two factors against
# whatever the sliders hold, and stanpumpR's own panel, TDMEngineR's page
# without a drug link and the HTTP API still start at the generic prior.
# Whether those should follow is open (docs/tdm-engine-r.md).
#
# Three choices are in it, each Claude's proposal that he accepted with that
# answer, and each his to overrule:
#   1. THE VOLUME FACTOR STARTS FROM ONE PARAMETER.  The registry is per
#      parameter and the update has one volume factor, which multiplies every
#      volume and every intercompartmental clearance.  It takes the central
#      volume's, which nearly every source reports and many report alone, and
#      where a source estimated none there, the first it did report
#      (PK_PRIOR_VOLUME_ORDER).  Amiodarone is the second case: its data
#      support no variability on V1, and its volume prior is V2/F's.
#   2. THE WITHIN-PATIENT SLIDER STARTS FROM THE RESIDUAL ROW, the source's
#      proportional (or log-transformed) residual.  An additive part, where a
#      source has one, is not carried: the update's residual is log-normal.
#   3. A RE-ESTIMATE HAS ITS OWN LABEL (PK_VARIABILITY_REESTIMATED), is used
#      for these priors, and is not used by targetAttainment().
#
# THE COLUMNS
# ===========
# drug          the stanpumpR drug name
# parameter     a PK set field (PK_MULTIPLIER_PARAMETERS: v1, v2, v3, cl1, cl2,
#               cl3), so that a value maps straight onto individualizeModel()'s
#               per-parameter multipliers; or "residual_proportional", which
#               targetAttainment() never uses (see R/targetAttainment.R) and
#               which is where a monitoring page's within-patient slider
#               starts (pkVariabilityPrior()); or a PAIR of
#               two of those fields, "a:b", on a covariance row (below), the one
#               row type whose parameter is not a single field.
# value, scale  the number and the scale it is on.  PK_VARIABILITY_SCALES, the
#               three DIAGONAL (per-parameter) scales:
#               "cv_percent" a coefficient of variation in per cent,
#               "omega_sd" a standard deviation on the log scale,
#               "omega_variance" a variance on the log scale.
#               And one OFF-DIAGONAL scale, PK_VARIABILITY_COVARIANCE_SCALE
#               "omega_covariance": a covariance between the pair of parameters
#               its row names, on the log scale (the units of omega_variance), as
#               the source printed it.  pkVariabilityOmega() ignores it (its
#               filter keeps only the single-field diagonal rows, so that
#               function and its callers are unchanged); pkVariabilityOmegaMatrix()
#               reads it into the Omega matrix's off-diagonal, and
#               targetAttainment() draws correlated etas from that matrix.  It is
#               read, never assumed, and written ONLY where a source prints the
#               off-diagonal of its Omega matrix -- most print the diagonal alone,
#               and a guessed off-diagonal is the same hazard as a guessed scale.
#               A covariance may be of either sign, so it is not held positive.
#               Gentamicin (Smit 2020, cl1:v1 = 0.074, correlation about 0.67) is
#               the first and only drug with one.
#               THE SCALE MUST BE READ, NOT ASSUMED.  Papers print ω, ω² and
#               %CV under headings that do not always distinguish them: Komatsu
#               2024's own Results text writes "the coefficients of variation of
#               the interindividual variability (ω2) ... were 25.6, 44.2 ...",
#               which mixes both namings in one sentence.  Its Table 3 settles
#               it with the column heading "% CV", and that is what this file
#               records.  Read as a variance instead, 25.6 would be a
#               coefficient of variation of 506%.
#
#               A SECOND, MILDER AMBIGUITY SURVIVES THAT, and cefazolin has it.
#               A heading of "% CV" settles CV against variance but not WHICH
#               CV: for an exponential (log-normal) random effect a paper may
#               print 100*sqrt(exp(omega^2) - 1), the exact coefficient of
#               variation, or 100*omega, the approximation good for small
#               omega, and most papers never say which.  Komatsu 2024 does not
#               (its digest card records the parameters as "%CV (formula not
#               stated)"), and neither do ciprofloxacin's or meropenem's
#               sources.  "cv_percent" means the exact log-normal form, which
#               is what bayesianSD() implements and the right default for an
#               exponential model.  The cost of being wrong was measured: if
#               Komatsu meant 100*omega, the log-scale SDs are 1.6% larger for
#               CL, 4.6% for Vc, 4.8% for Q and 1.1% for Vp -- rounding-level in
#               a probability of target attainment, which is why these rows are
#               used.  Do not quietly switch the convention to close the gap: it
#               is a property of each source, not of this file.
#
#               BUT THE GAP GROWS WITH THE CV, so "small" is a statement about
#               cefazolin and not about the convention.  THIS TABLE IS IN THE
#               DIRECTION THIS FILE CONSUMES: the row's `value` IS a printed
#               %CV, and the figure is the per cent by which the naive 100*omega
#               reading of it exceeds the exact inversion, which is how far the
#               omega used here could be from the source's own.  0.2% at a CV of
#               10, 1.5% at 25, 4.8% at 45, 8.2% at 60, 17.5% at 92, 23.5% at
#               110: negligible below about 30% and material above about 70%.
#               The OTHER direction is a different and larger number, and is the
#               one to quote where the hazard is a bare fraction being fed in as
#               an omega: reading a printed 0.92 as omega gives a CV of 115.4%
#               against 92%, so 25.4% rather than 17.5%, and 39.5% rather than
#               23.5% at 1.10.  Neither is wrong; they answer different
#               questions, so say which one a figure came from.
#               So a future drug whose source prints a large CV without naming
#               the formula is NOT in cefazolin's comfortable position, and its
#               `notes` should say so; ceftaroline, whose two prodrug terms are
#               92%, is the example (next paragraph).
# printed_as    the row label the source itself printed, so the mapping from
#               the paper's name to stanpumpR's can be checked
# source, pmid  where it was read
# verification  read_full_text / read_abstract / pending_verification, as the
#               therapeutic-range and pregnancy registries use it.  ONLY A ROW
#               READ IN A PRIMARY SOURCE IS USED: pkVariabilityOmega() returns
#               nothing for a drug whose rows are pending, exactly as
#               therapeuticRanges.csv records a candidate range without drawing
#               it.  A number taken from a digest card is a lead until the card
#               itself says it was read on the PDF.
#               One more value, "reestimated" (PK_VARIABILITY_REESTIMATED): no
#               source prints the row, which is this project's own re-estimate
#               from a source's individual data, and `source` names the
#               document that records how it was made.  pkVariabilityOmega()
#               does not use it, so the probability of target attainment
#               never runs on a number nobody published; pkVariabilityPrior()
#               does.  On such a row, and on the residual row, "omega_sd" is
#               simply a standard deviation on the log scale.
# notes         the precision the source reported, and any caveat
#
# ADDING A DRUG
# =============
# Read the source's own variability table, transcribe the value with the scale
# as printed, map the paper's parameter name onto the PK set field, and say in
# `notes` how precisely it was estimated.  Do not convert between scales in the
# CSV; pkVariabilityOmega() does that.  Do not pool two models of one drug: a
# published variability is what that model's covariates left behind, so two
# models of the same drug can report different values and both be right.
#
# WHAT IS NOT YET HERE
# ====================
# Between-patient variability has been extracted from the digest cards for 19
# of the 25 perioperative antibiotics, but reading a card is not reading the
# paper, and several of those cards were themselves written off interleaved PDF
# text layers.  Those drugs are deliberately absent rather than present and
# unused: a row here is a claim that someone read the source.  Cefazolin is
# first because its Table 3 was read on the PDF on 2026-12-17, in the version
# corrected on 30 May 2024 -- and the correction was TO THAT TABLE's column
# headings, which is exactly how a variability value gets attached to the wrong
# parameter.
#
# A ROW WITH NO READABLE SCALE BELONGS IN THIS PARAGRAPH AND NOT IN THE CSV.
# Where a source prints a bare number that is never said to be a CV, an SD or a
# variance, omega against omega squared is a factor of two, and a factor of two
# on a clearance is the difference between a regimen that holds 95% and one that
# does not.  No amount of arithmetic recovers it: that takes a sentence in the
# Methods or the model's own control stream.  Such a drug gets no row rather
# than a row on a guessed scale.
#
# Ceftaroline was written up here as the proven example of that, and it is NOT.
# Two corrections, both made on 2026-12-17 within hours of the claim, and worth
# keeping because each is a different kind of mistake.  First, and dispositive:
# STANPUMPR HAS NO CEFTAROLINE MODEL.  There is no R/drugs_ceftaroline.R and no
# drugDefaults_global.csv row; before this paragraph was rewritten, the only
# mention of the drug in any R file was this header.  So it could never have had
# a usable row whatever its scale -- pkVariabilityOmega() would have returned
# numbers nothing consumes, and targetAttainmentCandidates() works on drawn
# drugs.  Its absence needs no argument about scales at all.  Second, THERE WAS
# NEVER A FACTOR OF TWO: Das 2019's Supplementary Table S3 carries "(CV)" in its
# Unit column on every IIV row, and every value is a fraction, so the numbers are
# coefficients of variation (0.92 is 92%, 0.26 is 26%), not variances and not
# log-scale SDs awaiting conversion.  That was established by re-reading the
# table in the paper-management session on 2026-12-17, which transcribed the
# Unit column verbatim; this session's earlier reading of the same supplement
# recorded the scale as unstated and was simply wrong, and the claim is recorded
# here on that session's authority rather than on a second reading of my own.
# What survives is only the FORMULA question, and it is not uniform across the
# table: the four smaller terms (26, 24, 33 and 9.5 per cent) differ by 1 to 3
# per cent between the conventions, but CLcf and Vccf are both 92%, where the
# gap is 17.5%.  So ceftaroline is cefazolin's comfortable case on the active
# moiety and not on the prodrug's two terms -- which is the growth above, met in
# one table.  The general rule stands on its own; it simply has no worked
# example in this library.
#
# Azithromycin can never have one: its stanpumpR model is oral, and no
# intravenous population model exists.
#
# WHICH ANTIBIOTICS CAN BE ADDED, surveyed on the digest cards at master
# 4007b88 on 2026-12-17, after New Paper Management counted the cards whose
# variability block records an unstated scale.  That count was withdrawn once
# each drug was checked, and the checking is the part worth keeping: of the
# library's perioperative antibiotics, cefazolin, ciprofloxacin (Guo 2022) and
# meropenem (Trang 2021) all print a "% CV" whose formula is unstated, which is
# usable.  So CIPROFLOXACIN AND MEROPENEM CAN JOIN THIS FILE whenever the panel
# is wanted for them, each read on its own source; ciprofloxacin is the more
# interesting of the two, being the only drug in the set that publishes
# between-occasion variability (13.6% on clearance, with 25% and 36% shrinkage
# on its two volumes, which is worth recording in `notes` when it is added).
# Cefoxitin, ertapenem and ceftaroline are not blocked by a scale at all:
# stanpumpR has no model for any of them, so there is nothing for a variability
# to attach to.
#
# Three traps turned that count from "five more antibiotics are blocked" into
# its opposite, and a later survey will meet them again.  (1) A CARD IS NOT A
# DRUG: a card is flagged if any one of its parameters lacks a scale, and a card
# may cover several drugs, so check the source THE DRUG'S OWN MODEL comes from
# -- Komatsu's card is flagged, and cefazolin is in this file; azithromycin's
# flagged card is a paper its model does not use.  (2) RESIDUAL SCALES ARE NOT
# IIV SCALES, and are bare far more often, so a search that matches a scale
# string anywhere in a card counts residual-error scales as between-subject ones
# -- that alone inverted the verdict on ciprofloxacin and meropenem, every one
# of whose bare rows is a residual.  (3) THE WORDING DOES NOT SORT THE TWO KINDS:
# a card may write "CV ... formula not stated" for a row that is substantively a
# bare number, so no classifier built on the scale string is reliable, and a
# count of these cards cannot be had by grep.  Whether the antiseizure drugs,
# whose sources are to be the pharmacokinetic interaction engine's database,
# have this gap is therefore UNKNOWN rather than counted; settling it wants the
# drug-to-source mapping done once, properly.
#
# Between-occasion variability is a separate quantity and is NOT in this file.
# It would belong here (it is real parameter variability, so it adds to the
# spread), but of the perioperative antibiotics only ciprofloxacin publishes it
# (Guo 2022, 13.6% on clearance).  Every target attainment computed without it
# is therefore a little optimistic, and R/targetAttainment.R says so.
# -----------------------------------------------------------------------------

#' The published between-patient variability registry
#'
#' @returns a data frame read from \code{inst/extdata/pkVariability.csv}
#' @keywords internal
pkVariabilityTable <- function()
  utils::read.csv(
    system.file("extdata", "pkVariability.csv", package = "stanpumpR"),
    stringsAsFactors = FALSE, na.strings = "NA")

#' One drug's published between-patient variability, as log-scale SDs
#'
#' Reads the registry, keeps the rows that were read in a primary source and
#' that name a PK set parameter, and converts each to a standard deviation on
#' the log scale, which is the scale \code{individualizeModel()}'s multipliers
#' are sampled on.
#'
#' @param drug a drug name
#' @param verified TRUE (the default) to use only rows whose `verification`
#'   says the source was read; FALSE to use every row, for a caller that has
#'   been told the numbers are leads
#' @returns a named numeric vector of log-scale SDs, named by PK set parameter,
#'   or NULL where the drug has no usable row
#' @keywords internal
pkVariabilityOmega <- function(drug, verified = TRUE)
{
  x <- pkVariabilityTable()
  x <- x[x$drug == drug & x$parameter %in% PK_MULTIPLIER_PARAMETERS, , drop = FALSE]
  if (verified) x <- x[x$verification %in% PK_VARIABILITY_READ, , drop = FALSE]
  if (nrow(x) == 0) return(NULL)
  if (anyDuplicated(x$parameter))
    stop("pkVariability.csv names ", drug, "'s ",
         paste(unique(x$parameter[duplicated(x$parameter)]), collapse = ", "),
         " more than once.")
  bad <- !x$scale %in% PK_VARIABILITY_SCALES
  if (any(bad))
    stop("pkVariability.csv gives ", drug, " an unknown variability scale: ",
         paste(unique(x$scale[bad]), collapse = ", "), ".")
  sd <- mapply(function(value, scale) switch(scale,
      cv_percent     = bayesianSD(value),
      omega_sd       = value,
      omega_variance = sqrt(value)),
    x$value, x$scale)
  if (!all(is.finite(sd) & sd > 0))
    stop("pkVariability.csv gives ", drug,
         " a variability that is not finite and positive.")
  stats::setNames(as.numeric(sd), x$parameter)
}

#' One drug's between-patient variability as a log-scale covariance matrix
#'
#' The diagonal is \code{pkVariabilityOmega()}'s log-scale SDs squared; the
#' off-diagonal is filled from any \code{"omega_covariance"} rows (whose
#' \code{parameter} is a pair "a:b"), read as printed on the same log-variance
#' scale.  Where a source prints no off-diagonal -- every registry drug but
#' gentamicin -- the matrix is diagonal, and sampling from it reduces EXACTLY to
#' the independent per-parameter draw it replaced (see \code{targetAttainment()}),
#' so no such drug's attainment moves.  Populated only where a source prints the
#' off-diagonal of its Omega matrix; a guessed correlation is the same hazard as
#' a guessed scale.
#'
#' @param drug a drug name
#' @param verified passed to \code{pkVariabilityOmega()} and applied to the
#'   covariance rows alike
#' @returns a named square matrix on the log scale, ordered as
#'   \code{pkVariabilityOmega()}'s vector, or NULL where the drug has no usable
#'   diagonal
#' @keywords internal
pkVariabilityOmegaMatrix <- function(drug, verified = TRUE)
{
  sd <- pkVariabilityOmega(drug, verified)
  if (is.null(sd)) return(NULL)
  p <- names(sd)
  Omega <- diag(sd^2, nrow = length(sd))
  dimnames(Omega) <- list(p, p)

  x <- pkVariabilityTable()
  x <- x[x$drug == drug & x$scale == PK_VARIABILITY_COVARIANCE_SCALE, , drop = FALSE]
  if (verified) x <- x[x$verification %in% PK_VARIABILITY_READ, , drop = FALSE]
  if (nrow(x) > 0) {
    pairs <- strsplit(x$parameter, ":", fixed = TRUE)
    if (any(lengths(pairs) != 2))
      stop("pkVariability.csv gives ", drug,
           " an omega_covariance row whose parameter is not a pair 'a:b'.")
    seen <- character(0)
    for (k in seq_len(nrow(x))) {
      a <- pairs[[k]][1]
      b <- pairs[[k]][2]
      if (a == b)
        stop("pkVariability.csv gives ", drug,
             " an omega_covariance row between ", a, " and itself.")
      if (!all(c(a, b) %in% p))
        stop("pkVariability.csv gives ", drug, " a covariance between ", a,
             " and ", b, ", but one is not a sampled between-patient parameter.")
      key <- paste(sort(c(a, b)), collapse = ":")
      if (key %in% seen)
        stop("pkVariability.csv names ", drug, "'s ", a, "-", b,
             " covariance more than once.")
      seen <- c(seen, key)
      v <- as.numeric(x$value[k])
      if (!is.finite(v))
        stop("pkVariability.csv gives ", drug, " a non-finite ", a, "-", b,
             " covariance.")
      Omega[a, b] <- v
      Omega[b, a] <- v
    }
    # A covariance matrix must be positive definite, or the correlated draw has
    # no Cholesky factor: a published off-diagonal too large for its diagonal
    # (|correlation| >= 1) is a transcription error, not a model.
    ev <- tryCatch(min(eigen(Omega, symmetric = TRUE, only.values = TRUE)$values),
                   error = function(e) NA_real_)
    if (!is.finite(ev) || ev <= 0)
      stop("pkVariability.csv gives ", drug,
           " a between-patient covariance matrix that is not positive definite.")
  }
  Omega
}

#' Whether a drug's variability is recorded but not yet read in its source
#'
#' @param drug a drug name
#' @returns TRUE where the drug has rows, none of them read in a source and
#'   none a re-estimate (\code{pkVariabilityReestimated()})
#' @keywords internal
pkVariabilityPending <- function(drug)
{
  x <- pkVariabilityTable()
  x <- x[x$drug == drug & x$parameter %in% PK_MULTIPLIER_PARAMETERS, , drop = FALSE]
  nrow(x) > 0 && !any(x$verification %in% PK_VARIABILITY_PRIOR)
}

#' Whether a drug's only recorded variability is this project's re-estimate
#'
#' @param drug a drug name
#' @returns TRUE where the drug has re-estimated rows and none read in a
#'   source, which the probability of target attainment does not use
#' @keywords internal
pkVariabilityReestimated <- function(drug)
{
  x <- pkVariabilityTable()
  x <- x[x$drug == drug & x$parameter %in% PK_MULTIPLIER_PARAMETERS, , drop = FALSE]
  any(x$verification %in% PK_VARIABILITY_REESTIMATED) &&
    !any(x$verification %in% PK_VARIABILITY_READ)
}

#' A drug's own starting priors for the Bayesian update, from the registry
#'
#' The update fits a clearance factor and a volume factor against a prior on
#' each, and a within-patient residual.  This reads the three from the drug's
#' rows: the clearance's from \code{PK_PRIOR_CLEARANCE_PARAMETER}, the
#' volume's from the first recorded of \code{PK_PRIOR_VOLUME_ORDER}, and the
#' residual from the \code{PK_VARIABILITY_RESIDUAL} row, each as the exact
#' log-normal coefficient of variation the sliders are in, per cent (the
#' inverse of \code{bayesianSD()}).  Rows read in a source and rows that are
#' this project's re-estimate are both used (\code{PK_VARIABILITY_PRIOR}); a
#' pending row is not.
#'
#' @param drug a drug name
#' @returns NULL where the drug has no usable row, else a list of
#'   \code{clearance}, \code{volume} and \code{residual}, each NULL or a list
#'   of \code{cv} (per cent), \code{parameter}, \code{printed} (the source's
#'   own name for it), \code{source} and \code{verification}
#' @keywords internal
pkVariabilityPrior <- function(drug)
{
  x <- pkVariabilityTable()
  x <- x[x$drug == drug & x$verification %in% PK_VARIABILITY_PRIOR &
           x$parameter %in% c(PK_MULTIPLIER_PARAMETERS, PK_VARIABILITY_RESIDUAL), , drop = FALSE]
  if (nrow(x) == 0) return(NULL)
  if (anyDuplicated(x$parameter))
    stop("pkVariability.csv names ", drug, "'s ",
         paste(unique(x$parameter[duplicated(x$parameter)]), collapse = ", "),
         " more than once.")
  bad <- !x$scale %in% PK_VARIABILITY_SCALES
  if (any(bad))
    stop("pkVariability.csv gives ", drug, " an unknown variability scale: ",
         paste(unique(x$scale[bad]), collapse = ", "), ".")
  one <- function(parameter) {
    row <- x[x$parameter == parameter, , drop = FALSE]
    if (nrow(row) == 0) return(NULL)
    sd <- switch(row$scale,
                 cv_percent     = bayesianSD(row$value),
                 omega_sd       = row$value,
                 omega_variance = sqrt(row$value))
    if (!is.finite(sd) || sd <= 0)
      stop("pkVariability.csv gives ", drug,
           " a variability that is not finite and positive.")
    list(cv = 100 * sqrt(exp(sd^2) - 1), parameter = parameter,
         printed = row$printed_as, source = row$source, verification = row$verification)
  }
  first <- function(parameters) {
    for (parameter in parameters) {
      found <- one(parameter)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  prior <- list(clearance = one(PK_PRIOR_CLEARANCE_PARAMETER),
                volume = first(PK_PRIOR_VOLUME_ORDER),
                residual = one(PK_VARIABILITY_RESIDUAL))
  if (all(vapply(prior, is.null, logical(1)))) NULL else prior
}
