# The osmolar gap: how a measured level of an osmotic agent (mannitol) is
# read, by the Bayesian update (R/bayesian.R) and by the plot.
#
# Steven L. Shafer, 2026-12-25: "Serum osmoles are regularly measured during
# critical care in patients with elevated intracranial pressure.  Is it
# possible to use measurements of serum osmoles to provide therapeutic drug
# monitoring to improve mannitol dosing?", and, the analysis below put to
# him, "Build gap monitoring".
#
# WHY NOT THE OSMOLALITY ITSELF
# =============================
# stanpumpR plots mannitol as the serum osmolality it is predicted to
# produce, baseline + 0.555 x plasma mannitol (R/drugs_mannitol.R), and until
# 2026-12-26 a measured level of mannitol was read in those units, as every
# drug's level is read in the units of its plot.  That did not work, for two
# reasons, each measured before this was built:
#
#   - The residual was proportional to the WHOLE osmolality, about 97% of
#     which is the patient's own solutes.  A patient clearing mannitol at 40%
#     of the model, on 0.5 g/kg every 6 hours, has troughs of 293, 295, 296
#     and 297 mOsm/kg against the model's 291 to 292; fitted to them the
#     clearance factor was 1.00 at the default within-patient variability of
#     23%, and 0.67 at the slider's minimum of 1%.
#   - The baseline is one number for the whole run, and in a patient on
#     osmotherapy it is not: the diuresis raises the sodium, and so does
#     hypertonic saline.  Garcia-Morales 2004 (Table 7): on about 1 g/kg every
#     2 to 8 hours for more than 3 days the trough osmolality was 313 against
#     a baseline of 298, while the trough gap was 13 against 11.  Of the 15
#     mOsm/kg, about 2 were mannitol.  Gondim 2005 (Table 2): osmolality up
#     19, gap up 5.5.  And it fails in the other direction too: as mannitol
#     accumulates it draws water out of cells and the sodium FALLS, so that
#     in Dorman 1990's worked example (p. 158) one osmolality of 310 is a
#     mannitol of 364 or of 1080 mg/dL, as the sodium is 140 or 120.
#
# THE GAP
# =======
# The osmolar gap is the measured osmolality less the osmolarity calculated
# from the solutes a chemistry panel reports:
#
#     gap = measured osmolality - (2 x Na + glucose / 18 + BUN / 2.8)
#
# with sodium in mmol/L and glucose and urea nitrogen in mg/dL (outside the
# United States, with glucose and urea in mmol/L, 2 x Na + glucose + urea).
# Whatever the sodium does is in both terms, so the gap follows the
# unmeasured solute, which here is mannitol.  This is the formula of Dorman
# 1990 and Gondim 2005, and formula 1 of Garcia-Morales 2004, whose eleven
# formulas all correlated alike with measured mannitol (R 0.75 to 0.80,
# against 0.60 for the osmolality itself; Table 6).  The constants below are
# for THIS formula: another formula's gap before any mannitol is different
# (from 1 to 24 mOsm/kg in Garcia-Morales' Table 3), and a level calculated
# with another formula is read with the wrong baseline.
#
# THE MODEL OF A MEASURED GAP
# ===========================
#     gap_i = b + C(t_i) + e_i
#
#   - C is the plasma mannitol concentration in mmol/L (the same number as
#     mOsm/L: mannitol does not dissociate), which is what the engine
#     simulates before the plot's osmolality transform is applied.  One
#     mOsm/kg of gap per mmol/L of mannitol: OSMOLAR_GAP_PER_MMOL.
#   - b is this patient's own gap without mannitol.  It is not zero and it
#     differs between patients, so it is a parameter of the fit, with a
#     normal prior (OSMOLAR_GAP_BASELINE_MEAN, OSMOLAR_GAP_BASELINE_SD), and
#     a gap measured before the first dose is a measurement of it: such a
#     level is USED, where every other drug's level before its first dose is
#     set aside.
#   - e is normal with a constant standard deviation
#     (OSMOLAR_GAP_RESIDUAL_SD), not log-normal as every other drug's
#     residual is: a trough gap is the patient's own gap plus very little
#     mannitol, its error does not shrink with the mannitol left, and a gap
#     can be read as zero or below.
#
# b enters linearly with normal errors, so it is integrated out exactly: the
# vector r = gap - C - mean(b) is normal with covariance sigma^2 I + s^2 11',
# and r' Sigma^-1 r is the sum of squares osmolarGapResiduals() returns, which
# the search adds to the etas' as it adds every drug's.  The estimate of b is
# its posterior mean, osmolarGapBaselineEstimate().
#
# WHERE THE NUMBERS COME FROM
# ===========================
# All three papers were read in full on 2026-12-25 and 2026-12-26, on the
# PDFs Steven L. Shafer supplied in the session (papers/pending-work.csv):
#
#   Garcia-Morales EJ, Cariappa R, Parvin CA, Scott MG, Diringer MN.  Osmole
#     gap in neurologic-neurosurgical intensive care unit: its normal value,
#     calculation, and relationship with mannitol serum concentrations.
#     Crit Care Med 2004;32:986-991.  PMID 15071390.
#   Gondim FAA, Aiyagari V, Shackleford A, Diringer MN.  Osmolality not
#     predictive of mannitol-induced acute renal insufficiency.  J Neurosurg
#     2005;103:444-447.  PMID 16235675.
#   Dorman HR, Sondheimer JH, Cadnapaphornchai P.  Mannitol-induced acute
#     renal failure.  Medicine (Baltimore) 1990;69:153-159.  PMID 2111870.
#
# One mOsm/kg per mmol/L.  Garcia-Morales measured mannitol by GC/MS beside
# the gap in ten patients (57 samples) and report "a 1 to 0.81 relationship":
# the least-squares slope of mannitol on the gap (Figure 1a: y = 0.8148 x -
# 5.33, R 0.80).  That slope is flattened by the scatter of the gap, which is
# on the x axis.  The 57 points of Figure 1a were digitized for this file
# (they reproduce the printed line: slope 0.814, intercept -5.43, R 0.796):
# the gap and the mannitol have the same spread (SD 12.2 mOsm/kg and 12.5
# mmol/L), so the symmetric (reduced major axis) slope is 1.02, and the gap
# less the mannitol averages 10.4, which is their own baseline gap for that
# formula (11 +/- 5, Table 3).  So the gap is the patient's own plus the
# mannitol, one for one, which is also Dorman's assumption (gap x 18.2 =
# mannitol in mg/dL).  The digitization and the arithmetic are Claude's, not
# the authors'.
#
# The baseline, 10 +/- 5 mOsm/kg.  With this formula: 9 +/- 5 in 18 neuro-ICU
# patients and 13 +/- 6 in 95 healthy controls (Garcia-Morales, Table 3), and
# 9.9 +/- 6.9 in 84 patients before mannitol (Gondim, Table 2; 4.0 +/- 5.7 in
# the 11 who went on to renal insufficiency).
#
# The residual, 6 mOsm/kg.  In the digitized Figure 1a the gap less the
# mannitol has a standard deviation of 7.9 mOsm/kg over the ten patients
# together; with 5 of it between patients (the baseline's), 6.1 is left
# within a patient: sqrt(7.9^2 - 5^2).  This is a derivation from one figure,
# of formula 4's gap (the paper drew no other), and the split between the two
# is not measured: the paper's own ICU patients without mannitol scattered
# far less (9 +/- 2 in 16 samples, Table 5).  The authors' explanation of the
# scatter: "since OG is the product of many calculations and measurements,
# the errors will multiply themselves".
#
# [decision] for Steven L. Shafer: the three constants are Claude's reading
# of those tables and that figure, 2026-12-26.  What they cost was simulated
# before the build (1 g/kg every 6 hours, a patient clearing at 40% of the
# model, one gap before mannitol): the fitted clearance factor after 4, 8
# and 12 troughs is 0.67 (5% to 95%: 0.47 to 0.92), 0.53 (0.40 to 0.73) and
# 0.49 (0.38 to 0.63) at a residual of 6, and 0.56, 0.47 and 0.46 at 4; a
# patient who clears as the model does is fitted as 1.00 (0.75 to 1.22).
# (At the clearance the model had until 2026-12-26, 0.07 L/min in the
# reference man where it is now 0.0860: 0.63, 0.49 and 0.46 at 6.)
# data-raw/osmolarGap.R prints these, and the figure's statistics above.
# Put to him on 2026-12-26 with the recommendation to keep all three (the
# residual, the weakest, errs on the cautious side if too large, and the
# slider scales it); he has not said whether he accepts them.
#
# The panel's Within-patient variability slider scales the residual: at its
# default (BAYES_RESIDUAL_VARIABILITY_DEFAULT) the standard deviation is
# OSMOLAR_GAP_RESIDUAL_SD, and at twice that twice as much
# (osmolarGapSigma()), so that the slider does for mannitol what it does for
# every drug, more weight on the levels as it is lowered.
#
# WHAT IS NOT IN THE GAP
# ======================
# Any other unmeasured solute raises it.  Garcia-Morales excluded ethanol,
# methanol, isopropyl alcohol, ethylene glycol and the like, a glucose above
# 300 mg/dL, samples drawn during an intravenous phenytoin infusion, and a
# lorazepam infusion above 6 mg/hr (both are given in propylene glycol).  The
# help page says so (inst/app-help/models/osmolar-gap.md).
#
# No threshold is drawn.  In practice mannitol has been held when the trough
# gap doubles or passes 20 (Gondim's unit) and Dorman proposed keeping it
# below 55 (a mannitol of 1000 mg/dL, from the renal vasoconstriction of
# animals above that, with a baseline gap assumed to be zero); neither has
# been shown to prevent renal injury, and under Gondim's rule neither the
# osmolality nor the gap predicted it.

# This patient's own osmolar gap without mannitol: the mean and the standard
# deviation between patients, mOsm/kg, for the formula in the header
OSMOLAR_GAP_BASELINE_MEAN <- 10
OSMOLAR_GAP_BASELINE_SD <- 5

# The standard deviation of one measured gap about the patient's own curve,
# mOsm/kg, at the default Within-patient variability
OSMOLAR_GAP_RESIDUAL_SD <- 6

# The rise in the gap, mOsm/kg, per mmol/L of mannitol in plasma
OSMOLAR_GAP_PER_MMOL <- 1

# The largest level read as a gap, mOsm/kg.  Above the largest gap in
# Dorman's review of mannitol intoxication (180, Table 4) and below any serum
# osmolality seen in practice, so that an osmolality typed where a gap is asked for (298), or
# a link made while a level of mannitol WAS its osmolality, is set aside and
# said, never fitted as a gap of 298.
# It is a cutoff, not a boundary between the two quantities: another solute
# can take a true gap past it (a massive ingestion of an alcohol or a glycol;
# CodeRabbit's review of PR 1438 cites a reported 271).  Such a gap is set
# aside and said like the rest, which fails safe, and it is not mannitol's.
OSMOLAR_GAP_MAX <- 200

# The gap panel's series is "<drug> osmolar gap", under the drug's own panel
OSMOLAR_GAP_PANEL <- "osmolar gap"

# The help page
OSMOLAR_GAP_HELP_PAGE <- "models/osmolar-gap"

#' Is a drug's measured level its osmolar gap?
#'
#' An osmotic agent's is (mannitol): the model returns an `osmotic` block,
#' which getDrugPK() keeps on the entry (R/drugs_mannitol.R).
#'
#' @param entry a drug's entry (recalculatePK(), or simulated)
#' @noRd
isOsmolarGapDrug <- function(entry) !is.null(entry) && is.list(entry$osmotic)

#' Plasma mannitol, mmol/L, from the plotted serum osmolality
#'
#' The plot's transform undone: osmolality = baseline + fraction x C
#' (simCpCe()).
#'
#' @param osmotic the entry's `osmotic` block (`baseline`, `fraction`)
#' @param osmolality the plotted series, mOsm/kg
#' @noRd
osmolarGapConcentration <- function(osmotic, osmolality)
{
  pmax((osmolality - osmotic$baseline) / osmotic$fraction, 0)
}

#' The standard deviation of a measured gap at a Within-patient variability
#'
#' @param residualVariability the panel's slider, percent
#' @returns OSMOLAR_GAP_RESIDUAL_SD at the slider's default, in proportion
#'   elsewhere
#' @noRd
osmolarGapSigma <- function(residualVariability = BAYES_RESIDUAL_VARIABILITY_DEFAULT)
{
  OSMOLAR_GAP_RESIDUAL_SD * residualVariability / BAYES_RESIDUAL_VARIABILITY_DEFAULT
}

#' The same, from the log-scale residual the fit is handed (bayesianSD())
#' @noRd
osmolarGapSigmaFromLog <- function(sigma) osmolarGapSigma(100 * sqrt(expm1(sigma^2)))

#' The residuals of measured gaps, the patient's own gap integrated out
#'
#' r = measured - predicted mannitol - the mean baseline is normal with
#' covariance sigma^2 I + s^2 11', and r' Sigma^-1 r = sum(d^2) / sigma^2 +
#' n mean(r)^2 / (sigma^2 + n s^2), d the deviations of r from its mean
#' (Sherman-Morrison).  Returned as the n + 1 numbers whose squares sum to
#' it, which is the form bayesianSearch() minimises.
#'
#' @param measured the measured gaps, mOsm/kg
#' @param concentration the predicted plasma mannitol at their times, mmol/L
#' @param sigma the residual standard deviation, mOsm/kg (osmolarGapSigma())
#' @param mean,sd the prior of the patient's own gap
#' @noRd
osmolarGapResiduals <- function(measured, concentration, sigma,
                                mean = OSMOLAR_GAP_BASELINE_MEAN,
                                sd = OSMOLAR_GAP_BASELINE_SD)
{
  r <- measured - OSMOLAR_GAP_PER_MMOL * concentration - mean
  n <- length(r)
  center <- base::mean(r)
  c((r - center) / sigma, sqrt(n) * center / sqrt(sigma^2 + n * sd^2))
}

#' This patient's own gap without mannitol, from the measured gaps
#'
#' The posterior mean of the baseline given the predicted mannitol:
#' mean + n s^2 / (sigma^2 + n s^2) x the mean of (measured - mannitol -
#' mean).  With no measurement it is the prior's mean.
#'
#' @inheritParams osmolarGapResiduals
#' @returns mOsm/kg
#' @noRd
osmolarGapBaselineEstimate <- function(measured, concentration, sigma,
                                       mean = OSMOLAR_GAP_BASELINE_MEAN,
                                       sd = OSMOLAR_GAP_BASELINE_SD)
{
  r <- measured - OSMOLAR_GAP_PER_MMOL * concentration - mean
  n <- length(r)
  if (n == 0) return(mean)
  mean + n * sd^2 / (sigma^2 + n * sd^2) * base::mean(r)
}

#' The predicted gap: the patient's own plus the mannitol
#' @noRd
osmolarGapPredicted <- function(concentration, baseline = OSMOLAR_GAP_BASELINE_MEAN)
{
  baseline + OSMOLAR_GAP_PER_MMOL * concentration
}

#' The patient's own gap an entry is drawn with
#'
#' The fit's estimate (`osmolarGapBaseline`, bayesianUpdateDrugs()), a
#' population companion its parent's (the baseline is the patient's, not the
#' model's), and without either the prior's mean.
#'
#' @param entry a drug's entry
#' @param drugs the drug list, in which a companion's parent is looked up
#' @noRd
osmolarGapBaselineOf <- function(entry, drugs = NULL)
{
  own <- entry[["osmolarGapBaseline", exact = TRUE]]
  if (is.null(own) && !is.null(entry$companionOf) && !is.null(drugs)) {
    parent <- purrr::detect(drugs, \(x) identical(x$drug, entry$companionOf))
    own <- parent[["osmolarGapBaseline", exact = TRUE]]
  }
  if (is.numeric(own) && length(own) == 1 && is.finite(own)) own else OSMOLAR_GAP_BASELINE_MEAN
}

#' A simulated osmotic agent's predicted gap against time
#'
#' Read off the drug's own plotted series (its plasma line is the serum
#' osmolality), so nothing is simulated again.
#'
#' @param entry a simulated entry (processdoseTable())
#' @param baseline the patient's own gap (osmolarGapBaselineOf())
#' @returns a data frame of `Time` and `Y` (mOsm/kg), or NULL for a drug whose
#'   level is not a gap or that has no series
#' @noRd
osmolarGapSeries <- function(entry, baseline = OSMOLAR_GAP_BASELINE_MEAN)
{
  if (!isOsmolarGapDrug(entry)) return(NULL)
  results <- entry$results
  if (is.null(results) || nrow(results) == 0) return(NULL)
  plasma <- results[results$Site == "Plasma", , drop = FALSE]
  if (nrow(plasma) == 0) return(NULL)
  data.frame(Time = plasma$Time,
             Y = osmolarGapPredicted(osmolarGapConcentration(entry$osmotic, plasma$Y), baseline))
}

#' The gap panel's series name: "mannitol osmolar gap"
#' @noRd
osmolarGapName <- function(drug) paste(drug, OSMOLAR_GAP_PANEL)

#' The drug behind a gap panel's series name, NA for any other series
#' @noRd
osmolarGapSeriesDrug <- function(series)
{
  series <- as.character(series)
  suffix <- paste0(" ", OSMOLAR_GAP_PANEL)
  ifelse(endsWith(series, suffix), substr(series, 1, nchar(series) - nchar(suffix)), NA_character_)
}

#' Is a level too high to be an osmolar gap?
#'
#' Above OSMOLAR_GAP_MAX a number is an osmolality typed in a gap's place.
#' One definition, for the fit, which sets such a level aside and says so,
#' and for the plot, which must not draw as a gap what the fit refused: drawn,
#' a 310 stretched the gap panel's axis over the real gaps (Devin's review of
#' PR 1438).
#'
#' @param level measured levels, mOsm/kg
#' @returns a logical vector, FALSE for a level not given
#' @noRd
osmolarGapTooHigh <- function(level) !is.na(level) & level > OSMOLAR_GAP_MAX

#' The drawn drugs whose measured levels are gaps
#'
#' @param drugs the drug list as simulationPlot() has it
#' @param observations the measured levels (Drug, Time, Concentration)
#' @returns the names of the osmotic agents among `drugs` that have a level
#'   that can be a gap: an osmolality typed alone is no reason for a panel
#' @noRd
osmolarGapObservedDrugs <- function(drugs, observations)
{
  if (is.null(observations) || nrow(observations) == 0) return(character(0))
  observations <- observations[!osmolarGapTooHigh(observations$Concentration), , drop = FALSE]
  osmotic <- purrr::keep(drugs, \(x) is.null(x$companionOf) && isOsmolarGapDrug(x))
  intersect(purrr::map_chr(osmotic, "drug"), unique(as.character(observations$Drug)))
}

#' Is a library drug's measured level its osmolar gap?
#'
#' By the Drug Library's row, for a caller with no built entry (the scenario
#' check, the panel's units line): a drug plotted as an osmolality.
#' @noRd
isOsmolarGapLibraryDrug <- function(drug, drugDefaults = getDrugDefaultsGlobal())
{
  as.character(drugDefaults$Concentration.Units[match(drug, drugDefaults$Drug)]) %in% "mOsm"
}

#' What the panel's units line says of a drug whose level is its gap
#' @noRd
osmolarGapUnitsNote <- function() "the osmolar gap"

#' The level's unit as the Bayesian panel names it: the plot's unit, and for
#' an osmotic agent that the number is its osmolar gap
#'
#' @param drugs drug names
#' @param drugDefaults the Drug Library
#' @param international units outside the United States?
#' @noRd
osmolarGapLevelUnits <- function(drugs, drugDefaults, international = FALSE)
{
  units <- concentrationUnitText(drugs, drugDefaults, international)
  ifelse(isOsmolarGapLibraryDrug(drugs, drugDefaults),
         paste0(units, ", ", osmolarGapUnitsNote()), units)
}
