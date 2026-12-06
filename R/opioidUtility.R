# -----------------------------------------------------------------------------
# The utility of an opioid: the probability of analgesia less the probability
# of ventilatory depression
# -----------------------------------------------------------------------------
# Dahan A, van Dam CJ, Niesters M, van Velzen M, Fossler MJ, Demitrack MA,
# Olofsen E.  Benefit and risk evaluation of biased mu-receptor agonist
# oliceridine versus morphine.  Anesthesiology 2020;133:559-568.
# PMID 32788558 (papers/digests/PMID_32788558.md).  Table 1 read on the page
# image, the two-column text layer having scrambled its rows.
#
# The paper defines
#   utility = P(analgesia >= 0.50) - P(respiratory depression >= 0.25)
# against the effect-site concentration, and estimates both probabilities by
# counting 10,000 simulated subjects.  stanpumpR writes "ventilatory
# depression" for the endpoint the paper calls respiratory depression: the
# measurement is the hypercapnic ventilatory response, which is ventilation.
#
# Both probabilities have a closed form, because the two endpoints are
# uncorrelated (the paper found no correlation between the between-subject
# variances) and each threshold depends on one log-normal parameter alone.
#
# ANALGESIA.  The predicted cold-pressor latency is
#   latency(Ce) = latency at baseline x (1 + Ce / C100),
# so a subject reaches a 50% increase when Ce >= C100_i / 2.  The baseline
# cancels.  With C100 log-normal,
#   P(analgesia) = Phi( log(2 Ce / C100) / omega ).
#
# VENTILATORY DEPRESSION.  The hypercapnic ventilatory response falls by
#   R(Ce) = Ce^gamma / (C50^gamma + Ce^gamma),   gamma fixed at 1,
# and the paper parameterizes it by the concentration Cx giving a reduction of
# x: C50 = Cx (1 - x) / x.  A reduction of 25% needs Ce >= C50_i / 3, so
#   P(ventilatory depression) = Phi( log(3 Ce x / ((1 - x) Cx)) / omega ).
# For oliceridine x is 0.25 and the term is log(Ce / C25); for morphine x is
# 0.50 and it is log(3 Ce / C50).  That reading is what makes the paper's own
# potency ratio come out: 3 x 27.4 / 33.7 = 2.44 against the reported 2.48.
#
# The curves reproduce the paper's Figure 2: oliceridine peaks at 0.43 near 16
# ng/mL and morphine reaches -0.31 near 22 ng/mL, crossing zero near 8 ng/mL.
#
# NOT carried: the between-occasion variances, the covariances among C100, the
# baseline latency and Z, and the uncertainty band, which came from 10,000
# Bayesian parameter draws that Table 1 does not contain.
#
# (Claude Code, 2026-12-06, at the request of Steven L. Shafer, for the
# utility figure of Miller's Anesthesia 11e chapter 23.)
# -----------------------------------------------------------------------------

#' Parameters of the opioid utility function
#'
#' One row per opioid, from Table 1 of Dahan 2020.  \code{c100} is the
#' concentration doubling the cold-pressor withdrawal latency and
#' \code{omega2C100} its between-subject variance (log scale); \code{cx} is
#' the concentration reducing the hypercapnic ventilatory response by
#' \code{reduction}, with variance \code{omega2Cx}.
#'
#' @format a list of lists, named by drug
#' @keywords internal
OPIOID_UTILITY_PARAMETERS <- list(
  oliceridine = list(c100 = 27.9, omega2C100 = 0.68,
                     cx = 27.4, reduction = 0.25, omega2Cx = 0.24),
  morphine    = list(c100 = 34.3, omega2C100 = 1.28,
                     cx = 33.7, reduction = 0.50, omega2Cx = 0.27))

#' The thresholds the utility function is defined at
#'
#' A 50% rise in the cold-pressor withdrawal latency, and a 25% fall in the
#' hypercapnic ventilatory response.  Dahan 2020 tested analgesia thresholds
#' from 10% to 200% and presents the 50% one.
#' @aliases OPIOID_UTILITY_DEPRESSION
#' @keywords internal
OPIOID_UTILITY_ANALGESIA <- 0.50
OPIOID_UTILITY_DEPRESSION <- 0.25

#' Utility of an opioid against its effect-site concentration
#'
#' The probability of analgesia less the probability of ventilatory
#' depression, as Dahan and colleagues defined it: the probability that a
#' subject's cold-pressor withdrawal latency rises by at least half, less the
#' probability that the hypercapnic ventilatory response falls by at least a
#' quarter.  A positive utility means analgesia is the more likely of the two.
#'
#' The endpoints are experimental, measured in 29 healthy male volunteers with
#' venous sampling, and the thresholds were chosen by the authors.  The
#' function is a property of the published pharmacodynamic model, not of
#' stanpumpR's pharmacokinetics: it takes an effect-site concentration and
#' returns probabilities.
#'
#' Both drugs are read in ng/mL, which is not what the library plots for
#' morphine.  Oliceridine's \code{Concentration.Units} is \code{ng}, so a
#' simulated oliceridine series arrives in ng/mL already.  Morphine's is
#' \code{mcg}, so a simulated morphine series is in mcg/mL and has to be
#' multiplied by 1000 first: \code{opioidUtility(ce * 1000, "morphine")}.  A
#' morphine effect-site concentration of 0.02 mcg/mL is 20 ng/mL, where the
#' utility is -0.31; passed as 0.02 it reads as nearly zero.
#'
#' @param ce effect-site concentration, ng/mL, for either drug
#' @param drug \code{"oliceridine"} or \code{"morphine"}
#' @param analgesia the rise in withdrawal latency that counts as analgesia
#' @param depression the fall in the hypercapnic ventilatory response that
#'   counts as ventilatory depression
#'
#' @returns a data frame with \code{ce}, \code{analgesia} and
#'   \code{depression} (the two probabilities) and \code{utility}, their
#'   difference
#'
#' @references Dahan A, van Dam CJ, Niesters M, van Velzen M, Fossler MJ,
#'   Demitrack MA, Olofsen E.  Benefit and risk evaluation of biased
#'   mu-receptor agonist oliceridine versus morphine.  Anesthesiology
#'   2020;133:559-568.  \url{https://pubmed.ncbi.nlm.nih.gov/32788558/}
#'
#' @examples
#' opioidUtility(c(5, 10, 20), "oliceridine")
#'
#' # Morphine is plotted in mcg/mL, so scale a simulated series to ng/mL.
#' opioidUtility(c(0.005, 0.02) * 1000, "morphine")
#'
#' @export
opioidUtility <- function(ce, drug = c("oliceridine", "morphine"),
                          analgesia = OPIOID_UTILITY_ANALGESIA,
                          depression = OPIOID_UTILITY_DEPRESSION)
{
  drug <- match.arg(drug)
  p <- OPIOID_UTILITY_PARAMETERS[[drug]]
  if (!is.numeric(ce) || any(!is.finite(ce) & !is.na(ce)) || any(ce < 0, na.rm = TRUE))
    stop("ce must be a finite, non-negative effect-site concentration in ng/mL")
  if (!is_valid_number(analgesia, 0, Inf) || analgesia <= 0)
    stop("analgesia must be a positive fraction")
  if (!is_valid_number(depression, 0, 1) || depression <= 0 || depression >= 1)
    stop("depression must be a fraction between 0 and 1")

  # The concentration at which this subject's latency rises by `analgesia`.
  pA <- stats::pnorm(log(ce / (analgesia * p$c100)) / sqrt(p$omega2C100))
  # The concentration at which the ventilatory response falls by `depression`,
  # written in terms of the published Cx.
  k <- (depression / (1 - depression)) * ((1 - p$reduction) / p$reduction)
  pD <- stats::pnorm(log(ce / (k * p$cx)) / sqrt(p$omega2Cx))
  pA[ce <= 0] <- 0
  pD[ce <= 0] <- 0

  data.frame(ce = ce, analgesia = pA, depression = pD, utility = pA - pD)
}
