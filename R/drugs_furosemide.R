# -----------------------------------------------------------------------------
# Furosemide (Lasix), intravenous and oral: Van Wart 2014
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of furosemide (the labels' basis; the source dosed the same), concentrations
# in mcg/mL of total furosemide in plasma.  Concentration only.  Drafted by
# Claude Code, 2026-12-01, at the request of Steven L. Shafer, who decided
# that day to port both routes, the oral Weibull approximated by pulses ("Port
# IV and oral"; the card's [decision], papers/digests/PMID_24151207.md).  The
# outpatient top-200 list of docs/library-expansion/plan.csv, rank 29.  Every
# number below was read on the archive's PDF (PMID_24151207.pdf): Table 2 and
# the absorption equation on the page images of PDF pages 5 and 7.
#
# SOURCE
# ======
# Van Wart SA, Shoaf SE, Mallikaarjun S, Mager DE.  Population-based
# meta-analysis of furosemide pharmacokinetics.  Biopharm Drug Dispos
# 2014;35:119-133 (PMID 24151207, doi 10.1002/bdd.1874).  Individual data
# from an Otsuka study (6 healthy men, 80 mg of Lasix orally) and individual
# and mean ("meta-individual") profiles digitised from the literature,
# intravenous and oral, 10 to 500 mg, in healthy subjects and in heart
# failure, cirrhosis and renal impairment: 45 individuals or
# meta-individuals (36 men, 9 groups of both sexes), 624 plasma
# concentrations and 779 urinary amounts.  Mean age 37.6 y, weight 73.3 kg,
# creatinine clearance 102 mL/min (Cockcroft-Gault).  Age, weight, heart
# failure and cirrhosis were tested and not retained.
#
# Three compartments, elimination split into renal (to urine) and non-renal
# clearance.  Table 2, final estimates:
#
#     CL_R  = 3.97 L/h x CL_CR/102    (Cockcroft-Gault, mL/min; linear)
#     CL_NR = 2.02 L/h                (no covariate)
#     Vc    = 5.97 L
#     CLd1  = 1.10 L/h,  Vp1 = 18.1 L
#     CLd2  = 2.55 L/h,  Vp2 = 3.01 L
#     F     = 0.591                   (oral, absolute: the fit has IV data)
#     Weibull oral input: ka 1.28 /h, gamma 1.56 (p. 123)
#
# These are absolute parameters, so intravenous doses run on them directly
# (the source gave intravenous doses as zero-order inputs, which the engine
# carries as an infusion or, over a short time, a bolus).  The amount excreted
# in urine, which the source fitted jointly and which drives diuresis, is not
# plotted: it is a sub-partition of the elimination already in cl1.
#
# THE ORAL INPUT, AND WHY IT IS DISCRETISED
# =========================================
# The source's oral depot empties as
#
#     dApo/dt = -(1 - exp(-(ka TSLD)^gamma)) Apo,   ka 1.28 /h, gamma 1.56
#
# with TSLD the time since the dose in hours: a rate constant that rises from
# zero toward exactly 1 /h, the printed form of the companion
# hydrochlorothiazide paper (Van Wart 2013; R/drugs_hydrochlorothiazide.R).
# The engine's depot is first order, so each "mg PO" dose is given as
# FUROSEMIDE_PULSE_FRACTION at FUROSEMIDE_PULSE_DELAY (oralPulses with the
# default-form key, R/oral-pulses.R), each absorbed at 1 /h -- the Weibull's
# own asymptotic rate constant, not a fitted number -- and each carrying F.
#
# Furosemide is harder than hydrochlorothiazide: its central volume is 6 L
# against 97, so the plasma curve follows the input closely and every pulse's
# kink shows.  Eight searched pulses could not get below 3.5% of the peak.
# The pulses here were placed by a construction rather than a search
# (data-raw/furosemidePulses.R): pulses at 1 /h make e^t times the input rate
# a step function, the exact Weibull input times e^t is smooth and rising, so
# the delays are where it crosses even steps of its limit, and the fractions
# are the exact minimax solution of a linear programme over the plasma curves
# at creatinine clearances every 5 mL/min from 10 to 200, each normalised by
# its own peak, the peak held to 70% of its limit there because the peak read
# on the package's grid moves between them.  Of 96 candidate delays the
# programme gave weight to 88.  (Fitted at the paper's four clearances alone,
# 24 pulses missed the peak by 0.033% at 100 mL/min; Devin on #1115.)  Against
# a numerical integration of the exact Weibull system every 2.5 mL/min from 10
# to 200, the worst point is 0.42% of the peak over the curve and 0.0066% at
# the peak itself, inside the limits the library's other discretisations meet
# (0.53% and 0.01%, MDMA's).  The test file checks both between the fitted
# clearances.  The
# pulses describe nothing about the tablet; they stand in for a published
# curve.
#
# THE RENAL COVARIATE
# ===================
# Renal clearance is linear in Cockcroft-Gault creatinine clearance over 102
# mL/min, the source's estimator and mean (an estimated power of 0.977 was
# simplified to 1).  The Patient Profile's serum creatinine reaches the model
# because the signature names `creatinine`, put on the adult scale by
# adultEquivalentCreatinine(); a blank field is an assumed normal value for
# age and sex, so renal impairment is then not represented.  Non-renal
# clearance has no covariate and is the floor.
#
# BODY SIZE.  No size covariate was fitted, so the volumes, the non-renal and
# intercompartmental clearances take pkSizeFactors() with legacy factors of 1
# (the published values with the switch off).  Cockcroft-Gault contains
# weight, so the renal term carries no further size factor; with the switch on
# it is evaluated at the pharmacokinetic weight.  BODY SIZE ANCHOR: the source
# is a meta-analysis of study means (73.3 kg, 37.6 years, 36 men and 9 groups
# of both sexes, no heights), which by Shafer's rule on partial data
# (2026-11-18) is not anchored, as hydrochlorothiazide's is not; the fixed
# values stay at the 70 kg reference man.
#
# PREGNANCY.  Vieira 2026 (J Clin Pharmacol 66:e70167, PMID 41729123, read on
# Europe PMC 2026-12-01) gave 40 mg orally to 10 healthy pregnant women
# (median 28.7 weeks, mostly third trimester) and 12 non-pregnant women: AUC
# 0-inf 1155.2 against 2189.4 ng.h/mL (geometric means, P <= .05), CL/F 647
# against 329 mL/min, while renal clearance (124 against 104 mL/min), renal
# secretory clearance and the half-life (6.4 against 5.9 h) did not differ.
# The authors attribute the change to absorption.  So with Pregnant ticked
# the ORAL bioavailability is multiplied by FUROSEMIDE_PREGNANCY_F, the AUC
# ratio, 0.528, and nothing else changes: not the renal clearance, because
# the measured renal clearance did not rise with filtration, so the library's
# usual rise in filtration (pregnancyGfrFactor()) is not applied; and not the
# intravenous route, for which there are no data.
#
# CHECKS (Lasix label, NDA 016273)
#   * Tablet bioavailability 64% of an intravenous dose in fasted men; the
#     model's F 0.591.
#   * Terminal half-life "approximately 2 hours".  The model's half-lives at
#     a creatinine clearance of 102 mL/min are 0.36, 1.33 and 13.7 h; the slow
#     phase, from Vp1 18.1 L behind a distribution clearance of 1.1 L/h,
#     carries little of the area, and the label's figure is the phase that
#     dominates after a dose (the paper's introduction quotes 0.5-2 h).
#
# References
# ----------
# Van Wart SA et al., Biopharm Drug Dispos 2014;35:119-133.
#   https://doi.org/10.1002/bdd.1874
# Vieira JW et al., J Clin Pharmacol 2026;66:e70167.
#   https://doi.org/10.1002/jcph.70167
# LASIX (furosemide) tablets, US prescribing information, Validus, NDA
#   016273; furosemide injection, Hospira, NDA 018667.
# -----------------------------------------------------------------------------
FUROSEMIDE_CL_R      <- 3.97     # L/h at the reference creatinine clearance
FUROSEMIDE_CRCL_REF  <- 102      # mL/min, Cockcroft-Gault
FUROSEMIDE_CL_NR     <- 2.02     # L/h
FUROSEMIDE_VC        <- 5.97     # L
FUROSEMIDE_CLD1      <- 1.10     # L/h
FUROSEMIDE_VP1       <- 18.1     # L
FUROSEMIDE_CLD2      <- 2.55     # L/h
FUROSEMIDE_VP2       <- 3.01     # L
FUROSEMIDE_F         <- 0.591    # oral, absolute

# The published Weibull, kept for the reader and the test: the pulses below
# stand for it (data-raw/furosemidePulses.R)
FUROSEMIDE_WEIBULL_SCALE <- 1.28   # /h, the Weibull's ka: NOT a rate constant
FUROSEMIDE_WEIBULL_SHAPE <- 1.56   # gamma
FUROSEMIDE_KA            <- 1.0    # /h, exact: the limit of 1 - exp(-(ka t)^gamma)

# 88 pulses: the fractions and delays the linear programme gave weight to
FUROSEMIDE_PULSE_FRACTION <- c(
  0.043267, 0.017307, 0.019837, 0.016446, 0.019068, 0.015753, 0.018299, 0.015396,
  0.017432, 0.015037, 0.016871, 0.014771, 0.016151, 0.014469, 0.015664, 0.014013,
  0.015381, 0.013671, 0.014790, 0.013623, 0.014060, 0.013669, 0.013411, 0.013480,
  0.013095, 0.013082, 0.012982, 0.012550, 0.012764, 0.012379, 0.012301, 0.012161,
  0.012037, 0.011869, 0.011770, 0.011594, 0.011506, 0.011325, 0.011240, 0.011091,
  0.010957, 0.010809, 0.010835, 0.010366, 0.010698, 0.010133, 0.010358, 0.010060,
  0.009940, 0.009897, 0.009663, 0.009661, 0.009406, 0.009412, 0.009191, 0.009189,
  0.008318, 0.010682, 0.005953, 0.011559, 0.034698, 0.007876, 0.007751, 0.007626,
  0.007500, 0.007372, 0.007243, 0.007113, 0.006981, 0.006847, 0.006711, 0.006573,
  0.006431, 0.006288, 0.006141, 0.005990, 0.005835, 0.005675, 0.005510, 0.011037,
  0.012596, 0.004228, 0.004374, 0.003937, 0.003805, 0.003475, 0.003138, 0.004550
)
FUROSEMIDE_PULSE_DELAY <- c(                                              # minutes
  2.4704, 6.7134, 8.2491, 9.6152, 10.8637, 12.0243, 13.1163, 14.1528,
  15.1436, 16.0959, 17.0152, 17.9062, 18.7725, 19.6170, 20.4424, 21.2509,
  22.0442, 22.8241, 23.5920, 24.3491, 25.0967, 25.8356, 26.5668, 27.2912,
  28.0096, 28.7226, 29.4310, 30.1354, 30.8363, 31.5343, 32.2299, 32.9237,
  33.6161, 34.3076, 34.9986, 35.6896, 36.3810, 37.0733, 37.7668, 38.4620,
  39.1593, 39.8591, 40.5618, 41.2679, 41.9778, 42.6919, 43.4107, 44.1347,
  44.8643, 45.6000, 46.3424, 47.0919, 47.8492, 48.6148, 49.3893, 50.1735,
  50.9679, 51.7734, 52.5906, 56.8857, 57.7938, 58.7212, 59.6693, 60.6398,
  61.6344, 62.6551, 63.7041, 64.7838, 65.8971, 67.0470, 68.2371, 69.4714,
  70.7546, 72.0922, 73.4904, 74.9568, 76.5004, 78.1319, 79.8645, 81.7148,
  83.7034, 90.8169, 93.7400, 97.0847, 101.0142, 105.8130, 112.0486, 139.5710
)

# Pregnancy: Vieira 2026's oral AUC ratio, pregnant against non-pregnant,
# 1155.2 / 2189.4 = 0.5276, to three places as the registry records it
FUROSEMIDE_PREGNANCY_F <- 0.528

#' Furosemide, intravenous and oral (Van Wart 2014)
#'
#' Three compartments with renal clearance linear in creatinine clearance; the
#' oral Weibull input is discretised into pulses of the default oral form.
#' See the header of \code{R/drugs_furosemide.R}.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM when \code{TRUE}, evaluate the creatinine-clearance term
#'   at the pharmacokinetic weight and scale the size-free parameters to
#'   fat-free mass
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value for age and sex, which represents no renal impairment
#' @param pregnant is the patient pregnant?  \code{TRUE} multiplies the oral
#'   bioavailability by 0.528 (Vieira 2026); nothing else changes
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
furosemide <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       creatinine = NULL, pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight

  # Cockcroft-Gault, the source's estimator; it contains weight, so the renal
  # term takes no further size factor
  crcl <- creatinineClearanceCG(pkW, age, sex,                      # mL/min
                                adultEquivalentCreatinine(creatinine, age, sex))
  clR <- FUROSEMIDE_CL_R * crcl / FUROSEMIDE_CRCL_REF               # L/h
  cl  <- clR + FUROSEMIDE_CL_NR * size$clearance                    # L/h

  f <- FUROSEMIDE_F * (if (isTRUE(pregnant)) FUROSEMIDE_PREGNANCY_F else 1)

  default <- list(
    v1  = FUROSEMIDE_VC * size$volume,
    v2  = FUROSEMIDE_VP1 * size$volume,
    v3  = FUROSEMIDE_VP2 * size$volume,
    cl1 = cl / 60,
    cl2 = FUROSEMIDE_CLD1 / 60 * size$clearance,
    cl3 = FUROSEMIDE_CLD2 / 60 * size$clearance,
    # the depot each pulse is absorbed through; the lag is in the delays
    ka_PO = FUROSEMIDE_KA / 60,
    bioavailability_PO = f,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Van Wart SA et al., Biopharm Drug Dispos 2014;35:119-133, a meta-analysis of ",
    "intravenous and oral furosemide: three compartments, renal CL 3.97 L/h x ",
    "CLcr/102 (Cockcroft-Gault from the entered serum creatinine; a blank field ",
    "is an assumed normal value), non-renal CL 2.02 L/h, Vc 5.97 L, CLd1 1.10 L/h, ",
    "Vp1 18.1 L, CLd2 2.55 L/h, Vp2 3.01 L, oral F 0.591. The oral input is a ",
    "Weibull (scale 1.28 /h, shape 1.56), discretised into 88 lagged fractions ",
    "absorbed at 1 /h, its asymptotic rate, within 0.42% of the peak of the exact ",
    "system and 0.0066% at the peak. Total plasma furosemide; no diuresis. ",
    "https://doi.org/10.1002/bdd.1874")
  if (isTRUE(pregnant))
    reference <- paste0(reference, "; ", pregnancyReference(
      "oral bioavailability x 0.528 (Vieira 2026, oral AUC pregnant against non-pregnant; renal clearance unchanged)"))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    oralPulses = stats::setNames(
      list(list(fraction = FUROSEMIDE_PULSE_FRACTION,
                delay    = FUROSEMIDE_PULSE_DELAY)),
      ORAL_PULSE_DEFAULT_FORM)
  )
}
