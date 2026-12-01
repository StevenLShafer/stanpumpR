# -----------------------------------------------------------------------------
# Spironolactone (CaroSpir suspension, Aldactone tablets), oral, with the
# canrenone it forms: Tatipalli 2021
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of spironolactone, concentrations in ng/mL of spironolactone and of
# canrenone in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-12-01, at the request of Steven L. Shafer; the outpatient top-200 list
# of docs/library-expansion/plan.csv, rank 50.
#
# SOURCE
# ======
# Tatipalli M, Siripuram VK, Long T, Shuster D, Bernstein G, Martineau P, Cook
# KA, Cristofoletti R, Schmidt S, Vozmediano V.  Model-informed optimization
# of a pediatric clinical pharmacokinetic trial of a new spironolactone liquid
# formulation.  Pharmaceutics 2021;13:849 (PMID 34201093, doi
# 10.3390/pharmaceutics13060849).  Read on the archive's PDF (card
# papers/digests/PMID_34201093.md; Table 3 and Figure 1 on the rendered page
# images) and checked against the full text Europe PMC serves (PMC8228864).
#
# 92 healthy men of South Asian descent (weight 64.1 +/- 6.4 kg, height
# 167.2 cm, age 30.3 years; Table 2) given single fasted doses of 25 or 100
# mg of CaroSpir oral suspension, from three phase I studies (NONMEM 7.3).
# Spironolactone is absorbed after a lag into two compartments, and leaves
# its central compartment by two routes: CL x (1 - Fm) by other routes, and
# CLM1 x Fm into canrenone, which has two compartments of its own (Figure 1).
# Table 3, all apparent (F unidentified):
#
#     ALAG1 0.156 h, ka 5.22 /h
#     spironolactone: CL 629 L/h, V2 (central) 517 L, Q 89.9 L/h, V3 777 L
#     Fm 0.7 (fixed), CLM1 217 L/h
#     canrenone: CLM 17 L/h, V4 (central) 189 L, Q1 60 L/h, V5 448 L
#
# So the parent's elimination rate constant is (CL x 0.3 + CLM1 x 0.7)/V2,
# total apparent clearance 340.6 L/h, of which CLM1 x 0.7 = 151.9 L/h forms
# canrenone (the metabolite's kFormation).  No covariate was retained: age,
# weight, BMI and the laboratory values were screened with no trend over the
# narrow range studied.
#
# THE FORMATION BASIS (Shafer's decision, 2026-12-01)
# ==================================================
# The paper does not say whether canrenone is formed in mass or in molecules
# (spironolactone 416.57, canrenone 340.46 g/mol, 18% apart), and its NONMEM
# code (supplement S1) could not be reached.  Shafer chose the fit as entered:
# a dataset with mg doses and ng/mL concentrations forms mass unless the
# authors converted, and nothing says they did.  So mwRatio is 1.  The labels
# print no canrenone concentration that could check it.
#
# THE PRODUCT.  The model is for the CaroSpir suspension, which gives 15-37%
# higher serum concentrations than Aldactone tablets at the same dose
# (CaroSpir label 12.3; Tatipalli's Introduction gives the range for AUC,
# larger at 100 mg); for a tablet the curve is high by about that much.  Food
# doubles the suspension's exposure (label); the volunteers fasted.
#
# BODY SIZE.  No size covariate, so the volumes and clearances (not ka or the
# lag) take pkSizeFactors() anchored at the cohort's central values (92 men,
# 64.1 kg, 167.2 cm, 30.3 y; Shafer's rule of 2026-11-18), the published
# values with the switch off.
#
# WHAT IS NOT CARRIED.  The sulfur-retaining metabolites
# 7-alpha-thiomethylspironolactone (TMS) and its 6-beta-hydroxy derivative,
# which carry much of the antimineralocorticoid effect, are not in the model;
# the curve under-represents the active moieties.  Canrenone's terminal
# half-life in the model is about 30 h, against 10-35 h for the metabolites
# on the CaroSpir label and 16.5 h on older labels; a sampling horizon of
# 72 h or less (the studies) bears on it.
#
# PREGNANCY.  No pharmacokinetic study in pregnant women was found; nothing is
# applied.  Spironolactone is generally avoided in pregnancy for its
# antiandrogenic effect on a male fetus.
#
# References
# ----------
# Tatipalli M et al., Pharmaceutics 2021;13:849.
#   https://doi.org/10.3390/pharmaceutics13060849
# CAROSPIR (spironolactone) oral suspension, US prescribing information, CMP
#   Pharma, NDA 209478.
# -----------------------------------------------------------------------------
SPIRONOLACTONE_LAG  <- 0.156   # h
SPIRONOLACTONE_KA   <- 5.22    # /h
SPIRONOLACTONE_CL   <- 629     # L/h, enters as CL x (1 - Fm)
SPIRONOLACTONE_V2   <- 517     # L, central
SPIRONOLACTONE_Q    <- 89.9    # L/h
SPIRONOLACTONE_V3   <- 777     # L, peripheral
SPIRONOLACTONE_FM   <- 0.7     # fixed
SPIRONOLACTONE_CLM1 <- 217     # L/h, enters as CLM1 x Fm, forming canrenone
CANRENONE_CLM       <- 17      # L/h
CANRENONE_V4        <- 189     # L, central
CANRENONE_Q1        <- 60      # L/h
CANRENONE_V5        <- 448     # L, peripheral
SPIRONOLACTONE_COHORT <- list(weight = 64.1, height = 167.2, age = 30.3,
                              men = 92, women = 0)

spironolactoneSize <- function(weight, height, age, sex, adjustToFFM)
  pkSizeFactors(weight, height, age, sex, adjustToFFM,
                legacyVolume = 1, legacyClearance = 1,
                cohort = do.call(cohortSizeFactors, SPIRONOLACTONE_COHORT))

#' Spironolactone, oral, forming canrenone (Tatipalli 2021)
#'
#' Two compartments of spironolactone after a lagged first-order input; 70% of
#' a share of its clearance forms canrenone (\code{\link{canrenone}}).  See the
#' header of \code{R/drugs_spironolactone.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
spironolactone <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- spironolactoneSize(weight, height, age, sex, adjustToFFM)
  v1 <- SPIRONOLACTONE_V2 * size$volume
  clFormation <- SPIRONOLACTONE_CLM1 * SPIRONOLACTONE_FM * size$clearance  # L/h
  clOther     <- SPIRONOLACTONE_CL * (1 - SPIRONOLACTONE_FM) * size$clearance
  cl1 <- (clOther + clFormation) / 60

  default <- list(
    v1  = v1,
    v2  = SPIRONOLACTONE_V3 * size$volume,
    v3  = 1,
    cl1 = cl1,
    cl2 = SPIRONOLACTONE_Q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = SPIRONOLACTONE_KA / 60,
    bioavailability_PO = 1,       # apparent parameters
    tlag_PO = SPIRONOLACTONE_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic range
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Tatipalli M et al., Pharmaceutics 2021;13:849, Table 3 (92 healthy men, ",
      "CaroSpir suspension 25 or 100 mg): two compartments, apparent, CL 629 L/h x 0.3 ",
      "plus CLM1 217 L/h x 0.7 forming canrenone, V2 517 L, Q 89.9 L/h, V3 777 L, ",
      "ka 5.22 /h after 0.156 h; anchored at the cohort's 64 kg men. Plasma ",
      "spironolactone; TMS not carried. https://doi.org/10.3390/pharmaceutics13060849"),
    metabolite = list(
      name              = "canrenone",
      kFormation        = clFormation / 60 / v1,   # CLM1 x Fm
      firstPassFraction = 0,
      mwRatio           = 1                        # mass, as fitted (Shafer)
    )
  )
}

#' Canrenone, formed from spironolactone (Tatipalli 2021)
#'
#' Two compartments, the metabolite model fitted jointly with
#' \code{\link{spironolactone}}; not dosed on its own.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
canrenone <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- spironolactoneSize(weight, height, age, sex, adjustToFFM)
  default <- list(
    v1  = CANRENONE_V4 * size$volume,
    v2  = CANRENONE_V5 * size$volume,
    v3  = 1,
    cl1 = CANRENONE_CLM / 60 * size$clearance,
    cl2 = CANRENONE_Q1 / 60 * size$clearance,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Tatipalli M et al., Pharmaceutics 2021;13:849, Table 3: canrenone formed from ",
      "spironolactone, two compartments, apparent, CLM 17 L/h, V4 189 L, Q1 60 L/h, ",
      "V5 448 L; formed in mass, as fitted. ",
      "https://doi.org/10.3390/pharmaceutics13060849")
  )
}
