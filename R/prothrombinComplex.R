# -----------------------------------------------------------------------------
# Kcentra (four-factor prothrombin complex concentrate): factors II, VII, IX
# and X, each from its own kinetics
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# IU, activity in IU/dL (= % of normal).  Each factor is plotted as the
# patient's own activity plus the activity infused (R/factorBaselines.R;
# Steven L. Shafer, 2026-11-25).  Drafted by Claude Code, 2026-11-29, at the
# request of Steven L. Shafer (docs/library-expansion/plan.csv, Biologics
# (surgery), prothrombin complex concentrate).
#
# THE PRODUCT.  Kcentra (CSL Behring, BLA 125421; Beriplex P/N outside the
# United States) is dosed in units of factor IX, IU/kg, by the INR.  It is a
# combination product (R/combination-products.R) drawn as its four
# procoagulant factors, each a component drug with no dose units of its own
# (R/drugs_factorII.R, R/drugs_factorVII.R, R/drugs_factorIX.R,
# R/drugs_factorX.R).  Proteins C and S, which the product also carries and
# whose kinetics the source reports, are not drawn (Shafer, 2026-11-29: "FII,
# FVII, FIX, FX").
#
# SOURCE
# ======
# Ostermann H, Haertel S, Knaub S, Kalina U, Jung K, Pabinger I.
# Pharmacokinetics of Beriplex P/N prothrombin complex concentrate in healthy
# volunteers.  Thromb Haemost 2007;98:790-797 (PMID 17938803).  Read on the
# PDF.  15 healthy volunteers (8 men, 7 women; age 41 (SD 13) years, weight
# 74.5 (9.6) kg, BMI 24.3 (1.9) kg/m2), one rapid infusion of 50 IU/kg (of
# factor IX) over a mean 18.9 min, sampled 5 min to 144 h after its end;
# one-stage clotting assays; individual one- or two-compartment fits in
# WinNonlin with the endogenous baseline (Methods).  The paper is a funded
# study of the manufacturer.
#
# Table 2, medians (n = 15) of the individual estimates:
#
#                    FII     FVII    FIX     FX
#   Terminal t1/2 h  59.7    4.2     16.7    30.7
#   IVR %/(IU/kg)    2.11    2.43    1.57    2.08
#   CL mL/kg/h       0.97    7.06    3.63    1.25
#   MRT h            81.7    6.1     21.6    44.3
#   Vdss mL/kg       71.0    41.8    92.4    56.1
#
# The Kcentra label (12.3, Table 9) prints the MEANS (SD) of the same 15
# volunteers; the medians are used because three factor IX terminal
# half-lives over 100 h (Results) carry its mean to 42.4 h against the
# median's 16.7, and the authors' own mean without them was 23.7 h.
#
# Each IVR is the factor's rise per IU/kg OF THAT FACTOR: the median rises at
# 5 min (FII 122%, FVII 62%, FIX 73%, FX 158%) divided by each factor's own
# dose under Table 1's composition (below) give 2.28, 2.21, 1.46 and 2.26.
#
# THE MODELS.  There is no population model of any PCC (PubMed, 2026-11-29),
# so each factor is DERIVED from its medians, as idarucizumab and methylene
# blue are.  A median of individual estimates is not the estimate of a median
# patient, and the medians do not close every model:
#
#   FII and FVII, two compartments: V1 = 100/IVR (mL/kg; the IVR is the rise
#   in IU/dL per IU/kg, so 1/IVR dL/kg), Vss and CL as printed, and the
#   terminal half-life, which close two compartments exactly
#   (twoCompartmentFromTerminal() below).  FII: V1 47.4, V2 23.6 mL/kg, Q
#   0.79 mL/kg/h, distribution half-life 11.8 h.  FVII: V1 41.2, V2 0.6
#   mL/kg, Q 0.18 mL/kg/h, almost one compartment.
#
#   FIX and FX, one compartment of CL and Vss (Shafer, 2026-11-29: "One cpt,
#   CL and Vss").  No two-compartment model can have them: a terminal
#   half-life cannot be shorter than ln2 x Vss/CL, and the printed 16.7 and
#   30.7 h are shorter than 17.6 and 31.1 h.  The half-lives are then 17.6
#   and 31.1 h (5% and 1% long), and the rise at the end of a bolus 1.08 and
#   1.78 IU/dL per IU/kg, 31% and 14% under the printed recoveries, which
#   were measured 5 minutes after an infusion of 19 minutes.  Keeping the
#   clearance and Vss keeps the exposure and the area, which the decision
#   chose over the peak.
#
# COMPOSITION, IU of each factor per IU of factor IX: Table 1 of the source,
# three consecutive batches, IU/mL (Shafer, 2026-11-29: "Ostermann Table
# 1"): FII 31.0, FVII 16.2, FIX 28.9, FX 40.5, so 1.073, 0.561, 1 and 1.401.
# The Kcentra label gives ranges per 500 units of factor IX (FII 380-800,
# FVII 200-500, FX 500-1020), whose midpoints (1.18, 0.70, 1.52) the
# measured batches sit below.
#
# BASELINE: each factor's Patient Profile field (Factor II, VII, IX, X
# baseline, IU/dL), added to the infused activity.  Blank: 100 IU/dL, normal
# activity, the healthy volunteers of the source, whose baselines the paper
# does not print (Shafer, 2026-11-29: "New fields, blank = 100").  A patient
# taking warfarin has much lower levels, which the user enters.  The factor
# IX field is shared with ALPROLIX (eftrenonacogAlfa), whose blank is a
# severe haemophiliac's 0.5 IU/dL; each model's blank is its own source's.
#
# BAND: none.  Kcentra is dosed to the INR, not to a factor level, and no
# target level of any one factor is established for the reversal of a
# vitamin K antagonist (inst/extdata/therapeuticRanges.csv).
#
# BODY SIZE: the medians are per kg of total weight with no size covariate,
# so they are the cohort's (docs/weight-adjustment.md, *Anchoring at the
# source's cohort*): each is multiplied by the cohort's mean 74.5 kg and the
# fat-free-mass factors anchored at the cohort's typical man and woman
# (cohortSizeFactors(), 8 men and 7 women, 41 years, BMI 24.3).  With the
# switch off, per kg of total weight as printed.
#
# RENAL FUNCTION: none; the factors are proteins, not filtered.
#
# PREGNANCY: no study (Kcentra label 8.1; inst/extdata/pregnancyRegistry.csv).
#
# NOT MODELLED: the INR the factors correct, the consumption of factors in a
# bleeding patient (the volunteers were not bleeding), and the vitamin K
# antagonist still acting.
#
# References
# ----------
# Ostermann H et al., Thromb Haemost 2007;98:790-797.
#   https://doi.org/10.1160/TH07-05-0367
# Kcentra prescribing information, BLA 125421.
# -----------------------------------------------------------------------------

# Table 1, IU/mL of each factor in Beriplex P/N (Kcentra)
PCC_COMPOSITION <- c(factorII = 31.0, factorVII = 16.2, factorIX = 28.9, factorX = 40.5)

# Table 2's medians, per kg of total weight
PCC_FACTOR_MEDIANS <- list(
  factorII  = list(halfLife = 59.7, ivr = 2.11, cl = 0.97, vss = 71.0, compartments = 2),
  factorVII = list(halfLife = 4.2,  ivr = 2.43, cl = 7.06, vss = 41.8, compartments = 2),
  factorIX  = list(halfLife = 16.7, ivr = 1.57, cl = 3.63, vss = 92.4, compartments = 1),
  factorX   = list(halfLife = 30.7, ivr = 2.08, cl = 1.25, vss = 56.1, compartments = 1)
)

# The cohort (Results): mean weight 74.5 kg, age 41 years, BMI 24.3, 8 men
# and 7 women
PCC_COHORT_WEIGHT <- 74.5
PCC_COHORT <- list(weight = 74.5, age = 41, men = 8, women = 7, bmi = 24.3)

# A blank baseline: normal activity, the source's healthy volunteers
PCC_BASELINE <- 100   # IU/dL

#' Two compartments from the central volume, Vss, clearance and terminal
#' half-life
#'
#' @param v1,vss volumes (any one unit)
#' @param cl clearance (that unit per hour)
#' @param halfLife terminal half-life, hours
#' @returns a list of v1, v2, cl and q, in the units given
#' @keywords internal
twoCompartmentFromTerminal <- function(v1, vss, cl, halfLife)
{
  beta <- log(2) / halfLife
  k10 <- cl / v1
  r <- vss / v1
  k21 <- beta * (k10 - beta) / (k10 - beta * r)
  k12 <- k21 * (r - 1)
  if (!(is.finite(k21) && k21 > 0 && k12 >= 0))
    stop("twoCompartmentFromTerminal(): no two-compartment model has these values")
  list(v1 = v1, v2 = vss - v1, cl = cl, q = k12 * v1)
}

#' One factor of Kcentra (Ostermann 2007)
#'
#' @param factor one of `names(PCC_FACTOR_MEDIANS)`
#' @inheritParams cefazolin
#' @param baseline the patient's own activity in IU/dL, or NULL for 100
#' @param label the factor as a reader names it ("factor II")
#' @returns a list in the shape \code{getDrugPK()} expects
#' @keywords internal
pccFactorModel <- function(factor, weight, height, age, sex, adjustToFFM, baseline, label)
{
  m <- PCC_FACTOR_MEDIANS[[factor]]
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = weight / PCC_COHORT_WEIGHT,
                        cohort = do.call(cohortSizeFactors, PCC_COHORT))
  # mL/kg and mL/kg/h at the cohort's weight
  set <- if (m$compartments == 2)
    twoCompartmentFromTerminal(100 / m$ivr, m$vss, m$cl, m$halfLife) else
    list(v1 = m$vss, v2 = 0, cl = m$cl, q = 0)
  vol <- PCC_COHORT_WEIGHT * size$volume / 1000      # mL/kg to L
  clr <- PCC_COHORT_WEIGHT * size$clearance / 1000 / 60  # mL/kg/h to L/min

  default <- if (m$compartments == 2)
    list(v1 = set$v1 * vol, v2 = set$v2 * vol, v3 = 1,
         cl1 = set$cl * clr, cl2 = set$q * clr, cl3 = 0) else
    list(v1 = set$v1 * vol, v2 = 1, v3 = 1,
         cl1 = set$cl * clr, cl2 = 0, cl3 = 0)
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  base <- if (is.null(baseline)) PCC_BASELINE else baseline
  shape <- if (m$compartments == 2) sprintf(
    "two compartments, V1 %s mL/kg (100/IVR), V2 %s mL/kg, CL %s mL/kg/h, Q %s mL/kg/h",
    signif(set$v1, 3), signif(set$v2, 3), signif(set$cl, 3), signif(set$q, 3)) else sprintf(
    "one compartment, V %s mL/kg (Vss), CL %s mL/kg/h", signif(set$v1, 3), signif(set$cl, 3))
  reference <- paste0(
    "Ostermann 2007 (Beriplex P/N, Kcentra, 50 IU/kg in 15 healthy volunteers), ",
    label, ", derived from Table 2's medians (terminal half-life ", m$halfLife,
    " h, CL ", m$cl, " mL/kg/h, Vss ", m$vss, " mL/kg, IVR ", m$ivr, " %/(IU/kg)): ",
    shape, ", per kg at the cohort's 74.5 kg. ",
    sprintf("%s IU of %s per IU of factor IX (Table 1). ",
            signif(PCC_COMPOSITION[[factor]] / PCC_COMPOSITION[["factorIX"]], 4), label),
    "Plotted as the patient's own ", label, " activity plus the infused: baseline ",
    signif(base, 3), " IU/dL",
    if (is.null(baseline)) " (blank: normal activity, the healthy volunteers of the source)" else "",
    ". No band: Kcentra is dosed to the INR. https://doi.org/10.1160/TH07-05-0367")

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = reference,
    endogenousActivity = base
  )
}
