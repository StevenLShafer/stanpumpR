# -----------------------------------------------------------------------------
# Bictegravir, oral, a component of Biktarvy: Ekobena 2025
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of bictegravir (the label's "50 mg of bictegravir (equivalent to 52.5 mg of
# bictegravir sodium)"), concentrations in mcg/mL of total bictegravir in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-11-30, at the
# request of Steven L. Shafer ("start on bictegravir"; docs/library-expansion/
# plan.csv, Antivirals).  Every number below was read on the PDF.
#
# A COMPONENT, NOT A DRUG OF ITS OWN.  In the United States bictegravir is
# given only in Biktarvy (bictegravir, emtricitabine, tenofovir alafenamide;
# docs/library-expansion/combination-only.csv), so by the rule of 2026-11-18
# this model has no dose units and no Category: a Biktarvy tablet reaches it
# as 50 mg of bictegravir (R/combination-products.R), and the product draws
# all three components (Shafer, 2026-11-24: a component with an effect of its
# own is drawn).
#
# SOURCE
# ======
# Ekobena P, Briki M, Dao K, Marzolini C, Andre P, Buclin T, Cavassini M,
# Guidi M, Thoueille P, on behalf of the Swiss HIV Cohort Study.  Population
# pharmacokinetics of bictegravir in real-world people with HIV.  J
# Antimicrob Chemother 2025;80:2782-2789 (PMID 40798866; card papers/digests/
# PMID_40798866.md).  Therapeutic drug monitoring in the Swiss HIV Cohort
# Study, 2019-2024: 708 steady-state concentrations from 572 people with HIV
# on 50 mg daily (Table 1: 396 men, 176 women; median age 51 y, 19-81; weight
# 74 kg, 37-135; height 173 cm, 147-198; White 373, Black 149, Hispanic
# American 20, Asian 25; 3 pregnant).  UHPLC-MS/MS, total plasma.
#
# Table 2 (apparent oral parameters):
#
#     ka   = 0.64 /h, fixed (too few early samples to estimate it)
#     V/F  = 10.9 L
#     CL/F = 0.46 L/h x exp(0.35 ln(BW/70) - 0.20 (age - 51)/51)
#
# One compartment, first-order absorption.  Sex, ethnicity, albumin, BMI,
# pregnancy (three women), inducers, inhibitors and divalent cations were
# tested and not retained.
#
# COVARIATES.  Body weight is the source's own size covariate on CL, kept as
# fitted and evaluated at the pharmacokinetic weight with the switch on (at
# total weight with it off); CL takes nothing more.  Age is held at 18 below
# (ADULT_AGE_TERM_FLOOR; the youngest studied was 19): the exponential term
# is finite at any age, and the rule holds an age term at the adult floor.
#
# BODY SIZE.  V/F has no size term: it takes the fat-free-mass factors
# anchored at Ekobena's cohort (Table 1 medians, 396 men and 176 women).
#
# CHECKS
#   * Biktarvy label, Table 5 (adults with HIV, population analysis): AUCtau
#     102 mcg.h/mL and Ctrough 2.61 mcg/mL.  This model at 70 kg and 51 y:
#     AUC 50/0.46 = 109, Ctrough 2.80 (Ekobena's simulated median for the
#     typical patient, 2781 ng/mL); 7% above both.  Ekobena quotes the manufacturer's model, CL
#     0.504 L/h and V 11.6 L, within 9% and 6%.
#   * Label Table 4: half-life 17.3 h (median); this model ln 2 x 10.9/0.46 =
#     16.4 h.
#
# PREGNANCY.  Powis KM et al., J Acquir Immune Defic Syndr 2025;98:300-307
# (PMID 39813286, IMPAACT 2026, full text from PubMed Central): 24 women
# paired between the third trimester and 6-12 weeks postpartum, intensive
# 24-hour sampling on Biktarvy; CL/F geometric mean ratio 2.07 (90% CI
# 1.82-2.34) and V/F 1.30 (1.11-1.52), the unbound fraction 42% higher and
# albumin lower.  Applied with Pregnant ticked: CL x 2.07, V x 1.30.  The
# comparator is postpartum, whose AUC (118) lay above the label's non-pregnant
# 102, so the factor may run a little high against a non-pregnant woman.
#
# References
# ----------
# Ekobena P et al., J Antimicrob Chemother 2025;80:2782-2789.
#   https://doi.org/10.1093/jac/dkaf297
# Powis KM et al., J Acquir Immune Defic Syndr 2025;98:300-307.
#   https://doi.org/10.1097/QAI.0000000000003571
# Biktarvy (bictegravir, emtricitabine and tenofovir alafenamide) tablets, US
#   prescribing information, Gilead Sciences, NDA 210251.
# -----------------------------------------------------------------------------
BICTEGRAVIR_KA      <- 0.64    # /h, fixed
BICTEGRAVIR_V       <- 10.9    # L
BICTEGRAVIR_CL      <- 0.46    # L/h at 70 kg and 51 years
BICTEGRAVIR_WT_EXP  <- 0.35
BICTEGRAVIR_AGE_THETA <- -0.20
BICTEGRAVIR_AGE_REF <- 51
# Powis 2025, third trimester against postpartum (paired)
BICTEGRAVIR_PREGNANCY_CL <- 2.07
BICTEGRAVIR_PREGNANCY_V  <- 1.30
BICTEGRAVIR_PREGNANCY_SOURCE <- paste0(
  "Powis KM, Pinilla M, McMorrow F, et al. J Acquir Immune Defic Syndr ",
  "2025;98:300-307. https://doi.org/10.1097/QAI.0000000000003571")
# Ekobena's cohort (Table 1)
BICTEGRAVIR_COHORT <- list(weight = 74, height = 173, age = 51, men = 396, women = 176)

#' Bictegravir, oral, a component of Biktarvy (Ekobena 2025)
#'
#' One compartment, apparent oral parameters; see the header of
#' \code{R/drugs_bictegravir.R}.
#'
#' @inheritParams cefazolin
#' @param pregnant is the patient pregnant?  \code{TRUE} applies Powis 2025's
#'   third-trimester clearance and volume ratios.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
bictegravir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                        pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, BICTEGRAVIR_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  a   <- max(age, ADULT_AGE_TERM_FLOOR)
  cl  <- BICTEGRAVIR_CL * exp(BICTEGRAVIR_WT_EXP * log(pkW / 70) +
                                BICTEGRAVIR_AGE_THETA * (a - BICTEGRAVIR_AGE_REF) /
                                BICTEGRAVIR_AGE_REF)
  v   <- BICTEGRAVIR_V * size$volume
  if (isTRUE(pregnant)) {
    cl <- cl * BICTEGRAVIR_PREGNANCY_CL
    v  <- v * BICTEGRAVIR_PREGNANCY_V
  }

  default <- list(
    v1  = v,
    v2  = 1,                     # one compartment
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = BICTEGRAVIR_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Ekobena P et al., J Antimicrob Chemother 2025;80:2782-2789 (572 people with HIV, ",
    "Swiss HIV Cohort Study): one compartment, ka 0.64 /h fixed, V/F 10.9 L, CL/F 0.46 ",
    "L/h x exp(0.35 ln(BW/70) - 0.20 (age - 51)/51). Total plasma bictegravir. ",
    "https://doi.org/10.1093/jac/dkaf297")
  if (isTRUE(pregnant))
    reference <- paste0(reference, "; ", pregnancyReference(
      "CL x 2.07 and V x 1.30, the third trimester against postpartum",
      BICTEGRAVIR_PREGNANCY_SOURCE))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic range; a trough floor only (help page)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
