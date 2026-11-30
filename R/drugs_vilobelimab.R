# -----------------------------------------------------------------------------
# Vilobelimab: two compartments, linear plus Michaelis-Menten elimination,
# intravenous (Gohibic)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg,
# concentrations in mcg/mL (mg/L).  Concentration only: no C5a endpoint is
# plotted.  Drafted by Claude Code, 2026-11-30, at the request of Steven L.
# Shafer (docs/library-expansion/plan.csv, Biologics (sepsis)); his decisions
# of 2026-11-30: the published model as it stands, no covariates with
# fat-free-mass scaling from the reference man, the EUA fact sheet as the
# label, no band.
#
# Vilobelimab (IFX-1) is a chimeric IgG4 monoclonal antibody against the
# complement split product C5a.  Gohibic is authorized in the US only under an
# Emergency Use Authorization (April 2023): COVID-19 in hospitalized adults,
# started within 48 hours of invasive mechanical ventilation or ECMO, 800 mg
# IV over 30-60 minutes on days 1, 2, 4, 8, 15 and 22 while in hospital.  It
# is not an approved product.
#
# SOURCE
# ======
# FDA, Center for Drug Evaluation and Research.  Emergency Use Authorization
# (EUA) for vilobelimab (IFX-1), CDER review, completed 2023-03-29 (Reference
# ID 5153022; https://www.fda.gov/media/167044/download), pp. 77-87, which
# reproduces the sponsor's "Abbreviated Population Pharmacokinetic/
# Pharmacodynamic modeling Report for IFX-1" of 2020-04-06.  Read on the PDF
# (Table 37 on the rendered page image), 2026-11-29.  No population model of
# vilobelimab has been published in a journal (PubMed, 2026-11-29).
#
# The data: 174 patients with moderate or severe hidradenitis suppurativa
# (HS), 12 from study IFX-1-P2.3 (1600 mg weekly) and 162 from IFX-1-P2.4
# (400 mg every 4 weeks to 1200 mg every 2 weeks), 1833 concentrations by
# ELISA; NONMEM 7.3.  Table 37, the final model, estimates excluding
# outliers (RSE):
#
#     Vmax 1.80 mg/h (0.079)          Km 13,600 ng/mL (0.070)
#     linear CL 0.0138 L/h (0.065)    V1 3.72 L (0.031)
#     k12 0.0109 /h (0.071)           k21 0.0120 /h (0.070)
#
# so Q = k12 V1 = 0.0405 L/h and V2 = Q/k21 = 3.38 L.  The model with the
# outliers (Model 82) is close for every parameter but k12 (0.001 /h); the
# table's own preferred column, excluding outliers, is used.
#
# COVARIATES: the final model has weight on V1 (exponent 0.231) and weight
# (0.864), the baseline IHS4 score (0.313), baseline C5a (0.127), eGFR (0.167)
# and age (0.236) on Vmax.  The review prints the exponents but neither the
# reference values they are centred on nor the cohort's demographics, so none
# can be applied (Shafer, 2026-11-30): the model is the typical HS patient's.
#
# NOT FITTED IN COVID-19 (Shafer, 2026-11-30: used as published).  The
# sponsor simulated the EUA regimen with this model and compared it with
# PANAMO's day-8 troughs (review Table 39): simulated median 231.3 mcg/mL
# (5th-95th 50.0-534.1), observed 154.2 (59.1-236.6) in 84 patients; the
# reviewers judged the model to predict the troughs reasonably but found the
# median about 50% high, which they could not attribute to disease or to
# demographics with the sparse data.  This model's typical patient gives 201
# mcg/mL (test file); Lim 2023's geometric mean was 137.9 (PMID 37332066).
# So the curve may run 30-50% high in a ventilated patient with COVID-19.
#
# CROSS-CHECKS.  The fact sheet (12.3): an elimination half-life of 95 h after
# 4 mg/kg in healthy volunteers, and AUC rising more than in proportion to the
# dose from 2 to 4 mg/kg; this model's terminal half-life is 78 h at low
# concentrations and about 250 h at 200 mcg/mL, the saturation the label
# describes.  Bauer 2021 (PMID 34806021; sepsis, 4 mg/kg) reports a peak of
# 103 mcg/mL, which a V1 of about 3.7 L reproduces for a 75-95 kg patient.
#
# BODY SIZE: the review prints no demographics, so the values cannot be
# anchored at the HS cohort; by the library's rule every parameter is scaled
# all the same (docs/weight-adjustment.md, *Every parameter is scaled*), V1
# and V2 by the volume factor, CL, Q and Vmax (a clearance capacity) by the
# clearance factor, from the 70 kg reference man.  BODY SIZE ANCHOR: the
# reference man, because the cohort's weight, height, age and sexes are not
# printed.  Km is a concentration and is not scaled.  With the switch off,
# the published values whatever the patient.
#
# THE ENGINE.  Elimination saturates, so the drug runs on the
# Michaelis-Menten engine (R/advanceMichaelisMenten.R) with the linear
# clearance as clLinear and the peripheral compartment as cl2/v2, as
# tocilizumab and evolocumab do.
#
# RENAL FUNCTION: an IgG4 is not filtered; the eGFR term on Vmax cannot be
# applied without its reference (above).
#
# PREGNANCY: no pharmacokinetic study (inst/extdata/pregnancyRegistry.csv).
# BAND AND THRESHOLD: none (Shafer, 2026-11-30).  The review's 120 mcg/mL,
# the average concentration that halves C5a in HS patients, was read by eye
# from a plot and is not a therapeutic range.
# DOSE BASIS: vilobelimab, mg, as the fact sheet doses it (800 mg).
#
# References
# ----------
# FDA CDER, EUA review for vilobelimab (IFX-1), 2023 (Reference ID 5153022).
#   https://www.fda.gov/media/167044/download
# GOHIBIC (vilobelimab) Fact Sheet for Healthcare Providers, EUA, FDA.
#   https://www.fda.gov/media/166824/download
# Lim EHT et al., Intensive Care Med Exp 2023;11:37.
#   https://doi.org/10.1186/s40635-023-00520-8
# Bauer M et al., Crit Care Explor 2021;3:e0577.
#   https://doi.org/10.1097/CCE.0000000000000577
# -----------------------------------------------------------------------------

VILOBELIMAB_VMAX <- 1.80     # mg/h
VILOBELIMAB_KM   <- 13.6     # mg/L (13,600 ng/mL)
VILOBELIMAB_CL   <- 0.0138   # L/h, linear
VILOBELIMAB_V1   <- 3.72     # L
VILOBELIMAB_K12  <- 0.0109   # /h
VILOBELIMAB_K21  <- 0.0120   # /h

#' Vilobelimab pharmacokinetics (intravenous)
#'
#' Two compartments with parallel linear and Michaelis-Menten elimination,
#' the sponsor's model in hidradenitis suppurativa as the FDA's EUA review
#' reproduces it; see the header of the file.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
vilobelimab <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)

  v1       <- VILOBELIMAB_V1 * size$volume                                   # L
  v2       <- VILOBELIMAB_V1 * VILOBELIMAB_K12 / VILOBELIMAB_K21 * size$volume
  q        <- VILOBELIMAB_V1 * VILOBELIMAB_K12 * size$clearance / 60         # L/min
  clLinear <- VILOBELIMAB_CL * size$clearance / 60                           # L/min
  vmax     <- VILOBELIMAB_VMAX * size$clearance / 60                         # mg/min
  km       <- VILOBELIMAB_KM                                                 # mg/L

  default <- list(
    v1 = v1, v2 = v2, v3 = 1,
    # cl1 is the low-concentration limit, linear plus Vmax / Km, for the help
    # tables only: the simulation uses the michaelisMenten block.
    cl1 = clLinear + vmax / km, cl2 = q, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "FDA EUA review of vilobelimab, 2023 (the sponsor's population model in ",
      "174 patients with hidradenitis suppurativa): two compartments, V1 3.72 L, ",
      "k12 0.0109 /h, k21 0.0120 /h, linear CL 0.0138 L/h, Vmax 1.80 mg/h, Km ",
      "13.6 mg/L; covariates not applied (their reference values are not ",
      "printed); scaled by fat-free mass from the 70 kg reference man. Not ",
      "fitted in COVID-19: it over-predicted PANAMO's day-8 troughs by about ",
      "50%. Plasma, concentration only. https://www.fda.gov/media/167044/download"
    ),
    michaelisMenten = list(
      vmax = vmax,
      km = km,
      clLinear = clLinear
    )
  )
}
