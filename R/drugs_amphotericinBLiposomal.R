# -----------------------------------------------------------------------------
# Liposomal amphotericin B (AmBisome), intravenous: Hope 2012, adults with
# neutropenic fever
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  TOTAL amphotericin B in serum
# (liposome-associated and free together), as the source and the label assay.
# Drafted by Claude Code, 2026-12-01, at the request of Steven L. Shafer; every
# number read on the PDF of Hope 2012 that Shafer supplied that day (not
# obtained through the archive; papers/pending-work.csv).
#
# SOURCE
# ======
# Hope WW, Goodwin J, Felton TW, Ellis M, Stevens DA.  Population
# pharmacokinetics of conventional and intermittent dosing of liposomal
# amphotericin B in adults: a first critical step for rational design of
# innovative regimens.  Antimicrob Agents Chemother 2012;56:5303-5308
# (PMID 22869566, doi 10.1128/AAC.00933-12).  30 adults with haematological
# malignancy and persistent neutropenic fever (Al-Ain, United Arab Emirates;
# Table 1: median ages 36 and 38 years, 17-55; 22 men and 8 women; mean
# weight 68 kg, in the Results), randomised to 3 mg/kg/day or to 10 mg/kg at
# 0 h then 5 mg/kg at 48 and 120 h, each over 2 hours; 28 analysed, 538 serum
# samples by HPLC.  Pmetrics NPAG.  Equations 1-3 are a CATENARY
# three-compartment model, central (1) to compartment 2 to compartment 3, with
# elimination from the central compartment; Table 2:
#
#                    mean     median
#     V (L)          20.61    16.82
#     K12 (/h)        1.94     1.12
#     K21 (/h)       15.34    15.31
#     CL (L/h)        1.60     1.36
#     K23 (/h)       11.35     3.59
#     K32 (/h)        5.69     0.24
#
# The pharmacokinetics were linear at both regimens.  The authors chose the
# means for their simulations ("Ultimately, the means were chosen"), and so
# does this model.  [decision] for Shafer: as in every NPAG fit, the medians
# of six marginal distributions are not one patient.
#
# THE ENGINE IS MAMMILLARY.  A catenary model with input to, sampling from and
# elimination from the central compartment has a triexponential unit
# disposition, which a mammillary model reproduces exactly:
# hopeMammillary() takes the exponents (30.36, 3.98 and 0.0560 /h, half-lives
# 1.4 min, 10.4 min and 12.4 h) and coefficients of Hope's system and returns
# the mammillary volumes and clearances through
# threeCompartmentFromTriexponential(): V1 20.61 L, V2 0.636 L, V3 7.17 L, CL
# 1.60 L/h, Q2 18.7 L/h, Q3 21.3 L/h (Vss 28.4 L in both forms).  The plasma
# curve is Hope's; the peripheral compartments are not Hope's 2 and 3.
#
# BODY SIZE: Hope's regression of the Bayesian clearances on weight, CL =
# 0.22 + 0.02 x weight L/h (P = 0.039; the volume's slope not significant), is
# a regression of posteriors, not a model covariate, so every parameter takes
# the fat-free-mass factors anchored at the cohort (AGENTS.md, "Every parameter
# is scaled"): 68 kg, 37 years, 22 men and 8 women.  Hope prints no height and
# no weight by sex; 170 cm for the men and 158 cm for the women are
# approximations for adults treated in the United Arab Emirates, not looked
# up (a check for the next reading).  With the switch off, the published
# values.  The label doses by total weight.
#
# CHECKS.  Hope's Figure 3B draws the mean curve for a 68 kg patient after 10
# mg/kg at about 22 mg/L at its peak; this model gives 23.5.  The AmBisome
# label (Astellas, NDA 050740, rev. 10/2026, read), in febrile neutropenic
# and marrow-transplant patients, gives day-1 clearance 39, 51 and 21 mL/h/kg
# at 1, 2.5 and 5 mg/kg; Hope's 1.60 L/h at 68 kg is 23.5 mL/h/kg, which agrees
# at the label's 5 mg/kg.  The label's peaks do not: at 5 mg/kg its Cmax is
# 57.6 mg/L and AUC0-24 269 mg h/L, where this model gives 11.7 and 154.  Only
# clearance is real (AGENTS.md); the central volume is where sampling and
# assay differ, and Hope's own data (Figure 3) peak far below the label's.
#
# THE OTHER MODEL READ, NOT USED.  Stott 2023 (J Antimicrob Chemother
# 78:276-283, doi 10.1093/jac/dkac389, read in full from PubMed Central),
# 87 adults with HIV-associated cryptococcal meningitis in southern Africa,
# mostly 10 mg/kg once: two compartments, CL 0.416 L/h, V 4.566 L, KCP 2.222
# /h, KPC 2.951 /h (Table 2's means).  Its clearance at 52 kg, 8 mL/h/kg, is a
# third of the label's at 5 mg/kg and is the label's nonlinearity carried to
# 10 mg/kg; at 5 mg/kg it gives Cmax 33 mg/L and AUC0-24 436 mg h/L.  Hope is
# used because its clearance agrees with the label at ordinary doses and its
# patients (neutropenic fever, 3 mg/kg/day) are the label's.  [decision] for
# Shafer: Stott describes the 10 mg/kg single dose of the WHO's 2022
# cryptococcal regimen better than Hope, and could be a candidate of a model
# group if the program is ever to choose by dose or indication.
#
# NOT MODELLED.  The nonlinearity the label describes; the free fraction;
# tissue (Hope's discussion: liver, spleen, lung).
#
# DOSE UNITS: mg of amphotericin B as labelled (AmBisome 50 mg vial), dosed
# per kg as the label does (3-6 mg/kg/day, infused over 2 hours).  AmBisome is
# not interchangeable with amphotericin B deoxycholate (Fungizone) or the lipid
# complex (Abelcet), whose pharmacokinetics differ, so each is its own drug.
#
# PREGNANCY: unknown (no human pharmacokinetic data; the label has none).
# BAND: none; no therapeutic range is established.  No effect site.
#
# Reference: https://doi.org/10.1128/AAC.00933-12
# -----------------------------------------------------------------------------

AMPHOTERICIN_B_LIPOSOMAL_HOPE <- list(v = 20.61, k12 = 1.94, k21 = 15.34,
                                      cl = 1.60, k23 = 11.35, k32 = 5.69)
AMPHOTERICIN_B_LIPOSOMAL_HOPE_COHORT <- list(groups = list(
  list(weight = 68, height = 170, age = 37, men = 22, women = 0),
  list(weight = 68, height = 158, age = 37, men = 0, women = 8)))

#' Hope 2012's catenary model as a mammillary one
#'
#' The exponents and coefficients of the catenary system (central to 2 to 3,
#' elimination from the central compartment), turned into the mammillary
#' volumes and clearances that give the same plasma curve.
#'
#' @param p the parameter list, \code{AMPHOTERICIN_B_LIPOSOMAL_HOPE}
#' @returns a list of v1, v2, v3 (L) and cl1, cl2, cl3 (L/h)
#' @noRd
hopeMammillary <- function(p = AMPHOTERICIN_B_LIPOSOMAL_HOPE)
{
  k10 <- p$cl / p$v
  a <- matrix(c(-(k10 + p$k12), p$k21, 0,
                p$k12, -(p$k21 + p$k23), p$k32,
                0, p$k23, -p$k32), 3, byrow = TRUE)
  e <- eigen(a)
  u <- e$vectors
  ui <- solve(u)
  coefficients <- Re(u[1, ] * ui[, 1]) / p$v
  threeCompartmentFromTriexponential(coefficients, -Re(e$values))
}

#' Liposomal amphotericin B (AmBisome; Hope 2012)
#'
#' Hope 2012's three-compartment model in adults with neutropenic fever, total
#' amphotericin B in serum, as its exact mammillary equivalent, scaled by
#' fat-free mass about the cohort.  See the header of
#' \code{R/drugs_amphotericinBLiposomal.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
amphotericinBLiposomal <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  m <- hopeMammillary()
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors,
                                         AMPHOTERICIN_B_LIPOSOMAL_HOPE_COHORT))

  default <- list(
    v1  = m$v1 * size$volume,
    v2  = m$v2 * size$volume,
    v3  = m$v3 * size$volume,
    cl1 = m$cl1 * size$clearance / 60,
    cl2 = m$cl2 * size$clearance / 60,
    cl3 = m$cl3 * size$clearance / 60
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
      "Hope WW, Goodwin J, Felton TW, Ellis M, Stevens DA. Population ",
      "pharmacokinetics of conventional and intermittent dosing of liposomal ",
      "amphotericin B in adults. Antimicrob Agents Chemother 2012;56:5303-5308, ",
      "doi 10.1128/AAC.00933-12. 28 adults with neutropenic fever at 3 mg/kg/day ",
      "or 10 then 5 mg/kg; three compartments (catenary), Table 2's means: ",
      "CL 1.60 L/h, V 20.61 L, K12 1.94, K21 15.34, K23 11.35, K32 5.69 /h, as ",
      "its exact mammillary equivalent; total amphotericin B. Scaled by ",
      "fat-free mass about the cohort (68 kg)."
    )
  )
}
