# -----------------------------------------------------------------------------
# Tenofovir alafenamide (TAF), oral, forming plasma tenofovir: Thoueille 2023
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of tenofovir alafenamide as labelled (the free base: Vemlidy's 25 mg tablet
# holds 28 mg of the hemifumarate), concentrations in ng/mL of plasma TAF and
# of plasma tenofovir.  Concentration only.  Drafted by Claude Code,
# 2026-11-30, at the request of Steven L. Shafer (docs/library-expansion/
# plan.csv, Antivirals).  Every number below was read on the PDF.
#
# THE DRUGS (Steven L. Shafer, 2026-11-30)
# ========================================
# "Two different prodrugs get different rows. The active moiety (metabolite),
# tenofovir, would share the same row in the extremely unlikely event that a
# patient received both drugs. Diphosphate would not be plotted."  So this
# file is the dosable prodrug `tenofovirAlafenamide` and the metabolite-only
# `tenofovir`, which a tenofovir disoproxil fumarate model would also form.
# TDF is held: Thoueille's model is TAF's alone, and its tenofovir disposition
# is an apparent one after TAF (below), which TDF cannot borrow.  The
# intracellular tenofovir diphosphate, the active moiety, is not plotted.
#
# SOURCE
# ======
# Thoueille P, Alves Saldanha S, Desfontaine V, Kusejko K, Courlet P, Andre P,
# Cavassini M, Decosterd LA, Buclin T, Guidi M, and the Swiss HIV Cohort
# Study.  Population pharmacokinetic modelling to characterize the effect of
# chronic kidney disease on tenofovir exposure after tenofovir alafenamide
# administration.  J Antimicrob Chemother 2023;78:1433-1443 (PMID 37042359;
# card papers/digests/PMID_37042359.md), and its supplement (supplied by
# Shafer, 2026-11-30).  Swiss HIV Cohort Study, therapeutic drug monitoring:
# 486 people with HIV in the build set (Table 1: 339 men, 147 women; median
# age 51 y, 19-79; weight 74 kg, 42-142; height 173 cm, 145-195; Cockcroft-
# Gault creatinine clearance 93 mL/min, 33-203; White 347, Black 109,
# Hispanic American 19, Asian 11), on 25 mg TAF daily or 10 mg with
# cobicistat; TAF itself measured in 54 of them (supplement Table S1: 45 men,
# 9 women; age 62 y, 22-76; weight 75 kg; height 172 cm; CLcr 72 mL/min).
# LC-MS/MS, doses and concentrations in nmol.
#
# The model is the supplement's Table S3, the final JOINT model of TAF and
# tenofovir (ADVAN5); the main paper's Table 2 is the tenofovir-only fit of
# the same data (V 2390 L, theta age -0.244, theta Black/Hispanic 0.119, P-gp
# -0.121), and its Table S2 the CLcr-only "reduced" model used for Table 3.
#
#     depot -> TAF            k12 = 2 /h, fixed (Shafer: as published)
#     TAF compartment         V_TAF/F  = 49.8 L
#     TAF -> tenofovir        CL_TAF/F = 211 L/h (all of it: conversion is
#                             TAF's only route in the model)
#     tenofovir compartment   V_TFV/F  = 2380 L
#                             CL_TFV/F = 42.2 L/h x (1 + 0.707 (CLcr - 100)/100)
#                                        x (1 - 0.250 (age - 51)/51)
#                                        x 1.122 if Black or Hispanic American
#                                        x (1 - 0.116) with a potent P-gp inhibitor
#     F = 1 for 25 mg without cobicistat (fixed); x (1 + 1.15) with cobicistat
#
# All parameters are apparent.  TAF is flip-flop (k12 below CL_TAF/V_TAF,
# 4.24 /h), so its terminal half-life is ln 2 / k12 = 0.35 h (label: 0.51 h).
# Tenofovir's large apparent volume is not a tissue: the authors read the
# slow phase as TAF's entry into cells, its conversion there and tenofovir's
# re-entry into plasma, which no plasma TAF measurement can separate.
#
# COVARIATES
#   * CLcr: Cockcroft-Gault (Table 1 footnote), at the entered serum creatinine
#     (a child's on the adult scale) or, if blank, an assumed normal creatinine
#     for age and sex (0.9 mg/dL for men, 0.8 for women, from 18 years), at the
#     pharmacokinetic weight with the switch on and at total weight with it
#     off.  The linear term is used at every CLcr, as published (Shafer,
#     2026-11-30, with the label's study in front of him): it stays positive,
#     29% of the reference at no clearance.  It UNDERREADS severe impairment:
#     the Vemlidy label's single-dose study (Table 8) gives tenofovir AUCinf
#     0.34 mcg.h/mL at CLcr >= 90 and 2.07 at 15-29, 6.1 times, where this term
#     gives about 2.5 times; Thoueille's patients went no lower than 33 mL/min.
#   * Age: held at 18 below (ADULT_AGE_TERM_FLOOR; the youngest studied was 19).
#   * Race and ethnicity (R/race.R): "Black or Hispano American" is the
#     Patient Profile's Race "Black" OR Hispanic or Latino ethnicity.  "Not
#     entered" is the reference (the cohort's White majority), the curve drawn
#     before the fields existed.  Asian patients (11) are the reference, as in
#     the source.
#   * Potent P-gp inhibitors (amiodarone, carvedilol, clarithromycin,
#     fluoxetine, itraconazole, methadone, quetiapine, rilpivirine,
#     risperidone, ritonavir, sertraline): held at none.  The Patient Profile
#     has no co-medication field.
#   * Cobicistat: not applied.  The model is TAF given alone (Vemlidy,
#     Descovy, Odefsey, Biktarvy: 25 mg).  For 10 mg TAF boosted by cobicistat
#     (Genvoya, Symtuza) Thoueille's F is 2.15, so the help page says to enter
#     21.5 mg, which this model treats exactly as Thoueille's boosted 10 mg.
#
# BODY SIZE.  CL_TFV carries weight inside Cockcroft-Gault, so it takes no
# size factor (never anchored: AGENTS.md, *Body size*).  V_TAF and CL_TAF have
# no size term: they take the fat-free-mass factors anchored at the 54
# patients whose TAF was measured (Table S1).  V_TFV has none either: it is
# anchored at the build set (Table 1).  Both cohorts print median heights.
#
# THE METABOLITE.  Thoueille's doses and concentrations are molar, so a mg of
# TAF forms 287.21/476.47 mg of tenofovir (tenofovir C9H14N5O4P, 287.21 g/mol;
# TAF free base C21H29N6O5P, 476.47 g/mol, the label's hemifumarate 534.50
# less half a fumaric acid, 58.04).
#
# CHECKS (label, Vemlidy, Gilead, NDA 208464, DailyMed 2025-07-25)
#   * Table 6, 25 mg daily in adults with hepatitis B (n = 8): tenofovir AUCtau
#     0.40 mcg.h/mL; this model, at 70 kg, 35 years and a normal creatinine
#     (CLcr 113 mL/min), 25 x 0.6028 / 42.2 / (1 + 0.707 x 0.13) / (1 + 0.250
#     x 16/51) = 0.30, a quarter low; at Thoueille's reference (CLcr 100, 51 y)
#     0.36.  TAF AUCtau 0.27 mcg.h/mL against 25/211 = 0.12, less than half:
#     Thoueille's TAF rests on sparse samples drawn within 6 h of a dose in 54
#     patients, and the label's study gave Vemlidy with food, which raises TAF's
#     AUC 1.65-fold (label Table 5).  Thoueille's tenofovir does not depend on
#     this: CL_TAF is all conversion, so tenofovir's exposure is F/CL_TFV.
#   * Table 8, single 25 mg, CLcr >= 90 (n = 13): tenofovir AUCinf 0.34
#     mcg.h/mL; this model at CLcr 115 and age 35, 0.30.  At 15-29 mL/min see
#     COVARIATES.
#   * Thoueille's terminal tenofovir half-life, 46 h; the label's about 32 h.
#     This model, at CLcr 100 and age 51: ln 2 x 2380/42.2 = 39 h.
#
# PREGNANCY.  Yu Y, Brooks KM, Doncel GF, et al., Clin Pharmacokinet 2026
# (PMID 41222898, read on the PDF): pregnant women in IMPAACT P1026s and
# IMPAACT 2026.  In the TAF arms (25 mg without cobicistat), TAF's
# bioavailability fell 5.1% in the third trimester (17.3% in the second); in
# the TDF arm, tenofovir's apparent clearance rose 13.1% in the third
# trimester.  Both are applied with Pregnant ticked: TAF's F x 0.949, and
# tenofovir's CL x 1.131 when the serum creatinine is left blank.  Yu's model
# had no renal covariate, so the 13.1% carries the rise in filtration: a
# measured pregnant creatinine already carries it through the CLcr term, and
# the factor is then not applied, as pregnancyGfrFactor() is not.  The CLcr
# term is NOT given pregnancyGfrFactor instead, which at a CLcr of 100 would
# raise the clearance 35%, nearly three times what Yu measured.  [decision] for Shafer: this
# takes a measured clearance change from TDF's arm (it carries TDF's own F)
# for tenofovir formed from TAF; the alternative is pregnancyGfrFactor on the
# CLcr term.
#
# References
# ----------
# Thoueille P et al., J Antimicrob Chemother 2023;78:1433-1443.
#   https://doi.org/10.1093/jac/dkad103
# Yu Y et al., Clin Pharmacokinet 2026 (PMID 41222898).
# Vemlidy (tenofovir alafenamide) tablets, US prescribing information, Gilead
#   Sciences, NDA 208464.
# -----------------------------------------------------------------------------
TAF_KA        <- 2        # /h, fixed
TAF_CL        <- 211      # L/h, conversion to tenofovir
TAF_V         <- 49.8     # L
TFV_CL        <- 42.2     # L/h at CLcr 100 mL/min and age 51 years
TFV_V         <- 2380     # L
TFV_CRCL_REF  <- 100      # mL/min
TFV_CRCL_THETA <- 0.707
TFV_AGE_REF   <- 51       # years, the build set's median
TFV_AGE_THETA <- -0.250
TFV_BLACK_HISPANIC <- 0.122
TFV_PGP_THETA <- -0.116   # potent P-gp inhibitors; held at none
TAF_COBICISTAT_THETA <- 1.15   # F = 1 + 1.15 with cobicistat; not applied
TAF_MW        <- 476.47   # g/mol, free base
TFV_MW        <- 287.21   # g/mol
# Yu 2026, third trimester against non-pregnant women
TAF_PREGNANCY_F  <- 1 - 0.051
TFV_PREGNANCY_CL <- 1 + 0.131
TFV_PREGNANCY_SOURCE <- paste0(
  "Yu Y, Brooks KM, Doncel GF, et al. Clin Pharmacokinet 2026. ",
  "https://pubmed.ncbi.nlm.nih.gov/41222898/")
# The 54 patients whose TAF was measured (supplement Table S1)
TAF_COHORT <- list(weight = 75, height = 172, age = 62, men = 45, women = 9)
# The build set (Table 1)
TFV_COHORT <- list(weight = 74, height = 173, age = 51, men = 339, women = 147)

#' Tenofovir alafenamide, oral (Thoueille 2023)
#'
#' One compartment of plasma TAF after first-order absorption, converted
#' entirely to plasma tenofovir (\code{tenofovir}); see the header of
#' \code{R/drugs_tenofovirAlafenamide.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value; read by the tenofovir formed
#' @param pregnant is the patient pregnant?  \code{TRUE} lowers TAF's
#'   bioavailability (and raises tenofovir's clearance) by Yu 2026's third
#'   trimester estimates.
#' @param race,ethnicity the Patient Profile's race and ethnicity
#'   (\code{RACE_VALUES}, \code{ETHNICITY_VALUES}); read by the tenofovir
#'   formed
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
tenofovirAlafenamide <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                 creatinine = NULL, race = RACE_DEFAULT,
                                 ethnicity = ETHNICITY_DEFAULT, pregnant = FALSE)
{
  checkRace(race)
  checkEthnicity(ethnicity)
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, TAF_COHORT))
  v1  <- TAF_V * size$volume
  cl1 <- TAF_CL * size$clearance / 60
  f   <- if (isTRUE(pregnant)) TAF_PREGNANCY_F else 1

  default <- list(
    v1  = v1,
    v2  = 1,                     # one compartment
    v3  = 1,
    cl1 = cl1,
    cl2 = 0,
    cl3 = 0,
    ka_PO = TAF_KA / 60,
    bioavailability_PO = f,      # apparent parameters, 25 mg without cobicistat
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Thoueille P et al., J Antimicrob Chemother 2023;78:1433-1443, supplement ",
    "Table S3 (Swiss HIV Cohort Study, 486 people with HIV): TAF absorbed at 2 /h ",
    "(fixed) into V/F 49.8 L, converted entirely to tenofovir at CL/F 211 L/h; ",
    "F 1 for 25 mg without cobicistat. Plasma TAF. https://doi.org/10.1093/jac/dkad103")
  if (isTRUE(pregnant))
    reference <- paste0(reference, "; ", pregnancyReference(
      "TAF bioavailability x 0.949, the third trimester", TFV_PREGNANCY_SOURCE))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    # Not a prodrug whose effect is on the metabolite's row: the active moiety
    # is intracellular tenofovir diphosphate, which is not plotted
    # (R/help-drugs.R reads this)
    prodrug = FALSE,
    metabolite = list(
      name              = "tenofovir",
      kFormation        = cl1 / v1,        # all of TAF's clearance
      firstPassFraction = 0,
      mwRatio           = TFV_MW / TAF_MW
    )
  )
}

#' Tenofovir's apparent clearance after TAF (Thoueille 2023)
#'
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min
#' @param age years
#' @param blackOrHispanic logical
#' @returns CL/F in L/h
#' @keywords internal
tenofovirClearance <- function(crcl, age, blackOrHispanic = FALSE)
{
  a <- max(age, ADULT_AGE_TERM_FLOOR)
  TFV_CL *
    (1 + TFV_CRCL_THETA * (crcl - TFV_CRCL_REF) / TFV_CRCL_REF) *
    (1 + TFV_AGE_THETA * (a - TFV_AGE_REF) / TFV_AGE_REF) *
    (if (isTRUE(blackOrHispanic)) 1 + TFV_BLACK_HISPANIC else 1)
}

#' Tenofovir formed from tenofovir alafenamide (Thoueille 2023)
#'
#' One compartment, apparent parameters; formed by
#' \code{tenofovirAlafenamide()}.  See the header of
#' \code{R/drugs_tenofovirAlafenamide.R}.
#'
#' @inheritParams tenofovirAlafenamide
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
tenofovir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                      creatinine = NULL, race = RACE_DEFAULT,
                      ethnicity = ETHNICITY_DEFAULT, pregnant = FALSE)
{
  race <- checkRace(race)
  ethnicity <- checkEthnicity(ethnicity)
  blackOrHispanic <- identical(race, RACE_BLACK) || ethnicityIsHispanic(ethnicity)
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, TFV_COHORT))
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  scr  <- adultEquivalentCreatinine(creatinine, age, sex)
  crcl <- creatinineClearanceCG(pkW, age, sex, scr)                  # mL/min
  # Yu's model had no renal covariate, so its pregnancy factor carries the
  # rise in filtration: a measured pregnant creatinine already does
  pregnancyCl <- if (isTRUE(pregnant) && is.null(creatinine)) TFV_PREGNANCY_CL else 1
  cl   <- tenofovirClearance(crcl, age, blackOrHispanic) * pregnancyCl  # L/h

  default <- list(
    v1  = TFV_V * size$volume,
    v2  = 1,                     # one compartment
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  creatinineNote <- if (is.null(creatinine))
    paste0("assumed normal serum creatinine ", format(scr), " mg/dL")
  else
    paste0("serum creatinine ", format(creatinine), " mg/dL")
  reference <- paste0(
    "Thoueille P et al., J Antimicrob Chemother 2023;78:1433-1443, supplement ",
    "Table S3: tenofovir formed from TAF, V/F 2380 L, CL/F 42.2 L/h x (1 + 0.707 ",
    "(CLcr - 100)/100) x (1 - 0.250 (age - 51)/51) x 1.122 if Black or Hispanic ",
    "American, P-gp inhibitors and cobicistat not applied; Cockcroft-Gault CLcr ",
    format(round(crcl)), " mL/min at the ", creatinineNote,
    ". https://doi.org/10.1093/jac/dkad103")
  if (pregnancyCl != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      "tenofovir clearance x 1.131, the third trimester", TFV_PREGNANCY_SOURCE))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
