# -----------------------------------------------------------------------------
# Remdesivir, intravenous (Veklury), forming GS-441524: Roberts 2025
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of remdesivir (the label's basis), concentrations in ng/mL of
# remdesivir and of its nucleoside metabolite GS-441524 in plasma (the CSV's
# Concentration.Units "ng").  Concentration only.  Drafted by Claude Code,
# 2026-12-01, at the request of Steven L. Shafer ("go on to ... remdesivir";
# docs/library-expansion/plan.csv, Antivirals: "COVID-19; its nucleoside
# metabolite GS-441524").  Every number below was read in the full text in
# PubMed Central (PMC12064607): the Methods, Table 1, the covariate equations
# and Table 2.
#
# SOURCE
# ======
# Roberts JA et al.  Population pharmacokinetic modelling of remdesivir and
# its metabolite GS-441524 in hospitalised patients with COVID-19.  Clin
# Pharmacokinet 2025 (PMID 40261493, doi 10.1007/s40262-025-01496-2).  33
# adults in four Australian hospitals, 2021-2022, on the licensed regimen
# (200 mg over 60 min, then 100 mg daily over 60 min); 25 for building the
# model (15 men and 10 women, median age 69 years, range 25-97; weight 92 kg,
# range 44-132; BMI 30; CKD-EPI eGFR 72 mL/min/1.73 m2, range 34-124) and 8 for
# its external validation (median prediction error -15.2%).  Patients with an
# eGFR below 30 were excluded.  49 remdesivir and 153 GS-441524
# concentrations, LC-MS/MS, LLOQ 5 ng/mL; Monolix.  The model is MOLAR:
# "concentration data were converted from ng/mL to uM" with molecular weights
# 602.585 (remdesivir) and 291.26 (GS-441524).  Table 2, final model:
#
#     remdesivir, one compartment     CL 105 L/h,  V 121 L
#       "renal clearance of remdesivir was fixed to 10% of the total
#       remdesivir clearance", so 90% of it is metabolism
#     GS-441524, one compartment      CL/fm 15.9 x (eGFR/80)^1.12 L/h
#                                     V/fm  429 x (age/68.5)^-1.15 L
#     fm, the fraction of the remdesivir metabolised that becomes GS-441524,
#     is not identified: the metabolite's parameters are apparent (divided by
#     fm), so the formation here is 90% of remdesivir's clearance, and fm sits
#     inside the metabolite's apparent volume and clearance.
#
# The Discussion quotes remdesivir clearance "(96.2 L/h)" and volume "(90.3
# L)", which differ from Table 2's 105 L/h and 121 L; Table 2's fitted values
# are used (its bootstrap medians, 100 and 111, are near them).  Remdesivir's
# own half-life is 121 ln 2 / 105 = 0.80 h (the label: about 1 h), so its
# curve is gone within hours of each infusion and the metabolite carries the
# exposure (label half-life 27 h).
#
# In the library's metabolite interface (getDrugPK()), kFormation =
# 0.9 x CL/V and mwRatio = 291.26 / 602.585 turns mg of remdesivir cleared by
# metabolism into mg of GS-441524 formed, mole for mole; GS-704277, the
# intermediate, is not carried (the source does not model it).
# METABOLITE_FORMATION_BASIS "joint": formation and the metabolite's apparent
# disposition come from the one source.
#
# COVARIATES.  eGFR on GS-441524's clearance (CKD-EPI 2021, the race-free
# equation of Inker 2021, which the Methods cite for it, reference 13; from
# the Patient Profile's serum creatinine, or the assumed normal creatinine for
# the patient's age and sex when it is blank).
# Below the studied 34 mL/min/1.73 m2 the power is extrapolated: GS-441524 is
# cleared by filtration and secretion (label: 49% of the dose in urine), and
# the label reports its exposure rising in severe renal impairment.  Age on
# GS-441524's volume, floored at 25 years, the youngest patient studied
# (AGENTS.md, Age terms).
#
# BODY SIZE.  No parameter carries a size term (weight, height and BMI were
# tested and not kept, which by AGENTS.md, *Every parameter is scaled*, is no
# reason to leave them fixed), so every volume and clearance takes the
# fat-free-mass factors anchored at the model-building cohort: 15 men and 10
# women, median 69 years and 92 kg, height from the median BMI of 30 (175
# cm).  The eGFR is indexed to 1.73 m2, so the clearance takes the size
# factor too.  With the switch off the published values are used at every
# weight.  Children (the label doses from birth and 1.5 kg) are an
# extrapolation.
#
# CHECKS
#   * The source's own: at 70 years and eGFR 80, the standard regimen's
#     GS-441524 trough on day 5 is 0.26 uM in the paper's simulation, 76
#     ng/mL; this model gives about the same (pinned in the test).
#   * The Veklury label (section 12.3, Table 13, population PK in 147 adults
#     with COVID-19, 100 mg over 30 min): GS-441524 AUCtau 2410 ng.h/mL, Cmax
#     143, Ctrough 61.5 ng/mL; remdesivir Cmax 2700 ng/mL.  At steady state the
#     metabolite's AUC is 100 x 0.9 x 291.26/602.585 / 15.9 mg.h/L = 2740
#     ng.h/mL at eGFR 80, 14% above the label's (the label's patients were
#     younger, its eGFR not given).
#   All pinned in tests/testthat/test-drugs-remdesivir.R.
#
# NOT MODELLED.  GS-704277, the intracellular triphosphate GS-443902 (the
# active moiety), the vehicle (sulfobutylether-beta-cyclodextrin, which
# accumulates in renal impairment), hepatic impairment and interactions.
#
# PREGNANCY.  Unchanged: the label (Table 14, IMPAACT 2032) and Brooks 2024
# found exposures in pregnancy similar to non-pregnant women.
#
# References
# ----------
# Roberts JA et al., Clin Pharmacokinet 2025.
#   https://doi.org/10.1007/s40262-025-01496-2
# Veklury (remdesivir) injection, US prescribing information, Gilead.
# -----------------------------------------------------------------------------
REMDESIVIR_ROBERTS <- list(
  cl = 105, v = 121,                 # remdesivir, L/h and L
  renalShare = 0.10,                 # fixed by the source
  clm = 15.9, vm = 429,              # GS-441524, CL/fm L/h and V/fm L
  egfrRef = 80, egfrPower = 1.12,
  ageRef = 68.5, agePower = -1.15, ageFloor = 25,
  mwRatio = 291.26 / 602.585         # GS-441524 over remdesivir
)
REMDESIVIR_COHORT <- list(weight = 92, age = 69, men = 15, women = 10, bmi = 30)

remdesivirSize <- function(weight, height, age, sex, adjustToFFM)
  pkSizeFactors(weight, height, age, sex, adjustToFFM,
                legacyVolume = 1, legacyClearance = 1,
                cohort = do.call(cohortSizeFactors, REMDESIVIR_COHORT))

#' Remdesivir, intravenous (Roberts 2025)
#'
#' One compartment forming GS-441524; see the header of
#' \code{R/drugs_remdesivir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
remdesivir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- REMDESIVIR_ROBERTS
  size <- remdesivirSize(weight, height, age, sex, adjustToFFM)
  v1 <- p$v * size$volume
  cl1 <- p$cl * size$clearance / 60
  default <- list(
    v1  = v1,
    v2  = 1,
    v3  = 1,
    cl1 = cl1,
    cl2 = 0,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Roberts JA et al., Clin Pharmacokinet 2025 (25 adults hospitalised with ",
    "COVID-19): remdesivir one compartment, CL 105 L/h, V 121 L, 90% forming ",
    "GS-441524 (one compartment, CL/fm 15.9 L/h x (eGFR/80)^1.12, V/fm 429 L x ",
    "(age/68.5)^-1.15), molar. https://doi.org/10.1007/s40262-025-01496-2")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    metabolite = list(
      name              = "remdesivirGS441524",
      kFormation        = (1 - p$renalShare) * cl1 / v1,
      firstPassFraction = 0,
      mwRatio           = p$mwRatio
    )
  )
}

#' GS-441524, the nucleoside metabolite of remdesivir (Roberts 2025)
#'
#' One compartment, eGFR on clearance and age on volume; formed by
#' \code{remdesivir()}.  See the header of \code{R/drugs_remdesivir.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed
#'   normal value for the patient's age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
remdesivirGS441524 <- function(weight, height, age, sex, adjustToFFM = TRUE,
                               creatinine = NULL)
{
  p <- REMDESIVIR_ROBERTS
  size <- remdesivirSize(weight, height, age, sex, adjustToFFM)
  egfr <- egfrCKDEPI2021(age, sex, adultEquivalentCreatinine(creatinine, age, sex))
  clm <- p$clm * (egfr / p$egfrRef)^p$egfrPower
  vm <- p$vm * (max(age, p$ageFloor) / p$ageRef)^p$agePower
  default <- list(
    v1  = vm * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = clm * size$clearance / 60,
    cl2 = 0,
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
      "Roberts JA et al., Clin Pharmacokinet 2025 (GS-441524 formed from ",
      "remdesivir: one compartment, CL/fm 15.9 L/h x (eGFR/80)^1.12 with CKD-EPI 2021 ",
      "eGFR from the serum creatinine (an assumed normal value when blank), V/fm ",
      "429 L x (age/68.5)^-1.15, age floored at 25 years). ",
      "https://doi.org/10.1007/s40262-025-01496-2")
  )
}
