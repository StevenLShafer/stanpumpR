# -----------------------------------------------------------------------------
# Ciprofloxacin, intravenous: Guo 2022, critically ill adults
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma ciprofloxacin.  Drafted
# by Claude Code, 2026-12-01, at the request of Steven L. Shafer; read in full
# from PubMed Central (PMC9249715).
#
# SOURCE
# ======
# Guo T, Abdulla A, Koch BCP, van Hasselt JGC, Endeman H, Schouten JA, Elbers
# PWG, Bruggemann RJM, van Hest RM; Dutch Antibiotic PK/PD Collaborators.
# Pooled population pharmacokinetic analysis for exploring ciprofloxacin
# pharmacokinetic variability in intensive care patients.  Clin
# Pharmacokinet 2022;61:869-879 (doi 10.1007/s40262-022-01114-5, PMID
# 35262847).  140 ICU patients from three Dutch studies (Table 1: 67 years,
# 59-74; 80 kg, 69-93; 66% men; MDRD eGFR 59, 37-96 mL/min/1.73 m2; albumin
# 25 g/L; 8% on CVVH), 1,094 total plasma concentrations after 400 mg IV
# twice or three times daily over 30-60 min; NONMEM FOCE-I.  Equations 3-6
# and Table 2:
#
#     CL = 14.7 L/h x (WT/70)^0.75 x [1 + 0.008 x (eGFR - 58.64)]
#     V1 = 61.2 L x WT/70,  Q = 44.9 L/h x (WT/70)^0.75,  V2 = 71.6 L x WT/70
#
# eGFR is the MDRD equation in mL/min/1.73 m2 (not de-indexed), from the
# entered serum creatinine or, blank, the assumed normal one for age and sex
# (egfrMDRD() on adultEquivalentCreatinine()).  The bracket stays positive
# for any eGFR above -66, so for every patient.  Age, sex, albumin, SOFA and
# CVVH were tested and not retained; the weight terms were fixed before the
# fit.
#
# THE POPULATION, AND THE LABEL.  Intravenous ciprofloxacin is given almost
# only in hospital, so the ICU model is drawn for every patient.  It is not
# the clearance of a healthy adult: the injection label (Sagent ANDA 078252,
# 2026, sec. 12.3) gives a total clearance "around 35 L/hr" and, after 400 mg
# IV every 12 h, AUC0-24 25.4 mg h/L at steady state (31.5 L/h); this model
# gives a 35-year-old 70 kg man with a normal creatinine (MDRD eGFR 96)
# 19.1 L/h, so 65% more exposure than the label's volunteers.
# Guo's own Table 3 shows a quarter's difference between its three ICU
# studies (12.6-16.6 L/h).  [decision] for Shafer: keep the ICU model for
# every patient (this file), or add a healthy-volunteer candidate for
# patients outside the ICU.
#
# NOT OFFERED: oral ciprofloxacin (absolute F 70-80%, label), which needs an
# absorption source; papers/pending-work.csv.
#
# BODY SIZE: the source's own weight terms on every parameter, at the
# pharmacokinetic weight with the switch on and total weight with it off; no
# cohort anchoring.  A child is extrapolated from adults (the plan's
# neonatal and paediatric models, Zhao 2014 and Thuo 2011, were not read).
# PREGNANCY: the rise in filtration through the eGFR term (x 1.5 with the
# creatinine blank); no human pregnancy pharmacokinetics was found.
# THRESHOLD: R/antibioticThresholds.R (P. aeruginosa, EUCAST 0.5 mg/L free);
# no band (R/antibioticMbc.R).  DOSE BASIS: mg of ciprofloxacin, as the
# injection is labelled.
#
# Reference: https://doi.org/10.1007/s40262-022-01114-5
# -----------------------------------------------------------------------------

CIPROFLOXACIN_GUO <- list(cl = 14.7, egfrSlope = 0.008, egfrRef = 58.64,
                          v1 = 61.2, q = 44.9, v2 = 71.6)

#' Ciprofloxacin (Guo 2022)
#'
#' Intravenous ciprofloxacin in critically ill adults: two compartments,
#' allometric weight, MDRD eGFR on clearance.  See the header of
#' \code{R/drugs_ciprofloxacin.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine, mg/dL; NULL for the assumed normal one
#' @param pregnant third trimester (the rise in filtration)
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
ciprofloxacin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          creatinine = NULL, pregnant = FALSE)
{
  p <- CIPROFLOXACIN_GUO
  w <- (if (isTRUE(adjustToFFM))
    pkSizeFactors(weight, height, age, sex, adjustToFFM)$pkWeight else weight) / 70
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  egfr <- egfrMDRD(age, sex, adultEquivalentCreatinine(creatinine, age, sex)) * gfrPregnancy
  default <- list(
    v1 = p$v1 * w, v2 = p$v2 * w, v3 = 1,
    cl1 = p$cl * w^0.75 * (1 + p$egfrSlope * (egfr - p$egfrRef)) / 60,
    cl2 = p$q * w^0.75 / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Guo 2022 (140 ICU patients, IV): two compartments, CL 14.7 L/h x (weight/70)^0.75 x ",
    "[1 + 0.008 x (MDRD eGFR - 58.64)] (eGFR ", round(egfr), " mL/min/1.73 m2 from the ",
    if (is.null(creatinine)) "assumed normal" else "entered", " creatinine), V1 61.2 L, ",
    "Q 44.9 L/h and V2 71.6 L per 70 kg. Total ciprofloxacin. ",
    "https://doi.org/10.1007/s40262-022-01114-5",
    if (isTRUE(pregnant) && gfrPregnancy != 1) paste0("; ", pregnancyReference(
      paste0("eGFR x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)"))) else "")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
