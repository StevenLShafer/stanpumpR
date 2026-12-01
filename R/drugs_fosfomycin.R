# -----------------------------------------------------------------------------
# Fosfomycin, intravenous (CONTEPO): Edwina 2023, healthy men
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Plasma fosfomycin, which is not bound
# to plasma proteins.  Drafted by Claude Code, 2026-12-01, at the request of
# Steven L. Shafer; read in full from PubMed Central (PMC10229474).
#
# SOURCE
# ======
# Edwina AE, Koch BCP, Muller AE, al Jalali V, Matzneller P, Zeitlinger M,
# Sassen SDT.  Population plasma and urine pharmacokinetics and the
# probability of target attainment of fosfomycin in healthy male volunteers.
# Eur J Clin Pharmacol 2023;79:787-797 (doi 10.1007/s00228-023-03477-5, PMID
# 37060459).  Eight healthy men (Table 1: 36.5 years, 23-42; 83.5 kg, 53-93;
# 181 cm; serum creatinine 0.91 mg/dL; CKD-EPI eGFR 120 mL/min), 8 g IV over
# 30 min every 8 h and, crossed over, 8 g then 1 g/h for 18 h; 176 plasma and
# 86 urine samples; NONMEM FOCE-I.  Table 2:
#
#     two compartments, CL = 6.34 L/h x (eGFR/120)^0.774,
#     Vc 10.2 L, Q 11.8 L/h, Vp 9.74 L
#
# eGFR is the CKD-EPI equation in mL/min, not indexed to 1.73 m2; the paper
# was written in 2022, before the 2021 equation was in use there, and its
# median creatinine and eGFR agree with the 2009 equation de-indexed by body
# surface area, egfrDeindexed() (R/renalFunction.R), which is used here, on
# the entered creatinine or, blank, the assumed normal one for age and sex.
# Nearly all the clearance is renal (the estimate of nonrenal clearance was
# negligible).
#
# THE LABEL (CONTEPO, Meitheal, NDA 212271, 2025, sec. 12.3): healthy adults,
# 6 g over 1 h: AUC 734 mg h/L (8.2 L/h), total clearance 8.5 L/h, volume
# 27 L, half-life 2.8 h, no protein binding.  This model gives the reference
# man (35 years, 70 kg, 170 cm, eGFR 115 mL/min) 6.1 L/h, a quarter lower, and
# a steady-state volume of 17 L against the label's 27 L.  Wenzler 2017,
# quoted by Edwina, found 7.8 L/h.  [decision] for Shafer: eight men is a small
# source, and the label's clearance is higher.
#
# BODY SIZE: clearance carries its own size through the de-indexed eGFR (body
# surface area inside), so it takes no further factor; Vc, Q and Vp, which
# have no size term, take the fat-free-mass factors anchored at the cohort
# (eight men, 83.5 kg, 181 cm, 36.5 years).  With the switch off the published
# values.  The label finds no effect of weight once renal function is
# accounted for.
#
# NOT OFFERED: oral fosfomycin tromethamine (Monurol, 3 g sachet), which needs
# an absorption source (papers/pending-work.csv).
#
# PREGNANCY: the rise in filtration through the eGFR term (x 1.5 with the
# creatinine blank); no human pregnancy pharmacokinetics was found.
# THRESHOLD: R/antibioticThresholds.R (E. coli, EUCAST iv 8 mg/L); no band
# (R/antibioticMbc.R).  DOSE BASIS: grams of fosfomycin, as CONTEPO is
# labelled (6 g of fosfomycin = 7.9 g of the disodium salt).
#
# Reference: https://doi.org/10.1007/s00228-023-03477-5
# -----------------------------------------------------------------------------

FOSFOMYCIN_EDWINA <- list(cl = 6.34, egfrRef = 120, clEgfr = 0.774,
                          v1 = 10.2, q = 11.8, v2 = 9.74)
FOSFOMYCIN_EDWINA_COHORT <- list(weight = 83.5, height = 181, age = 36.5,
                                 men = 8, women = 0)

#' Fosfomycin (Edwina 2023)
#'
#' Intravenous fosfomycin: two compartments, the de-indexed CKD-EPI eGFR on
#' clearance.  See the header of \code{R/drugs_fosfomycin.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine, mg/dL; NULL for the assumed normal one
#' @param pregnant third trimester (the rise in filtration)
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
fosfomycin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       creatinine = NULL, pregnant = FALSE)
{
  p <- FOSFOMYCIN_EDWINA
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, FOSFOMYCIN_EDWINA_COHORT))
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  egfr <- egfrDeindexed(weight, height, age, sex,
                        adultEquivalentCreatinine(creatinine, age, sex)) * gfrPregnancy
  default <- list(
    v1 = p$v1 * size$volume, v2 = p$v2 * size$volume, v3 = 1,
    cl1 = p$cl * (egfr / p$egfrRef)^p$clEgfr / 60,
    cl2 = p$q * size$clearance / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Edwina 2023 (8 healthy men, IV): two compartments, CL 6.34 L/h x (eGFR/120)^0.774 (CKD-EPI ",
    "eGFR ", round(egfr), " mL/min from the ",
    if (is.null(creatinine)) "assumed normal" else "entered", " creatinine), Vc 10.2 L, ",
    "Q 11.8 L/h, Vp 9.74 L",
    if (isTRUE(adjustToFFM)) " (volumes and Q scaled by fat-free mass about the study's men)" else "",
    ". Fosfomycin is not protein bound. https://doi.org/10.1007/s00228-023-03477-5",
    if (isTRUE(pregnant) && gfrPregnancy != 1) paste0("; ", pregnancyReference(
      paste0("eGFR x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)"))) else "")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
