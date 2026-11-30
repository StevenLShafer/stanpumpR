# -----------------------------------------------------------------------------
# Cefuroxime, intravenous: Mouton 2025, critically ill adults (a candidate of
# the cefuroxime group, R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma cefuroxime.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer; read on the PDF
# and supplement he supplied that day (papers/pending-work.csv).
#
# SOURCE
# ======
# Mouton (and colleagues).  Population pharmacokinetics and optimized dosing
# of cefuroxime in critically ill patients.  Br J Clin Pharmacol 2025 (doi
# 10.1002/bcp.70144, PMID 40545248).  20 ICU adults (Table 1: 69 years
# [65-75], 29-86; 85 kg [75-100], 55-120; 10 men), 750 or 1500 mg every 8 h,
# six samples over one interval from a central venous or arterial catheter;
# NONMEM 7.5.  Supplement Table S2 and the control stream:
#
#     CL = 8.0 L/h x MDRD / 93     (MDRD absolute, not indexed: mL/min)
#     V1 = 6.3 L x FFM/58.2, V2 = 14.3 L x FFM/58.2, Q = 26.5 L/h x (FFM/58.2)^0.75
#
# with FFM Janmahasatian's (the control stream's equation).  The control
# stream labels 58.2 kg the FFM of a 70 kg, 180 cm man, but its own equation
# gives him 57.2 kg; the printed 58.2 is used, as the parameters were fitted
# with it.  The eGFR is the MDRD eGFR (175 constant) times BSA/1.73 (the
# supplement; the BSA formula is not named, Du Bois taken).
#
# BODY SIZE: the source's own FFM terms, kept as fitted, from total weight in
# both switch positions (an FFM computed from the pharmacokinetic weight would
# count the adjustment twice); CL's size is inside the absolute eGFR.
# PREGNANCY: eGFR x 1.5 with the creatinine blank (pregnancyGfrFactor).
# THRESHOLD: the group's (R/antibioticThresholds.R); no band.
#
# Reference: https://doi.org/10.1002/bcp.70144
# -----------------------------------------------------------------------------

CEFUROXIME_MOUTON <- list(cl = 8.0, egfrRef = 93, v1 = 6.3, v2 = 14.3, q = 26.5,
                          ffmRef = 58.2)

#' Cefuroxime, critically ill adults (Mouton 2025)
#'
#' Two compartments, clearance proportional to the absolute MDRD eGFR, the
#' rest scaled by fat-free mass; a candidate of the \code{cefuroxime} group.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cefuroximeMouton <- function(weight, height, age, sex, adjustToFFM = TRUE,
                             creatinine = NULL, pregnant = FALSE)
{
  p <- CEFUROXIME_MOUTON
  ffm <- lbwJanmahasatian(weight, height, sex) / p$ffmRef
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  egfr <- egfrMDRD(age, sex, adultEquivalentCreatinine(creatinine, age, sex)) *
    bsaDuBois(weight, height) / 1.73 * gfrPregnancy
  default <- list(
    v1 = p$v1 * ffm, v2 = p$v2 * ffm, v3 = 1,
    cl1 = p$cl * egfr / p$egfrRef / 60,
    cl2 = p$q * ffm^0.75 / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Mouton 2025 (20 critically ill adults): two compartments, CL 8.0 L/h x eGFR/93 with ",
    "eGFR the absolute MDRD (", round(egfr), " mL/min, ",
    if (is.null(creatinine)) "assumed normal creatinine" else "entered creatinine",
    "), V1 6.3 L, V2 14.3 L and Q 26.5 L/h by fat-free mass. Total cefuroxime. ",
    "https://doi.org/10.1002/bcp.70144")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("eGFR x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)")))
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
