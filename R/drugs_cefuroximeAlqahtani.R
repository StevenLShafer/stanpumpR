# -----------------------------------------------------------------------------
# Cefuroxime, intravenous: Alqahtani 2018, adults having cardiac surgery
# (the adults' candidate of the cefuroxime group, R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma cefuroxime.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer (docs/library-
# expansion/plan.csv, Antibiotics); read on the PDF he supplied that day
# (papers/pending-work.csv).
#
# SOURCE
# ======
# Alqahtani S, Abouelkheir M, Alsultan A, et al.  Population pharmacokinetic
# model-based evaluation of standard dosing regimens for cefuroxime used in
# coronary artery bypass graft surgery with cardiopulmonary bypass.
# Antimicrob Agents Chemother 2018;62:e02241-17 (PMID 29358296).  78 adults
# at King Saud University Medical City, Riyadh, given 1.5 g before incision
# (again on bypass if surgery passed 4 h), then 1.5 g every 12 h or 1 g every
# 8 h for 48 h; 468 samples from the RADIAL ARTERY (AGENTS.md, arterial
# pharmacokinetics are preferred); HPLC; Monolix 4.4.
#
# Table 2, final model (read on the page image):
#
#     CL = 3.43 L/h x (CLCR / 78.5)^0.56     (footnote b)
#     V1 = 3.88 L, Q = 22.2 L/h, V2 = 5.7 L
#
# CLCR is Cockcroft-Gault (Methods), here at the pharmacokinetic weight with
# the switch on and total weight with it off, as cefazolin's is.  Table 1:
# age 54.2 +/- 13.2 years (18-80), weight 76.7 +/- 14.7 kg (41-111.8), BMI
# 28.6, CLCR 78.5 +/- 24 mL/min (28.3-125), 76% men.
#
# RENAL FLOOR ([decision], Claude Code 2026-11-30, the recommendation put to
# Shafer that day, unanswered): the power term reaches zero clearance at no
# renal function, so CLCR is held at 1 mL/min or more: CL 0.29 L/h, a
# half-life of about 23 h, near what is reported in anuria.  Nothing above
# 1 mL/min changes.  No upper hold: the source simulated up to 125 mL/min.
#
# BODY SIZE: CL carries the weight inside Cockcroft-Gault and takes no size
# factor (AGENTS.md, a renal term with weight inside is never anchored).  V1,
# Q and V2 have no size term and take the fat-free-mass factors anchored at
# the cohort's typical patient: 76.7 kg, 54.2 years, BMI 28.6, 59 men and 19
# women (76% of 78).  With the switch off they are the published values.
#
# PREGNANCY: CLCR x 1.5 with the creatinine blank (pregnancyGfrFactor), so CL
# x 1.5^0.56 = 1.26; Philipson and Stiernstedt's paired cefuroxime study
# (quoted in papers/digests/PMID_28391404.md, Table 4) measured 15.5 L/h at
# term against 11.9 outside pregnancy, 1.30.
# BAND AND THRESHOLD: R/antibioticThresholds.R, the group's row: free drug at
# the S. aureus ECOFF, 4 mg/L, at 50% binding 8 mg/L of total drug; no band
# (no MBC source read, R/antibioticMbc.R).
# DOSE BASIS: cefuroxime (as the sodium salt is labelled), mg.
#
# Reference: https://doi.org/10.1128/AAC.02241-17
# -----------------------------------------------------------------------------

CEFUROXIME_ALQAHTANI <- list(cl = 3.43, crclRef = 78.5, crclExp = 0.56,
                             v1 = 3.88, q = 22.2, v2 = 5.7, crclMin = 1)
CEFUROXIME_ALQAHTANI_COHORT <- list(groups = list(
  list(weight = 76.7, bmi = 28.6, age = 54.2, men = 59, women = 0),
  list(weight = 76.7, bmi = 28.6, age = 54.2, men = 0, women = 19)))

#' Cefuroxime, adults having cardiac surgery (Alqahtani 2018)
#'
#' Two compartments, clearance a power of the Cockcroft-Gault creatinine
#' clearance; the adults' candidate of the \code{cefuroxime} group.  See the
#' header of \code{R/drugs_cefuroximeAlqahtani.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cefuroximeAlqahtani <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                creatinine = NULL, pregnant = FALSE)
{
  p <- CEFUROXIME_ALQAHTANI
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, CEFUROXIME_ALQAHTANI_COHORT))
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- creatinineClearanceCG(pkW, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex)) * gfrPregnancy
  crcl <- max(crcl, p$crclMin)
  default <- list(
    v1 = p$v1 * size$volume, v2 = p$v2 * size$volume, v3 = 1,
    cl1 = p$cl * (crcl / p$crclRef)^p$crclExp / 60,
    cl2 = p$q * size$clearance / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Alqahtani 2018 (78 adults having CABG on cardiopulmonary bypass, arterial samples): ",
    "two compartments, CL 3.43 L/h x (CrCl/78.5)^0.56 with CrCl Cockcroft-Gault (",
    round(crcl), " mL/min, ",
    if (is.null(creatinine)) "assumed normal creatinine" else "entered creatinine",
    "; held at 1 mL/min or more), V1 3.88 L, Q 22.2 L/h, V2 5.7 L. Total cefuroxime. ",
    "https://doi.org/10.1128/AAC.02241-17")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("CrCl x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)")))
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
