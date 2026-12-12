# -----------------------------------------------------------------------------
# Cetirizine, adults: two compartments derived from the FDA review of
# intravenous cetirizine (Quzyttir, NDA 211415) and its oral comparator
# -----------------------------------------------------------------------------
# A CANDIDATE OF THE CETIRIZINE GROUP (R/modelSelection.R): the drug a user
# doses is cetirizine, whose model the program chooses.  This model is chosen
# for adults; children get Pitsiu 2004 (R/drugs_cetirizinePitsiu.R).
#
# Units: time in minutes, volumes in litres, clearances in L/min; amounts in
# mg, plotted in ng/mL, total plasma cetirizine.
#
# Drafted by Claude Code, 2026-12-03, at the request of Steven L. Shafer
# ("Derive an adult cetirizine model from IV and oral data"), after a PubMed
# search of 2026-12-02 found no adult population or compartmental model of
# cetirizine (docs/library-expansion/plan.csv, the cetirizine row): the only
# adult model is Jeong 2024's levocetirizine, whose parameters are in a
# supplement not obtained, and Melander 2025 measured breast milk only.
#
# DERIVED, NOT FITTED (as methylene blue's model was derived from its label)
# ==========================================================================
# The sources, read 2026-12-02 and 2026-12-03:
# - FDA Multidisciplinary Review and Evaluation of NDA 211415 (Quzyttir,
#   reference ID 4501367), Table 16 (page 38, read on the page image): study
#   ETTAU-01 (CTN-P0-741), 24 healthy adults, crossover, fasted, 10 mg
#   cetirizine hydrochloride intravenously over 1 to 1.5 minutes against the
#   10 mg Zyrtec tablet.  Geometric least-squares means: IV Cmax 1162.16
#   ng/mL, AUC(0-inf) 2693.51 ng.h/mL; tablet Cmax 312.63 ng/mL, AUC(0-inf)
#   2617.06 ng.h/mL; IV/oral AUC ratio 102.92%.  The IV elimination half-life
#   is 7.7 h (page 39).
# - The Quzyttir label (DailyMed, Esteve, revised 8/2026, section 12.3; in
#   papers/labels): the 10 mg IV peak at 0.03 h (1.8 min); the oral tablet's
#   Tmax about 1 hour; half-life 8.3 h and CL/F about 53 mL/min across 146
#   volunteers; protein binding 93%.
#
# Five numbers fix the model exactly, with no freedom left:
#   CL = 10 mg / 2693.51 ng.h/mL                     = 3.713 L/h
#   F  = 1 / 1.0292 (the IV/oral AUC ratio)           = 0.972
#   beta = ln 2 / 7.7 h (the IV terminal half-life)
#   the 10 mg IV injection over 1.25 min reaching 1162 ng/mL at 0.03 h
#   the tablet's peak 312.6 ng/mL at 1.0 h
# Solving for V1, Q, V2 (V2 from beta) and ka gives
#   V1 8.33 L, V2 25.41 L, Q 10.04 L/h, CL 3.713 L/h, ka 0.823 /h,
# a distribution half-life of 0.36 h and Vss 33.7 L (0.48 L/kg at 70 kg).
# The solution barely moves with the sampling time of the IV peak (V1 8.28 L
# at 2 min, 8.05 L at 3 min).  tests/testthat/test-drugs-cetirizine.R
# re-derives it by an independent matrix exponential.
#
# CHECKS (not used in the derivation)
# ===================================
# - Vss 33.7 L, 0.48 L/kg: the old Zyrtec prescribing information's 0.45 L/kg.
# - Vz = CL/beta = 41.2 L and CL 3.7 L/h: Desager's 16 young adults (quoted by
#   Pitsiu 2004, p. 9): V/F 39 +/- 9 L, CL/F 3.2 +/- 0.7 L/h, t1/2 8.6 h.
# - The label's arithmetic mean 5 mg IV peak, 495 ng/mL at 0.06 h: the model
#   gives 553 (a geometric mean is below an arithmetic one, so the two agree
#   within the difference).
# - The label's 10 mg once daily for 10 days, Cmax 311 ng/mL with no
#   accumulation: the model gives 338 ng/mL at steady state.
#
# DOSE BASIS: mg of cetirizine hydrochloride (the dihydrochloride), as every
# US product is labelled; the derivation used the labelled doses, so no
# conversion.
#
# THE RENAL TERM (Steven L. Shafer, 2026-12-12: "Yes to a renal term for
# cetirizine")
# ==========================================================================
# About half the dose is excreted unchanged in urine.  The label (section
# 12.3, the Zyrtec studies it reprints) gives three groups after 10 mg daily
# for 7 days: clearance "similar" to normal in mild impairment (creatinine
# clearance 42-77 mL/min), and a 70% decrease with a 3-fold longer half-life
# in moderate impairment (11-31 mL/min) and on haemodialysis (a single 10 mg
# dose).  Matzke 1987 (Ann Allergy 59:25-30, PMID 2892446; abstract, the full
# text in papers/pending-work.csv) says the same in its own words: clearance
# follows creatinine clearance only above about 40 mL/min, and further falls
# below that do not lower it further; its volume did not change (0.41-0.47
# L/kg), which is why the derived volumes are held.  So the term is a
# two-plateau ramp on Cockcroft-Gault creatinine clearance (mL/min, not
# indexed), as fosinopril's is (R/drugs_fosinopril.R):
#     clearance x 1      at CrCl >= 42 (the label's mild group, as normal)
#     clearance x 0.30   at CrCl <= 31 (its moderate and haemodialysis groups)
#     linear between, the one interval no group covers (an assumption).
# Q, V1 and V2 do not move, so the terminal half-life lengthens about 2.9-fold
# at the lower plateau (the label's 3-fold).  The creatinine is the Patient
# Profile's through adultEquivalentCreatinine(), an assumed normal creatinine
# for the age and sex when blank, and Cockcroft-Gault sees the pharmacokinetic
# weight with the size switch on and total weight with it off.  The derivation
# (healthy adults) is taken as the normal plateau: at the 70 kg reference man
# with a blank creatinine Cockcroft-Gault gives 113 mL/min, well above 42.
#
# WHAT IS NOT IN THE MODEL (each stated on the help page)
# =======================================================
# - Age.  The label's 16 subjects of mean age 77 had 40% lower clearance than
#   14 of mean age 53, which it puts down to renal function; not applied
#   beyond what Cockcroft-Gault's age term does through the renal term above.
# - Hepatic disease: 40% lower clearance in chronic liver disease (label).
# - Food: AUC unchanged, Tmax 1.7 h later and Cmax 23% lower.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# BODY SIZE ANCHOR: the review prints no demographics for ETTAU-01's 24
# healthy adults (men and women), so the fixed values stay anchored at the
# 70 kg reference man.  All five are scaled by fat-free mass with the switch
# on, volumes by $volume and clearances by $clearance; with it off they are
# the derived values for everyone.
#
# PREGNANCY: no pharmacokinetic study in pregnancy (registry row).  No
# therapeutic range.  Concentration only: no effect site.
# -----------------------------------------------------------------------------

CETIRIZINE_FDA <- list(
  cl = 3.713,   # L/h, 10 mg / 2693.51 ng.h/mL
  v1 = 8.33,    # L
  v2 = 25.41,   # L
  q  = 10.04,   # L/h
  ka = 0.823,   # /h
  f  = 0.9716   # 1 / 1.0292, the IV/oral AUC ratio
)
# The numbers the derivation reproduces (ETTAU-01, geometric means)
# The renal ramp (header): the label's mild group's lowest creatinine
# clearance, its moderate group's highest, and the moderate group's clearance
CETIRIZINE_CRCL_NORMAL   <- 42     # mL/min
CETIRIZINE_CRCL_IMPAIRED <- 31     # mL/min
CETIRIZINE_CL_IMPAIRED   <- 0.30   # x normal: "a 70% decrease in clearance"

#' Cetirizine clearance relative to normal at a creatinine clearance
#'
#' The two-plateau ramp of the label's renal groups; see the header of
#' \code{R/drugs_cetirizineFDA.R}.
#'
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min
#' @returns a multiple of the normal clearance, 0.30 to 1
#' @keywords internal
cetirizineRenalFactor <- function(crcl)
{
  f <- pmin(1, pmax(0, (crcl - CETIRIZINE_CRCL_IMPAIRED) /
                       (CETIRIZINE_CRCL_NORMAL - CETIRIZINE_CRCL_IMPAIRED)))
  CETIRIZINE_CL_IMPAIRED + (1 - CETIRIZINE_CL_IMPAIRED) * f
}

CETIRIZINE_FDA_SOURCE <- list(dose = 10, ivAuc = 2693.51, oralAuc = 2617.06,
                              ivCmax = 1162.16, ivTmax = 0.03, injection = 1.25 / 60,
                              oralCmax = 312.63, oralTmax = 1.0, halfLife = 7.7)

#' Cetirizine, adults: derived from the FDA review of NDA 211415 (a candidate of the cetirizine group)
#'
#' Two compartments, intravenous and oral, derived from study ETTAU-01's
#' intravenous and oral exposures; see the header of
#' \code{R/drugs_cetirizineFDA.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine, mg/dL; NULL for an assumed normal
#'   value for the age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cetirizineFDA <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          creatinine = NULL)
{
  p <- CETIRIZINE_FDA
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  crcl <- creatinineClearanceCG(pkW, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex))
  renal <- cetirizineRenalFactor(crcl)
  default <- list(
    v1  = p$v1 * size$volume,
    v2  = p$v2 * size$volume,
    v3  = 1,
    cl1 = p$cl / 60 * size$clearance * renal,
    cl2 = p$q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = p$f,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Derived from the FDA review of intravenous cetirizine (Quzyttir, NDA 211415, study ",
      "ETTAU-01: 24 healthy adults, 10 mg IV and 10 mg tablet): two compartments, CL 3.71 L/h, ",
      "V1 8.33 L, V2 25.4 L, Q 10.0 L/h, oral ka 0.823 /h and F 0.97, fixed by the IV and ",
      "oral exposures and the 7.7 h half-life",
      if (isTRUE(adjustToFFM)) ", scaled by fat-free mass about the 70 kg reference man" else "",
      ". Clearance x ", signif(renal, 3), " for a Cockcroft-Gault creatinine clearance of ",
      round(crcl), " mL/min (the label's renal groups: as normal at 42 and above, 70% lower ",
      "at 31 and below",
      if (is.null(creatinine) || is.na(creatinine)) ", serum creatinine assumed normal" else "",
      "). ",
      "https://www.accessdata.fda.gov/drugsatfda_docs/nda/2019/211415Orig1s000MultidisciplineR.pdf")
  )
}
