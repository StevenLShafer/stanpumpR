# -----------------------------------------------------------------------------
# Levofloxacin, intravenous: Tao 2026, children with severe refractory
# Mycoplasma pneumoniae pneumonia (the children's candidate of the
# levofloxacin group, R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma levofloxacin.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer; read on the PDF
# and supplement he supplied that day (papers/pending-work.csv).
#
# SOURCE
# ======
# Tao X, Zhou Y, Xu S, Su Y, Tang Y, Zhang S, Chang Z, Xie F, Lv M.
# Population pharmacokinetics and exposure-response analysis of levofloxacin
# in Chinese pediatric patients with severe refractory Mycoplasma pneumoniae
# pneumonia.  Antimicrob Agents Chemother 2026;70:e01853-25 (doi
# 10.1128/aac.01853-25, PMID 42003577).  191 children (0.16-16 years; Table 1:
# 7.07 +/- 2.77 years, 24.05 +/- 9.00 kg, 100 boys and 91 girls, serum
# creatinine 31.77 +/- 8.03 umol/L) given 8-10 mg/kg intravenously over 0.5-2 h,
# 293 scavenged samples; HPLC-MS/MS; Phoenix NLME, two compartments.  Table 2:
#
#     CL = 6.85 L/h x (BW/24.05)^1.11 x (SCr/31.77 umol/L)^-0.20
#     V1 = 25.04 L x (BW/24.05)^1.83,  Q = 1.20 L/h,  V2 = 5.28 L
#
# Age did not enter (BW, age and height correlate at r 0.84-0.88, so only BW
# was screened), nor did a maturation term; seven patients were under 2 years.
# SCr is the child's own creatinine, converted at 88.4 umol/L per mg/dL
# (patientCreatinine(): the source applied it to children's creatinine).  A
# blank field is the assumed normal creatinine for age and sex.
#
# BODY SIZE: CL and V1 keep the source's own weight terms, at the
# pharmacokinetic weight with the switch on and total weight with it off.  Q
# and V2 have no size term in the source and take the fat-free-mass factors
# anchored at the cohort's typical child (AGENTS.md, every parameter is
# scaled): 24.05 kg, 7.07 years, 100 boys and 91 girls, heights 125.4 and
# 126.6 cm (NCD-RisC 2020, Chinese boys and girls aged 7 in 2019; the paper
# prints no height).  With the switch off they are the published values.
# PREGNANCY: not applicable (children).
# THRESHOLD: R/antibioticThresholds.R, the group's row; no band.
#
# Reference: https://doi.org/10.1128/aac.01853-25
# -----------------------------------------------------------------------------

LEVOFLOXACIN_TAO <- list(cl = 6.85, wtRef = 24.05, clWt = 1.11, scrRef = 31.77,
                         clScr = -0.20, v1 = 25.04, v1Wt = 1.83, q = 1.20, v2 = 5.28)
LEVOFLOXACIN_TAO_COHORT <- list(groups = list(
  list(weight = 24.05, height = 125.4, age = 7.07, men = 100, women = 0),
  list(weight = 24.05, height = 126.6, age = 7.07, men = 0, women = 91)))

#' Levofloxacin, children (Tao 2026)
#'
#' Two compartments, weight on clearance and the central volume, the child's
#' serum creatinine on clearance; the children's candidate of the
#' \code{levofloxacin} group.  See the header of
#' \code{R/drugs_levofloxacinTao.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
levofloxacinTao <- function(weight, height, age, sex, adjustToFFM = TRUE,
                            creatinine = NULL)
{
  p <- LEVOFLOXACIN_TAO
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, LEVOFLOXACIN_TAO_COHORT))
  w <- (if (isTRUE(adjustToFFM)) size$pkWeight else weight) / p$wtRef
  scr <- patientCreatinine(creatinine, age, sex) * SCR_UMOL_PER_MG_DL
  default <- list(
    v1 = p$v1 * w^p$v1Wt, v2 = p$v2 * size$volume, v3 = 1,
    cl1 = p$cl * w^p$clWt * (scr / p$scrRef)^p$clScr / 60,
    cl2 = p$q * size$clearance / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Tao 2026 (191 Chinese children 0.16-16 years with severe Mycoplasma pneumonia): two ",
    "compartments, CL 6.85 L/h x (weight/24.05)^1.11 x (SCr/31.77 umol/L)^-0.20 (SCr ",
    round(scr, 1), " umol/L, ",
    if (is.null(creatinine)) "assumed normal creatinine" else "entered creatinine",
    "), V1 25.04 L x (weight/24.05)^1.83, Q 1.20 L/h and V2 5.28 L",
    if (isTRUE(adjustToFFM)) " scaled by fat-free mass about the study's typical child" else "",
    ". Total levofloxacin. https://doi.org/10.1128/aac.01853-25")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
