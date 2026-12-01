# -----------------------------------------------------------------------------
# Polymyxin B, intravenous: Tang 2023, critically ill adults with pneumonia
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma polymyxin B (B1 + B2).
# Drafted by Claude Code, 2026-12-01, at the request of Steven L. Shafer; read
# in full from PubMed Central (PMC10142183).
#
# SOURCE
# ======
# Tang T, Li Y, Xu P, Zhong Y, Yang M, Ma W, Xiang D, Zhang B, Zhou Y.
# Optimization of polymyxin B regimens for the treatment of carbapenem-
# resistant organism nosocomial pneumonia: a real-world prospective study.
# Crit Care 2023;27:164 (doi 10.1186/s13054-023-04448-z, PMID 37106370).
# 105 ICU patients in Changsha (Table 1: 65 years, IQR 55-76; 55.0 kg, 50-65;
# 76 men and 29 women; creatinine clearance 72 mL/min; none on renal
# replacement), 295 concentrations at steady state after a 100-200 mg loading
# dose and 40-100 mg every 12 h over at least 1 h; Phoenix NLME, FOCE-ELS.
# Table 2:
#
#     two compartments, CL 1.56 L/h, Vc 12.5 L, CLd 2.41 L/h, Vp 29.9 L
#
# No covariate was retained: age, sex, weight, the liver tests, albumin and
# creatinine clearance were tested.  Polymyxin B is cleared almost entirely
# by the body, not the kidney (urinary recovery 4%, Sandri 2013), so there is
# no renal term.
#
# CROSS-CHECK: Sandri AM et al., Clin Infect Dis 2013;57:524-531 (PMID
# 23697744, abstract): 24 critically ill patients in Brazil, CL 0.0276 L/h
# per kg of total body weight, 1.52 L/h at Tang's median 55 kg (Tang 1.56).
#
# BODY SIZE: no size term in the source, so every parameter takes the
# fat-free-mass factors anchored at the cohort (AGENTS.md, "Every parameter
# is scaled"): 55 kg, 65 years, 76 men and 29 women.  Tang prints no height;
# 165 cm for the men and 154 cm for the women stand for Chinese adults born
# about 1955 (approximately NCD-RisC's adult heights for that birth cohort,
# not looked up; a check for the next reading).  With the switch off the
# published values.  [decision] for Shafer: Sandri 2013 found clearance
# proportional to total body weight and the consensus guideline (Tsuji 2019)
# doses by total weight; Tang's cohort was too narrow in weight to find it.
# The fat-free-mass anchor gives a 70 kg man 1.86 L/h, Sandri 1.93 L/h.
#
# DOSE UNITS: mg of polymyxin B base, as clinicians and the 2019 consensus
# guideline dose it.  The US label (Sagent, ANDA 207322) doses in units,
# 10,000 units = 1 mg of polymyxin B base (15,000-25,000 units/kg/day), which
# stanpumpR has no way to convert yet: [decision] for Shafer, units as a dose
# unit.  The intramuscular and intrathecal routes of the label are not
# offered.
#
# PREGNANCY: unknown (no human data).  THRESHOLD: R/antibioticThresholds.R
# (2 mg/L, Sandri's unbound fraction 0.42); no band (R/antibioticMbc.R).
#
# Reference: https://doi.org/10.1186/s13054-023-04448-z
# -----------------------------------------------------------------------------

POLYMYXIN_B_TANG <- list(cl = 1.56, v1 = 12.5, q = 2.41, v2 = 29.9)
POLYMYXIN_B_TANG_COHORT <- list(groups = list(
  list(weight = 55, height = 165, age = 65, men = 76, women = 0),
  list(weight = 55, height = 154, age = 65, men = 0, women = 29)))

#' Polymyxin B (Tang 2023)
#'
#' Intravenous polymyxin B in critically ill adults: two compartments, no
#' covariates, scaled by fat-free mass about the cohort.  See the header of
#' \code{R/drugs_polymyxinB.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
polymyxinB <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- POLYMYXIN_B_TANG
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, POLYMYXIN_B_TANG_COHORT))
  default <- list(
    v1 = p$v1 * size$volume, v2 = p$v2 * size$volume, v3 = 1,
    cl1 = p$cl * size$clearance / 60, cl2 = p$q * size$clearance / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Tang 2023 (105 critically ill adults with pneumonia, IV): two compartments, CL 1.56 L/h, ",
    "Vc 12.5 L, CLd 2.41 L/h, Vp 29.9 L",
    if (isTRUE(adjustToFFM)) ", scaled by fat-free mass about the study's typical patient (55 kg)" else "",
    ". Total polymyxin B. https://doi.org/10.1186/s13054-023-04448-z")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
