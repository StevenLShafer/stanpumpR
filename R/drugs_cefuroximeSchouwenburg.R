# -----------------------------------------------------------------------------
# Cefuroxime, intravenous: Schouwenburg 2026, critically ill term neonates and
# children (the children's candidate of the cefuroxime group,
# R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma cefuroxime.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer; read on the PDF
# and supplement he supplied that day (papers/pending-work.csv).
#
# SOURCE
# ======
# Schouwenburg S, Preijers T, Wosten-van Asperen RM, et al.  Low target
# attainment of intravenous cefuroxime in critically ill term neonates and
# children: a pooled population pharmacokinetics study.  Clin Pharmacokinet
# 2026;65:97-108 (doi 10.1007/s40262-025-01577-2, PMID 41182478).  45
# children in three Dutch PICU studies (Table 2: 1.07 years [0.00-16.80], 9.0
# kg [2.8-70.0], gestational age 39.3 weeks [26-42], 55.6% girls), 148
# samples; NONMEM 7.5.  Table 3, final model:
#
#     CL = 5.29 L/h x (BW/70)^0.75 x (CRCL/81.3)^0.754 x (PNA/391 d)^0.0869
#     V1 = 5.02 L x BW/70, V2 = 12.3 L x BW/70, Q = 27.9 L/h x (BW/70)^0.75
#
# with CRCL the bedside Schwartz eGFR (0.413 x height / creatinine, mL/min/
# 1.73 m2), on the child's own creatinine (patientCreatinine(); the source
# applied the equation to children's creatinine), and PNA the postnatal age
# in days.
#
# FLOORS ([decision], Claude Code 2026-11-30): the PNA power is zero at birth,
# so the postnatal age is held at 1 day or more (AGENTS.md, age terms: no
# lower than the youngest studied, 0 days, and finite); the CRCL power is held
# at 1 mL/min/1.73 m2 or more, as the adults' candidate's is.
#
# BODY SIZE: the source's own allometric weight terms, at the
# pharmacokinetic weight with the switch on and total weight with it off.
# PREGNANCY: not applicable (children).
# THRESHOLD: the group's (R/antibioticThresholds.R); no band.
#
# Reference: https://doi.org/10.1007/s40262-025-01577-2
# -----------------------------------------------------------------------------

CEFUROXIME_SCHOUWENBURG <- list(cl = 5.29, crclRef = 81.3, crclExp = 0.754,
                                pnaRef = 391, pnaExp = 0.0869,
                                v1 = 5.02, v2 = 12.3, q = 27.9, wtRef = 70,
                                pnaMin = 1, crclMin = 1)

#' Cefuroxime, critically ill neonates and children (Schouwenburg 2026)
#'
#' Two compartments, allometric in weight, clearance on the bedside Schwartz
#' eGFR and postnatal age; the children's candidate of the \code{cefuroxime}
#' group.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cefuroximeSchouwenburg <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                   creatinine = NULL)
{
  p <- CEFUROXIME_SCHOUWENBURG
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  w <- (if (isTRUE(adjustToFFM)) size$pkWeight else weight) / p$wtRef
  crcl <- max(egfrBedsideSchwartz(height, patientCreatinine(creatinine, age, sex)), p$crclMin)
  pna <- max(age * 365.25, p$pnaMin)
  default <- list(
    v1 = p$v1 * w, v2 = p$v2 * w, v3 = 1,
    cl1 = p$cl * w^0.75 * (crcl / p$crclRef)^p$crclExp * (pna / p$pnaRef)^p$pnaExp / 60,
    cl2 = p$q * w^0.75 / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Schouwenburg 2026 (45 critically ill term neonates and children): two compartments, ",
    "CL 5.29 L/h x (weight/70)^0.75 x (eGFR/81.3)^0.754 x (postnatal age/391 d)^0.0869 with ",
    "eGFR the bedside Schwartz (", round(crcl), " mL/min/1.73 m2, ",
    if (is.null(creatinine)) "assumed normal creatinine" else "entered creatinine",
    "), V1 5.02 L and V2 12.3 L x weight/70, Q 27.9 L/h x (weight/70)^0.75. Total ",
    "cefuroxime. https://doi.org/10.1007/s40262-025-01577-2")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
