# -----------------------------------------------------------------------------
# Levofloxacin, intravenous: Preston 1998, adults with community-acquired
# infection (the adults' candidate of the levofloxacin group,
# R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma levofloxacin.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer (docs/library-
# expansion/plan.csv, Antibiotics); read on the PDF he supplied that day
# (papers/pending-work.csv).
#
# SOURCE
# ======
# Preston SL, Drusano GL, Berman AL, Fowler CL, Chow AT, Dornseif B, Reichl V,
# Natarajan J, Wong FA, Corrado M.  Levofloxacin population pharmacokinetics
# and creation of a demographic model for prediction of individual drug
# clearance in patients with serious community-acquired infection.
# Antimicrob Agents Chemother 1998;42:1098-1104 (PMID 9593134).  272 adults
# (18 years or older) given 500 mg (250 mg for urinary infection) as a 1-h
# infusion every 24 h, sampled at optimal times after the third dose; HPLC;
# NPEM2, two compartments.  Table 2: age 46.9 +/- 18.6 years, weight 77.5 +/-
# 18.2 kg, Cockcroft-Gault CLCR 86.4 +/- 31.3 mL/min, 162 men and 110 women;
# Caucasian 162, Black 80, Hispanic 28, other 2.  Patients with a CLCR below
# 20 mL/min were excluded.
#
# Table 1, population means (272 patients): V1 0.836 L/kg (VS, the slope of
# V1 on body weight), Kcp 0.487 /h, Kpc 0.647 /h, CL 9.27 L/h.
#
# Table 3, the demographic model of CL (L/h, 172 patients, r2 0.396), which
# the paper validated in the other 100 (median bias 0.5%, precision 18.3%):
#
#     CL = 5.945 + race + 0.070 x CLCR - 0.032 x age
#
# with CLCR Cockcroft-Gault (mL/min) and the race terms in effects coding
# (they sum to zero): Caucasian -1.486, Black -0.484, Hispanic -3.167, other
# +5.137 (one patient).  The minus signs are printed as dashes the text layer
# reads as "2"; the sum to zero confirms them.
#
# RACE ([decision], Claude Code 2026-11-30): held at the model-generation
# group's own mix, (114 x -1.486 + 40 x -0.484 + 17 x -3.167 + 1 x 5.137)/172
# = -1.381 L/h, so every patient gets the curve of the study's population.
# Wiring the Race field (white -1.486, black -0.484, Hispanic -3.167) would
# move clearance by up to 1.8 L/h; the "other" term rests on one patient and
# would not be used.  The US label says race did not affect clearance.  For
# Shafer to decide.
#
# The demographic model and not the population mean is used for CL, because
# it carries renal function, which the label and every later study (Roberts
# 2016, Cojutti 2017, Tao 2026) find decisive.  At the model-generation
# group's means (CLCR 82.9 mL/min, 48.4 years) it gives 8.82 L/h against the
# population mean of 9.27.  CL stays positive for any legal patient (1.69 L/h
# at 90 years with no renal function), so it needs no floor.
#
# CHECK: Roberts 2016 (PMID 26666946, read on the PDF Shafer supplied, 35
# adults, 18 critically ill, Pmetrics, two compartments): CL 8.66 L/h mean,
# 7.49 median, at a Cockcroft-Gault 70 mL/min and ages 61-70; this model
# gives 7.4 L/h at 70 mL/min and 65 years.
#
# BODY SIZE: V1 is the source's own linear weight term, kept as fitted; Q and
# V2 follow it through the rate constants (Q = Kcp V1, V2 = V1 Kcp/Kpc).  The
# weight is the pharmacokinetic weight with the switch on, total weight with
# it off.  CL takes weight through Cockcroft-Gault and no size factor (a
# renal term with weight inside is never anchored, AGENTS.md).
# PREGNANCY: CLCR x 1.5 with the creatinine blank (pregnancyGfrFactor): CL x
# 1.33 at the reference woman; Sawe 2025 (PMID 40167446) measured x 1.38.
# THRESHOLD: R/antibioticThresholds.R, the group's row; no band.
# DOSE BASIS: levofloxacin (hemihydrate labelled as anhydrous), mg.
#
# Reference: https://doi.org/10.1128/AAC.42.5.1098
# -----------------------------------------------------------------------------

LEVOFLOXACIN_PRESTON <- list(cl0 = 5.945, clcr = 0.070, age = -0.032,
                             race = c(caucasian = -1.486, black = -0.484,
                                      hispanic = -3.167, other = 5.137),
                             raceN = c(caucasian = 114, black = 40, hispanic = 17, other = 1),
                             v1PerKg = 0.836, kcp = 0.487, kpc = 0.647)

#' The race term Preston 1998 gives the study's own population
#' @keywords internal
levofloxacinPrestonRaceMix <- function()
{
  p <- LEVOFLOXACIN_PRESTON
  sum(p$race * p$raceN) / sum(p$raceN)
}

#' Levofloxacin, adults (Preston 1998)
#'
#' Two compartments, clearance a linear function of the Cockcroft-Gault
#' creatinine clearance and age; the adults' candidate of the
#' \code{levofloxacin} group.  See the header of
#' \code{R/drugs_levofloxacinPreston.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
levofloxacinPreston <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                creatinine = NULL, pregnant = FALSE)
{
  p <- LEVOFLOXACIN_PRESTON
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1)
  w <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- creatinineClearanceCG(w, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex)) * gfrPregnancy
  cl <- p$cl0 + levofloxacinPrestonRaceMix() + p$clcr * crcl + p$age * age
  v1 <- p$v1PerKg * w
  default <- list(
    v1 = v1, v2 = v1 * p$kcp / p$kpc, v3 = 1,
    cl1 = cl / 60, cl2 = p$kcp * v1 / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Preston 1998 (272 adults with community-acquired infection): two compartments, ",
    "CL = 5.945 - 1.381 (the study's race mix) + 0.070 x CrCl - 0.032 x age L/h, CrCl ",
    "Cockcroft-Gault (", round(crcl), " mL/min, ",
    if (is.null(creatinine)) "assumed normal creatinine" else "entered creatinine",
    "), V1 0.836 L/kg, Kcp 0.487 /h, Kpc 0.647 /h. Total levofloxacin. ",
    "https://doi.org/10.1128/AAC.42.5.1098")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("CrCl x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)")))
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
