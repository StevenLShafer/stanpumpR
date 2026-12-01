# -----------------------------------------------------------------------------
# Azithromycin, oral (Zithromax tablets): Chotsiri 2022
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of azithromycin (as the labels state the strength), concentrations in
# mcg/mL (mg/L) of total azithromycin in serum.  Concentration only.  Drafted
# by Claude Code, 2026-12-01, at the request of Steven L. Shafer; the
# outpatient top-200 list of docs/library-expansion/plan.csv, rank 62.
#
# SOURCE
# ======
# Chotsiri P, Tarning J, Hoglund RM, Watson JA, White NJ.  Pharmacometric and
# electrocardiographic evaluation of chloroquine and azithromycin in healthy
# volunteers.  Clin Pharmacol Ther 2022;112:824-835 (PMID 35598114, doi
# 10.1002/cpt.2665).  Read in the full text PubMed Central serves
# (PMC9540484), not obtained through the archive (papers/pending-work.csv).
#
# Pfizer's healthy-volunteer study, made available through Vivli: men and
# women aged 18-55 years, fasted, given chloroquine with azithromycin
# (Zithromax) 500, 1,000 or 1,500 mg daily for 3 days (23, 24 and 23
# volunteers), sampled to 120 hours.  Three compartments with first-order
# absorption and no lag, allometric on body weight about the study's median
# 80.8 kg (exponent 0.75 on clearances, 1 on volumes); no other covariate
# (age, sex, race, height and the arm) was retained, and chloroquine did not
# change azithromycin's pharmacokinetics.  Table 1, at 80.8 kg, apparent (F
# fixed at 1):
#
#     ka 1.59 /h, CL/F 101 L/h, Vc/F 451 L
#     Q1/F 80.6 L/h, VP1/F 2,510 L;  Q2/F 343 L/h, VP2/F 824 L
#
# CHOSEN OVER Zhao 2014 (Malar J 13:36, PMC3909452, read in full), whose
# three-compartment model (CL/F 100 L/h at 70 kg) was fitted to 40 healthy US
# adults and 179 African children with malaria taking a combination tablet:
# Chotsiri's 70 volunteers are healthy adults taking the marketed tablet (the program chooses the model whose population
# matches; AGENTS.md).  Fischer 2012 (Antimicrob Agents Chemother 56:715-724,
# PMID 22106226), a population model in women with a pregnancy term, could
# not be read here (papers/pending-work.csv).
#
# CHECKS (the Zithromax label, Pfizer, revised 2026, sec. 12.3).  A 500 mg
# dose to 36 fasted men: Cmax 0.5 mcg/mL at 2.2 h, AUC(0-72) 4.3 mcg.h/mL.
# The 3-day regimen (1,500 mg in all) to 12 volunteers: AUC(0-inf) 17.4
# mcg.h/mL; at 70 kg CL/F is 90.6 L/h, so 1,500 mg gives 16.6.
#
# BODY SIZE.  The model's own covariate, weight about 80.8 kg, evaluated at
# pkSizeFactors()'s pharmacokinetic weight with the switch on and at total
# weight with it off (as R/drugs_abacavir.R does).
#
# NOT APPLIED.  Food raises Cmax by 23% and leaves the AUC unchanged (label);
# the volunteers fasted.  Renal function was not studied; about 6% of a dose
# is excreted in urine (label).
#
# THE MIC LINE.  Free azithromycin at 0.25 mg/L, the EUCAST v16.1 breakpoint
# for Streptococcus pneumoniae (S <= 0.25, R > 0.25 mg/L, for 0.5 g daily).
# Binding falls with the concentration, from 51% at 0.02 mcg/mL to 7% at 2
# mcg/mL (label): one saturable site through those two points (Kd 0.134,
# capacity 0.150 mg/L, Claude's fit) puts free 0.25 at 0.35 mg/L of total
# azithromycin (antibioticMicTable()).  Azithromycin acts in the tissues and
# cells it concentrates in, at many times the serum level, so a serum line is
# a weak guide; Steven L. Shafer's choice of organism is open.
#
# PREGNANCY: see the registry (data-raw/pregnancyRegistry.R).
#
# References
# ----------
# Chotsiri P et al., Clin Pharmacol Ther 2022;112:824-835.
#   https://doi.org/10.1002/cpt.2665
# ZITHROMAX (azithromycin) tablets and oral suspension, US prescribing
#   information, Pfizer, revised 2026.
# -----------------------------------------------------------------------------
AZITHROMYCIN_KA     <- 1.59    # /h
AZITHROMYCIN_CL     <- 101     # L/h at 80.8 kg
AZITHROMYCIN_VC     <- 451     # L
AZITHROMYCIN_Q1     <- 80.6    # L/h
AZITHROMYCIN_VP1    <- 2510    # L
AZITHROMYCIN_Q2     <- 343     # L/h
AZITHROMYCIN_VP2    <- 824     # L
AZITHROMYCIN_WT_REF <- 80.8    # kg, the study's median

#' Azithromycin, oral (Chotsiri 2022)
#'
#' Three compartments, apparent, allometric on weight, first-order
#' absorption.  See the header of \code{R/drugs_azithromycin.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
azithromycin <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  w <- if (isTRUE(adjustToFFM))
    pkSizeFactors(weight, height, age, sex, adjustToFFM)$pkWeight else weight
  fv  <- w / AZITHROMYCIN_WT_REF
  fcl <- fv^0.75

  default <- list(
    v1  = AZITHROMYCIN_VC * fv,
    v2  = AZITHROMYCIN_VP1 * fv,
    v3  = AZITHROMYCIN_VP2 * fv,
    cl1 = AZITHROMYCIN_CL * fcl / 60,
    cl2 = AZITHROMYCIN_Q1 * fcl / 60,
    cl3 = AZITHROMYCIN_Q2 * fcl / 60,
    ka_PO = AZITHROMYCIN_KA / 60,
    bioavailability_PO = 1,       # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no MBC band (antibioticNoBands())
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Chotsiri P et al., Clin Pharmacol Ther 2022;112:824-835, Table 1 (healthy ",
      "volunteers, Zithromax 500-1,500 mg daily for 3 days, fasted): three compartments, ",
      "apparent, per 80.8 kg (exponents 0.75 and 1) CL/F 101 L/h, Vc/F 451 L, Q1/F 80.6 ",
      "L/h, VP1/F 2,510 L, Q2/F 343 L/h, VP2/F 824 L, ka 1.59 /h. Total serum ",
      "azithromycin. https://doi.org/10.1002/cpt.2665")
  )
}
