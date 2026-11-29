# -----------------------------------------------------------------------------
# Recombinant activated factor VII, eptacog alfa (NovoSeven RT), intravenous
# Klitgaard 2006, population pharmacokinetics in bleeding trauma patients
# Drafted by Claude Code, 2026-11-28.
# -----------------------------------------------------------------------------
#
# THE SOURCE: Klitgaard T, Tabanera y Palacios R, Boffard KD, et al.
# Pharmacokinetics of recombinant activated factor VII in trauma patients with
# severe bleeding.  Crit Care 2006;10:R104.  Read in full 2026-11-28 from the
# open-access text (PubMed Central PMC1750999), its tables from the
# publisher's XML through Europe PMC (the PDF host refused this container).
# 230 patients (123 given rFVIIa) of the two randomised trials of Boffard
# 2005 in blunt and penetrating trauma, 16-64 years (mean 32 +/- 11), 191 men
# and 39 women, after 8 units of red cells: 200 mcg/kg, then 100 mcg/kg at 1
# and 3 h.  FVII coagulant activity (FVII:C, a one-stage clotting assay that
# counts the patient's own FVII with the drug), NONMEM FOCE-I, two
# compartments with an individual constant baseline (0.29 U/mL).
#
# Table 2: CL 40 mL/kg/h (30% CV), V1 89 mL/kg (32%), Q 24 mL/kg/h, V2 31
# mL/kg, initial and terminal half-lives 0.6 and 2.4 h.  The text gives
# clearance as CL = 40.45 x 1.014^(RBC - 8.7) mL/kg/h, RBC the red cell units
# transfused after the first dose (48 h) and 8.7 the trauma population's
# mean.  These parameters give half-lives of 0.574 and 2.377 h, and Table
# 3's clearances at 0, 20, 30 and 40 units (36, 47, 54, 62) within 0.5
# mL/kg/h (the equation gives 62.5 at 40); the test file checks both.  Table 2 prints the confidence interval of the factor
# 1.014 as "1.003-1.0025", a misprint (its upper limit is below its estimate).
#
# THE RED CELL TERM is held at its mean, 8.7 units, so CL is 40.45 mL/kg/h
# (Steven L. Shafer, 2026-11-28: "8.7 units, trauma average"; a patient given
# rFVIIa is bleeding).  stanpumpR has no field for the units transfused after
# the dose, a quantity known only afterwards.  At 0 units the model gives 36
# mL/kg/h, the healthy volunteers' 33-37 (the NovoSeven RT label, Table 4);
# at 40 units 62.
#
# WHAT IS PLOTTED: rFVIIa in ng/mL above the patient's own FVII (Shafer,
# 2026-11-28: "Mass, ng/mL, no baseline").  The volumes and clearances do
# not depend on the unit, so the dose in micrograms gives a mass
# concentration with no conversion.  Klitgaard's FVII:C is in U/mL, which he
# equates with molar concentrations (65 U/mL about 43 nM, 40 U/mL about 26
# nM); at the label's molecular mass of about 50 kDa (11) the trials' target
# of 40 U/mL is about 1,300 ng/mL, a derived conversion (Klitgaard's own
# areas imply about 31 U of FVII:C per microgram, the label's about 34).
# There is no band all the same: no laboratory measure, FVII:C included, has
# been shown to correlate with haemostasis (label 5.4), so the target is a
# trial's dosing aim, not a validated range.
#
# DOSE BASIS: micrograms of eptacog alfa, as labelled (the vials are 1, 2, 5
# and 8 mg; the doses are per kg).
#
# BODY SIZE (docs/weight-adjustment.md): every parameter is published per
# kilogram of body weight, so the 70 kg values (x 70) are scaled as the
# library's other per-kilogram models are (ketamine, lidocaine): volumes by
# size$volume and clearances by size$clearance with the fat-free-mass switch
# on, and both by weight / 70 with it off, which is the published linear
# per-kilogram scaling.  Klitgaard tested body weight and did not keep it as
# a further covariate; he prints no weight, so the reference anchor is kept.
#
# CHILDREN: the trials enrolled 16-64 years.  The label (12.3, Table 5)
# gives per-kg clearance 82% and 42% higher than adults' in children with
# haemophilia aged 2-5 and 6-12 years; that is not applied (a different
# population and a non-compartmental comparison), and the help page says a
# child is drawn with the adult per-kg model.
#
# PREGNANCY (R/pregnancy.R): no pharmacokinetics in pregnancy (PubMed
# 2026-11-28, 'recombinant factor VIIa pharmacokinetics pregnancy', no
# records); the label (8.1) has no data.
#
# NO EFFECT SITE: no pharmacodynamic marker predicts the haemostatic effect
# (Klitgaard; label 5.4).
#
# References
# ----------
# Klitgaard T et al., Crit Care 2006;10:R104.  https://doi.org/10.1186/cc4977
# Klitgaard T, Nielsen TG.  Overview of the human pharmacokinetics of
#   recombinant activated factor VII.  Br J Clin Pharmacol 2008;65:3-11.
#   https://doi.org/10.1111/j.1365-2125.2007.03030.x
# NOVOSEVEN RT prescribing information, BLA 103665, revised 7/2020.
# -----------------------------------------------------------------------------

# Klitgaard 2006, Table 2 and the clearance equation (per kg of body weight)
EPTACOG_ALFA_CL      <- 40.45     # mL/kg/h at 8.7 units of red cells
EPTACOG_ALFA_V1      <- 89        # mL/kg
EPTACOG_ALFA_Q       <- 24        # mL/kg/h
EPTACOG_ALFA_V2      <- 31        # mL/kg
EPTACOG_ALFA_CL_RBC  <- 1.014     # factor per unit of red cells after the dose
EPTACOG_ALFA_RBC_REF <- 8.7       # units, the trauma population's mean
EPTACOG_ALFA_RBC     <- 8.7       # units, held (header, THE RED CELL TERM)

#' Recombinant activated factor VII, eptacog alfa (Klitgaard 2006)
#'
#' Two compartments per kilogram in bleeding trauma patients, clearance at the
#' population's mean transfusion; see the header of
#' \code{R/drugs_eptacogAlfa.R}.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM \code{TRUE} (default) scales the 70 kg volumes and
#'   clearances by fat-free mass; \code{FALSE} keeps the published
#'   per-kilogram parameters on total weight
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
eptacogAlfa <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # header, BODY SIZE: the 70 kg values, volumes and clearances scaled apart
  # with the switch on, both by weight / 70 (the published per-kg) with it off
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  ref <- FFM_REFERENCE_WEIGHT                       # 70 kg

  cl <- EPTACOG_ALFA_CL *
    EPTACOG_ALFA_CL_RBC^(EPTACOG_ALFA_RBC - EPTACOG_ALFA_RBC_REF)    # mL/kg/h
  default <- list(
    v1  = EPTACOG_ALFA_V1 / 1000 * ref * size$volume,             # L
    v2  = EPTACOG_ALFA_V2 / 1000 * ref * size$volume,
    v3  = 1,                                        # placeholder: two compartments
    cl1 = cl / 1000 / 60 * ref * size$clearance,                   # L/min
    cl2 = EPTACOG_ALFA_Q / 1000 / 60 * ref * size$clearance,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Klitgaard T et al., Crit Care 2006;10:R104. Two compartments per kg in 230 ",
    "bleeding trauma patients 16-64 years: CL 40.45 mL/kg/h (at the mean 8.7 ",
    "units of red cells transfused after the dose; 36 at none), V1 89 mL/kg, ",
    "Q 24 mL/kg/h, V2 31 mL/kg. Plotted as ng/mL of rFVIIa above the patient's ",
    "own factor VII. https://doi.org/10.1186/cc4977")

  list(PK = PK, tPeak = 0, MEAC = 0,
       typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
