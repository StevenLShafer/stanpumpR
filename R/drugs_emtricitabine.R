# -----------------------------------------------------------------------------
# Emtricitabine, oral: Valade 2014, women with HIV; the label's renal study
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of emtricitabine as dosed, concentrations in mcg/mL (mg/L) of total
# emtricitabine in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-29, at the request of Steven L. Shafer (docs/library-expansion/
# plan.csv, Antivirals; "Go to the next antimicrobial").  Every number below
# was read on the PDF.
#
# SOURCE
# ======
# Valade E, Treluyer J-M, Dabis F, Arrive E, Pannier E, Benaboud S, Fauchet
# F, Bouazza N, Foissac F, Urien S, Hirt D.  Modified renal function in
# pregnancy: impact on emtricitabine pharmacokinetics.  Br J Clin Pharmacol
# 2014;78:1378-1386 (PMID 24995851; card papers/digests/PMID_24995851.md).
# 179 women with HIV (Table 1: median age 35 y, 16-72; weight 69 kg, 37-130;
# Cockcroft-Gault creatinine clearance 135 mL/min, 35-335), 103 non-pregnant
# and 83 pregnant (seven in both), from therapeutic drug monitoring at Cochin
# Hospital, Paris (200 mg once daily, 148 women) and the TEmAA ANRS 12109
# study (one 400 mg dose at the start of labour, 31 women, sampled 1-24 h);
# 457 plasma concentrations, LC-MS/MS.
#
# Table 2 (apparent oral parameters, F unknown):
#
#     ka   = 0.616 /h
#     CL/F = 22.3 L/h x (CLcr/135)^0.33     (Cockcroft-Gault, mL/min)
#     Vc/F = 100 L
#     Q/F  = 5.89 L/h
#     Vp/F = 76.1 L
#
# Two compartments, first-order absorption.  Pregnancy, gestational age,
# age, weight and creatinine were each significant alone, and none added to
# the creatinine clearance once it was in the model: pregnancy acts through
# the rise in filtration (median CLcr 160 against 106 mL/min).
#
# THE RENAL TERM: THE LABEL BELOW 140 mL/min (Steven L. Shafer, 2026-11-29)
# =========================================================================
# Valade's cohort had few patients with impaired renal function (CLcr from
# 35 mL/min, median 135), and its power of 0.33 is far shallower than the
# clearance the US label measured in renal impairment.  Emtriva label
# (Gilead, NDA 021500/021896, DailyMed 2026-11-09), Table 7, adults given one
# 200 mg capsule, mean +/- SD:
#
#     baseline CLcr (mL/min)   107 +/- 21  59.8 +/- 6.5  40.9 +/- 5.1  22.9 +/- 5.3
#     CL/F (mL/min)            302 +/- 94  168 +/- 10    138 +/- 28    99 +/- 6
#     CL/F (L/h)               18.1        10.1          8.28          5.94
#     Valade 2014 (L/h)        20.7        17.0          15.0          12.4
#
# so Valade predicts 1.7-2.1 times the measured clearance below 60 mL/min, and
# a patient given the label's reduced doses would look underdosed.  The label
# shows emtricitabine's renal clearance exceeding the creatinine clearance
# (filtration and tubular secretion), and the label's study is the only one
# that addresses impairment, so a later finding does not displace it here
# (AGENTS.md, *A label is frozen at approval*).  Shafer's choice, put to him
# with both curves: below the creatinine clearance where the two meet, CL/F
# is the least-squares line through the label's four group means (mL/min x
# 0.06, on the baseline means, unweighted; the dialysis group, on CL/F 64
# mL/min at a baseline 8.8, is left out of the fit and lies 10% above the
# line there),
#
#     CL/F = 2.228 + 0.1453 x CLcr  L/h,
#
# which is within 8% of every group (-2%, +8%, -1%, -6%); above it, Valade's
# power term.  The two meet at 140.0 mL/min (22.6 L/h), near the cohort's
# median, so the curve is continuous and Valade governs the high clearances of
# pregnancy.  At 107 mL/min the two differ by 13% (17.8 against 20.7 L/h).
# The line is above zero at any creatinine clearance (2.23 L/h at none), so
# no floor is needed.  The label's study is the capsule's.
#
# RENAL FUNCTION: Cockcroft-Gault at the entered serum creatinine (a child's
# on the adult scale) or, if blank, an assumed normal creatinine for age and
# sex (0.9 mg/dL for men, 0.8 for women, from 18 years), at the
# pharmacokinetic weight with the switch on and at total weight with it off,
# as Valade computed it.
#
# FORMULATIONS.  The model is the capsule's (Valade's patients took 200 mg
# capsules or co-formulated tablets; the label's renal study, capsules).  The
# oral solution's bioavailability is about 80% of the capsule's (label 12.3),
# which is why the label gives 240 mg of solution where it gives 200 mg of
# capsule.  A dose of solution is entered as the capsule dose it equals.
#
# CHECKS
#   * Table 3: geometric mean AUC over 24 h after 200 mg, 9.77 h.mg/L in the
#     non-pregnant women (CLcr median 106) and 8.30 in the pregnant (160).  At
#     those clearances this model gives 200/(2.228 + 0.1453 x 106) = 11.3 and
#     200/22.3/(160/135)^0.33 = 8.47: the second within 2%; the first 16%
#     above, the label line lying below Valade's at 106 mL/min.
#   * Label 12.3: 200 mg capsules once daily in 20 patients with HIV, AUC over
#     24 h 10.0 +/- 3.1 mcg.h/mL, half-life about 10 h.  At Valade's median
#     creatinine clearance the half-lives are 2.3 and 12.1 h.
#
# BODY SIZE.  The clearance carries the patient's weight inside Cockcroft-
# Gault, so it takes no size factor (never anchored: AGENTS.md, *Body size*).
# Vc, Q and Vp have no size term, so they take the fat-free-mass factors
# anchored at Valade's cohort, 179 women of median weight 69 kg and age 35 y.
# No height is printed.  The rule is NCD-RisC's mean height at 18 for the
# country and birth cohort (France, about 1979), which this session could not
# reach (the network refused ncdrisc.org); 161.6 cm, the latest French women's
# value in the library (NCD-RisC, birth cohort 1958; R/drugs_tacrolimus.R),
# stands in, and papers/pending-work.csv asks for the 1979 value.  Two
# centimetres move the cohort's factors by about 1%.  Thirty-one of the 179
# women were from the Ivory Coast, Cambodia and South Africa.
#
# POPULATION.  Women 16-72 years.  The model is offered at every age and to
# men.  The label's children's study (77 children and 20 neonates) gives
# exposures, not a model; there is no children's model in the library.
#
# PREGNANCY.  Valade's own: with the creatinine left blank, the creatinine
# clearance is multiplied by PREGNANCY_GFR_FACTOR (1.5), the rise Valade
# measured (160/106 = 1.51), and the clearance follows the renal term.  A
# measured creatinine already carries the rise.
#
# References
# ----------
# Valade E et al., Br J Clin Pharmacol 2014;78:1378-1386.
#   https://doi.org/10.1111/bcp.12457
# Emtriva (emtricitabine) capsules and oral solution, US prescribing
#   information, Gilead Sciences, NDA 021500 and 021896.
# -----------------------------------------------------------------------------
EMTRICITABINE_KA        <- 0.616    # /h
EMTRICITABINE_CL        <- 22.3     # L/h at CLcr 135 mL/min
EMTRICITABINE_CRCL_REF  <- 135      # mL/min, the cohort's median
EMTRICITABINE_CRCL_EXP  <- 0.33
EMTRICITABINE_VC        <- 100      # L
EMTRICITABINE_Q         <- 5.89     # L/h
EMTRICITABINE_VP        <- 76.1     # L
# The least-squares line through the label's Table 7 (see the header)
EMTRICITABINE_LABEL_INTERCEPT <- 2.228   # L/h
EMTRICITABINE_LABEL_SLOPE     <- 0.1453  # L/h per mL/min
# Valade's cohort: 179 women, median 69 kg and 35 y; height a stand-in (header)
EMTRICITABINE_COHORT <- list(weight = 69, height = 161.6, age = 35,
                             men = 0, women = 179)

#' Emtricitabine apparent clearance from the creatinine clearance
#'
#' The label's line below the creatinine clearance where it meets Valade
#' 2014's power term, Valade's term above it; see the header of
#' \code{R/drugs_emtricitabine.R}.
#'
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min
#' @returns CL/F in L/h
#' @keywords internal
emtricitabineClearance <- function(crcl)
{
  line <- EMTRICITABINE_LABEL_INTERCEPT + EMTRICITABINE_LABEL_SLOPE * crcl
  valade <- EMTRICITABINE_CL * (crcl / EMTRICITABINE_CRCL_REF)^EMTRICITABINE_CRCL_EXP
  ifelse(crcl < emtricitabineSwitch(), line, valade)
}

#' The creatinine clearance where the label's line meets Valade's term
#' @returns mL/min
#' @keywords internal
emtricitabineSwitch <- function()
{
  stats::uniroot(function(c)
    EMTRICITABINE_LABEL_INTERCEPT + EMTRICITABINE_LABEL_SLOPE * c -
      EMTRICITABINE_CL * (c / EMTRICITABINE_CRCL_REF)^EMTRICITABINE_CRCL_EXP,
    c(60, 300), tol = 1e-10)$root
}

#' Emtricitabine, oral (Valade 2014; the Emtriva label's renal study)
#'
#' Two compartments, apparent oral parameters; see the header of the file.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value for age and sex
#' @param pregnant is the patient pregnant?  \code{TRUE}, with the creatinine
#'   left blank, multiplies the creatinine clearance by the rise in glomerular
#'   filtration of pregnancy.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
emtricitabine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          creatinine = NULL, pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, EMTRICITABINE_COHORT))
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  scr  <- adultEquivalentCreatinine(creatinine, age, sex)
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- creatinineClearanceCG(pkW, age, sex, scr) * gfrPregnancy   # mL/min
  cl   <- emtricitabineClearance(crcl)                                # L/h

  default <- list(
    v1  = EMTRICITABINE_VC * size$volume,
    v2  = EMTRICITABINE_VP * size$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = EMTRICITABINE_Q * size$clearance / 60,
    cl3 = 0,
    ka_PO = EMTRICITABINE_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  creatinineNote <- if (is.null(creatinine))
    paste0("assumed normal serum creatinine ", format(scr), " mg/dL")
  else
    paste0("serum creatinine ", format(creatinine), " mg/dL")
  reference <- paste0(
    "Valade E et al., Br J Clin Pharmacol 2014;78:1378-1386 (179 women with HIV): ",
    "two compartments, ka 0.616 /h, Vc/F 100 L, Q/F 5.89 L/h, Vp/F 76.1 L, ",
    "CL/F 22.3 L/h x (CLcr/135)^0.33 above a creatinine clearance of 140 mL/min; ",
    "below it CL/F 2.228 + 0.1453 x CLcr L/h, the Emtriva label's renal-impairment ",
    "study (Table 7); Cockcroft-Gault CLcr ", format(round(crcl)), " mL/min at the ",
    creatinineNote, ". https://doi.org/10.1111/bcp.12457")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("creatinine clearance x ", PREGNANCY_GFR_FACTOR,
             ", the rise in filtration Valade measured (160/106 mL/min)")))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
