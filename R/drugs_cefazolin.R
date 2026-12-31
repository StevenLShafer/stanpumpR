# -----------------------------------------------------------------------------
# Cefazolin: unbound two-compartment disposition (Komatsu 2024)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in mcg/mL (= mg/L).
#
# THE PLOTTED CONCENTRATION IS UNBOUND CEFAZOLIN
# ==============================================
# Komatsu et al. jointly fitted total and unbound serum cefazolin from 152
# adults having prostatectomy or nephrectomy; the clinical doses were infused
# over 10 minutes (Methods), while the paper's own simulations and abstract
# used a separate, 15-minute infusion assumption.  The
# disposition in their final model is written on UNBOUND concentration: a
# linear two-compartment system whose clearance acts on free drug, with total
# concentration recovered afterwards through a saturable albumin binding
# relationship, Ct = Cu + Bmax Cu / (Kd + Cu).
#
# stanpumpR's engine is linear, so it simulates the part of that model that
# is linear, the unbound disposition, and plots UNBOUND cefazolin.  That is
# also the concentration that matters pharmacodynamically: the cefazolin
# target is the fraction of the dosing interval the FREE concentration spends
# above the organism's MIC (fT > MIC).  Anyone comparing the curve against a
# measured TOTAL level must apply the source's binding relationship
# themselves, not a fixed multiplier: Ct = Cu + Bmax Cu / (Kd + Cu) with
# Bmax 319 mg/L x (albumin/32)^0.401 and Kd 28.7 mg/L, so the total/unbound
# ratio is 1 + Bmax/(Kd + Cu), concentration- (and albumin-) dependent, and
# FALLS as the unbound level rises because the binding term saturates.  Over
# a 2 g dose this model's own free-drug peak the ratio is near 5, rising to
# roughly 10 as the level falls toward the trough; Komatsu's reported group
# medians (unbound about 12% of total near incision, a ratio near 8-9) are
# evidence of the same relationship at the concentrations they sampled, not
# individual paired conversions and not a fixed 2-4x as earlier stated here.
#
# The source's two-compartment "volumes" (36.6 and 42.2 L) are dose-accounting
# volumes for free drug, not anatomical spaces; dividing a dose by them gives
# the free concentration directly, which is why the free curve is implemented
# exactly as published and not through a bound reservoir.
#
# RENAL FUNCTION
# ==============
# CLu = 29.3 x (CrCL / 70)^0.586 L/h, with CrCL the Cockcroft-Gault creatinine
# clearance in mL/min, at the patient's serum creatinine from the Patient
# Profile (a child's read on the adult scale).  When none is entered CrCL is
# estimated from age, sex and body size at an ASSUMED NORMAL creatinine
# (R/renalFunction.R); renal impairment is
# then not represented, and the curve in a patient with a raised creatinine
# will decline too fast.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# The source retained no body-size term on its volumes or on Qu, so they are
# the cohort's typical patient's (median 66.5 kg, 66 years, 139 men and 13
# women), and with the switch on they are anchored at that patient
# (CEFAZOLIN_COHORT; Steven L. Shafer, 2026-11-18): volumes x FFM / FFM_ref
# divided by 0.941, Qu x that ratio ^ 0.75 divided by 0.956, with the switch
# off leaving them as published.  The renal term already carries size through Cockcroft-Gault,
# which uses the pharmacokinetic weight with the switch on and total body
# weight with it off.  CLu itself receives no further size factor.
#
# NOT MODELLED
# ============
# Albumin (the binding capacity Bmax = 319 x (albumin/32)^0.401 mg/L) plays no
# part in the free curve and is not an input.  No active metabolite.  Doses
# are cefazolin equivalents: the sodium salt label already states them so.
#
# EXTERNAL VALIDATION
# ===================
# The model has been tested on patients it was not fitted to, by its own
# authors: Komatsu T et al., Biol Pharm Bull 2025;48:650-656 (PMID 40399048),
# read in full on the PDF Steven L. Shafer supplied on 2026-12-30 (it has no
# digest card yet: papers/pending-work.csv).  64 adults having prostatectomy
# or nephrectomy at the same hospital from August 2023 to November 2024, after
# the model's own cohort had closed (52 men and 12 women; median 67 years,
# 66.5 kg, creatinine clearance 63 mL/min, albumin 32 g/L), gave 218 unbound
# serum concentrations.  Each was compared with the POPULATION prediction,
# made from the patient's covariates with no fit to that patient, of the four
# published models of unbound cefazolin the authors' PubMed search kept.
# Its Table 3, with 95% confidence intervals:
#
#   Model          MAE, mg/L         RMSE, mg/L        MRE, %              R2
#   Komatsu 2024    4.7 (3.7-5.7)     9.0 (8.2-9.8)     30.2 (26.6-33.8)   0.59
#   Chung 2023     11.5 (10.0-13.0)  16.1 (14.6-17.6)  107.2 (94.2-120.2)  0.61
#   Kim 2022       13.1 (11.9-14.4)  16.0 (14.5-17.5)  170.7 (153.7-187.7) 0.15
#   Asada 2021     14.1 (12.0-16.1)  21.0 (19.0-23.0)  160.7 (143.1-178.3) 0.25
#
# MAE is the mean absolute error, RMSE the root mean square error and MRE the
# mean relative error, the mean of |observed - predicted| / observed.  So of
# the published models of unbound cefazolin this one had the smallest error in
# patients none of them was fitted to.  What that does and does not show:
#
# - The errors run one way.  The prediction errors (observed minus predicted,
#   the paper's Eq. 1) were biased positive, so the model UNDER-predicts, most
#   of all shortly after a dose and after the redose at about 3 h.  The
#   authors' explanation is that a two-compartment model does not represent
#   the minutes after a dose (a study sampled at 5 and 20 minutes needed three
#   compartments).  The other three models over-predicted.  So this curve's
#   peak is likely to read low.  The lower concentrations before a redose are
#   the ones that decide the time above the MIC and the probability of target
#   attainment (R/targetAttainment.R), and there the authors call its accuracy
#   "fairly good"; the paper prints no error for those samples alone.
# - It is the PUBLISHED model that was tested, in patients of the size it was
#   fitted in.  For such a patient stanpumpR's parameters are the published
#   ones (CEFAZOLIN_COHORT, below); the fat-free-mass scaling away from that
#   size is stanpumpR's own and was not tested.
# - It is not an independent test: the same authors, hospital, assay and two
#   operations.  The authors name that as a limit, with their patients' normal
#   albumin and small blood loss.  It says nothing about cardiac surgery or
#   bypass (next section), obesity, low albumin or major bleeding.
#
# Nothing in the model was changed for it.
#
# NO CARDIOPULMONARY BYPASS TERM
# ==============================
# Komatsu's cohort had prostatectomy or nephrectomy, so the model knows
# nothing of cardiopulmonary bypass, and the simulated curve for a patient on
# bypass is the curve of a patient who is not.  That matters more here than it
# would for most drugs, because cefazolin is the routine prophylactic in
# cardiac surgery and because it has rows in inst/extdata/pkVariability.csv,
# so the probability of target attainment (R/targetAttainment.R) is computed
# for it, and that share is of patients who were never on bypass.  Bypass is
# reported to change cefazolin disposition substantially: the hemodilution of
# the prime lowers albumin and so raises the free fraction, the circuit itself
# holds and adsorbs drug, and the volume of distribution grows.  The direction
# is not one number, and it is easy to quote backwards: the published factors
# for TOTAL and for UNBOUND clearance run in OPPOSITE directions, because the
# free fraction roughly doubles over bypass.  stanpumpR plots unbound
# cefazolin, so only the unbound factors would apply here.
#
# Three sources quantify it.  Each has had a digest card since 2026-12-26
# (papers/digests/PMID_<pmid>.md), which checked what this section says of
# its paper against the PDF and found it to match.  Nothing of them is
# applied.  What follows is as the cards record it:
#
#   Asada 2021 (PMID 33211137): 27 adults, total and unbound drug measured
#     across bypass, the clearance and volume fitted being of TOTAL drug.
#     Total clearance is 2.03 L/h off bypass and 2.62 on (its Table 2); the
#     fall of about 40% in unbound clearance is the authors' inference from
#     the free fraction, not an estimate.  Its ABSTRACT states the sign of
#     the clearance change the opposite way from its own Table 2 and
#     Discussion, so it must not be cited for the direction.
#   Lanckohr 2016 (PMID 27209020): 24 adults, perioperative prophylaxis in
#     cardiac surgery.  It does not separate bound from unbound drug, so it
#     cannot be compared with this unbound model without that step, and its
#     covariate equations are not printed, so its model cannot be rebuilt
#     from the paper.
#   O'Hanlon 2026 (PMID 43164161): 50 patients, neonates to children and no
#     adults, unbound and total, with the bypass circuit as a compartment of
#     its own.  Unbound clearance x 0.588 during and after bypass (bootstrap
#     interval 0.499 to 0.734).
#
# So the one estimated factor for unbound clearance is from children, and the
# adult sources' clearances are of total drug.  Whether stanpumpR should model
# bypass at all is a decision for Steven L. Shafer, recorded as an open
# [decision] on Asada's card, and applying a factor would be an ordinary drug
# update with the full procedure of docs/adding-a-drug.md behind it.
#
# TIME UNTIL THRESHOLD: FREE DRUG AT THE MIC
# ==========================================
# The curve is UNBOUND cefazolin, so the default threshold (endCe in
# drugDefaults_global.csv) is the MIC itself: 2 mg/L for methicillin-
# susceptible S. aureus.  That is the EUCAST S. aureus ECOFF and the MSSA
# MIC90 at standard inoculum (Nannini 2009), the unbound target anaesthesia
# prophylaxis studies use (Eley 2020), and the CLSI Enterobacterales
# susceptible breakpoint (S <= 2), so it covers E. coli too.  It is not a
# staphylococcal breakpoint: CLSI dropped those in 2013 and EUCAST infers
# staphylococcal susceptibility from cefoxitin.  See R/antibioticThresholds.R.
#
# PREGNANCY
# =========
# Ansari, Carvalho, Shafer and Flood (Anesth Analg 2016;122:786-804, Table 7
# and text, from Elkomy 2014 and others): "Pregnancy increases the clearance
# of cefazolin likely because of increased renal excretion", with a larger
# volume of distribution, so that 2 g and a 3- to 6-hour interval are
# recommended.  The review prints no factor for cefazolin itself; its
# physiological statement is that renal blood flow and glomerular filtration
# are "increased 50% by the second trimester".  With the Patient Profile's
# Pregnant field on, the creatinine clearance the published renal term reads
# is multiplied by PREGNANCY_GFR_FACTOR = 1.5 (R/constants.R), which with
# Komatsu's exponent of 0.586 raises the unbound clearance by 1.5^0.586 =
# 1.27.  The larger volume is NOT applied, as the review gives no figure, so
# the simulated peak in a parturient is too high.  Komatsu's model is of
# unbound cefazolin, whose fraction rises as albumin falls in pregnancy; the
# unbound curve is the one plotted, and the free fraction is not an input.
# The factor is applied only when the serum creatinine is left blank
# (pregnancyGfrFactor()): a pregnant woman's measured creatinine is already
# low, and the renal estimate made from it already carries the rise.
# See R/pregnancy.R.
#
# References
# ----------
# Komatsu T et al., Antimicrob Agents Chemother 2024;68:e00267-24.
#   https://doi.org/10.1128/aac.00267-24
# Komatsu T et al., Biol Pharm Bull 2025;48:650-656.
#   https://doi.org/10.1248/bpb.b25-00027 (external validation)
# Ansari J, Carvalho B, Shafer SL, Flood P.  Anesth Analg 2016;122:786-804.
#   https://doi.org/10.1213/ANE.0000000000001143 (pregnancy)
# Nannini EC et al., Antimicrob Agents Chemother 2009;53:3437-3441.
#   https://doi.org/10.1128/AAC.00317-09
# Eley VA et al., Anesth Analg 2020;131:199-207.
#   https://doi.org/10.1213/ANE.0000000000004766
# -----------------------------------------------------------------------------

# Komatsu 2024 (PMID 38771029), Table 1, read on the PDF 2026-11-18: 152
# patients, median 66.5 kg and 66 years, 139 men and 13 women, Kitasato
# University Hospital, December 2021 to July 2023.
# No height is printed: each sex's is the country's mean adult height for the
# birth year (NCD Risk Factor Collaboration, eLife 2016;5:e13410, height at 18
# by birth year), less the 0.2 cm (men) and 0.3 cm (women) a cohort loses per
# decade of age after 18 that the same paper reports. Japan, born 2022 - 66 =
# 1956: 168.4 cm for men and 155.1 for women.
# The volumes and Qu are anchored at this cohort (Steven L. Shafer,
# 2026-11-18; docs/weight-adjustment.md, Anchoring at the source's cohort);
# the renal clearance is not, its Cockcroft-Gault creatinine clearance already
# carrying the patient's size.
# Factors 0.941 on volume, 0.956 on clearance (Qu).
CEFAZOLIN_COHORT <- list(groups = list(
  list(weight = 66.5, height = 168.4, age = 66, men = 139, women = 0),
  list(weight = 66.5, height = 155.1, age = 66, men = 0, women = 13)))

#' Cefazolin pharmacokinetics (unbound)
#'
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex sex as a string
#' @param adjustToFFM \code{TRUE} (the default) scales the model to the
#'   patient's fat-free mass as described in the
#'   \href{https://github.com/StevenLShafer/stanpumpR/blob/master/docs/weight-adjustment.md}{weight-adjustment guide};
#'   \code{FALSE} reproduces the published size scaling exactly.  Each drug
#'   file's header says what the switch changes for that model; for cefazolin
#'   it also sets the weight the creatinine-clearance estimate uses.
#' @param creatinine the patient's serum creatinine in mg/dL, or NULL for the
#'   assumed normal value for the patient's age and sex (R/renalFunction.R)
#' @param pregnant is the patient pregnant?  \code{TRUE} multiplies the
#'   creatinine clearance the renal term reads by 1.5, the rise in glomerular
#'   filtration of pregnancy (Ansari 2016; see the file's header).
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cefazolin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                      creatinine = NULL, pregnant = FALSE)
{
  # Size scaling (see docs/weight-adjustment.md and the header).  The
  # published volumes and Qu carry no size term, so with the switch off they
  # are used as published (legacyVolume = 1).  pkW is the weight the renal
  # covariate sees: the pharmacokinetic weight with the switch on, total
  # weight with it off.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1, cohort = do.call(cohortSizeFactors, CEFAZOLIN_COHORT))
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight

  crcl <- creatinineClearanceCG(pkW, age, sex,       # mL/min
                                adultEquivalentCreatinine(creatinine, age, sex))
  # Pregnancy (see the header): the renal term alone.
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- crcl * gfrPregnancy

  # Komatsu 2024, unbound: CLu 29.3 (CrCL/70)^0.586 L/h, Vcu 36.6 L,
  # Qu 54.4 L/h, Vpu 42.2 L
  cl1 <- 29.3 * (crcl / 70)^0.586 / 60   # L/min, renal covariate carries size
  v1  <- 36.6 * size$volume
  cl2 <- 54.4 / 60 * size$clearance
  v2  <- 42.2 * size$volume
  v3  <- 1                                # no third compartment
  cl3 <- 0

  default <- list(
    v1 = v1,
    v2 = v2,
    v3 = v3,
    cl1 = cl1,
    cl2 = cl2,
    cl3 = cl3
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  # No effect site: an antibiotic's effect is its plasma exposure relative to
  # the MIC, and the engine has nothing to equilibrate it into.
  tPeak <- 0
  MEAC  <- 0

  # Band: free drug at the expected MBC of the common pathogens, placed on
  # the plotted curve (R/antibioticMbc.R).
  band         <- antibioticMbcBand("cefazolin")$plotted
  typical      <- band[["typical"]]
  upperTypical <- band[["upper"]]
  lowerTypical <- band[["lower"]]

  reference <- paste0(
    "Komatsu T et al., Antimicrob Agents Chemother 2024;68:e00267-24. ",
    "Unbound two-compartment model; the plotted concentration is UNBOUND ",
    "cefazolin. Creatinine clearance is from the entered creatinine or an ",
    "assumed normal one. https://doi.org/10.1128/aac.00267-24"
  )
  if (gfrPregnancy != 1) {
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("creatinine clearance x ", PREGNANCY_GFR_FACTOR)))
  }

  return(
    list(
      PK = PK,
      tPeak = tPeak,
      MEAC = MEAC,
      typical = typical,
      upperTypical = upperTypical,
      lowerTypical = lowerTypical,
      reference = reference
    )
  )
}
