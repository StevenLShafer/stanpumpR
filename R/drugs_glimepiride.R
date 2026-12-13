# -----------------------------------------------------------------------------
# Glimepiride, oral (immediate-release tablets): Yoo 2011
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of glimepiride (the tablets are labelled as the base; no salt), plotted in
# ng/mL of glimepiride in serum.  Apparent oral parameters (divided by the
# unknown F).
#
# Drafted by Claude Code, 2026-12-12, at the request of Steven L. Shafer
# (docs/library-expansion/plan.csv, the outpatient top-200 list, rank 128;
# his decision of 2026-12-12 on the absorption, "Yes to ... glimepiride's
# absorption", below).
#
# SOURCE
# ======
# Yoo HD, Kim MS, Cho HY, Lee YB.  Population pharmacokinetic analysis of
# glimepiride with CYP2C9 genetic polymorphism in healthy Korean subjects.
# Eur J Clin Pharmacol 2011;67:889-898 (PMID 21476064, doi
# 10.1007/s00228-011-1035-2).  Read on the archive's PDF (card
# papers/digests/PMID_21476064.md): Table 1 (p. 890), the equations (p. 893)
# and Table 2 (p. 894) on the page images.
#
# 177 healthy Korean men (19-30 years, mean 23.1; 44-106.3 kg, mean 67.6;
# 173.2 cm; creatinine clearance 70.08-196.8 mL/min, median 105.3), the
# reference arms of seven bioequivalence studies, each given one 2 mg Amaryl
# tablet fasting; serum sampled to 12 hours.  CYP2C9*1/*1 163, *1/*3 14 (only
# *3 was genotyped).  NONMEM VI, FOCE-I.  The final model (Table 2):
#
#     two compartments, Vc/F 2.34 L, Q/F 0.434 L/h, Vp/F 4.15 L
#     CL/F = (1.84 - 0.694 G(*1/*3)) (CrCL / 105.3)^0.371 L/h
#     Weibull-type absorption, Ka 0.434 /h, gamma 1.47
#
# The CYP2C9 term is ADDITIVE, as the printed final equation and the
# Discussion's "CL/F of CYP2C9*1/*3 (1.15 L/h)" both read (1.84 - 0.694 =
# 1.146), although the Methods call theta4 a "fractional change" (the card's
# [check]: 1.84 x (1 - 0.694) would be 0.56 L/h, which the Discussion rules
# out).
#
# THE ABSORPTION (Steven L. Shafer, 2026-12-12: "Yes to ... glimepiride's
# absorption", the equations as printed)
# ======================================================================
# The paper writes (p. 893)
#
#     dA(1)/dt = -WB A(1),   WB = 1 - exp(-(Ka t)^gamma)
#
# the printed form of Van Wart's hydrochlorothiazide and furosemide, in which
# WB, a cumulative fraction, is used as a rate (the card's [decision]).  Ka
# and gamma were estimated under that form, so it is implemented as printed:
# the depot's rate constant rises from 0 to exactly 1 /h (t in hours), and
# the engine, whose ka_PO is a constant, carries it as PULSES of the default
# oral form (`oralPulses`, R/oral-pulses.R, the reserved ORAL_PULSE_DEFAULT_FORM
# key), each absorbed at 1.0 /h, the Weibull's own asymptotic rate constant,
# their fractions and delays fitted by data-raw/glimepiridePulses.R:
# furosemide's method (the delays on the staircase of e^t g(t), the
# fractions the exact minimax solution of a linear programme) against an
# independent numerical integration of the exact Weibull system, pooled over
# both genotypes Yoo fitted, creatinine clearances across his studied range
# (the model holds it there) and three body sizes (the volumes and Q x 0.75,
# 1 and 1.33), each normalised by its own peak, and held to hydrochlorothiazide's
# standard: 0.53% of the peak over the curve and 0.01% at the peak.
# tests/testthat/test-drugs-glimepiride.R checks the result against its own
# integration of the exact system, at the pulse times where the
# approximation kinks.  t is the time since each dose (single doses in the
# source), so every dose is pulsed afresh.  The pulses describe nothing about
# the tablet.
#
# THE RENAL TERM, AND WHY IT IS HELD TO YOO'S RANGE ([decision] for Shafer)
# ========================================================================
# Yoo does not name the estimator of CrCL (mL/min, not indexed); it is taken
# as Cockcroft-Gault (an assumption: the library's usual reading of an
# unindexed creatinine clearance), at the pharmacokinetic weight with the
# switch on and total weight with it off, on the Patient Profile's creatinine
# through adultEquivalentCreatinine() (an assumed normal value when blank).
# The term was fitted in healthy men at 70 to 197 mL/min, borderline
# (delta OFV 5.11, P = 0.024), and the label's renal study runs the other way
# below that range: "Although glimepiride serum concentrations decreased with
# decreasing renal function ... The apparent terminal half-life (T 1/2) for
# glimepiride did not change" (single 3 mg doses in 15 patients from CLcr
# above 50 to below 20 mL/min; the label, sec. 12.3, which gives no reason;
# the parent is >99.5% bound, and less binding would raise its clearance).  Extrapolated, Yoo's
# term would RAISE the concentrations there.  So the creatinine clearance is
# held to Yoo's studied 70.08-196.8 mL/min (GLIMEPIRIDE_CRCL_RANGE): renal
# impairment changes nothing, and the help page says what the label found.
# The metabolites M1 and M2, which accumulate in renal failure (the label),
# are not modelled.
#
# CYP2C9 ([decision] for Shafer).  Only *1/*3 was fitted (no *3/*3; *2 not
# genotyped, being rare in Koreans).  *1/*3 takes Yoo's 1.146 L/h; every
# other diplotype takes the reference *1/*1 value, the library's rule for a
# category its source did not fit.  So *2/*3 and *3/*3, which lose more
# CYP2C9 activity than *1/*3, are drawn as *1/*1 here: the curve for them is
# too LOW, and the help page says so.
#
# CHECKS (not used in the fit)
# ============================
# - Clearance: the label's intravenous clearance is 47.8 mL/min (2.87 L/h)
#   and Vd 8.8 L in healthy subjects, so with complete absorption Yoo's
#   1.84 L/h is 36% lower, and his Vss/F 6.49 L a quarter lower.  Yoo cites
#   CL/F of 4.31 L/h in Finns and 3.65 L/h in Japanese patients with
#   diabetes, and puts the differences down to structure and population.
#   Recorded, not reconciled (only clearance is real; it is lower here).
# - The label: peak 2 to 3 hours after a dose (the model: see the test);
#   no accumulation with once-daily dosing; between-subject variability 24 to
#   29%, within-subject 15 to 23%.  Yoo's observed peaks after 2 mg were
#   118.6-489.5 ng/mL, means 264.4 (*1/*1) and 316.1 (*1/*3) ng/mL.
#
# VARIABILITY (Yoo 2011, Table 2, final model; recorded per the rule of
# 2026-12-09, not used): between-subject CV 29.00% on CL/F, 32.25% on Q/F,
# 53.76% on Ka; none on Vc/F, Vp/F or gamma; residual 25.77% proportional
# and 4.87 ng/mL additive; eta shrinkage all below 0.21.
#
# BODY SIZE (docs/weight-adjustment.md).  CL/F carries Cockcroft-Gault, which
# has weight inside it, so it takes no size factor (never anchored).  Vc/F,
# Q/F and Vp/F have no size term in the source (weight, BSA and age were
# screened and not retained) and take the fat-free-mass factors anchored at
# Yoo's cohort (Table 1: 177 men, 23.1 years, 67.6 kg, 173.2 cm), volumes by
# $volume and Q by $clearance; with the switch off they are the published
# values for everyone.
#
# PREGNANCY: no pharmacokinetic study in pregnancy (registry row).  No
# therapeutic range.  Concentration only: no effect site, no glucose.
#
# References
# ----------
# Yoo HD et al., Eur J Clin Pharmacol 2011;67:889-898.
#   https://doi.org/10.1007/s00228-011-1035-2
# Glimepiride tablets, US prescribing information, Accord Healthcare, ANDA
#   078181, revised 12/2026 (papers/labels).
# -----------------------------------------------------------------------------

GLIMEPIRIDE_CL         <- 1.84     # L/h, CYP2C9*1/*1 at CrCL 105.3 mL/min
GLIMEPIRIDE_CL_STAR3   <- -0.694   # L/h, added for *1/*3
GLIMEPIRIDE_CRCL_REF   <- 105.3    # mL/min, the cohort's median
GLIMEPIRIDE_CRCL_EXP   <- 0.371
GLIMEPIRIDE_CRCL_RANGE <- c(70.08, 196.8)   # mL/min, Table 1
GLIMEPIRIDE_VC         <- 2.34     # L
GLIMEPIRIDE_Q          <- 0.434    # L/h
GLIMEPIRIDE_VP         <- 4.15     # L
GLIMEPIRIDE_WEIBULL_KA    <- 0.434 # /h, the Weibull's scale: NOT a rate constant
GLIMEPIRIDE_WEIBULL_SHAPE <- 1.47  # gamma
GLIMEPIRIDE_KA         <- 1.0      # /h, exact: the limit of 1 - exp(-(Ka t)^gamma)
GLIMEPIRIDE_COHORT <- list(weight = 67.6, age = 23.1, men = 177, women = 0, height = 173.2)

# The discretisation (header; data-raw/glimepiridePulses.R, run as
# "256:0.5": 256 delays on the staircase, offset 0.5, of which the linear
# programme keeps 43).  Pooled over both genotypes, Yoo's studied creatinine
# clearances and three body sizes: 0.344% of the peak over the curve and
# 0.0045% at the peak, about 65% and 45% of the standard.  The fractions are
# printed to six places, so they are renormalised to sum to exactly 1.
GLIMEPIRIDE_PULSE_FRACTION <- local({
  f <- c(0.025686, 0.036141, 0.054485, 0.014230, 0.064060, 0.026278, 0.057129,
         0.060955, 0.069439, 0.007987, 0.069151, 0.028853, 0.059081, 0.047858,
         0.058477, 0.035113, 0.056787, 0.035096, 0.012467, 0.039244, 0.011113,
         0.003703, 0.009450, 0.007758, 0.003567, 0.002321, 0.006722, 0.001284,
         0.006001, 0.002337, 0.007402, 0.003986, 0.004856, 0.002892, 0.005714,
         0.001675, 0.005195, 0.005391, 0.004137, 0.016890, 0.018556, 0.003035,
         0.007499)
  f / sum(f)
})
GLIMEPIRIDE_PULSE_DELAY <- c(7.5639, 14.8526, 24.2275, 31.0582, 36.6440, 43.6565, 49.6275, 56.5431,
                             65.4644, 70.7545, 75.6651, 82.4900, 88.8232, 95.7507, 105.0263, 112.0737,
                             121.4025, 131.2871, 136.1692, 145.0948, 151.6167, 154.0786, 156.5525,
                             159.8736, 161.5453, 163.2253, 164.9142, 166.6128, 168.3218, 170.0420,
                             172.6447, 175.2768, 177.9411, 179.7367, 182.4613, 185.2264, 187.0941,
                             190.8924, 194.7830, 200.8154, 226.9642, 245.0504, 284.9039)   # minutes

#' Glimepiride apparent oral clearance (Yoo 2011)
#'
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min; held to the
#'   studied 70.08-196.8
#' @param cyp2c9 CYP2C9 diplotype; only "*1/*3" moves it
#' @returns CL/F in L/h
#' @keywords internal
glimepirideClearance <- function(crcl, cyp2c9 = CYP2C9_DEFAULT)
{
  crcl <- min(max(crcl, GLIMEPIRIDE_CRCL_RANGE[1]), GLIMEPIRIDE_CRCL_RANGE[2])
  (GLIMEPIRIDE_CL + if (identical(cyp2c9, "*1/*3")) GLIMEPIRIDE_CL_STAR3 else 0) *
    (crcl / GLIMEPIRIDE_CRCL_REF)^GLIMEPIRIDE_CRCL_EXP
}

#' Glimepiride, oral (Yoo 2011)
#'
#' Two compartments with Yoo's Weibull absorption, carried as pulses of the
#' default oral form; CYP2C9*1/*3 and creatinine clearance on CL/F.  See the
#' header of \code{R/drugs_glimepiride.R}.
#'
#' @inheritParams cefazolin
#' @param cyp2c9 CYP2C9 diplotype, one of \code{CYP2C9_VALUES}; only "*1/*3"
#'   was fitted
#' @param creatinine serum creatinine, mg/dL; NULL for an assumed normal
#'   value for the age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
glimepiride <- function(weight, height, age, sex, adjustToFFM = TRUE,
                        cyp2c9 = CYP2C9_DEFAULT, creatinine = NULL)
{
  if (length(cyp2c9) != 1 || !cyp2c9 %in% CYP2C9_VALUES)
    stop("Invalid cyp2c9: ", paste(cyp2c9, collapse = ", "), ". Must be one of: ",
         paste(CYP2C9_VALUES, collapse = ", "))
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, GLIMEPIRIDE_COHORT))
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  crcl <- creatinineClearanceCG(pkW, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex))
  cl <- glimepirideClearance(crcl, cyp2c9)

  default <- list(
    v1  = GLIMEPIRIDE_VC * size$volume,
    v2  = GLIMEPIRIDE_VP * size$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = GLIMEPIRIDE_Q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = GLIMEPIRIDE_KA / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = 0               # the lag is in the pulse delays
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Yoo HD et al., Eur J Clin Pharmacol 2011;67:889-898, Table 2 (177 healthy Korean men, ",
    "2 mg): two compartments, CL/F (1.84 - 0.694 for CYP2C9*1/*3) x (CrCL/105.3)^0.371 L/h ",
    "(here ", signif(cl, 3), " L/h, CYP2C9 ", cyp2c9, ", Cockcroft-Gault ",
    round(crcl), " mL/min",
    if (is.null(creatinine) || is.na(creatinine)) ", serum creatinine assumed normal" else "",
    ", held to the studied 70-197), Vc/F 2.34 L, Q/F 0.434 L/h, Vp/F 4.15 L; its Weibull ",
    "absorption (Ka 0.434 /h, gamma 1.47, as printed) carried as ",
    length(GLIMEPIRIDE_PULSE_FRACTION), " lagged fractions absorbed at 1.0 /h, the ",
    "Weibull's asymptotic rate",
    if (isTRUE(adjustToFFM)) "; volumes scaled by fat-free mass about Yoo's cohort" else "",
    ". Serum glimepiride. https://doi.org/10.1007/s00228-011-1035-2")

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    oralPulses = stats::setNames(
      list(list(fraction = GLIMEPIRIDE_PULSE_FRACTION,
                delay    = GLIMEPIRIDE_PULSE_DELAY)),
      ORAL_PULSE_DEFAULT_FORM)
  )
}
