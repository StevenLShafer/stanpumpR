# Losartan, oral, forming its active metabolite EXP3174
# (Claude Code, 2026-12-12, at the request of Steven L. Shafer: "Yes, build
# losartan with EXP3174 and the FDA review.")
#
# SOURCES
# =======
# Lo MW, Goldberg MR, McCrea JB, Lu H, Furtek CI, Bjornsson TD.
#   Pharmacokinetics of losartan, an angiotensin II receptor antagonist, and
#   its active metabolite EXP3174 in humans. Clin Pharmacol Ther
#   1995;58:641-9 (PMID 8529329; card papers/digests/PMID_8529329.md), read
#   in full: intravenous losartan, intravenous EXP3174 and oral losartan in
#   healthy men, analysed NON-COMPARTMENTALLY.
# The FDA's 1995 approval review of Cozaar (NDA 020386,
#   https://www.accessdata.fda.gov/drugsatfda_docs/nda/96/020386Orig1s000rev.pdf),
#   scanned, read on the page images: Table 13.1 (PDF p220, study 013,
#   intravenous losartan 10 and 40 mg), Table 17.1 (PDF p224, study 017,
#   intravenous EXP3174 10, 40 and 80 mg), Table 22.3 (PDF p226, study 022),
#   Table 60.1 (PDF p242, study 060, which is Lo's study 2).
# Every number below is derived in data-raw/losartanDerivation.R, which
# prints the arms, the solutions and the checks.
#
# WHY IT CLOSES NOW
# =================
# docs/antihypertensives.md section 15.2 recorded losartan as REFUTED: Lo
# prints CL, Vss and one terminal exponent for each intravenous arm, three
# numbers where two compartments need four, and every member of the family
# left open (V1 6 to 27.5 L with ka fitted to a 1-hour oral peak) gave an
# oral peak 2 to 10 times below Lo's.  The review supplies the fourth number
# Lo does not print: the concentration at the end of each 20-minute
# infusion, C20.  With CL, Vss and the exponent fixed, C20 picks V1.  It is
# printed for three losartan arms and four EXP3174 arms, each of which
# closes on its own:
#
#     losartan  V1 6.82, 6.67, 8.85 L;  V2 26.2, 19.3, 37.7 L; Q 11.9, 7.5, 11.1 L/h
#     EXP3174   V1 4.12, 4.05, 4.50, 3.79 L; V2 12.3, 6.2, 5.3, 6.5 L
#
# POOLING (Steven L. Shafer, 2026-12-13).  The arms are pooled by their
# curves, not their parameters (Sheiner's standard two-stage analysis, which
# is never done here) and not their published inputs: each arm's model is
# simulated as its study ran it, its own 20-minute infusion at its own
# sampling times and never past its last sample, and one two-compartment unit
# disposition function is fitted to the whole cloud of points on the log
# scale, each arm weighted by the subjects it stands for (study 013's two
# arms are the same six men, as are study 017's 10 and 40 mg arms, so each
# carries 3; the rest 6).  Losartan V1 7.78, V2 28.18 L, CL 34.65, Q 8.99
# L/h (distribution half-life 7.3 min, terminal 2.77 h); EXP3174 V1 4.24, V2
# 7.00 L, CL 3.04, Q 1.06 L/h (41 min, 6.47 h).  Weighting the arms equally
# or by the square root of their subjects moves V1 by under 5% and the
# clearances by under 1%.  Study 060's losartan dose is its
# mean ACTUAL 26.4 mg (Lo, Table II footnote), on which its CL was computed;
# the 30 mg nominal dose, which an earlier reading in this session used,
# gives V1 12.1 L.  Study 017 dosed EXP3174 as the hydrochloride and
# computed its clearance on the free acid (CL 0.90-0.91 of nominal dose over
# mean AUC at every dose, 436.905/473.366 = 0.923), so its doses enter as
# free acid.
#
# The refutation failed for a reason worth stating: the fitted family had a
# ONE-HOUR plasma peak from a first-order input.  With V1 7.2 L, losartan's
# central rate constant is 4.7 /h, so the plasma curve after an oral dose
# follows the absorption rate itself and peaks almost at once; no first-
# order input puts a peak at an hour (ka 0.087 /h does, at a tenth of the
# observed peak).  Lo's mean tablet curve (Figure 1) rises from 43 ng/mL at
# 15 minutes to a plateau of 130 to 175 from 30 to 90 minutes: an input
# delayed and then fast.
#
# ABSORPTION.  First order with a lag, fitted to Lo's mean losartan curve
# after the 50 mg tablet (Figure 1, read from a 400-dpi rendering; the
# points are in the derivation script): ka 0.6103 /h, lag 12.72 min.  The
# bioavailability is READ, not fitted: Lo's tablet, 32.6% (geometric mean,
# Table I), the label's "approximately 33%".  The model gives the tablet's
# AUC as 470 ng.h/mL against Lo's 476, a number it was not fitted to.
#
# EXP3174.  14.3% of systemic losartan forms EXP3174 (Lo Table IV, from the
# intravenous arm, molar), so kFormation is 0.143 x CL/V1; 8.0% of an oral
# dose is converted before it reaches the circulation (Table IV,
# presystemic, molar), the metabolite block's firstPassFraction.  Formation
# passes through one transit compartment, which the data require: after
# INTRAVENOUS losartan, gone from the plasma within two hours, EXP3174 still
# peaks at 2.6 to 4 h (review Tables 13.1, 22.3, 60.1), which formation
# straight into EXP3174's 4.1 L could not do.  The intermediate is the
# aldehyde EXP3179, through which losartan is oxidised to the acid; it is
# not plotted.  Its rate, 0.2653 /h (mean 226 min), is fitted to Lo's mean
# EXP3174 curve after the tablet, and first-pass formation passes through
# it too (R/metaboliteCoefficients.R).  mwRatio 436.905/461.015, EXP3174
# free acid over losartan potassium (Lo, Methods).
#
# DOSE BASIS AND UNITS.  Doses are losartan potassium, as labelled.  Lo
# assayed losartan "as potassium salt" and EXP3174 "as free acid", so the
# losartan curve is in losartan potassium equivalents (9.2% above the free
# acid) and the EXP3174 curve in the free acid, as Lo and the review print
# them.  ng/mL.
#
# CHECKS (data-raw/losartanDerivation.R).  50 mg tablet, Lo study 1:
# losartan peak 176 ng/mL at 0.67 h (Lo's mean of individual peaks 296 at
# 1.0 h; his mean curve's peak about 175), AUC 470 (476); EXP3174 peak 186
# at 4.3 h (mean of peaks 249 at 4.1 h; mean curve 215 at 4 h), AUC 1972
# (1915).  50 mg daily for 7 days, the label's Table 2 (hypertensive
# adults): losartan peak 176 (224) at 0.68 h (median 0.9), AUC 470 (442);
# EXP3174 195 (212) at 4.3 h (median 3.5), AUC 1973 (1685).  Study 022's
# 100 mg tablet, whose own bioavailability was 23%: losartan 352 (486), AUC
# 941 (722); EXP3174 372 (584), AUC 3945 (3561).  After intravenous
# losartan the model's EXP3174 peaks earlier (2.6 h) than the review's mean
# of individual times to peak (2.6 to 4.0 h), the one feature one transit
# compartment does not carry; losartan is offered by mouth only, where the
# EXP3174 curve was fitted.
#
# [decision] for Shafer: (1) ka, the lag and the transit rate are fitted to
# Lo's mean curves read from his figure; (2) no renal term, below.  The
# pooling is his (above).
#
# COVARIATES
# ==========
# None was studied: the sources are young healthy men.  Not applied, and
# said on the help page: the label's 50 to 90% higher concentrations and
# areas of both moieties in mild and moderate renal impairment (creatinine
# clearance 30 to 74 mL/min), on no relation to creatinine clearance; its
# losartan concentrations about twice as high in women with hypertension
# (EXP3174 similar); its hepatic impairment (losartan 5-fold, EXP3174
# 1.7-fold); and CYP2C9, whose effect on the conversion is reported by
# genotype group without a model.
#
# BODY SIZE ANCHOR.  No size covariate, so every volume and clearance takes
# the fat-free-mass factors anchored at the sources' cohort
# (docs/weight-adjustment.md): young men, 76.6 kg (Lo's 18 men, 12 at 75.6
# and 6 at 78.6 kg, the only weights the sources print), 24 years (Lo 21 to
# 36; study 013 23.8, study 017 24.2), height 177.3 cm, NCD-RisC's mean
# height at 18 for the United States for birth years about 1967, interpolated
# between the values R/drugs_amlodipine.R records for 1953 (177.17) and 1976
# (177.52).  ka, the lag, the transit rate and the fractions are not scaled.
# With the switch off the published values are used as printed.
#
# PREGNANCY.  No pharmacokinetic study in pregnant women; the drug is
# contraindicated once pregnancy is detected (boxed warning).  Nothing is
# applied (pregnancyRegistry).
#
# VARIABILITY.  No population model was fitted.  Lo prints the between-
# subject spread of the non-compartmental quantities (losartan CL SD 107-
# 188 mL/min, tablet F 12.1 to 66.6%); no between-subject or residual
# variance of a model exists to record.
# -----------------------------------------------------------------------------
LOSARTAN_V1  <- 7.7817     # L, the arms' pooled fit (losartanDerivation.R)
LOSARTAN_V2  <- 28.1842    # L
LOSARTAN_CL  <- 34.6468    # L/h
LOSARTAN_Q   <- 8.9944     # L/h
LOSARTAN_KA  <- 0.6103     # /h, fitted to Lo Figure 1
LOSARTAN_TLAG <- 12.72     # min, fitted to Lo Figure 1
LOSARTAN_F   <- 0.326      # tablet, Lo Table I (geometric mean)
LOSARTAN_F_SYSTEMIC    <- 0.143   # fraction of systemic losartan forming EXP3174, Lo Table IV
LOSARTAN_F_PRESYSTEMIC <- 0.080   # fraction of an oral dose formed before the circulation, Lo Table IV
LOSARTAN_KTR <- 0.2653     # /h, the formation transit, fitted to Lo Figure 1
LOSARTAN_MW_RATIO <- 436.905 / 461.015   # EXP3174 free acid / losartan potassium (Lo, Methods)

EXP3174_V1 <- 4.2435       # L, the arms' pooled fit (losartanDerivation.R)
EXP3174_V2 <- 7.0027       # L
EXP3174_CL <- 3.0411       # L/h
EXP3174_Q  <- 1.0557       # L/h

# The sources' cohort: young healthy men (see the header)
LOSARTAN_COHORT <- list(weight = 76.6, height = 177.3, age = 24, men = 18,
                        women = 0)

losartanSize <- function(weight, height, age, sex, adjustToFFM)
  pkSizeFactors(weight, height, age, sex, adjustToFFM,
                legacyVolume = 1, legacyClearance = 1,
                cohort = do.call(cohortSizeFactors, LOSARTAN_COHORT))

#' Losartan, oral, forming its active metabolite EXP3174
#'
#' Two compartments of losartan with a lagged first-order oral input; 14.3\%
#' of its clearance and 8.0\% of an oral dose form EXP3174
#' (\code{EXP3174}) through a transit compartment.  The dispositions are
#' Lo 1995's intravenous arms closed by the FDA review's end-of-infusion
#' concentrations.  See the header of \code{R/drugs_losartan.R}.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM when \code{TRUE}, scale the volumes and clearances by
#'   fat-free mass, anchored at the sources' cohort
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
losartan <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- losartanSize(weight, height, age, sex, adjustToFFM)
  v1  <- LOSARTAN_V1 * size$volume
  cl1 <- LOSARTAN_CL * size$clearance / 60
  default <- list(
    v1  = v1,
    v2  = LOSARTAN_V2 * size$volume,
    v3  = 1,
    cl1 = cl1,
    cl2 = LOSARTAN_Q * size$clearance / 60,
    cl3 = 0,
    ka_PO = LOSARTAN_KA / 60,
    bioavailability_PO = LOSARTAN_F,
    tlag_PO = LOSARTAN_TLAG
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Lo MW et al., Clin Pharmacol Ther 1995;58:641-9, intravenous arms ",
      "closed by the end-of-infusion concentrations of the FDA review of ",
      "Cozaar (NDA 020386, studies 013 and 060), the arms' curves pooled by ",
      "subjects: two compartments, V1 7.78 L, V2 28.18 L, CL 34.65 L/h, Q ",
      "8.99 L/h; tablet F 0.326 (Lo); ka 0.610 /h after a 13-min lag (fitted ",
      "to Lo's mean curve); 14.3% of clearance and 8.0% of an oral dose form ",
      "EXP3174 through a transit compartment (0.265 /h); volumes and ",
      "clearances anchored at the ",
      "sources' young men by fat-free mass. In ng/mL of losartan potassium. ",
      "https://doi.org/10.1016/0009-9236(95)90020-9"),
    metabolite = list(
      name              = "EXP3174",
      kFormation        = LOSARTAN_F_SYSTEMIC * cl1 / v1,
      firstPassFraction = LOSARTAN_F_PRESYSTEMIC,
      kTransit          = LOSARTAN_KTR / 60,
      mwRatio           = LOSARTAN_MW_RATIO
    )
  )
}

#' EXP3174, losartan's active carboxylic acid metabolite
#'
#' Formed from \code{losartan} and not dosed: two compartments, V1 4.24 L,
#' V2 7.00 L, CL 3.04 L/h, Q 1.06 L/h at the sources' cohort, from
#' intravenous EXP3174 (Lo 1995 and the FDA review's study 017), in ng/mL of
#' the free acid.  See the header of \code{R/drugs_losartan.R}.
#'
#' @inheritParams losartan
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
EXP3174 <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- losartanSize(weight, height, age, sex, adjustToFFM)
  default <- list(
    v1  = EXP3174_V1 * size$volume,
    v2  = EXP3174_V2 * size$volume,
    v3  = 1,
    cl1 = EXP3174_CL * size$clearance / 60,
    cl2 = EXP3174_Q * size$clearance / 60,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Lo MW et al., Clin Pharmacol Ther 1995;58:641-9, and the FDA review ",
      "of Cozaar (NDA 020386, studies 017 and 060): intravenous EXP3174 ",
      "closed by its end-of-infusion concentrations and the arms' curves ",
      "pooled by subjects, two compartments, V1 4.24 L, V2 7.00 L, CL 3.04 ",
      "L/h, Q 1.06 L/h, anchored at the sources' ",
      "young men by fat-free mass; formed from losartan. In ng/mL of the free ",
      "acid. https://doi.org/10.1016/0009-9236(95)90020-9")
  )
}
