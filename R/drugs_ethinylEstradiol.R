# -----------------------------------------------------------------------------
# Ethinyl estradiol and drospirenone, the components of Yaz and Yasmin:
# Reif 2013
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min.  Ethinyl
# estradiol is plotted in pg/mL (amounts in ng), drospirenone in ng/mL.
# Drafted by Claude Code, 2026-12-02, at Steven L. Shafer's request of that
# day ("fit losartan, ethinyl estradiol, and cetirizine in that order").
#
# SOURCE
# Reif S, Snelder N, Blode H.  Characterisation of the pharmacokinetics of
#   ethinylestradiol and drospirenone in extended-cycle regimens: population
#   pharmacokinetic analysis from a randomised Phase III study.  J Fam Plann
#   Reprod Health Care 2013;39:e1.  PMID 23493606, doi
#   10.1136/jfprhc-2012-100397.  Read on the PDF (papers/digests/
#   PMID_23493606.md), Appendices 1 and 2 (pp. 12-13) on the page images.
#
# About 1100 healthy young women taking ethinyl estradiol 20 mcg with
# drospirenone 3 mg (Yaz) once daily in three regimens; two serum samples at
# week 3 and two at week 27, 99% within 36 h of a dose; 4218 ethinyl
# estradiol samples (GC-MS, LOQ 5 pg/mL) from 1109 women and 4042
# drospirenone samples (RIA, LOQ 0.1 ng/mL) from 1096.  Age median 24
# (5th-95th 19-34) years, weight median 62 (51-79.8) kg, BMI median 22.
# NONMEM VI, FOCE-I; structures from Bayer's Phase I model (Blode 2012).
#
# ETHINYL ESTRADIOL (Appendix 1): three compartments, first-order absorption
# after a lag, apparent (F = 1 at week 3):
#   CL/F  25.3 L/h x (1 + 0.208 (ln AGE - ln 24)) x (1 + 0.00591 (BW - 62))
#   V2/F  23.9 L (central), V4/F 23.9 L (set equal), Q4/F 8.49 L/h
#   V3/F  1330 L (deep), Q3/F 52.9 L/h
#   ka 0.295 /h, ALAG 0.353 h
#   relative F at week 27 +8.15%, not applied: week 3 is the reference.
# The library's v2/cl2 is the source's V4/Q4 and v3/cl3 its deep V3/Q3.
#
# DROSPIRENONE (Appendix 2): two compartments, first-order absorption after a
# lag, apparent:
#   CL/F  3.52 L/h x (1 + 0.00672 (BW - 62)) (week 3; week 27 -6.55%, not
#         applied)
#   V2/F  51.6 L, V3/F 204 L, Q3/F 17.5 L/h, ka 2.18 /h, ALAG 0.372 h
# The covariate line printed "CO2 = (1 CL_BW* (BW-62))" has lost its "+";
# the card shows that reading it as 1 + 0.00672 (BW - 62) reproduces Table 3.
#
# DOSE BASIS: mg of each steroid as labelled (Yaz: 3 mg drospirenone and
# 0.02 mg ethinyl estradiol per active tablet; Yasmin 3 mg and 0.03 mg).
#
# EXPOSURE, AND WHERE IT DISAGREES WITH THE LABEL.  The model's steady-state
# AUC(0-24) at 20 mcg is 20 / 25.3 = 790 pg.h/mL of ethinyl estradiol (Table
# 3: 789.8) and 3 / 3.52 = 852 ng.h/mL of drospirenone.  The Yaz label's Table
# 3 (cycle 1, day 21, 23 women) gives drospirenone 763 ng.h/mL, which agrees,
# but ethinyl estradiol 220 pg.h/mL, a third of the model's; the authors
# themselves report 220 and 225 in their Phase I studies and put the
# difference down to ethinyl estradiol's known variability (p. 10).  The
# label's figure is the outlier among the sources at 20 mcg: the Alesse label
# (levonorgestrel combination) gives 776 pg.h/mL and Koch's GC-MS study 596
# (both quoted by Luo 2019, Contraception 99:256, PMC6441376), and the Yasmin
# label 461 at 30 mcg (307 at 20).  By the rule that a later finding
# outranks a label (AGENTS.md), and since Reif's women took the same product,
# the model is used as published and the help page says so.  Ethinyl
# estradiol's terminal phase (the deep compartment) is the source's; the
# label's 24-hour half-life is a reported literature value.
#
# BODY SIZE.  Each clearance carries its own weight term, kept as fitted and
# given nothing more.  The volumes and the intercompartmental clearances have
# no size covariate, so they are anchored at the cohort (median 62 kg, 24
# years, BMI 22, 1109 women) and scaled by fat-free mass with the switch on;
# the switch off gives the published values.  The age term on ethinyl
# estradiol's clearance floors at 18 years (ADULT_AGE_TERM_FLOOR): ln(age)
# is -Inf at age 0, and the source studied women from about 19.
#
# PREGNANCY: contraindicated (the labels); no pregnancy pharmacokinetics.
# No therapeutic range.  Concentration only: no effect site.
# -----------------------------------------------------------------------------

EE_CL       <- 25.3    # L/h, 24 years, 62 kg
EE_CL_AGE   <- 0.208   # per unit ln(age) about ln(24)
EE_CL_BW    <- 0.00591 # per kg about 62 kg
EE_V1       <- 23.9    # L, the source's V2/F (central)
EE_V2       <- 23.9    # L, the source's V4/F, set equal to the central
EE_Q2       <- 8.49    # L/h, the source's Q4/F
EE_V3       <- 1330    # L, the source's deep V3/F
EE_Q3       <- 52.9    # L/h, the source's Q3/F
EE_KA       <- 0.295   # /h
EE_TLAG     <- 0.353   # h
DROSPIRENONE_CL    <- 3.52    # L/h, week 3, 62 kg
DROSPIRENONE_CL_BW <- 0.00672 # per kg about 62 kg
DROSPIRENONE_V1    <- 51.6    # L
DROSPIRENONE_V2    <- 204     # L
DROSPIRENONE_Q2    <- 17.5    # L/h
DROSPIRENONE_KA    <- 2.18    # /h
DROSPIRENONE_TLAG  <- 0.372   # h
REIF_REFERENCE_AGE    <- 24
REIF_REFERENCE_WEIGHT <- 62
# Reif 2013, Table 2 (the ethinyl estradiol dataset): medians
REIF_COHORT <- list(weight = 62, age = 24, men = 0, women = 1109, bmi = 22)

reifReference <- function(detail)
  paste0("Reif S et al., J Fam Plann Reprod Health Care 2013;39:e1 (about 1100 ",
         "healthy women taking Yaz): ", detail, "; volumes and intercompartmental ",
         "clearances anchored at the cohort (62 kg, 24 years). ",
         "https://doi.org/10.1136/jfprhc-2012-100397")

#' Ethinyl estradiol (Reif 2013), a component of Yaz and Yasmin
#'
#' Three compartments with first-order absorption after a lag, apparent oral
#' parameters, fitted in about 1100 healthy young women taking ethinyl
#' estradiol 20 mcg with drospirenone 3 mg.  Weight and age on clearance.
#' Plotted in pg/mL.  Concentration only.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
ethinylEstradiol <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, REIF_COHORT))
  ageTerm <- max(age, ADULT_AGE_TERM_FLOOR)
  cl <- EE_CL * (1 + EE_CL_AGE * (log(ageTerm) - log(REIF_REFERENCE_AGE))) *
    (1 + EE_CL_BW * (weight - REIF_REFERENCE_WEIGHT))

  default <- list(
    v1  = EE_V1 * size$volume,
    v2  = EE_V2 * size$volume,
    v3  = EE_V3 * size$volume,
    cl1 = cl / 60,
    cl2 = EE_Q2 / 60 * size$clearance,
    cl3 = EE_Q3 / 60 * size$clearance,
    ka_PO = EE_KA / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = EE_TLAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reifReference(sprintf(
      "ethinyl estradiol three compartments, CL/F %.1f L/h (25.3 L/h at 24 years and 62 kg), V1 23.9, V2 23.9, V3 1330 L, Q2 8.49, Q3 52.9 L/h, ka 0.295 /h, lag 0.353 h",
      cl))
  )
}
