# -----------------------------------------------------------------------------
# Gentamicin: two-compartment model with a de-indexed eGFR covariate
# (Smit 2020)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in mcg/mL (= mg/L), total serum.
#
# DISPOSITION
# ===========
# Smit et al. fitted total serum gentamicin in 542 individuals, mostly
# overweight or obese hospital patients with 28 healthy participants of a
# prospective study, with 208 more for validation:
#
#     CL = 3.53 x (G/74) x 0.751^ICU   L/h
#     Vc = 16.6 x (W/70)               L
#     Q  = 1.48                        L/h
#     Vp = 13.4                        L
#
# where G is the DE-INDEXED CKD-EPI eGFR in mL/min (indexed eGFR x BSA/1.73),
# W total body weight, and ICU an indicator for intensive-care admission.
# The ICU factor is not an input here and is left at 1 (not in ICU).  The
# source kept de-indexed eGFR alone on CL, which carries size through G:
# adding total body weight as well brought parameter correlation and no
# significant improvement.  On Vc it fixed the exponent of total body weight
# at 1 (estimated 0.91).
#
# RENAL FUNCTION
# ==============
# G is taken to be the CKD-EPI 2009 equation without the race term (the
# 2021 equation post-dates the source's data, and its main text names only
# "CKD-EPI"; the equations are in a supplement that was not read) at the
# patient's serum creatinine from the Patient Profile, de-indexed by the
# Du Bois body surface area (R/renalFunction.R; a child's creatinine is
# read on the adult scale).  When no creatinine is entered it is an ASSUMED
# NORMAL one: age and sex are then represented but
# renal impairment is not, and gentamicin is the drug for which that matters
# most.  The training range of G was about
# 6-216 mL/min; renal replacement was excluded.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# With the switch on, the weight that enters Vc and the body surface area is
# the pharmacokinetic weight (70 kg x FFM / FFM_ref).  Q and Vp, with no size
# covariate, belong to Smit's typical patient, and with the switch on they are
# anchored at the cohort (GENTAMICIN_COHORT, below; Steven L. Shafer,
# 2026-11-19, after Carbon's second repository audit, A2-F4): they follow the
# library convention (Vp x FFM ratio, Q x ratio ^ 0.75) divided by the
# cohort's factors, 1.0963 and 1.0714, so that Smit's own typical patient
# receives the published values; scaled from the 70 kg reference man, as they
# were, that patient received a Vp 9.6% and a Q 7.1% above them.  A size
# covariate on Vc and (through the de-indexed eGFR) CL does not exempt Q and
# Vp.  Vc and the renal term are not anchored: Vc carries its own weight term,
# and a renal term with body size inside never is.  With it off, total body
# weight enters as published and Q and Vp are fixed.
#
# TARGET
# ======
# Peak/MIC of 8-10 is the historical benchmark, measured in Kashuba 1999 as
# the concentration extrapolated to 30 min after a 30-min infusion, not the
# end-infusion maximum of a two-compartment model.  Troughs are kept below
# 1-2 mg/L to limit toxicity.  No toxicity probability is modelled.
#
# TIME UNTIL THRESHOLD: FREE DRUG AT THE MIC
# ==========================================
# The default threshold (endCe in drugDefaults_global.csv) is the TOTAL
# concentration at which FREE gentamicin equals the MIC of 2 mg/L for the
# Enterobacterales: the susceptible breakpoint of CLSI M100 (from 2023,
# lowered from 4; now FDA-recognised) and EUCAST (S <= 2), and the MIC90 of
# 9,809 US Enterobacterales (Sader 2023).  Gentamicin is essentially unbound
# in serum under physiological conditions (Gordon 1972), so the threshold is
# the MIC itself.  The lowest credible measurements put the free fraction
# near 0.8 (van der Mast 2019; Myers 1978, bracketed at physiological calcium
# and magnesium), which would raise the threshold to 2.5 mg/L.  Around surgery it is given for Gram-negative cover.  See
# R/antibioticThresholds.R.
#
# PREGNANCY
# =========
# Popovic, Grujic and Sabo (J Clin Pharm Ther 2007;32:595-602, Table 2, read
# on the page image; papers/digests/PMID_18021337.md): 4 mg/kg IV at
# induction, 18 women at caesarean section at term against 4 non-pregnant
# women at gynaecological surgery, one-compartment analysis of two samples
# each.  Clearance 3.6 against 3.41 L/h (x 1.056) and Vd 9.05 against 12.05 L
# (x 0.751), so with the Patient Profile's Pregnant field on the clearance is
# multiplied by GENTAMICIN_PREGNANCY_CL and both volumes by
# GENTAMICIN_PREGNANCY_V.  Chosen by Steven L. Shafer on 2026-12-02 ("Most
# recent model usually wins") over the rise in filtration the library applied
# until then (eGFR x 1.5, so CL x 1.5, from Lazebnik 1985's shorter half-life
# at 28-34 weeks and Ansari 2016's physiology), and over Zaske 1980, whose
# patients were postpartum.
# The clearance factor is applied only when the serum creatinine is left blank,
# as the rise in filtration was (pregnancyGfrFactor()): a measured creatinine
# already carries what pregnancy does to the renal estimate.  The volume
# factor does not depend on the creatinine and is applied whenever the field
# is on.  The groups were not matched (81 against 66 kg, a larger weight-based
# dose in the pregnant women), the ratios are of absolute values, and the
# non-pregnant group is 4 women, so the factors are uncertain.
# See R/pregnancy.R.
#
# References
# ----------
# Smit C et al., J Antimicrob Chemother 2020;75:3286-3292.
#   https://doi.org/10.1093/jac/dkaa312
# Popovic J, Grujic Z, Sabo A.  J Clin Pharm Ther 2007;32:595-602.
#   https://doi.org/10.1111/j.1365-2710.2007.00864.x (pregnancy)
# Kashuba ADM et al., Antimicrob Agents Chemother 1999;43:623-629.
#   https://doi.org/10.1128/AAC.43.3.623
# Sader HS et al., Open Forum Infect Dis 2023;10:ofad058.
#   https://doi.org/10.1093/ofid/ofad058
# Gordon RC et al., Antimicrob Agents Chemother 1972;2:214-216.
#   https://doi.org/10.1128/AAC.2.3.214
# van der Mast JE et al., Pharmacol Res Perspect 2019;7:e00483.
#   https://doi.org/10.1002/prp2.483
# Myers DR et al., Clin Pharmacol Ther 1978;23:356-360.
#   https://doi.org/10.1002/cpt1978233356
# -----------------------------------------------------------------------------

# Smit 2020, Table 1, the 542 individuals of the training set: 347 men and 195
# women, median age 69.5 years, weight 90.0 kg, height 175 cm (BMI 29.3).  The
# pooled height is used: the Methods' sex medians (180 and 167 cm) move the
# factor by 0.2%.  Q and Vp are anchored at this cohort (Steven L. Shafer,
# 2026-11-19, after Carbon's second repository audit, A2-F4; see the header).
GENTAMICIN_COHORT <- list(weight = 90, height = 175, age = 69.5, men = 347, women = 195)

# Popovic 2007, Table 2: caesarean at term (n = 18) over non-pregnant (n = 4),
# clearance and one-compartment volume (see the header; Shafer, 2026-12-02).
GENTAMICIN_PREGNANCY_CL <- 3.6 / 3.41
GENTAMICIN_PREGNANCY_V  <- 9.05 / 12.05

#' Gentamicin pharmacokinetics
#'
#' @inheritParams cefazolin
#' @param adjustToFFM evaluate the central volume and the de-indexed CKD-EPI
#'   eGFR (at the entered creatinine, or an assumed normal one) at the
#'   fat-free-mass weight, and
#'   scale the peripheral volume and intercompartmental clearance to fat-free
#'   mass; when \code{FALSE}, use total body weight and the published fixed
#'   peripheral parameters.
#' @param pregnant is the patient pregnant?  \code{TRUE} multiplies both
#'   volumes by 0.751 and, when the creatinine is blank, the clearance by
#'   1.056 (Popovic 2007; see the file's header).
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
gentamicin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       creatinine = NULL, pregnant = FALSE)
{
  # Size scaling (see the header): size$volume is the weight ratio the
  # published Vc and the body surface area see, and is not anchored;
  # sizeFree$clearance and sizeFree$volume scale the size-free Q and Vp,
  # anchored at Smit's cohort (GENTAMICIN_COHORT), and are 1 with the switch
  # off.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = weight / 70, legacyClearance = 1)
  sizeFree <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                            legacyVolume = 1, legacyClearance = 1,
                            cohort = do.call(cohortSizeFactors, GENTAMICIN_COHORT))
  pkW  <- 70 * size$volume

  G <- egfrDeindexed(pkW, height, age, sex,         # mL/min
                     adultEquivalentCreatinine(creatinine, age, sex))
  # Pregnancy (see the header): Popovic 2007's ratios, the clearance's only
  # when the creatinine is blank.
  clPregnancy <- if (isTRUE(pregnant) && is.null(creatinine)) GENTAMICIN_PREGNANCY_CL else 1
  vPregnancy  <- if (isTRUE(pregnant)) GENTAMICIN_PREGNANCY_V else 1
  ICU <- 0                                         # not an input; not in ICU

  cl1 <- 3.53 * (G / 74) * 0.751^ICU / 60 * clPregnancy   # L/min
  v1  <- 16.6 * size$volume * vPregnancy
  cl2 <- 1.48 / 60 * sizeFree$clearance
  v2  <- 13.4 * sizeFree$volume * vPregnancy
  v3  <- 1                                         # no third compartment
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

  tPeak <- 0     # no effect site: exposure against the MIC is the effect
  MEAC  <- 0

  # Band: free drug at the expected MBC of the common pathogens, placed on
  # the plotted curve (R/antibioticMbc.R).
  band         <- antibioticMbcBand("gentamicin")$plotted
  typical      <- band[["typical"]]
  upperTypical <- band[["upper"]]
  lowerTypical <- band[["lower"]]

  reference <- paste0(
    "Smit C et al., J Antimicrob Chemother 2020;75:3286-3292. ",
    "Two-compartment total-serum model with de-indexed CKD-EPI eGFR, ",
    "from the entered creatinine or an assumed normal one; not in ICU. ",
    "https://doi.org/10.1093/jac/dkaa312"
  )
  if (isTRUE(pregnant)) {
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0(if (clPregnancy != 1) sprintf("CL x %.3f, ", clPregnancy),
             sprintf("V1 and V2 x %.3f", vPregnancy)),
      "Popovic J et al., J Clin Pharm Ther 2007;32:595-602"))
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
