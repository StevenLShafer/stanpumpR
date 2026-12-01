# -----------------------------------------------------------------------------
# Baclofen, oral: Vourc'h 2019
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of baclofen (the tablets are labelled as baclofen itself, not a salt),
# concentrations in ng/mL of baclofen in plasma.  Drafted by Claude Code,
# 2026-12-01, at the request of Steven L. Shafer; the outpatient top-200 list
# of docs/library-expansion/plan.csv, rank 111.
#
# SOURCE
# ======
# Vourc'h M, Dailly E, Hourmant Y, Bellouard R, Mahe PJ, Deslandes G,
# Gregoire M, Asehnoune K.  Pharmacokinetics and toxicity of high-dose
# baclofen in ICU patients.  Prog Neuropsychopharmacol Biol Psychiatry
# 2019;92:450-456 (PMID 30826461, doi 10.1016/j.pnpbp.2019.02.016).  Read on
# the archive's PDF (card papers/digests/PMID_30826461.md; Table 4 on the
# page image, Table 1 on the text layer, 2026-12-01).
#
# Twenty mechanically ventilated men in a surgical ICU (median 60.1 years,
# BMI 23.55, CKD-EPI eGFR 103 mL/min/1.73 m2; Table 1), given 50 to 150 mg a
# day of crushed tablets by feeding tube, sampled over 8 h on day 3.  NONMEM:
# one compartment, first-order absorption after a lag, apparent parameters
# (Table 4):
#
#     CL/F = 13.5 x (eGFR/103)^0.839 L/h   (eGFR CKD-EPI, mL/min/1.73 m2)
#     V/F  = 105 L
#     ka   = 2.2 /h, lag 0.37 h
#
# The text prints the clearance with a "+" for the product; Table 4's product
# is used.  Age and weight were tested and not retained.
#
# THE CHOICE OF SOURCE (Steven L. Shafer, 2026-12-01: "Vourc'h, renal
# term").  Vourc'h is the only population model of oral baclofen with a renal
# covariate, and baclofen is excreted mainly unchanged by the kidney (label),
# which is where its toxicity comes from.  Its patients were in intensive
# care and took crushed tablets by feeding tube; the authors attribute the
# lag to altered absorption and ileus.  The outpatient alternative,
# Chevillard 2018 (Fundam Clin Pharmacol 32:239-248, PMID 29091319, 143
# alcohol-dependent outpatients, abstract read), gives CL/F 8.0 L/h, V/F
# 44.5 L and ka 2.23 /h with no renal term; Marsot 2014 (PMID 24033763)
# gives CL/F 9.9 L/h and V/F 80.7 L in outpatients.  Vourc'h's clearance at
# the reference eGFR is a third to two thirds higher than theirs, and its
# volume larger.  Agarwal 2015 (PMID 25028414, card) measured an absolute F
# of 0.74 and a half-life of 4.5 h in healthy volunteers; this model's
# half-life at eGFR 103 is 5.4 h.
#
# RENAL FUNCTION.  CKD-EPI 2009 (the source's equation, its data being from
# 2015) at the entered serum creatinine on the adult scale
# (adultEquivalentCreatinine()) or, if blank, an assumed normal creatinine
# for age and sex.  The exponent rests on 5 patients with renal impairment
# (bootstrap 95% CI 0.18-1.55), so the curve at low eGFR is uncertain.
#
# BODY SIZE.  No size covariate, so V/F and CL/F take pkSizeFactors()
# anchored at the cohort (Steven L. Shafer's rule of 2026-11-18): 20 men,
# 60.1 years, BMI 23.55.  No weight or height is printed: NCD-RisC's mean
# height for French men of the birth cohort 1955 (2015 less 60) less the loss
# with age is taken as 174 cm (between the 174.2 cm R/drugs_tacrolimus.R
# records for the 1956 cohort at 55 and the 171.7 cm R/drugs_epinephrine.R
# records for the 1942 cohort at 64), so 71.3 kg from the BMI.  The eGFR is
# indexed to body surface area, so it carries no weight and the anchor
# applies to the clearance too.  ka and the lag are not scaled.
#
# THE BAND.  None.  The label states no therapeutic range, and the AGNP
# update 2026 (Hart 2026, Table 5) has no baclofen row.  Vourc'h cites 1.1
# mg/L as a toxic level (from Schulz 2012, a compilation); it is not drawn.
#
# PREGNANCY.  No maternal pharmacokinetics in pregnancy was found (PubMed,
# 2026-12-01; Balakirouchenane 2021, PMID 34569533, is a newborn's case with
# one maternal sample).  The eGFR takes the rise in glomerular filtration of
# pregnancy (pregnancyGfrFactor(), x 1.5 when the creatinine is blank), an
# assumption, as for pramipexole.
#
# References
# ----------
# Vourc'h M et al., Prog Neuropsychopharmacol Biol Psychiatry 2019;92:450-456.
#   https://doi.org/10.1016/j.pnpbp.2019.02.016
# Chevillard L et al., Fundam Clin Pharmacol 2018;32:239-248.
#   https://doi.org/10.1111/fcp.12330
# Baclofen tablets USP, US prescribing information (Par, ANDA 077068).
# -----------------------------------------------------------------------------

BACLOFEN_CL       <- 13.5    # L/h at eGFR 103
BACLOFEN_EGFR_REF <- 103     # mL/min/1.73 m2
BACLOFEN_EGFR_EXP <- 0.839
BACLOFEN_V        <- 105     # L
BACLOFEN_KA       <- 2.2     # /h
BACLOFEN_LAG      <- 0.37    # h
# Vourc'h 2019, Table 1: 20 men, 60.1 years, BMI 23.55 (see BODY SIZE)
BACLOFEN_COHORT <- list(weight = 23.55 * 1.74^2, height = 174, age = 60.1,
                        men = 20, women = 0)

#' Baclofen, oral (Vourc'h 2019)
#'
#' One compartment with first-order absorption after a lag, apparent oral
#' parameters, CKD-EPI eGFR on clearance; see the header of
#' \code{R/drugs_baclofen.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#' @param pregnant third trimester: the eGFR x 1.5 when the creatinine is blank
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
baclofen <- function(weight, height, age, sex, adjustToFFM = TRUE,
                     creatinine = NULL, pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, BACLOFEN_COHORT))
  scr  <- adultEquivalentCreatinine(creatinine, age, sex)
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  egfr <- egfrCKDEPI2009(age, sex, scr) * gfrPregnancy
  cl <- BACLOFEN_CL * (egfr / BACLOFEN_EGFR_REF)^BACLOFEN_EGFR_EXP

  default <- list(
    v1  = BACLOFEN_V * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = cl * size$clearance / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = BACLOFEN_KA / 60,
    bioavailability_PO = 1,
    tlag_PO = BACLOFEN_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  creatinineNote <- if (is.null(creatinine))
    paste0("assumed normal serum creatinine ", format(scr), " mg/dL")
  else
    paste0("serum creatinine ", format(creatinine), " mg/dL")
  reference <- paste0(
    "Vourc'h M et al., Prog Neuropsychopharmacol Biol Psychiatry 2019;92:450-456, ",
    "Table 4 (20 ventilated ICU men, crushed tablets by feeding tube): one compartment, ",
    "CL/F 13.5 L/h x (eGFR/103)^0.839, V/F 105 L, ka 2.2 /h, lag 0.37 h; CKD-EPI 2009 ",
    "eGFR ", sprintf("%.0f", egfr), " mL/min/1.73 m2, ", creatinineNote,
    "; anchored at the cohort (20 men, 60 years, BMI 23.6). ",
    "https://doi.org/10.1016/j.pnpbp.2019.02.016")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("eGFR x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)")))

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
