# -----------------------------------------------------------------------------
# Rilpivirine (Edurant, 25 mg film-coated tablet; a non-nucleoside reverse
# transcriptase inhibitor of HIV-1): oral, one compartment with ZERO-ORDER
# absorption, apparent (/F) parameters
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min; amounts in
# mg and Concentration.Units "ng", so the plotted concentration is ng/mL of
# total rilpivirine in plasma.
#
# Drafted by Claude Code, 2026-11-30, by the weekly library-expansion routine
# (docs/library-expansion/README.md; plan.csv, Antivirals).  Every number was
# read on the PDF of the source (Table 1 and Table 2 on the page images, the
# Results and Methods in the text layer).  nlmixr2lib's entry
# Aouri_2017_rilpivirine led to the paper; none of its code was used
# (docs/nlmixr2lib/README.md).
#
# SOURCE: AOURI 2017
# ==================
# Aouri M, Barcelo C, Guidi M, Rotger M, Cavassini M, Hizrel C, Buclin T,
# Decosterd LA, Csajka C, and the Swiss HIV Cohort Study.  Population
# pharmacokinetics and pharmacogenetics analysis of rilpivirine in
# HIV-1-infected individuals.  Antimicrob Agents Chemother 2017;61(1):
# e00899-16.  doi 10.1128/AAC.00899-16 (PMID 27799217).  325 plasma
# concentrations (LC-MS/MS, lower limit 5 ng/mL; 1 to 4 per patient, mostly
# one) from 249 adults with HIV-1 in routine therapeutic drug monitoring at
# six Swiss centres, April 2013 to January 2015, all at steady state (at
# least 4 weeks on therapy), all taking rilpivirine 25 mg once daily with
# emtricitabine and tenofovir disoproxil fumarate in one tablet (Methods).
# NONMEM 7.1.0, FOCE-I.  Table 1, medians (ranges): age 46 (22-80) years,
# weight 74 (42-112) kg, height 175 (150-198) cm; 181 men (72.7%), so 68
# women; 51.4% Caucasian, 11.6% African, 35.3% of unknown ethnicity.
#
# Table 2, final model (RSE):
#
#     CL/F = 11.7 L/h     (2.8%; bootstrap 95% CI 10.9-12.5; IIV 33%)
#     V/F  = 401 L        (14.1%; CI 291-525)
#     D1   = 4 h          (24.7%; CI 2.1-9.5), the duration of a zero-order
#                         absorption; the Results call the mean absorption
#                         time 2 h, which is D1/2
#
# One- and two-compartment models with first- and zero-order absorption were
# tested; first-order and sequential zero- then first-order absorption and a
# lag "did not improve the description of the data" (Results).  So the
# absorption is the library's zero-order release (R/oral-zero-order.R), with
# no lag, as carvedilol's.
#
# NO COVARIATES
# =============
# None was retained.  Women's clearance was 13% lower (95% CI 3-25%), dOFV
# -5.3, short of the 7.88 the authors required.  No genotype of CYP3A4*22,
# CYP3A5*3, CYP2C19*2/*17, UGT1A1*28 or UGT1A4*2 improved the fit.  Weight,
# height, age, race, AST, ALT, hepatitis B and C and co-medication were
# tested too.
#
# THE HALF-LIFE IS TOO SHORT
# ==========================
# The model's half-life is ln 2 x 401 / 11.7 = 23.8 h ("24 h", Results).  The
# Edurant label gives a terminal half-life of "approximately 50 hours", and
# the authors (Discussion) attribute the difference to their design: most of
# their samples were drawn within 28 hours of a dose (all 1.25 to 36 h), which cannot see the
# terminal redistribution, and their V/F of 401 L is below the 1,064 L of a
# two-compartment model fitted to the phase 3 data (their reference 1).  So
# THE CURVE IS RIGHT OVER A DOSING INTERVAL AT STEADY STATE AND TOO FAST ON
# EITHER SIDE OF IT: accumulation over the first week, and the washout after
# the last dose, are drawn too quickly.  A missed dose drops the trough
# further here than it does in a patient.  This is said on the help page.
#
# CHECKS (tests/testthat/test-drugs-rilpivirine.R)
# ================================================
# * The authors' simulation (Results): the steady-state trough at 24 h on 25
#   mg once daily averages 69 ng/mL (95% prediction interval 33.5-125.6),
#   with between-subject variability.  This model's typical patient, the
#   cohort's (switch off), gives 65.2 ng/mL, peaks at 117 ng/mL 4 h after
#   the dose (Fig 2A: a median peak near 110 ng/mL at about 4 h) and has an
#   AUC(0-24) of 25/11.7 = 2,137 ng.h/mL.
# * The Edurant label (DailyMed set id 03880372-2c68-45c6-a53a-f420c49541d6,
#   revised 9/2025, section 12.3, read), Table 7, the phase 3 trials in
#   previously untreated adults through week 96 (n = 679): AUC(0-24)
#   2,235 +/- 851 ng.h/mL, median 2,096; trough 79 +/- 35 ng/mL, median 73.
#   Peak "within 4-5 hours".  This model's AUC is 2% above the phase 3
#   median and its trough 11% below it, a difference in the direction the
#   short half-life predicts.
#
# FOOD
# ====
# The label: exposure is about 40% lower fasting than with a meal, and 50%
# lower with only a protein drink; Edurant is to be taken with a meal.  The
# source recorded neither food nor adherence (Discussion); its parameters are
# its outpatients' as they took the drug, but the curve assumes every dose
# entered was taken (AGENTS.md, *Adherence*).
#
# DOSE
# ====
# "Each EDURANT 25 mg tablet contains 27.5 mg of rilpivirine hydrochloride,
# which is equivalent to 25 mg of rilpivirine" (label, section 11).  The
# source's dose is the labelled 25 mg.  Doses are entered as labelled, in mg
# of rilpivirine, with no salt conversion (AGENTS.md, *Dose basis*).
# Edurant PED, 2.5 mg tablets for oral suspension for children, is a
# different product (the label gives it 28-31% lower exposure fasting or with
# yogurt than with a meal) and is not what this model describes.  The
# long-acting intramuscular injection (Cabenuva, with cabotegravir) is not
# this model's either.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# Fixed published values with no size covariate, so they belong to the
# source's cohort (*Anchoring at the source's cohort*): pkSizeFactors() with
# cohortSizeFactors() at Table 1's medians, 74 kg, 175 cm, 46 years, 181 men
# and 68 women.  Every parameter is scaled (*Every parameter is scaled*):
# V/F by the volume factor, CL/F by the clearance factor.  D1 takes none.
# With the switch off every patient receives the published values.  The
# source's own weight test does not exempt them: failing p < 0.05 in a cohort
# of 42 to 112 kg is not evidence that size does not matter (Shafer,
# 2026-11-19).
#
# PREGNANCY
# =========
# Recorded, not applied (data-raw/pregnancyRegistry.R): total exposure in the
# third trimester is 30% to 45% below the same women's postpartum, but no
# lower than the phase 3 trials' non-pregnant adults (label), and a later
# population study found no effect of pregnancy.
#
# NOT MODELLED
# ============
# Unbound rilpivirine (99.7% bound, mainly to albumin, label); interactions
# (it is cleared by CYP3A: rifampin and other inducers, and proton-pump
# inhibitors, are contraindicated, label); food.  No effect site, no band:
# no therapeutic range is established (inst/extdata/therapeuticRanges.csv).
# -----------------------------------------------------------------------------

RILPIVIRINE_CL_F <- 11.7    # L/h, CL/F (Table 2)
RILPIVIRINE_V_F  <- 401     # L, V/F (Table 2)
RILPIVIRINE_D1_H <- 4       # h, duration of the zero-order absorption (Table 2)

# Table 1's medians: the cohort the published values belong to
RILPIVIRINE_COHORT <- list(weight = 74, height = 175, age = 46,
                           men = 181, women = 68)

#' Rilpivirine (Aouri 2017)
#'
#' One compartment with zero-order absorption over 4 h, apparent oral
#' parameters, fitted to 249 adults with HIV-1 in routine therapeutic drug
#' monitoring; no covariates.  Total plasma rilpivirine.  See the header of
#' \code{R/drugs_rilpivirine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
rilpivirine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, RILPIVIRINE_COHORT))

  default <- list(
    v1  = RILPIVIRINE_V_F * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = RILPIVIRINE_CL_F / 60 * size$clearance,
    cl2 = 0,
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
    # The release the engine delivers each oral dose through
    # (R/oral-zero-order.R), in minutes; the source found no lag
    oralZeroOrder = list(duration = RILPIVIRINE_D1_H * 60, lag = 0),
    reference = paste0(
      "Aouri M, Barcelo C, Guidi M, et al., Antimicrob Agents Chemother ",
      "2017;61:e00899-16, Table 2 (249 adults with HIV-1 in routine drug ",
      "monitoring, 25 mg once daily): one compartment with zero-order absorption ",
      "over 4 h, CL/F 11.7 L/h, V/F 401 L, no covariates; anchored at the ",
      "cohort's medians (74 kg, 175 cm, 46 years, 181 men, 68 women). The ",
      "half-life, 24 h, is about half the label's 50 h, most samples having been ",
      "drawn within 28 h of a dose (all within 36 h), so accumulation and washout are drawn too fast. ",
      "Doses in mg of rilpivirine as labelled. https://doi.org/10.1128/AAC.00899-16")
  )
}
