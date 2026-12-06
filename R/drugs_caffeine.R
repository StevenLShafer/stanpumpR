# -----------------------------------------------------------------------------
# Caffeine in adults, oral (Csajka 2005): one compartment, first-order absorption
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in liters, clearances in L/min; amounts in
# mg of caffeine base, so the plotted concentration is mg/L (mcg/mL).
#
# Drafted by Claude Code, 2026-12-06, at the request of Steven L. Shafer ("Add
# oral and iv caffeine if not already there").  The library held only
# caffeineNeonatal (Lee 2002: intravenous caffeine citrate in preterm
# neonates).  This file adds the adult oral drug.  Every number below was read
# on the PDF of the source (PMID_15752380.pdf in the archive): the Methods
# (equations 1-4), the Results, Table 1 and Table 3 (printed p. 344, confirmed
# on the page image).
#
# THE SOURCE
# ==========
# Csajka C, Haller CA, Benowitz NL, Verotta D.  Mechanistic pharmacokinetic
# modelling of ephedrine, norephedrine and caffeine in healthy subjects.
# Br J Clin Pharmacol 2005;59:335-345 (doi 10.1111/j.1365-2125.2005.02254.x).
# 24 healthy adults pooled from two UCSF crossover studies (Table 1): study 1,
# 8 subjects (5 women, 3 men, 25-38 years, 52-88.9 kg) given a herbal
# supplement whose dose was assayed at 175 mg caffeine; study 2, 16 subjects
# (9 women, 7 men, 22-39 years, 58.6-91.5 kg, 144-188 cm) given 200 mg of
# pharmaceutical caffeine, alone and with ephedrine.  Six women took oral
# contraceptives.  417 caffeine plasma concentrations from 30 min to 18 h, by
# LC-MS/MS (limit 25 ng/mL).  NONMEM, FOCE-INTERACTION.  Caffeine was modeled
# first and on its own: one compartment with first-order absorption (a second
# compartment lowered the objective function by only 0.1), the residual
# caffeine present before dosing in 22 subjects carried as a baseline.
#
#     CL/F = 0.083 L/min (SE 9%, IIV 38%), x (1 - 0.54) with oral contraceptives
#     V/F  = 38.6 L      (SE 5%, IIV 20%)
#     ka   = 0.064 /min  (SE 14%, IIV 50%)
#     lag  = 22.2 min after the herbal formulation only; none after the
#            pharmaceutical caffeine
#
# The half-life these give is ln 2 x 38.6 / 0.083 = 322 min, 5.4 h, as the
# Results (5.3 h) and the Discussion (5.4 h) print.  Ephedrine did not change
# caffeine's disposition.
#
# The parameters are APPARENT (CL/F, V/F): "Since no intravenous drug
# concentration data were available, the absolute bioavailability could not be
# estimated".  The model is offered only by mouth, so the apparent values are
# used with F = 1 inside them, and no intravenous dose is offered (below).
#
# Checked against what the fit did not see, in the Discussion: "the t1/2 of 5.4
# h and the oral clearance of 5.0 l h-1 in subjects not taking oral
# contraceptives are in agreement with previously reported values of a t1/2 of
# 5.2-6.8 h and oral clearance of 3.9-5.6 l h-1"; and the half-life with oral
# contraceptives, 11.7 h, against 10.7 h reported before.
#
# DOSE BASIS
# ==========
# Caffeine tablets sold in the US (NoDoz, Vivarin and the like) are labelled in
# mg of caffeine (anhydrous caffeine, the base), and so are beverages; the
# doses here are caffeine base, entered as labelled ("mg PO").  The source is
# not explicit: its Methods call study 2's dose "200 mg caffeine sulphate" and
# its Results call it "caffeine citrate", and caffeine citrate is half caffeine
# base.  Three things say the model's doses were caffeine base.  (1) Study 1's
# dose was assayed as 175 mg of caffeine, and the two studies were fitted with
# one V/F and one CL/F: had study 2 entered 200 mg of citrate for 100 mg of
# base, the herbal product's relative bioavailability would have come out near
# 2, where the fit found 1.19, not retained (delta OF -3.9).  (2) V/F, 38.6 L,
# is 0.5-0.7 L/kg over the subjects' weights, which is caffeine's volume of
# total body water; on a citrate basis the true volume would be half that.
# (3) The Discussion compares the oral clearance with other studies' on a base
# basis and finds agreement.  And the study-2 report itself, Haller 2004 (ref
# 14; Clin Pharmacol Ther 75:259-273, PMID 15060505), says in its abstract
# that its subjects ingested "200 mg caffeine".  [decision] If Haller 2004's
# Methods show a citrate dose entered as citrate, every volume and clearance
# halves; its full text is a row of papers/pending-work.csv.
#
# NO INTRAVENOUS ROUTE
# ====================
# Oral data cannot show a distribution phase, so a model fitted to them is
# wrong in exactly the minutes after an intravenous bolus (Steven L. Shafer's
# decision on ephedrine, 2026-10-28, AGENTS.md).  No adult intravenous caffeine
# study could be read in full for this file: Blanchard and Sawers 1983 (Eur J
# Clin Pharmacol 24:93-98, PMID 6832208; intravenous infusion and oral
# solution, 5 mg/kg, in the same 10 young men; F 108.3 +/- 3.6% in its
# abstract) is the source to build the adult intravenous route from, and it is
# a row of papers/pending-work.csv.  Its abstract (and Newton 1981, PMID
# 7333346: "completely available at all doses") says oral caffeine is
# completely absorbed, which is why apparent and absolute are near each other
# here; that is context, not a number this model uses.
#
# caffeineNeonatal and this drug are different routes and populations, so the
# program's model selection (R/modelSelection.R) has nothing to choose between
# today.  [decision] When the adult intravenous route arrives, Shafer may want
# the two folded into one caffeine group chosen by age, as the chemotherapy
# drugs are; caffeineNeonatal reads no age, and the nearest-population rule
# would hand a child the neonatal model, which is far too slow for a child.
#
# WHAT IS NOT IN THE MODEL
# ========================
# - Oral contraceptives: CL x (1 - 0.54) in the source (Table 3; the Results'
#   "46% decrease" is the share kept, 0.038 of 0.083 L/min).  The Patient
#   Profile has no field for them; held at none, CAFFEINE_OC_DECREASE records
#   the factor.
# - Smoking, which induces CYP1A2 and roughly doubles caffeine clearance (Seng
#   2009, PMID 19125908, abstract: CL 114 + 110 x SMOKE mL/min).  No field.
# - The herbal product's 22.2-min lag: the pharmaceutical form had none, and
#   that is the form a dose table describes.
# - Liver disease, pregnancy (below), CYP1A2 inhibitors (fluvoxamine,
#   ciprofloxacin), and the saturation of caffeine's metabolism at large doses
#   (Kaplan 1997, PMID 9378841, abstract: lower clearance at 500 than at 250
#   mg).  The model is linear.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# The published values carry no size covariate (weight, age and sex were not
# tested), so they take the library's fat-free-mass scaling, volumes by
# $volume and clearances by $clearance; with the switch off they are the
# published values for everyone (legacyVolume = legacyClearance = 1).
# BODY SIZE ANCHOR: Table 1 prints ranges only (22-39 years, 52-91.5 kg, a
# height only for study 2), no central weight, so there is no cohort patient
# to anchor at, and the values stay the 70 kg reference man's, as Shafer
# decided for ranges-only sources on 2026-11-29 (docs/weight-adjustment.md).
# The cohort was 14 women and 10 men.
#
# PREGNANCY
# =========
# Caffeine's half-life rises two- to threefold late in pregnancy (Knutti 1981,
# PMID 7341280, and 1982, abstracts), but no full text with a clearance was
# read, so the change is recorded (registry row, unquantified) and not
# applied; the model does not name `pregnant`.
#
# THE BAND
# ========
# None.  No therapeutic range is established for caffeine in adults (the
# therapeutic-range row), and the conventional neonatal window of 5-20 mg/L
# (caffeineNeonatal) is for apnea of prematurity.  Concentration only: no
# effect site.
# -----------------------------------------------------------------------------

# Csajka 2005, Table 3: caffeine, subjects not taking oral contraceptives
CAFFEINE_CL <- 0.083   # L/min (CL/F)
CAFFEINE_V  <- 38.6    # L (V/F)
CAFFEINE_KA <- 0.064   # /min
# Recorded and not applied (header): the fractional fall in CL/F with oral
# contraceptives, and the lag after the herbal formulation only
CAFFEINE_OC_DECREASE <- 0.54
CAFFEINE_HERBAL_LAG  <- 22.2   # min

#' Caffeine in adults, oral (Csajka 2005)
#'
#' One compartment with first-order absorption, apparent oral parameters,
#' dosed as caffeine (base); see the header of \code{R/drugs_caffeine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
caffeine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)

  default <- list(
    v1  = CAFFEINE_V * size$volume,
    v2  = 1,                          # placeholders: one compartment
    v3  = 1,
    cl1 = CAFFEINE_CL * size$clearance,
    cl2 = 0,
    cl3 = 0,
    ka_PO = CAFFEINE_KA,
    bioavailability_PO = 1,           # apparent parameters: F is inside them
    tlag_PO = 0
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Csajka C et al., Br J Clin Pharmacol 2005;59:335-345: one compartment with ",
    "first-order absorption in 24 healthy adults (22-39 years) given oral caffeine, ",
    "CL/F 0.083 L/min, V/F 38.6 L, ka 0.064 /min (no oral contraceptives)",
    if (isTRUE(adjustToFFM)) ", scaled by fat-free mass about the 70 kg reference man" else "",
    ". Doses are caffeine (base), by mouth only. ",
    "https://doi.org/10.1111/j.1365-2125.2005.02254.x"
  )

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
