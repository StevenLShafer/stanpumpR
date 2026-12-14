# -----------------------------------------------------------------------------
# Unfractionated heparin: two-compartment intravenous model of anti-IIa
# activity during and after cardiopulmonary bypass (Jia 2015)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in
# international units (IU), and the plotted curve is plasma anti-factor IIa
# activity in IU/mL.  Concentration.Units "IU" (simCpCe()).
#
# SOURCE
# ======
# Jia Z, Tian G, Ren Y, Sun Z, Lu W, Hou X.  Pharmacokinetic model of
# unfractionated heparin during and after cardiopulmonary bypass in cardiac
# surgery.  J Transl Med 2015;13:45.  41 Chinese adults enrolled (32
# completed) at Beijing Anzhen Hospital, with kidney, liver and coagulation
# dysfunction excluded.  375 IU/kg before bypass, 125 IU/kg in the prime, and
# further doses by the coagulation tests; about 33,000 IU an operation.
# Anti-IIa activity (Heparin Chromogenic Activity Kit 820, ACL-TOP) every 30
# min until protamine, then at 2, 4, 8, 12 and 24 h.  NONMEM, two
# compartments, first-order elimination; age, weight and sex were tested and
# none was retained, so the parameters are absolute:
#
#     CL = 1.18 L/h     V1 = 3.04 L     Q = 0.171 L/h     V2 = 8.01 L
#
# PROVENANCE
# ==========
# These four values are the final-model estimates of the paper's Table 2,
# confirmed against the published article: CL 1.18 L/h, V(UFH-C) 3.04 L,
# Q(UFH) 0.171 L/h and V(UFH-P) 8.01 L, with the V terms the apparent central
# and peripheral distribution volumes (2026-10-17).  They also reproduce three
# results the text states: an initial half-life of about 90 min (these give
# 93 min); a rebound after protamine, which the authors modelled by emptying
# the central compartment, that peaks at 0.04 IU/mL about 8 h after bypass and
# stays above 0.02 IU/mL at 24 h (these give 0.039 IU/mL at 8 h and 0.030 at
# 24 h); and a median of 4.8 IU/mL at the end of bypass (about 4 IU/mL for the
# study's doses in a 70 kg patient).
#
# WHAT THIS MODEL IS
# ==================
# Linear kinetics fitted in the setting of bypass: hemodilution, hypothermia
# to 32 C, high doses.  Heparin's clearance is saturable, and its half-life
# outside bypass rises with the dose (the label gives 0.5 to 2 h); none of
# that is in the model, which should not be read as heparin's kinetics on
# the ward or in a low-dose infusion.  Anti-IIa activity is not anti-Xa
# activity and not the ACT: no conversion between them is applied.  The
# initial half-life is 93 min and the terminal one 37 h, the slow return of
# heparin from the peripheral compartment that the authors used to explain
# rebound.
#
# PROTAMINE
# =========
# The clinical event "Protamine" neutralises the drug: at its time the CENTRAL
# compartment is emptied and the PERIPHERAL amount carries over, and the slow
# return of that peripheral heparin is the post-protamine rebound.  That is
# exactly what Jia modelled (their Eqs 11-14: at the neutralisation time Tneu
# the central amount is set to zero while the peripheral amount is carried
# forward), and it is what reproduces their reported rebound, 0.04 IU/mL about
# 8 h after bypass and still above 0.02 IU/mL at 24 h.  Mechanically it is a
# reset of one state variable rather than the change of parameters every other
# clinical event makes, so the set in force after the event is the default set
# again and the work is done by neutralizeState() (R/convertState.R), which
# advanceClosedForm1() applies at the event's time; the drug declares it with
# `neutralization = list(event = "Protamine")` and getDrugPK() carries it.
#
# WHAT THE PROTAMINE EVENT IS NOT.  Jia's protamine is INSTANTANEOUS and
# COMPLETE, and does not depend on the protamine dose: there is no
# heparin-protamine binding model in the paper and none here, so the event
# takes no dose and a half dose is not a half reversal.  Real practice titrates
# protamine to the heparin given, and an inadequate dose leaves circulating
# heparin this event removes.  Nothing of protamine's own kinetics, its
# elimination, its anticoagulant effect in excess, or any reaction to it is
# modelled.  The rebound drawn after the event is the model's peripheral
# return and nothing else; it is not a prediction that a particular patient
# will bleed, and it is not an ACT.  Do not add a dose-response without a
# source that fitted one.
#
# THRESHOLDS
# ==========
# tPeak = 0, so the curve is plasma activity.  No band, no MEAC and no time
# until threshold: anticoagulation on bypass is managed with the ACT, which
# this model does not predict.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# The parameters are fixed values with no size covariate (none was
# retained), so they are the cohort's typical patient's (Table 1, read
# 2026-11-18: 66 kg, 53.4 years, 13 men and 19 women), and with the switch on
# they are anchored at that patient (HEPARIN_COHORT; Steven L. Shafer,
# 2026-11-18): the reference man receives the published volumes divided by
# 0.821 and clearances by 0.862; with it off they are as published
# (legacyVolume = 1).  Heparin is dosed per kilogram (IU/kg), and that
# scaling of the dose is independent of the model's.
#
# (Claude Code, 2026-10-17, at the request of Steven L. Shafer.)
# -----------------------------------------------------------------------------

# Jia 2015 (PMID 25638272), Table 1 (p. 2), read on the PDF 2026-11-18: mean
# 66 kg and 53.4 years, 13 men and 19 women (the 32 who completed; the table's
# heading says 41), Beijing.
# No height is printed: each sex's is the country's mean adult height for the
# birth year (NCD Risk Factor Collaboration, eLife 2016;5:e13410, height at 18
# by birth year), less the 0.2 cm (men) and 0.3 cm (women) a cohort loses per
# decade of age after 18 that the same paper reports. China, born 2015 - 53 =
# 1962: 167.7 cm for men and 156.6 for women.
# The model is anchored at this cohort (Steven L. Shafer, 2026-11-18;
# docs/weight-adjustment.md, Anchoring at the source's cohort).
# Factors 0.821 on volume, 0.862 on clearance.
HEPARIN_COHORT <- list(groups = list(
  list(weight = 66, height = 167.7, age = 53.4, men = 13, women = 0),
  list(weight = 66, height = 156.6, age = 53.4, men = 0, women = 19)))

#' Unfractionated heparin pharmacokinetics (anti-IIa activity, bypass)
#'
#' Jia 2015; see the header of \code{R/drugs_heparin.R}.
#'
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex sex as a string, "female" or "male"
#' @param adjustToFFM scale volumes to the patient's fat-free mass and
#'   clearances to that ratio to the 0.75 power (the default); when
#'   \code{FALSE}, use the published parameters unscaled
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
heparin <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1, cohort = do.call(cohortSizeFactors, HEPARIN_COHORT))

  default <- list(
    v1  = 3.04 * size$volume,
    v2  = 8.01 * size$volume,
    v3  = 1,                                   # two compartments
    cl1 = 1.18  / 60 * size$clearance,
    cl2 = 0.171 / 60 * size$clearance,
    cl3 = 0
  )

  # Protamine (see PROTAMINE above): the kinetics after neutralisation are the
  # same kinetics, so this second PK set is the default one again, and what
  # the event does is empty the central compartment (PK$neutralization,
  # getDrugPK(); neutralizeState(), applied by advanceClosedForm1()).
  Protamine <- default

  events <- c(PK_EVENT_DEFAULT, "Protamine")
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    neutralization = list(event = "Protamine"),
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Jia Z et al., J Transl Med 2015;13:45 (two-compartment model of ",
      "anti-IIa activity during and after cardiopulmonary bypass in cardiac ",
      "surgery; final-model Table 2 estimates). ",
      "https://doi.org/10.1186/s12967-015-0404-5"
    )
  )
}
