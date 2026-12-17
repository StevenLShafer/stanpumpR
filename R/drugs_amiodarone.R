# -----------------------------------------------------------------------------
# Amiodarone: long-term oral therapy, with desethylamiodarone as its active
# metabolite
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code, 2026-10-07, at the request of
# Steven L. Shafer, a co-author of the source.  Every number below was checked
# against the published article (Table II, Methods, Results and Discussion).
# Verified by tests/testthat/test-drugs-amiodarone.R, which derives its
# expectations independently of this file.
#
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in mcg/mL (= mg/L) of serum amiodarone.  Doses are the
# labelled mg of amiodarone hydrochloride tablets, as Pollak's patients took
# them.  The source reports clearances in L/day; they are divided by
# MINS_PER_DAY here.
#
# THE SOURCE
# ==========
# Pollak, Bouillon and Shafer 2000: 77 patients (50 men, 27 women) treated
# for ventricular and supraventricular arrhythmias in a Halifax, Nova Scotia
# clinic, 605 trough serum samples drawn fasting before the morning dose, each
# assayed for amiodarone and desethylamiodarone by HPLC (limit of
# quantitation 0.1 mg/L), over a mean of 24 months of therapy (0.2 to 92).
# NONMEM, first-order conditional estimation with eta-epsilon interaction.  A
# two-compartment model improved the objective function by 164 points over
# one compartment; three compartments did not improve it.
#
# Table II, apparent parameters (see below), with interindividual CV:
#
#     V1/F    882 L        not estimable (%SE 32.4)
#     V2/F    12,700 L     58.4%
#     CL1/F   229 L/day    31.2%
#     CL2/F   588 L/day    56.2%
#
# The abstract prints CL2/F as 599 L/day; that is a misprint (Steven L. Shafer,
# a co-author, 2026-10-08), and Table II's 588 is the estimate.  The
# difference is small: the half-lives are 17.33 h and 55.36 days with 588,
# 17.09 h and 55.09 days with 599, and the paper reports 17 h and 55 days.
#
# APPARENT ORAL PARAMETERS, AND WHY THERE IS NO INTRAVENOUS UNIT
# ==============================================================
# No patient received intravenous amiodarone, so every parameter is divided
# by the unmeasured bioavailability F.  Apparent parameters predict oral
# concentrations correctly, because F cancels, and intravenous ones wrong by
# 1/F (docs/adding-a-drug.md, "Apparent parameters restrict the route").
# There is a second reason.  The paper's own limitations section says that
# the paucity of data in the first month (11 observations in the first week,
# 64 in the first month) may account for the large V1 and its high standard
# error, "making the model ill-suited to predict what happens after single
# doses or short-term intravenous infusions".  Acute intravenous amiodarone
# has its own population kinetics (Korth-Bradley 1996, Pollak's reference
# 37), whose clearance, about 0.22 L/h/kg, is larger than 229 L/day x F for
# any F up to 1, so no choice of F reconciles the two.  Intravenous
# amiodarone is therefore a separate drug, "amiodaroneIV", built on that
# intravenous model (R/drugs_amiodaroneIV.R).
#
# ORAL INPUT AS A CONSTANT DAILY RATE
# ===================================
# Pollak modelled a daily oral dose as a constant-rate input over 24 hours
# (400 mg/day as 16.7 mg/h), for three stated reasons: no patient was sampled
# more than once within a dosing interval, so no absorption rate constant
# could be estimated; the elimination half-life exceeds the dosing interval
# 60-fold; and the daily dose is small against the amount in the body, so the
# concentration should vary by less than 10% within a dosing interval.
#
# The unit "mg/day PO" (poRateUnits, R/constants.R) is that input.  simCpCe()
# runs it as a rate on the apparent parameters, with no absorption rate
# constant and no bioavailability, both being inside the apparent scale; the
# model therefore carries no ka_PO.  Each row sets the running daily rate
# from its time, and 0 mg/day PO stops it.  No first-order "mg PO" unit is
# offered, because Pollak identified no ka: any value would be an assumption,
# and a first-order input on these parameters would put the troughs, which
# are what was fitted, below the published fit.  No salt or molecular-weight
# conversion is applied: the doses Pollak fitted were tablet mg, and F
# absorbs the difference.
#
# DESETHYLAMIODARONE
# ==================
# The input to Pollak's metabolite model was "the quantity of amiodarone
# permanently cleared from the serum (presumably by metabolism to
# desethylamiodarone)", from each patient's post hoc parent parameters.  That
# is a formation flux of CL1/F x Cp on a mass basis: every milligram of
# amiodarone eliminated becomes a milligram of desethylamiodarone input.  In
# the library's terms, kFormation = cl1 / v1 (k10), firstPassFraction = 0 and
# mwRatio = 1.  The engine does not subtract formation from the parent,
# whose fitted clearance already contains it, and here that is exactly the
# published structure (Pollak's Fig 2): all of the parent's elimination
# feeds the metabolite.  kFormation is computed from the SCALED cl1 and v1
# so that it remains the parent's own k10 under size scaling.  The molar
# ratio (617.3 / 645.3) and the hydrochloride salt factor are deliberately
# NOT applied: the metabolite's parameters were fitted on this mass basis,
# and are apparent on it (R/drugs_desethylamiodarone.R).
#
# AN ACTIVE PARENT WITH NO EFFECT SITE, NOT A PRODRUG
# ===================================================
# Amiodarone is itself active, and desethylamiodarone appears to be of equal
# potency (Nattel and Talajic 1988, Pollak's reference 40).  Neither has an
# effect-site model: no human ke0 for the antiarrhythmic effect has been
# published, and Pollak's discussion notes that serum reflects the site of
# action only at steady state.  tPeak is therefore zero, ke0 is zero, and
# the plot shows serum concentrations, which is what the therapeutic window
# refers to.  prodrug = FALSE tells the help page (R/help-drugs.R) that this
# is an active parent that merely lacks an effect-site model, not a prodrug
# like codeine whose effect is entirely the metabolite's.
#
# THERAPEUTIC WINDOW AND THE TIME UNTIL THRESHOLD
# ===============================================
# The band in inst/extdata/drugDefaults_global.csv is the 1.0 to 2.5 mg/L
# window of the product monograph, which Pollak's Fig 1 draws over the
# PARENT concentrations, with the paper's target of 1.5 mg/L as the typical
# value.  The window is for amiodarone only; no range has been established
# for desethylamiodarone.  endCe is 1.0 mg/L, so the time until threshold is
# the time for serum amiodarone to fall below the window if dosing stopped:
# Pollak's context-sensitive decrement put in clinical terms.  It is timed on
# the plasma, as for every drug without an effect site.  MEAC is zero:
# amiodarone is not an opioid.
#
# COVARIATES AND BODY SIZE (docs/weight-adjustment.md)
# ====================================================
# None.  Age, sex, height, weight and lean body mass were tested against
# every volume and clearance and none met the inclusion criterion (P < .01).
# Pollak's parameters are therefore fixed published values, the typical
# values of his cohort, and with the switch on they are anchored at it
# (Steven L. Shafer, 2026-11-18; docs/weight-adjustment.md, Anchoring at the
# source's cohort): volumes x the fat-free-mass ratio to the cohort's typical
# patient, clearances x that ratio ^ 0.75.  With the switch off, the published
# values unscaled (legacy factors 1), which reproduces Pollak exactly whatever
# the patient's size.
#
# The cohort is taken sex by sex at each sex's own means (Table I, read on
# the PDF 2026-11-18: men 81.4 kg, 173 cm, 61.3 y, n 50; women 71.7 kg,
# 158 cm, 69.0 y, n 27), AMIODARONE_COHORT.  Its factors are 0.977 on volume
# and 0.982 on clearance, so the reference man's values are 2% above the
# published ones.  (Until 2026-11-18 this header judged the 1% difference in
# fat-free mass too small to re-anchor; the rule now anchors every such
# model.)  Desethylamiodarone makes the identical call: its apparent
# scale is only consistent with the parent's if both scale together.  The
# cohort was adults of 22 to 86 years and 39 to 133 kg; the help page's
# child and infant are extrapolation, evaluated only because every model in
# the library is tabulated at them.
#
# THE PHYSIOLOGY SLIDERS (2026-12-17)
# ==================================
# Both this entry and desethylamiodarone have rows in
# inst/extdata/physiologyParameters.csv, wholly hepatic (fraction_renal 0,
# fraction_hepatic 1): renal excretion of unchanged amiodarone is negligible,
# renal impairment does not alter its disposition and it is not dialysable,
# and the drug is N-dealkylated by CYP3A and CYP2C8 (Cordarone label 12.3).
# The extraction ratio computed from the apparent CL1/F is 0.097 (about 0.048
# at the label's F of 0.5), so the drug is low extraction and the well-stirred
# model moves CL1/F nearly in proportion to the liver slider (x0.53 at liver
# x0.5) and hardly at all with the cardiac slider (x0.91 at cardiac x0.5).
# oral_first_pass is FALSE: F is already inside the apparent scale and there
# is no ka_PO to correct.
#
# THE METABOLITE MOVES WITH IT.  physiologyUnsupported() refused any model
# carrying an X$metabolite until Steven L. Shafer lifted it narrowly on
# 2026-12-17 ("Lift it narrowly"), because applyPhysiology() scaled each set's
# cl1 and v1 but not X$metabolite$kFormation.  For this drug the consequence
# was arithmetical and exact: kFormation IS the parent's whole k10 (cl1/v1,
# all of its elimination being formation), so left unscaled beside a scaled
# k10 the steady-state formation flux would become the dose rate x v1Factor /
# clFactor -- halving the liver would form desethylamiodarone at twice the
# rate amiodarone is given.  applyPhysiology() now scales kFormation by
# clearance / v1, which keeps it the parent's own k10 exactly as the size
# scaling already does, and metaboliteScalable() admits only that structure:
# a partial fraction metabolised stays refused, because the blended clearance
# factor need not be the factor of the route that forms the metabolite.
#
# Desethylamiodarone carries the same hepatic row (E 0.107 from its own
# apparent clearance), so both clearances take a similar but not identical
# factor and the 0.90 steady-state ratio between them is APPROXIMATELY
# preserved, by how much depending on where the sliders are: within about
# half a per cent at liver x0.5, but up to about 9 per cent at the corners of
# the slider range, where the two extraction ratios diverge most (cardiac
# x0.1 with liver x10 takes it from 0.90 to 0.99; cardiac x0.1 alone to
# 0.94).  Over nearly all of the range the two move the same way, but not
# all: a factor is 1 where E = q(l - 1)/(l - q), so the two straddle 1 --
# one clearance rising while the other falls -- in the thin band where that
# E* lies between 0.097 and 0.107, about 0.15 per cent of the slider range,
# hugging the cardiac = liver line on which the two factors coincide exactly
# (cardiac x0.5 with liver x1.13 is in it: 1.0069 against 0.9958).  What
# holds everywhere is that the metabolite never overtakes the parent: the
# ratio's largest value over the whole range is 0.986 (CodeRabbit on PR
# 1357, 2026-12-17, which caught the earlier claim that they always move
# together).  That is the direction every human source gives:
# Vadiei 1996 found amiodarone clearance 134, 117 and 104 mL/h/kg across
# normal, moderate and severe left ventricular dysfunction (P = 0.63) while
# desethylamiodarone's half-life ran about 60% longer in the severe group
# (P = 0.004); Hirai 2022 retained no covariate at all on CL_AMD, cardiac
# comorbidity included, while glucocorticoid lowered CL_DEA/fm by 35%; and
# the Nexterone label reports amiodarone unchanged in cirrhosis with
# desethylamiodarone's Cmax lower.  The parent is robust and the metabolite
# is what moves, which is what a low extraction ratio predicts.
#
# WHAT THE SLIDER IS NOT.  No human study has measured amiodarone clearance
# in liver disease (Klotz 2007), and the label's cirrhosis observation is a
# single-dose one, which cannot detect a clearance change in a drug whose
# terminal half-life is weeks.  The liver slider therefore shows the
# well-stirred model's prediction from the route of elimination, not a
# measured effect -- the wording topotecan's row uses for the same situation.
#
# A PHYSIOLOGY EVENT AFTER TIME 0 IS STILL REFUSED.  physiologyEventsBlocked()
# reads PK$metaboliteName and holds any metabolite-forming model at normal
# physiology through a run that steps through physiology events, because the
# event engine switches linear PK sets only and does not carry the metabolite
# across a switch.  So the sliders reach this entry and a later event does
# not, and the panel names it in $physiologyStepsSkipped.  Lifting that is a
# larger change than this one: it is the event engine, not a rate constant.
# An event at time 0 ALONE is not one of them: physiologyEventsAfterStart()
# returns no rows unless something is after 0, so the settings it records are
# the physiology the run starts at and reach this entry exactly as the
# sliders do -- which is the Physiology panel's default Apply, its Time field
# offering 0 (CodeRabbit on PR 1357, 2026-12-17, verified: 1 row recorded,
# 0 stepped through).
#
# DESETHYLAMIODARONE IS HELD WITH IT.  Its whole curve is what this entry
# formed, so recalculatePK() resolves an undosed metabolite without the
# events and names the hold in its own $physiologyStepsSkipped.  Left to
# itself it would have built stepped sets, having a row of its own now, and
# the Visualizer draws an amount as concentration x the volume in force
# (pkAt), so at a cardiac output of x0.5 its drawn central amount halved
# while its concentration, formed by a parent that never stepped, did not
# (Devin's review of PR 1357, 2026-12-17, reproduced: v1 3064 -> 1532 L).
# That was not new to this drug -- codeine's morphine has had a row all
# along and stepped the same way -- but this entry is what found it.
#
# References
# ----------
# Pollak PT, Bouillon T, Shafer SL. Population pharmacokinetics of long-term
#   oral amiodarone therapy. Clin Pharmacol Ther 2000;67:642-652.
#   https://doi.org/10.1067/mcp.2000.107047
# Nattel S, Talajic M. Recent advances in understanding the pharmacology of
#   amiodarone. Drugs 1988;36:121-131.
# Korth-Bradley JM, Rose GM, de Vane PJ, Peters J, Chiang ST. Population
#   pharmacokinetics of intravenous amiodarone in patients with refractory
#   ventricular tachycardia/fibrillation. J Clin Pharmacol 1996;36:715-719.
# Vadiei K, O'Rangers EA, Klamerus KJ, et al. Pharmacokinetics of intravenous
#   amiodarone in patients with impaired left ventricular function.
#   J Clin Pharmacol 1996;36:720-727.  https://doi.org/10.1002/j.1552-4604.1996.tb04241.x
# Hirai T, Kasai H, Takahashi M, et al. Population pharmacokinetic model of
#   amiodarone and N-desethylamiodarone focusing on glucocorticoid and
#   inflammation. Biol Pharm Bull 2022;45:948-954.
#   https://doi.org/10.1248/bpb.b21-00940
# Klotz U. Antiarrhythmics: elimination and dosage considerations in hepatic
#   impairment. Clin Pharmacokinet 2007;46:985-996 (abstract read 2026-12-17).
#   https://doi.org/10.2165/00003088-200746120-00002
# -----------------------------------------------------------------------------

# Pollak 2000, Table II.  Apparent parameters (divided by F), litres and
# litres per day, converted to per minute in the model.
AMIODARONE_V1  <- 882     # L, V1/F
AMIODARONE_V2  <- 12700   # L, V2/F
AMIODARONE_CL1 <- 229     # L/day, CL1/F
AMIODARONE_CL2 <- 588     # L/day, CL2/F (Table II; the abstract's 599 is a misprint)

# The citation both members of the pair return.  One string, so that the
# bibliography lists one item for both drugs (test-help-drugs.R counts each
# citation exactly once).
# Pollak 2000, Table I (printed p. 644): each sex at its own means.  Shared
# by desethylamiodarone, which must scale identically.
AMIODARONE_COHORT <- list(groups = list(
  list(weight = 81.4, height = 173, age = 61.3, men = 50, women = 0),
  list(weight = 71.7, height = 158, age = 69.0, men = 0, women = 27)
))

AMIODARONE_REFERENCE <- paste0(
  "Pollak PT, Bouillon T, Shafer SL. Population pharmacokinetics of long-term ",
  "oral amiodarone therapy. Clin Pharmacol Ther 2000;67:642-652. ",
  "https://pubmed.ncbi.nlm.nih.gov/10872646/"
)

#' Amiodarone pharmacokinetics (long-term oral therapy), forming
#' desethylamiodarone
#'
#' Apparent oral parameters of Pollak, Bouillon and Shafer (2000), given as a
#' constant daily rate ("mg/day PO").  See the file header.
#'
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex sex as a string
#' @param adjustToFFM scale volumes to the patient's fat-free mass and
#'   clearances to that ratio to the 0.75 power; when \code{FALSE}, use the
#'   published fixed parameters unscaled.
#' @returns a list in the shape \code{getDrugPK()} expects, naming
#'   desethylamiodarone as the active metabolite
#' @noRd
amiodarone <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # Fixed published parameters (see the header): legacy factors 1.
  # Desethylamiodarone must make this call identically.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, AMIODARONE_COHORT))

  v1  <- AMIODARONE_V1 * size$volume
  v2  <- AMIODARONE_V2 * size$volume
  v3  <- 1                                                # no third compartment
  cl1 <- AMIODARONE_CL1 / MINS_PER_DAY * size$clearance   # L/min
  cl2 <- AMIODARONE_CL2 / MINS_PER_DAY * size$clearance   # L/min
  cl3 <- 0

  # No ka_PO, bioavailability_PO or tlag_PO: the drug is given only as a
  # constant daily rate on the apparent parameters.  See the header.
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

  # Band, serum amiodarone mg/L: the product monograph's therapeutic window
  # and Pollak's target.  The plot reads the CSV; these mirror it.
  typical      <- 1.5
  upperTypical <- 2.5
  lowerTypical <- 1.0

  return(
    list(
      PK = PK,
      tPeak = 0,        # no effect-site model; see the header
      MEAC = 0,         # not an opioid
      typical = typical,
      upperTypical = upperTypical,
      lowerTypical = lowerTypical,
      reference = AMIODARONE_REFERENCE,
      # An active parent without an effect site, not a prodrug: read by the
      # help page only.
      prodrug = FALSE,
      metabolite = list(
        name              = "desethylamiodarone",
        # Formation flux CL1/F x Cp, mass basis: the parent's own k10
        kFormation        = cl1 / v1,
        firstPassFraction = 0,
        mwRatio           = 1
      )
    )
  )
}
