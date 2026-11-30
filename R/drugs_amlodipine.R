# -----------------------------------------------------------------------------
# Amlodipine: two compartments, first-order oral absorption with a lag
# (Norvasc), apparent oral parameters
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in ng/mL.  Concentration only: no blood pressure is plotted
# (inst/app-help/models/antihypertensives.md says why).
# Drafted by Claude Code, 2026-11-30, at the request of Steven L. Shafer
# (outpatient top-200, rank 4; docs/library-expansion/plan.csv).  First built
# from Courlet 2021 (PR #1098); rebuilt from Song 2013 the same day on
# Shafer's decision ("Yes, build it with Song"), after the comparison under
# WHY THIS MODEL.
#
# SOURCE
# ======
# Song S (SaeHeum Song), Carrothers TJ, Moore H, Green M, Miller R, Rohatagi
# S, Lee J, Wang A, Melino M, Patel M, Heyrman R, Salazar DE.  Model-supported
# development of CS-8635: a fixed-dose combination of olmesartan, amlodipine,
# and hydrochlorothiazide.  Clin Pharmacol Drug Dev 2013;2:103-112.  PMID
# 27121665, https://doi.org/10.1002/cpdd.17.  Read on 2026-11-30 from the
# copies Shafer supplied (papers/pending-work.csv): the paper (Equation 9 read
# on the page image) and both supplements, the figures
# (cpdd17-sup-0001-data1.ppt, Figures S1-S12) and the tables
# (cpdd17-sup-0002-data2.doc, Tables S1-S8).
#
# The population model of amlodipine from Daiichi Sankyo's olmesartan,
# amlodipine and hydrochlorothiazide programmes, fitted in NONMEM to 1927
# subjects given amlodipine (Supplemental Table S1): 415 healthy volunteers
# in ten phase I studies with rich sampling (CS8663-A-U101, -U110, -U111,
# -U112; CS8635-A-U101 to -U104, -E105, -U106) and 1512 adults with
# hypertension in two phase III trials with sparse sampling (CS8663-A-U301,
# 556; CS8635-A-U301, the TRINITY study, 956), who took the drug at home.
# Two-compartment disposition with first-order absorption and a lag.
# Supplemental Table S4, the final model (estimate, RSE %, between-subject
# CV %):
#
#     CL/F   = 23.4 L/h x (age/50.9)^-0.349   (1.1%, BSV 39%; CLAGE 7.2%)
#     Vc/F   = 1060 L  x (weight/ref)^0.285   (1.7%, BSV 30%; Vc,WTKG 18%)
#     Vp/F   = 465 L                          (2.8%, BSV 17%)
#     Q/F    = 26.6 L/h                       (4.1%)
#     ka     = 0.215 /h                       (2.6%, BSV 38%)
#     ALAG1  = 0.315 h                        (1.7%)
#
# The age term is printed in the paper as Equation 9 (age in years, 50.9 the
# reference).  The weight term's reference is printed nowhere, in the paper
# or either supplement.  It is taken as the pooled mean weight of the 1927
# subjects, 91.47 kg from Table S1 (415 x 78.0 and 1512 x 95.2, each a
# weighted mean of the studies' printed means; Shafer's decision of
# 2026-11-30).  The printed age reference, 50.9, sits beside the pooled mean
# age, 50.2, so the references look like the pooled medians; with an
# exponent of 0.285 a 10% error in the weight reference moves Vc by under 3%.
#
# The age term is a negative power of age, so it sees max(age, 18)
# (ADULT_AGE_TERM_FLOOR; AGENTS.md, *Age terms*): every subject was an adult.
#
# WHY THIS MODEL
# ==============
# Shafer chose it on 2026-11-30 over Courlet 2021 (Eur J Clin Pharmacol
# 77:979-987, PMID 33452585, the drug's first source, read on the PDF) and
# over a model group by age, after this comparison at 5 mg:
#
#                               Courlet 2021   Song 2013   reference
#   young adult, single dose:
#     Cmax (ng/mL)                4.55          3.25        2.3 (Sun 1994)
#     AUC(0-144 h) (ng.h/mL)      268           160         114 (Sun 1994)
#   time of the peak (h)          6.4           9-10        6-12 (label)
#   half-life (h)                 40.8          40-51       30-50 (label)
#   exposure at 75 against 28     unchanged     +41%        +40-60% (label)
#
# Sun 1994 (Eur J Clin Pharmacol 47:285-289, PMID 7867683; healthy
# volunteers, fitted by neither) is the independent check, and Song is the
# closer, though still about 40% high.  Song carries the effect of age that
# Courlet lacked (Courlet tested age and did not keep it, in 55 people living
# with HIV sampled to 28 h); it was fitted to 35 times as many subjects, most
# of them outpatients taking the drug at home (AGENTS.md, *Adherence*); and a
# model group by age would always have chosen Song, whose population contains
# Courlet's ages and is larger (R/modelSelection.R).  Courlet stays in the
# antihypertensive registry as a model read and not drawn, with its
# antiretroviral interaction factors (CL x 0.51 with a boosted CYP3A4
# inhibitor, x 2.40 with efavirenz), and Heo 2016 (Young-A Heo et al., Br J
# Clin Pharmacol 82:1557-1567, PMID 27504853; 48 healthy young Korean men, one
# dose, CL/F 39.4 L/h) is not used.
#
# Clearance, the parameter that can be compared across studies (AGENTS.md,
# *Comparing sources: only clearance is real*): Song's 22.0 L/h at 61 and
# 28.5 L/h at 29 lie between Courlet's 17.0 L/h at a median 61 and Heo's
# 39.4 L/h in young men.
#
# CHECKS AGAINST THE LABEL
# ========================
# Norvasc (amlodipine besylate), Viatris, NDA 019787, DailyMed setid
# 7367289c-b0b0-466a-83e2-558e2985c29f, read 2026-11-30, section 12.3: peak
# 6-12 h after a dose; absolute bioavailability 64-90%; terminal half-life
# 30-50 h; steady state after 7-8 days; renal impairment has no significant
# effect; the elderly and patients with hepatic insufficiency or moderate to
# severe heart failure have a 40-60% larger AUC.  With the switch off, at the
# reference man (70 kg, 35 years) this model gives a single 5 mg dose peaking
# at 3.29 ng/mL at 9.6 h and a terminal half-life of 42.4 h, and at 5 mg a
# day a steady-state peak of 8.75 ng/mL and AUC(0-24) 187 ng.h/mL (5000/CL).
# The half-life is 39.7 h at 28 years and 51.3 h at 61 (79 kg), the top of
# the label's range, and a 75-year-old's clearance is 71% of a 28-year-old's.
#
# DOSE BASIS
# ==========
# Norvasc tablets are labelled as amlodipine, and Song's doses are the
# labelled strengths of the combinations (5 and 10 mg): entered as labelled,
# with no conversion.
#
# APPARENT PARAMETERS
# ===================
# Fitted to oral data alone, so every clearance and volume is divided by the
# unmeasured bioavailability: oral units only, bioavailability_PO = 1.
#
# WHAT IS NOT REPRESENTED
# =======================
# * Hepatic insufficiency and heart failure (label: 40-60% larger AUC).
# * Interacting drugs: the label's diltiazem (+60% exposure) and strong CYP3A
#   inhibitors, and Courlet's antiretroviral factors.  Song's patients took
#   amlodipine with olmesartan and, in TRINITY, hydrochlorothiazide; neither
#   changes amlodipine's kinetics on the label.
# * Race: Song tested demographic covariates (its Supplemental Materials) and
#   kept only age and weight.
#
# BODY SIZE ANCHOR
# ================
# Vc/F carries the source's own weight term, evaluated at the FFM-equivalent
# weight with the switch on (size$pkWeight, as R/drugs_abacavir.R does) and at
# the patient's weight with it off; it takes nothing more.  CL/F, Vp/F and Q/F
# have no size term, so they take the fat-free-mass factors anchored at
# Song's cohort (docs/weight-adjustment.md, *Every parameter is scaled* and
# *Anchoring at the source's cohort*), CL/F keeping its age term.  The cohort
# is Table S1's: the phase I subjects (307 men, 108 women; mean 31.6 years,
# 78.0 kg) and the phase III patients (800 men, 712 women; 55.4 years,
# 95.2 kg), each a weighted mean of the studies' printed means.  No height,
# BMI or BSA is printed, so each sex's height is NCD-RisC's mean height at 18
# for the United States (where all but one study, CS8635-A-E105, was run;
# NCD Risk Factor Collaboration, eLife 2016;5:e13410, the country-by-birth-
# year file) for birth years 1976 (phase I: men 177.52, women 163.95 cm) and
# 1953 (phase III: men 177.17, women 163.46 cm), less the 0.2 cm (men) and
# 0.3 cm (women) per decade after 18 that the same paper reports, as
# R/drugs_droperidol.R does: 177.3 and 163.5 cm, and 176.4 and 162.3 cm.
# With the switch off the published values are used as printed.
#
# PREGNANCY
# =========
# Not applied (unquantified; inst/extdata/pregnancyRegistry.csv).  The only
# measurements are around delivery and after it: Morgan 2018 (PMID 29523279)
# at delivery (maternal and cord blood) and on postpartum day 2, and Naito
# 2015 (PMID 26654672) early postpartum, the latter finding higher CYP3A
# activity; no third-trimester comparison exists.
# -----------------------------------------------------------------------------

AMLODIPINE_CL      <- 23.4    # L/h at the reference age, Song 2013 Table S4
AMLODIPINE_AGE_REF <- 50.9    # years, Equation 9
AMLODIPINE_CL_AGE  <- -0.349  # CLAGE, Table S4
AMLODIPINE_VC      <- 1060    # L, Table S4
AMLODIPINE_VC_WT   <- 0.285   # Vc,WTKG, Table S4
AMLODIPINE_WT_REF  <- 91.47   # kg, the pooled mean of Table S1 (not printed)
AMLODIPINE_VP      <- 465     # L, Table S4
AMLODIPINE_Q       <- 26.6    # L/h, Table S4
AMLODIPINE_KA      <- 0.215   # /h, Table S4
AMLODIPINE_LAG     <- 0.315   # h, ALAG1, Table S4

# Song's cohort, each sex at its NCD-RisC height and its group's mean weight
# (see BODY SIZE ANCHOR).
AMLODIPINE_COHORT <- list(groups = list(
  list(weight = 78.0, height = 177.3, age = 31.6, men = 307, women = 0),
  list(weight = 78.0, height = 163.5, age = 31.6, men = 0,   women = 108),
  list(weight = 95.2, height = 176.4, age = 55.4, men = 800, women = 0),
  list(weight = 95.2, height = 162.3, age = 55.4, men = 0,   women = 712)))

#' Amlodipine pharmacokinetics (oral)
#'
#' Song et al. (2013): two compartments with lagged first-order absorption,
#' apparent oral parameters, fitted in 1927 healthy volunteers and adults with
#' hypertension; clearance falls with age and the central volume rises with
#' weight, as the source fitted.  With \code{adjustToFFM = TRUE} the clearance,
#' the peripheral volume and the intercompartmental clearance also scale by
#' fat-free mass, anchored at the source's cohort; absorption and the lag do
#' not scale.
#' Concentration only.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM scale to fat-free mass, anchored at the source's cohort
#'   (\code{TRUE}), or use the published parameters (\code{FALSE}).  Either
#'   way the central volume keeps the source's weight term, whose reference
#'   weight Song et al. do not print: 91.47 kg, the pooled mean of their
#'   Table S1, is assumed.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
amlodipine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, AMLODIPINE_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  ageTerm <- (max(age, ADULT_AGE_TERM_FLOOR) / AMLODIPINE_AGE_REF)^AMLODIPINE_CL_AGE

  default <- list(
    v1  = AMLODIPINE_VC * (pkW / AMLODIPINE_WT_REF)^AMLODIPINE_VC_WT,
    v2  = AMLODIPINE_VP * size$volume,
    v3  = 1,
    cl1 = AMLODIPINE_CL * ageTerm / 60 * size$clearance,
    cl2 = AMLODIPINE_Q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = AMLODIPINE_KA / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = AMLODIPINE_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Song 2013 (1927 healthy volunteers and adults with hypertension, the ",
      "olmesartan/amlodipine/hydrochlorothiazide programmes): two compartments, ",
      "apparent oral parameters, CL/F 23.4 L/h x (age/50.9)^-0.349, Vc/F 1060 L x ",
      "(weight/91.47 kg)^0.285 (the reference weight not printed: the pooled mean), ",
      "Vp/F 465 L, Q/F 26.6 L/h, ka 0.215/h, lag 0.315 h; dose as labelled ",
      "(amlodipine); hepatic insufficiency and interacting drugs not represented; ",
      "concentration only. https://doi.org/10.1002/cpdd.17"
    )
  )
}
