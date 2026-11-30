# -----------------------------------------------------------------------------
# Amlodipine: one compartment, first-order oral absorption with a lag
# (Norvasc), apparent oral parameters
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in ng/mL.  Concentration only: no blood pressure is plotted
# (inst/app-help/models/antihypertensives.md says why).
# Drafted by Claude Code, 2026-11-30, at the request of Steven L. Shafer
# (outpatient top-200, rank 4; docs/library-expansion/plan.csv).
#
# SOURCE
# ======
# Courlet P, Guidi M, Alves Saldanha S, Cavassini M, Stoeckle M, Buclin T,
# Marzolini C, Decosterd LA, Csajka C; Swiss HIV Cohort Study.  Population
# pharmacokinetic modelling to quantify the magnitude of drug-drug
# interactions between amlodipine and antiretroviral drugs.  Eur J Clin
# Pharmacol 2021;77:979-987.  PMID 33452585, PMC8184532,
# https://doi.org/10.1007/s00228-020-03060-2 (open access).  Read on the PDF
# (stanpumpRPapers PMID_33452585.pdf) on 2026-11-30: Methods, Results, Table
# 1, Table 2, Table 3 and the Discussion; digest card
# papers/digests/PMID_33452585.md.
#
# 163 concentrations from 55 people living with HIV taking amlodipine 2.5-10
# mg once daily (three 5 mg twice daily) for hypertension, Lausanne and
# Basel: Swiss HIV Cohort Study project 815 (sparse, 1-3 samples each) and
# the intensive study NCT03515772 (8 patients, 84 samples; ethics approval
# CER-VD 2018-00369), sampled up to 28 h after a dose, steady state assumed.
# Plasma, UHPLC-MS/MS, LLOQ 0.3 ng/mL.  One and two compartments and every
# usual absorption were compared; one compartment with first-order
# absorption and a lag fitted best (the lag dOFV -7.39).  Table 2, the final
# model:
#
#     ka    = 0.69 /h   (RSE 25%)
#     ALAG  = 0.87 h    (RSE 28%)
#     V/F   = 1000 L    (RSE 16%)
#     CL/F  = 17.0 L/h  (RSE 9%, BSV 42%)
#     CL/F  = 17.0 x (1 - 0.49 x CYP3A4 inhibitor) x (1 + 1.40 x efavirenz)
#
# Age, sex, weight, albumin, AST, ALT and creatinine clearance were tested
# and none was significant (dOFV > -1.1).  Only the antiretroviral
# interactions were kept; the curve here is a patient on neither (the
# library does not model the interactions, as for rosuvastatin).
#
# WHY THIS SOURCE
# ===============
# The only complete adult population model of amlodipine in the archive
# whose patients took the drug at home, at the age most patients taking it
# are (median 61); the library prefers the outpatient model for a drug taken
# at home (AGENTS.md, *Adherence*), and its rosuvastatin is the same group's
# model of the same cohort.  The alternatives:
#
# * Song 2013 (SaeHeum Song et al., Clin Pharmacol Drug Dev 2:103-112, PMID
#   27121665; the olmesartan/amlodipine/hydrochlorothiazide programme, 1927
#   subjects given amlodipine: 415 healthy volunteers in ten phase I studies
#   and 1512 adults with hypertension in two phase III trials, Supplemental
#   Table S1) is the largest and the best matched.  Its paper prints only the
#   clearance, CL/F = 23.4 x (age/50.9)^-0.349 L/h (Equation 9, read on the
#   page image); Supplemental Table S4 (the second supporting file,
#   cpdd17-sup-0002-data2.doc, read 2026-11-30 from the copy Shafer supplied)
#   completes it: two compartments, Vc/F 1060 L x (weight/ref)^0.285, Vp/F
#   465 L, Q/F 26.6 L/h, ka 0.215 /h, lag 0.315 h.  The reference weight of
#   the Vc term is printed nowhere; the other references (age 50.9, and
#   olmesartan's creatinine clearance 111) look like the pooled medians, and
#   the pooled mean weight is about 91 kg (Table S1).
# * Heo 2016 (Young-A Heo et al., Br J Clin Pharmacol 82:1557-1567, PMID
#   27504853; the valsartan model's source) is complete, two compartments
#   with a zero-order input, but in 48 healthy young Korean men given one
#   dose: CL/F 39.4 L/h at 70 kg.
#
# Clearance, the one parameter that can be compared across studies
# (AGENTS.md, *Comparing sources: only clearance is real*): Courlet's 17.0
# L/h at median age 61 against Song's 22.0 L/h at 61 and 28.5 L/h at 29, and
# Heo's 39.4 L/h at 29.  Courlet's is the lowest of the patient fits, as its
# authors say ("still with a lower apparent clearance in our analysis").
# THE MODEL HAS NO AGE TERM, and the other sources show that clearance falls
# with age: the label reports a 40-60% larger AUC in the elderly, Song's
# exponent gives a 61-year-old 77% of a 29-year-old's clearance, and Sun
# 1994's healthy volunteers (Eur J Clin Pharmacol 47:285-289, PMID 7867683;
# not fitted) had AUC(0-144 h) 114 ng.h/mL and Cmax 2.3 ng/mL after 5 mg,
# against 268 and 4.55 here.  So the curve describes a patient of about 60
# and overstates the exposure of a young adult, perhaps twofold.  [decision]
# for Shafer: keep Courlet alone; switch to Song, whose Table S4 is now read
# (it carries the age term, and needs a reference weight for its Vc term);
# or a model group by age with Heo for young adults.
#
# CHECKS AGAINST THE LABEL AND THE SOURCE
# =======================================
# Norvasc (amlodipine besylate), Viatris, NDA 019787, DailyMed setid
# 7367289c-b0b0-466a-83e2-558e2985c29f (revised 2/2023, posted 2025-12-10),
# read 2026-11-30, section 12.3: peak 6-12 h after a dose; absolute
# bioavailability 64-90%, unaffected by food; terminal half-life 30-50 h;
# steady state after 7-8 days; renal impairment has no significant effect;
# the elderly and patients with hepatic insufficiency or moderate to severe
# heart failure have a 40-60% larger AUC.  This model at the cohort's typical
# patient gives:
#
# * a half-life of 40.8 h (0.693 x 1000/17.0, the paper's own figure);
# * a single 5 mg dose peaking at 4.55 ng/mL at 6.37 h, within the label's
#   6-12 h;
# * at 5 mg a day, a steady-state peak of 13.97 ng/mL, a trough of 10.33
#   ng/mL 24 h after a dose (Table 3's definition) and AUC(0-24) 294
#   ng.h/mL, against the medians of Courlet's own simulation of 1000 patients
#   with between-subject variability (Table 3: 13.6, 10.2 and 290.8).  The
#   lowest concentration, 10.18 ng/mL, comes 0.87 h after the next dose, the
#   lag holding its absorption back.
#
# No renal term, as the label says.  No hepatic or heart-failure term.
#
# DOSE BASIS
# ==========
# Norvasc tablets are labelled as amlodipine (2.5, 5, 10 mg, "amlodipine
# besylate equivalent to" that amount), and Courlet's doses are the
# prescribed 2.5-10 mg: entered as labelled, amlodipine, with no conversion.
#
# APPARENT PARAMETERS
# ===================
# Fitted to oral data alone, so CL and V are divided by the unmeasured
# bioavailability (64-90% on the label): oral units only,
# bioavailability_PO = 1.
#
# WHAT IS NOT REPRESENTED
# =======================
# * Age (see WHY THIS SOURCE), hepatic insufficiency and heart failure.
# * Interacting drugs: the source's own CYP3A4-inhibitor (CL x 0.51) and
#   efavirenz (CL x 2.40) terms, and the label's diltiazem (+60% exposure)
#   and strong CYP3A inhibitors.
# * The two-compartment shape the longer-sampled studies find: Courlet
#   sampled to 28 h, which, as its authors say, cannot capture the prolonged
#   terminal phase.
#
# BODY SIZE ANCHOR
# ================
# No size covariate (weight was tested and not kept): the parameters are
# fixed values, anchored at Courlet's cohort (docs/weight-adjustment.md,
# *Anchoring at the source's cohort*): 41 men and 14 women, median 61 years
# and 79 kg (Table 1), Switzerland, ethics approval 2018, so born about
# 1957.  No height, BMI or BSA is printed: each sex's height is NCD-RisC's
# mean height at 18 for Switzerland, birth year 1957 (NCD Risk Factor
# Collaboration, eLife 2016;5:e13410, the country-by-birth-year file read
# 2026-11-30: men 175.44 cm, women 163.45 cm), less the 0.2 cm (men) and 0.3
# cm (women) per decade after 18 that the same paper reports, as
# R/drugs_droperidol.R does: 174.6 and 162.2 cm, each at the cohort's median
# weight, as R/drugs_rosuvastatin.R does.  With the switch off the published
# values are used as printed.
#
# PREGNANCY
# =========
# Not applied (unquantified; inst/extdata/pregnancyRegistry.csv).  The only
# measurements are around delivery and after it: Morgan 2018 (PMID 29523279)
# at delivery (maternal and cord blood) and on postpartum day 2, and Naito
# 2015 (PMID 26654672) early postpartum, the latter finding higher CYP3A
# activity; no third-trimester comparison exists.
# -----------------------------------------------------------------------------

AMLODIPINE_KA   <- 0.69    # /h, Courlet 2021 Table 2
AMLODIPINE_LAG  <- 0.87    # h, ALAG, Table 2
AMLODIPINE_V    <- 1000    # L, V/F, Table 2
AMLODIPINE_CL   <- 17.0    # L/h, CL/F, Table 2 (no interacting drug)

# Courlet's cohort, each sex at its NCD-RisC height and the cohort's median
# weight (see BODY SIZE ANCHOR).
AMLODIPINE_COHORT <- list(groups = list(
  list(weight = 79, height = 174.6, age = 61, men = 41, women = 0),
  list(weight = 79, height = 162.2, age = 61, men = 0, women = 14)))

#' Amlodipine pharmacokinetics (oral)
#'
#' Courlet et al. (2021): one compartment with lagged first-order absorption,
#' apparent oral parameters, fitted in adults taking amlodipine 2.5-10 mg
#' daily.  None of the source's covariates is applied; with
#' \code{adjustToFFM = TRUE} the parameters scale by fat-free mass, anchored
#' at Courlet's cohort.  Concentration only.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
amlodipine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # Fixed values with no size covariate, anchored at Courlet's cohort (see
  # BODY SIZE ANCHOR above); the switch off reproduces the published values.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, AMLODIPINE_COHORT))

  default <- list(
    v1  = AMLODIPINE_V * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = AMLODIPINE_CL / 60 * size$clearance,
    cl2 = 0,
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
      "Courlet 2021 (55 adults living with HIV taking amlodipine 2.5-10 mg daily, ",
      "Swiss HIV Cohort Study): one compartment, apparent oral parameters, ",
      "CL/F 17.0 L/h, V/F 1000 L, ka 0.69/h, lag 0.87 h; no covariates (age, sex, ",
      "weight and creatinine clearance tested); dose as labelled (amlodipine); ",
      "age, hepatic insufficiency and interacting drugs not represented, so a young ",
      "adult's exposure is overstated; concentration only. ",
      "https://doi.org/10.1007/s00228-020-03060-2"
    )
  )
}
