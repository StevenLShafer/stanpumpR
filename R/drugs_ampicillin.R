# -----------------------------------------------------------------------------
# Ampicillin (Reeder 2023): two compartments in surgical patients, clearance on
# Cockcroft-Gault creatinine clearance and heart failure, central volume on
# body surface area
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min; amounts in
# mg, so the plotted concentration is mcg/mL (= mg/L), total plasma.
#
# Drafted by Claude Code, 2026-12-31, at the request of Steven L. Shafer, who
# supplied the paper and its supplement that day.  Source, read in full with
# its supplement: Reeder JA, O'Sullivan CT, Xu M, Wu N, Ince D, Rogers WK, An
# G.  Model-informed clinical practice --- determining an appropriate
# ampicillin-sulbactam redosing regimen in surgical patients by utilizing
# population pharmacokinetics and target attainment analysis.  Antimicrob
# Agents Chemother 2023;67(4):e01248-22.  doi 10.1128/aac.01248-22 (PMID
# 36920230).  Author list and affiliations read from the paper's own title
# page; an earlier draft of this header named six authors who are not on it.
#
# Added for the perioperative antibiotic work: the protocol it supports
# names ampicillin-sulbactam among its antibiotics, and the library had
# none (2026-12-30).
#
# THE SOURCE
# ==========
# 40 adults undergoing prolonged surgery (95% head and neck) at Thomas
# Iowa Hospitals and Clinics, 476 plasma samples, each patient receiving at least
# two doses.  Table 1: 29 men and 11 women; age median 64 (29 to 90) years,
# mean 63 +/- 14; height median 175.2 cm, mean 174.4 +/- 10.7; weight median
# 79.7 kg, mean 79.5 +/- 19.8; body surface area median 1.96 m2, mean 1.95 +/-
# 0.28; preoperative serum creatinine median 0.8 mg/dL, mean 0.9 +/- 0.2;
# Cockcroft-Gault creatinine clearance median 93.4 mL/min, mean 97.9 +/- 41.2
# (range 37.0 to 210.2); 5 patients (12.5%) with chronic systolic heart
# failure.  The dosing was an initial 3 g (2 g ampicillin / 1 g sulbactam)
# before incision and 3 g every two hours thereafter, each as an intermittent
# infusion of a median 0.25 h.  Two compartments with first-order elimination,
# fitted in NONMEM; ampicillin and sulbactam were modelled separately, each
# with its own parameters, so a dose entering this model is milligrams of
# ampicillin.  Table 2, ampicillin:
#
#     Vc 12.7 L (RSE 7%)        CL 10.1 L/h (6%)
#     Vp 6.42 L (9%)            Q  8.24 L/h (19%)
#     CL x (CLcr / 93.4)^0.75   (RSE 19%)
#     Vc x (BSA / 1.96)^1.69    (RSE 22%)
#     CL x (1 + theta x HF), theta -0.525  (RSE 16%)
#
# The text's own check: "The total volume of distribution (Vc + Vp) are
# estimated to be 19.1 L for ampicillin" (12.7 + 6.42 = 19.12).
#
# HEART FAILURE
# =============
# The Patient Profile's Heart failure field (R/heartFailure.R), the first
# covariate in the library to use it.  With heart failure, clearance is
# multiplied by 1 - 0.525 = 0.475, a 52.5% fall; without it, by 1.  That is the
# multiplier BEFORE the clearance floor, which is applied after it and which
# attenuates the fall below a CLcr of about 19 mL/min (see THE LOWEST
# CLEARANCE).  The
# source fitted one yes/no indicator of chronic systolic heart failure in 5 of
# 40 patients, so the size of the effect rests on those 5: the direction is
# what the source establishes (it survived forward addition at p < 0.05 and
# backward elimination at p < 0.001, and the Discussion reports that CLcr and
# heart failure together explained 23.3% of the interindividual variability in
# clearance), and the magnitude is one estimate from a small subgroup with an
# RSE of 16%.  The help page says so.  The source graded no severity, so
# neither does stanpumpR.
#
# THE BODY SURFACE AREA FORMULA IS AN ASSUMPTION
# ==============================================
# The source centres the central volume on a body surface area of 1.96 m2 and
# does NOT print the formula it used (its Methods name Cockcroft-Gault for the
# creatinine clearance and nothing for the BSA).  Mosteller is used here,
# sqrt(weight x height / 3600), as bsaMosteller() computes it, under Steven L.
# Shafer's decision of 2026-11-23 that Mosteller is the best validated of the
# BSA formulas.  CHECK: at the cohort's median weight and height (79.7 kg,
# 175.2 cm) Mosteller gives 1.9695 m2 against the printed median of 1.96, a
# 0.5% difference, which is as close as two medians drawn from different
# patients can be expected to agree.  DuBois at the same pair gives 1.9545,
# also within 0.3%, so the choice between them moves the central volume by
# under 2% ((1.9695/1.9545)^1.69 = 1.013) and no conclusion here turns on it.
#
# THE LOWEST CLEARANCE (the label's own half-lives)
# =================================================
# Clearance in proportion to CLcr^0.75 tends to zero with renal function, and
# the source studied no patient below a CLcr of 37 mL/min.  The UNASYN label
# (Roerig/Pfizer, DailyMed setid 155c7ec0, revised 7/2026, read in full)
# gives the half-life by creatinine clearance in its Table 3: 1 h at 30
# mL/min or more, 5 h at 15 to 29, and 9 h at 5 to 14.  Taking the 9 h with
# this model's total volume of 19.12 L gives 19.12 x ln 2 / 9 = 1.47 L/h, the
# clearance left at the bottom of the range the label documents, and that is
# the floor (AMPICILLIN_CL_MIN).
#
# WHERE IT BINDS DEPENDS ON THE HEART-FAILURE FLAG, the floor being applied
# LAST, after the multiplier (CodeRabbit's review of PR 1504): without heart
# failure it is reached at a CLcr of about 7 mL/min, WITH heart failure at
# about 19.3, and above those it changes nothing.  Applying it last is the
# deliberate choice: the floor stands for the non-renal clearance the label's
# 75 to 85% urinary recovery leaves, and heart failure does not abolish a
# non-renal route, so a patient with both a failing heart and a failing kidney
# keeps the same minimum as one with the failing kidney alone.  The cost is
# that the heart-failure effect is ATTENUATED below about 19 mL/min and gone
# below 7: at a CLcr of 10 the flag lowers clearance from 1.890 to the floor's
# 1.473 L/h, 22% and not 52.5%.  The label gives no heart-failure data at any
# renal function, so neither order can be sourced; this one is stated rather
# than left to be discovered.  Two independent routes agree on it: the
# label's "Approximately 75 to 85% of both ampicillin and sulbactam are
# excreted unchanged in the urine" leaves 15 to 25% of the normal 10.1 L/h as
# non-renal clearance, 1.5 to 2.5 L/h, and the floor sits at the bottom of
# that range.  The label gives no half-life below 5 mL/min.
#
# CHECKS (the label and the source's conclusion, neither fitted)
# ==============================================================
# THE PEAK.  The label: "Immediately after completion of a 15-minute
# intravenous infusion of UNASYN, peak serum concentrations of ampicillin and
# sulbactam are attained.  Peak ampicillin serum levels ranging from 109 to
# 150 mcg/mL are attained after administration of 2000 mg of ampicillin plus
# 1000 mg sulbactam".  This model, at Reeder's median patient (79.7 kg, 175.2
# cm, 64 years, creatinine 0.8 mg/dL) given 3 g of Unasyn over 15 minutes,
# peaks at 134.0 mcg/mL, at the end of the infusion: the middle of the
# label's range.  The label's volunteers are not Reeder's patients, so this
# is agreement between two populations and not a fit.  Entered as a BOLUS the
# same dose peaks at 160.4, above the label's range, which is why Unasyn is
# offered the 15-minute finite infusion the label and the source both use
# (R/combination-products.R).
#
# THE SOURCE'S OWN CONCLUSION.  "Pursuing a conservative PK/PD target of 100%
# fT > MIC, redosing ampicillin-sulbactam every <=4 h can reach the breakpoint
# of 2 mg/L for ampicillin in all populations", and at every 8 hours Table 3's
# breakpoints fall away.  Simulated here in the median patient, 3 g over 15
# minutes every 2, 4, 6 and 8 hours, the free trough before the fourth dose is
# 37.1, 10.9, 3.87 and 1.47 mg/L: above the 2 mg/L target through 6-hourly
# dosing and below it at 8-hourly.  That the median patient clears the target
# at 6 hours while the source requires 4 is what a target attained in 90% of
# the population, rather than in the median patient, means --- and run through
# stanpumpR's own probability of target attainment, which samples the
# population, the 95% share is held throughout a 24-hour run of 4-hourly doses
# and fails at 266 minutes on 8-hourly doses, which is the source's conclusion
# reproduced on its own criterion (test-target-attainment-server.R).
#
# THE HALF-LIFE.  The label's healthy volunteers: "The mean serum half-life of
# both drugs is approximately 1 hour".  This model at the library's reference
# man (70 kg, 170 cm, 35 years, assumed creatinine 0.9 mg/dL) gives a terminal
# half-life of 1.29 h, a little longer, as is expected of parameters fitted in
# patients with a median age of 64.
#
# THE RENAL EXTRAPOLATION, below the studied range.  At a CLcr of 10 mL/min
# (the middle of the label's 5 to 14 row) the model's clearance is 1.89 L/h, a
# terminal half-life of 7.2 h against the label's 9 h, and at 20 mL/min (the
# middle of 15 to 29) 4.4 h against the label's 5 h.  Both are of the right
# order and a little fast.  test-drugs-ampicillin.R pins all of these.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# Vc has the source's own size term, the body surface area, and takes no
# further scaling: the BSA reads the pharmacokinetic weight with the
# fat-free-mass switch on and total body weight with it off.  CL is never
# scaled or anchored, its Cockcroft-Gault creatinine clearance carrying
# weight inside it (the standing rule: "a creatinine-clearance term with
# weight inside is never anchored", or clearance would be corrected twice).
# Vp and Q have no size term in the source.  With the switch on they are
# scaled, Vp by the library's factor for a volume and Q by its factor for a
# clearance, under Steven L. Shafer's first-principles rule of 2026-11-19
# that a covariate a dataset did not detect is not evidence that the
# pharmacokinetics are insensitive to it; the source tested weight, BSA and
# BMI and retained BSA on Vc alone.  They are anchored at Reeder's cohort
# (AMPICILLIN_COHORT), so a patient like its median patient receives the
# published 6.42 L and 8.24 L/h: the anchor is the cohort's weighted
# geometric mean over its 29 men and 11 women, so neither sex alone sits at
# the published value (that man takes Vp 6.780 L and Q 8.584 L/h, that woman
# 5.561 and 7.399, and their 29:11 geometric mean is 6.420 and 8.240
# exactly).  With the switch off they are as published, unscaled.  Note that
# the CLEARANCE at that same patient is not the published 10.1 L/h but 10.78:
# the published value belongs to a CLcr of 93.4 mL/min, the cohort's MEDIAN
# creatinine clearance, and the medians of weight, age and creatinine do not
# compose into it (79.7 kg, 64 years and 0.8 mg/dL give 102 mL/min on the
# pharmacokinetic weight, 105 on total weight).  That is a property of
# medians, not an error: clearance is a function of the patient's own CLcr,
# as the source wrote it, and ampicillinClearance(93.4) is 10.100 L/h
# exactly.  Fitted in adults (29 to 90 years) and offered at every age: the
# Cockcroft-Gault equation sees the patient's own age, and a child's
# creatinine is put on the adult scale (adultEquivalentCreatinine()).  The
# label states that in children "The pharmacokinetics of ampicillin and
# sulbactam in pediatric patients receiving UNASYN are similar to those
# observed in adults" with a half-life of about 1 hour, which supports
# offering it, but no pediatric model was fitted here.
#
# PREGNANCY
# =========
# See the pregnancy registry row.  The creatinine clearance takes the 50%
# rise in filtration of late pregnancy when the serum creatinine is blank
# (pregnancyGfrFactor()); a measured pregnant creatinine already carries it.
#
# DOSE
# ====
# Milligrams of ampicillin, as labelled and as dosed in the source.  The
# UNASYN label: "Each 1.5 g vial contains ampicillin 1 g and sulbactam 0.5 g
# (equivalent to 1.063 g ampicillin sodium and 0.547 g sulbactam sodium)", so
# the grams a prescriber writes are the base and no salt conversion is made.
# Ampicillin is a COMPONENT drug here, drawn but not dosed on its own: the
# dosable drug is Unasyn (R/combination-products.R), entered as the label and
# the source enter it, in grams of the pair, of which 2/3 is ampicillin.  Its
# library row therefore carries no dose units and no Category, as
# ceftolozane's and piperacillin's do.
#
# [decision] WHETHER PLAIN AMPICILLIN SHOULD BE DOSABLE TOO, for Steven L.
# Shafer.  Ampicillin alone is a marketed US product (ampicillin for
# injection, and oral capsules), and nothing in the pharmacokinetics depends
# on sulbactam being given with it, so this model would describe it; imipenem
# is the precedent for a drug that is both dosable (PRIMAXIN) and a component
# (RECARBRIO).  It is left component-only here for two reasons, neither
# decisive: the source fitted ampicillin given AS ampicillin-sulbactam to
# surgical patients, and the protocol this drug was added for uses the
# combination; and offering plain ampicillin would need its own
# FDA label row (a different label from UNASYN) and, for the oral capsules,
# an absorption model this source does not contain.  Making it dosable is a
# row's worth of work if he wants it.
#
# THE MIC LINE AND THE BAND
# =========================
# The line is free drug at the MIC, from R/antibioticThresholds.R: 2 mg/L,
# the source's own figure.  Reeder's Discussion singles it out --- "It is
# worth pointing out that the MIC of 2 mg/L covers the anticipated breakpoint
# values of most pathogens commonly seen in head and neck surgery (e.g.,
# Streptococcus species and Staphylococcus species)" --- and its conclusion is
# stated at it: "redosing ampicillin-sulbactam every <=4 h can reach the
# breakpoint of 2 mg/L for ampicillin in all populations".
#
# [decision] THE FREE FRACTION, for Steven L. Shafer.  0.82 is used, the
# value Reeder's own Monte Carlo used ("Monte Carlo simulations for free
# fraction of ampicillin was set to 0.82"), which puts the line at 2 / 0.82 =
# 2.4 mg/L of total ampicillin.  The UNASYN label disagrees: "Ampicillin has
# been found to be approximately 28% reversibly bound to human serum protein",
# a free fraction of 0.72, which would put the line at 2.8 mg/L.  Reeder's
# 0.82 was chosen because the 2 mg/L figure IS Reeder's, computed at that
# free fraction, so pairing the two keeps the line meaning what the source's
# conclusion means; the house pattern elsewhere in antibioticMicTable() is a
# label-sourced free fraction, which would argue the other way.  The
# difference is 14% in where one line sits and nothing else.  Two further
# notes for whoever settles it.  Reeder attributes "18% for ampicillin and 38%
# for sulbactam" to its reference 7, Rolinson GN and Sutherland R, 1965, "The
# binding of antibiotics to serum proteins" --- which cannot be the source of
# the sulbactam figure, sulbactam having been synthesised in the 1970s; that
# paper has not been read here, so 0.82 is recorded as Reeder quotes it, not
# as read.  And Reeder's sulbactam figure, 38% bound, matches the label's
# "sulbactam approximately 38% reversibly bound" exactly, while its ampicillin
# figure does not match the label's 28%.
#
# There is no band (antibioticNoBands()): no MBC source for ampicillin has
# been read, and the source's own target is a time above the MIC (100% or 50%
# fT > MIC), not a range on the curve.
# -----------------------------------------------------------------------------

# Reeder 2023, Table 2 (ampicillin)
AMPICILLIN_VC       <- 12.7    # L at a body surface area of 1.96 m2
AMPICILLIN_CL       <- 10.1    # L/h at a creatinine clearance of 93.4 mL/min
AMPICILLIN_VP       <- 6.42    # L
AMPICILLIN_Q        <- 8.24    # L/h
AMPICILLIN_CRCL_REF <- 93.4    # mL/min
AMPICILLIN_CRCL_EXP <- 0.75
AMPICILLIN_BSA_REF  <- 1.96    # m2
AMPICILLIN_BSA_EXP  <- 1.69
# CL x (1 + theta x HF); theta is negative, so heart failure lowers clearance
AMPICILLIN_HF_THETA <- -0.525

# The UNASYN label's Table 3, the 5-14 mL/min row: a half-life of 9 h on this
# model's total volume of distribution (see the header's THE LOWEST CLEARANCE)
AMPICILLIN_CL_MIN <- (AMPICILLIN_VC + AMPICILLIN_VP) * log(2) / 9   # L/h

# Reeder 2023, Table 1: the cohort's median patient, 29 men and 11 women.  The
# medians are used, not the means, because the covariate references the model
# is centred on (93.4 mL/min, 1.96 m2) are the medians, so this is the patient
# the published values describe.  Vp and Q are anchored here (Steven L.
# Shafer's first-principles rule, 2026-11-19; see the header's BODY SIZE).
AMPICILLIN_COHORT <- list(weight = 79.7, height = 175.2, age = 64,
                          men = 29, women = 11)

#' Ampicillin clearance (Reeder 2023)
#'
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min
#' @param heartFailure TRUE for chronic systolic heart failure
#' @returns clearance, L/h, held at \code{AMPICILLIN_CL_MIN} or more
#' @keywords internal
ampicillinClearance <- function(crcl, heartFailure = FALSE)
{
  cl <- AMPICILLIN_CL * (crcl / AMPICILLIN_CRCL_REF)^AMPICILLIN_CRCL_EXP
  if (isTRUE(heartFailure)) cl <- cl * (1 + AMPICILLIN_HF_THETA)
  max(cl, AMPICILLIN_CL_MIN)
}

#' Ampicillin (Reeder 2023)
#'
#' Two compartments in surgical patients; clearance on the Cockcroft-Gault
#' creatinine clearance and on heart failure, central volume on body surface
#' area.  See the header of \code{R/drugs_ampicillin.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value for age and sex
#' @param pregnant is the patient pregnant?  \code{TRUE} raises the creatinine
#'   clearance by \code{PREGNANCY_GFR_FACTOR} when the creatinine is blank.
#' @param heartFailure does the patient have heart failure?  \code{TRUE}
#'   multiplies clearance by \code{1 + AMPICILLIN_HF_THETA}.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
ampicillin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       creatinine = NULL, pregnant = FALSE,
                       heartFailure = FALSE)
{
  # Size (see the header's BODY SIZE): the BSA on Vc reads the
  # pharmacokinetic weight, as does the Cockcroft-Gault clearance, which
  # takes no further scaling; sizeFree scales the size-free Vp and Q,
  # anchored at Reeder's cohort, and is 1 with the switch off.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  sizeFree <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                            legacyVolume = 1, legacyClearance = 1,
                            cohort = do.call(cohortSizeFactors, AMPICILLIN_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight

  scr <- adultEquivalentCreatinine(creatinine, age, sex)
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- creatinineClearanceCG(pkW, age, sex, scr) * gfrPregnancy
  bsa <- bsaMosteller(pkW, height)
  cl <- ampicillinClearance(crcl, heartFailure)

  default <- list(
    v1  = AMPICILLIN_VC * (bsa / AMPICILLIN_BSA_REF)^AMPICILLIN_BSA_EXP,
    v2  = AMPICILLIN_VP * sizeFree$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = AMPICILLIN_Q / 60 * sizeFree$clearance,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  # `scr` is what Cockcroft-Gault was fed, which for a child is the assumed
  # creatinine put on the adult scale (adultEquivalentCreatinine()) and not the
  # child's own: a 5-year-old's assumption is 0.353 mg/dL and reaches the
  # equation as 0.9.  So the note gives the age's own assumption and, where it
  # differs, the value the clearance was computed from, which is what lets a
  # reader reproduce the printed clearance (CodeRabbit's review of PR 1504).
  # The two coincide from 18 years, so an adult's note is unchanged.
  creatinineNote <- if (is.null(creatinine)) {
    own <- patientCreatinine(NULL, age, sex)
    paste0("assumed normal serum creatinine ", format(signif(own, 3)), " mg/dL",
           if (!isTRUE(all.equal(own, scr)))
             paste0(", which Cockcroft-Gault takes as ", format(signif(scr, 3)),
                    " mg/dL on the adult scale"))
  }
  else
    paste0("serum creatinine ", format(creatinine), " mg/dL")
  reference <- paste0(
    "Reeder JA, O'Sullivan CT, Xu M, et al., Antimicrob Agents Chemother ",
    "2023;67:e01248-22, Table 2: two compartments in 40 surgical patients, ",
    "CL = 10.1 L/h x (CLcr/93.4 mL/min)^0.75, Vc 12.7 L x (BSA/1.96 m2)^1.69, ",
    "Vp 6.42 L, Q 8.24 L/h; Cockcroft-Gault creatinine clearance ",
    sprintf("%.0f", crcl), " mL/min, ", creatinineNote, "; body surface area ",
    sprintf("%.2f", bsa), " m2 (Mosteller, the source printing no formula); ",
    "clearance held at 1.47 L/h, the UNASYN label's half-life of 9 h at a ",
    "creatinine clearance of 5-14 mL/min, or more. ",
    "https://doi.org/10.1128/aac.01248-22")
  if (isTRUE(heartFailure))
    reference <- paste0(reference, "; heart failure: clearance x ",
                        format(1 + AMPICILLIN_HF_THETA),
                        " (Table 2's theta of ", format(AMPICILLIN_HF_THETA),
                        ", fitted in 5 of 40 patients)")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("creatinine clearance x ", PREGNANCY_GFR_FACTOR,
             " (physiological rise in filtration)")))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
