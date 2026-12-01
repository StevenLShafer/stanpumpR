# -----------------------------------------------------------------------------
# Adalimumab: two compartments, subcutaneous (Humira and its biosimilars)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg,
# concentrations in mcg/mL (mg/L) of adalimumab in serum.  Concentration only:
# no TNF neutralisation or disease activity is plotted.  Drafted by Claude
# Code, 2026-12-01, at the request of Steven L. Shafer; the outpatient top-200
# list of docs/library-expansion/plan.csv, rank 125.  Digest card
# papers/digests/PMID_32363771.md.
#
# SOURCE
# ======
# Kang J, Eudy-Byrne RJ, Mondick J, Knebel W, Jayadeva G, Liesenfeld KH.
# Population pharmacokinetics of adalimumab biosimilar adalimumab-adbm and
# reference product in healthy subjects and patients with rheumatoid
# arthritis to assess pharmacokinetic similarity.  Br J Clin Pharmacol
# 2020;86:2274-2285 (PMID 32363771, doi 10.1111/bcp.14330).  Read on the
# archive's PDF (Tables 1-4 and Equation 5, PDF pp. 4-7).
#
# Three studies were fitted separately with one structure: two compartments,
# sequential zero-order (duration D1) then first-order (ka) absorption, linear
# elimination, apparent (/F) parameters, CL and Q x (WT/70)^0.75 and the
# volumes x WT/70 (exponents fixed).  This model is the PHASE 3 BASE study
# (Table 3; NCT02137226): 644 adults with rheumatoid arthritis, all on
# methotrexate, 40 mg every other week of adalimumab-adbm or Humira for 48
# weeks; Table 1: mean age 53, mean weight 73-77 kg (38.5-139), 82-85% women,
# albumin 32-52 g/L.  Chosen over the phase 1 model (324 healthy men, one
# dose) because these are the patients the drug is given to; the phase 3
# volumes and Q rest on priors from phase 1 (the card's caveat), and the
# extension study (Table 4) is the same patients later.  Humira and
# adalimumab-adbm did not differ (clearance ratio 1.02).
#
#     CL/F = 0.0244 L/h x (WT/70)^0.75 x 0.560 [ADA negative]
#            x (ALB/43 g/L)^-0.693 x (CRP/3 mg/L)^0.0867 x (BRF/47 IU/mL)^0.0278
#     Vc/F = 2.96 L x WT/70     Q/F = 0.0766 L/h x (WT/70)^0.75
#     Vp/F = 4.27 L x WT/70     ka  = 0.0117 /h     D1 = 2.82 h
#
# Equation 5 is log-linear: the antidrug-antibody (ADA) indicator enters as
# theta7 x ADA-, so an ADA-negative patient has exp(theta7) of the clearance
# at the reference titre of 16; the text gives that as "approximately 44.0%
# lower" for this study, which is Table 3's 0.560 (the phase 1 model's 0.421
# is "approximately 42.1%" of it).
#
# ANTIDRUG ANTIBODIES.  No Patient Profile field records them.  The curve is
# for a patient WITHOUT antibodies (Steven L. Shafer, 2026-12-01, "No
# antibodies"): 95% had none at baseline, though 55% of this study's patients
# developed them over 48 weeks.  At the reference titre of 16 clearance is
# 1/0.560 = 1.79 times this, and higher titres raise it further, (titre/16)
# ^0.178; the help page says so.
#
# CRP AND RHEUMATOID FACTOR are held at the model's reference, 3 mg/L and 47
# IU/mL (no field; together they change clearance by a few per cent across
# most of the studied range: a CRP of 13 mg/L, the study's mean, raises it
# 13.5%).  ALBUMIN is the Patient Profile's Serum albumin (g/dL x 10), held
# within the 32-52 g/L of the phase 3 base study (Table 1); blank is the
# reference 43 g/L.
#
# METHOTREXATE.  Every patient took it, and it lowers adalimumab's clearance
# (label 12.3: by 29% after one dose and 44% with repeated dosing).  A
# patient not taking methotrexate (most with Crohn's disease, ulcerative
# colitis, psoriasis or hidradenitis) clears it faster; no factor is applied,
# and the help page says the curve may then run high.
#
# ABSORPTION.  The zero-order input fills the depot over D1 (zeroOrderSC,
# into = "depot", R/subcutaneous.R), as the source's sequential model does;
# the depot then empties at ka.  F is inside the apparent parameters (the
# label's absolute bioavailability is 64%), so bioavailability_SC is 1.  The
# intravenous route is not offered (Humira is not approved for it).
#
# BODY SIZE: the source's own weight terms on every disposition parameter,
# kept as fitted, evaluated at the pharmacokinetic weight with the switch on
# and at total weight with it off, as for emicizumab and evolocumab.  ka and
# D1 carry no size term.  The 70 kg normaliser is the source's own.
#
# CHECKS (70 kg, albumin 43 g/L, no antibodies; test-drugs-adalimumab.R)
# ======
# 40 mg every other week: steady-state trough 7.0 mcg/mL, against the Humira
# label's 8 to 9 mcg/mL in rheumatoid arthritis with methotrexate (about 5
# without it).  Terminal half-life 16.3 days (label: about 2 weeks, 10 to 20
# days).  Apparent clearance 13.7 mL/h; the label's systemic clearance, about
# 12 mL/h after intravenous doses, over its F of 0.64 is 19 mL/h, the
# difference being methotrexate's.
#
# PREGNANCY.  Seow 2017 and Flanagan 2020 (abstracts read) found adalimumab
# concentrations stable through pregnancy in women with inflammatory bowel
# disease: registry row "unchanged", no factor.
#
# References
# ----------
# Kang J et al., Br J Clin Pharmacol 2020;86:2274-2285.
#   https://doi.org/10.1111/bcp.14330
# HUMIRA (adalimumab) injection, prescribing information, AbbVie, BLA 125057,
#   revised 12/2025 (DailyMed setid 608d4f0d-b19f-46d3-749a-7159aa5f933d).
# -----------------------------------------------------------------------------

ADALIMUMAB_CL      <- 0.0244   # L/h at 70 kg, ADA titre 16, CRP 3, ALB 43, BRF 47
ADALIMUMAB_ADA_NEG <- 0.560    # clearance factor without antidrug antibodies
ADALIMUMAB_VC      <- 2.96     # L at 70 kg
ADALIMUMAB_Q       <- 0.0766   # L/h at 70 kg
ADALIMUMAB_VP      <- 4.27     # L at 70 kg
ADALIMUMAB_KA      <- 0.0117   # /h
ADALIMUMAB_D1      <- 2.82     # h, zero-order fill of the depot
ADALIMUMAB_ALB_EXP <- -0.693
ADALIMUMAB_ALB_REF <- 43       # g/L
ADALIMUMAB_ALB_MIN <- 32       # g/L, Table 1, phase 3 base study
ADALIMUMAB_ALB_MAX <- 52       # g/L
ADALIMUMAB_WT_REF  <- 70

#' Adalimumab pharmacokinetics (subcutaneous)
#'
#' Two compartments with sequential zero- and first-order absorption,
#' apparent parameters, for a patient without antidrug antibodies (Kang 2020,
#' phase 3); see the header of the file.
#'
#' @inheritParams cefazolin
#' @param albumin serum albumin, g/dL, or NULL for the reference 4.3 g/dL
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
adalimumab <- function(weight, height, age, sex, adjustToFFM = TRUE, albumin = NULL)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  w    <- pkW / ADALIMUMAB_WT_REF

  if (!is.null(albumin) && (length(albumin) != 1 || !is.finite(albumin))) albumin <- NULL
  alb <- if (is.null(albumin)) ADALIMUMAB_ALB_REF else
    min(max(10 * albumin, ADALIMUMAB_ALB_MIN), ADALIMUMAB_ALB_MAX)

  cl <- ADALIMUMAB_CL * w^0.75 * ADALIMUMAB_ADA_NEG *
    (alb / ADALIMUMAB_ALB_REF)^ADALIMUMAB_ALB_EXP            # L/h
  default <- list(
    v1  = ADALIMUMAB_VC * w,
    v2  = ADALIMUMAB_VP * w,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = ADALIMUMAB_Q * w^0.75 / 60,
    cl3 = 0,
    ka_SC = ADALIMUMAB_KA / 60,
    bioavailability_SC = 1,
    tlag_SC = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    zeroOrderSC = list(fraction = 1, duration = ADALIMUMAB_D1 * 60, into = "depot"),
    reference = paste0(
      "Kang 2020 (644 adults with rheumatoid arthritis on methotrexate, phase 3): two ",
      "compartments, CL/F 0.0244 L/h x (weight/70)^0.75 x 0.560 (no antidrug antibodies) ",
      "x (albumin/43 g/L)^-0.693, Vc/F 2.96 L, Q/F 0.0766 L/h, Vp/F 4.27 L (x weight/70), ",
      "zero-order fill of the depot over 2.82 h then ka 0.0117/h; albumin ",
      if (is.null(albumin)) "43 g/L, the reference, while the Serum albumin field is blank (an entered value is used, held within the studied 32-52 g/L)" else
        paste0(signif(alb, 3), " g/L (held within the studied 32-52)"),
      "; CRP and rheumatoid factor at the reference. Concentration only. ",
      "https://doi.org/10.1111/bcp.14330"
    )
  )
}
