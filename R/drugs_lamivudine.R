# -----------------------------------------------------------------------------
# Lamivudine (Epivir, 150 and 300 mg tablets and 10 mg/mL oral solution; a
# nucleoside reverse transcriptase inhibitor): oral, two compartments with a
# first-order absorption, apparent (/F) parameters
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min; amounts in
# mg, so the plotted concentration is mcg/mL (= mg/L) of lamivudine in
# plasma.
#
# Drafted by Claude Code, 2026-11-30, by the weekly library-expansion routine
# (docs/library-expansion/README.md; plan.csv, Antivirals).  Every number was
# read on the PDF of the source (Table 1 and the covariate equations on the
# page image of PDF p. 3).  nlmixr2lib's entry Bouazza_2011_lamivudine led to
# the paper; none of its code was used (docs/nlmixr2lib/README.md).
#
# SOURCE: BOUAZZA 2011
# ====================
# Bouazza N, Hirt D, Blanche S, Frange P, Rey E, Treluyer JM, Urien S.
# Developmental pharmacokinetics of lamivudine in 580 pediatric patients
# ranging from neonates to adolescents.  Antimicrob Agents Chemother
# 2011;55(7):3498-3504.  doi 10.1128/AAC.01622-10 (PMID 21576443).  2,106
# plasma concentrations (HPLC-UV, limit 0.02 mg/L) from therapeutic drug
# monitoring in 580 children in Paris, aged 2 days to 18 years (median 7.41)
# and weighing 1 to 84 kg (median 23), given tablets or oral solution to treat
# HIV-1 or, in the newborns, to prevent mother-to-child transmission; median
# dose 7.5 mg/kg/day.  MONOLIX 3.1, SAEM.  Gestational age was set to 40
# weeks where it was not known.  No pregnant women were in the study: the
# patients were the children.
#
# Table 1, standardised to 70 kg, with the equations of p. 3500:
#
#     CL/F = 31 L/h   x (BW/70)^0.75 x PMA^3.02 / (59^3.02 + PMA^3.02)
#     Vc/F = 76.4 L   x (BW/70)
#     Q/F  = 5.83 L/h x (BW/70)^0.75
#     Vp/F = 129 L    x (BW/70)
#     ka   = 0.432 /h
#
# PMA is the postmenstrual age in weeks, the gestational age at birth plus the
# postnatal age; PMA50 59 weeks is the PMA at which clearance reaches half the
# adult value for size.  The formulation (tablet or solution) had no
# significant effect.
#
# WHO IT COVERS
# =============
# Children from birth to 18 years.  The maturation is complete by about four
# years (at a term birth, 94% at 2 years, 98.7% at 4), so a patient above that is drawn
# at 31 L/h per 70 kg^0.75, which the authors and the label's adult values
# support (CHECKS); an adult is an extrapolation of the children's model in
# weight alone.  The Patient Profile's Gestational age at birth reaches the
# maturation through postmenstrualAge() (R/gestationalAge.R); a blank field
# is a term birth, 40 weeks, as the source assumed.
#
# RENAL FUNCTION: NOT A COVARIATE
# ===============================
# About 70% of lamivudine leaves unchanged in the urine, by filtration and
# active secretion, and the Epivir label halves the dose at a creatinine
# clearance of 30-49 mL/min.  The source fitted no renal term (it had no
# creatinine) and none is invented here (AGENTS.md, *Renal covariates*), so
# the curve is that of a patient with the renal function normal for his age;
# in renal impairment it is too low.  The label's Table 7 (adults, single 300
# mg dose): CL/F 464, 114 and 36 mL/min at creatinine clearances of 111, 28
# and 6 mL/min.
#
# CHECKS (tests/testthat/test-drugs-lamivudine.R)
# ===============================================
# * The model's own adult limit, 31 L/h at 70 kg, against the adult values the
#   source quotes: CL/F 29.6 and 26.7 L/h, Vc/F + Vp/F 205.4 L against 128
#   and 238 L (Discussion, p. 3501).
# * Epivir label (DailyMed set id 89226149-47fa-4f7d-bb1f-1aa7034486b8,
#   revised 8/2024, section 12.3, read): 150 mg twice daily in 12 adults,
#   AUC(0-12) 5.53 mcg.h/mL (geometric mean), Cmax 1.40 mcg/mL; 300 mg orally
#   to adults with a creatinine clearance above 60 mL/min, CL/F 464 mL/min
#   (27.8 L/h), AUC 11.0.  This model's 70 kg adult: CL/F 31 L/h, so an
#   AUC(0-12) of 150/31 = 4.84 mcg.h/mL at steady state, 12% below the label's
#   5.53; the 300 mg AUC 9.7 against 11.0.
# * Table 2 of the source: children 1-11 years on 4 mg/kg twice daily, median
#   AUC(0-24) 12.5 mg.h/L.  This model's 20 kg, 6-year-old child: CL/F 31 x
#   (20/70)^0.75 = 12.0 L/h (maturation 0.996), AUC(0-24) 8 x 20/12.0 = 13.3.
#
# DOSE
# ====
# Lamivudine is not a salt: the tablets and the oral solution contain
# lamivudine, and the source dosed in mg of lamivudine.  Doses are entered as
# labelled, with no conversion (AGENTS.md, *Dose basis*).  The label: 300 mg a
# day for adults (150 mg twice daily or 300 mg once daily); the oral solution
# 5 mg/kg twice daily or 10 mg/kg once daily from 3 months.  Epivir-HBV, a
# lower dose for hepatitis B, is the same drug.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# The model carries its own size covariate, allometric weight with exponents
# fixed at 0.75 and 1, on all four disposition parameters, so it does not use
# pkSizeFactors()'s factors: with the switch on, weight is the
# pharmacokinetic weight (pkWeight); with it off, total body weight.  Studied
# weights 1-84 kg.  The absorption rate takes no size term, as fitted.
#
# PREGNANCY
# =========
# Applied: CL/F x 1.22 (Benaboud 2012, a population model of 228 women, of
# whom some were pregnant; abstract read).  The Epivir label's statement that
# pregnancy does not change the pharmacokinetics rests on 36 women at 36-38
# weeks in South Africa (Moodley 1998); Benaboud's larger analysis is later
# (AGENTS.md, *A label is frozen at approval*).  The model has no renal term
# for the rise in filtration to act on, so the factor is applied to the
# clearance directly (data-raw/pregnancyRegistry.R).
#
# NOT MODELLED
# ============
# The intracellular lamivudine triphosphate, which carries the antiviral
# effect; renal function (above); food, which slows absorption (label: tmax
# 0.9 h fasted, 3.2 h fed) without changing the AUC; sorbitol-containing
# solutions, which lower a child's exposure (label).  No effect site, no band:
# no therapeutic range is established (inst/extdata/therapeuticRanges.csv).
# -----------------------------------------------------------------------------

LAMIVUDINE_CL        <- 31      # L/h, CL/F at 70 kg, fully mature
LAMIVUDINE_VC        <- 76.4    # L, Vc/F at 70 kg
LAMIVUDINE_Q         <- 5.83    # L/h, Q/F at 70 kg
LAMIVUDINE_VP        <- 129     # L, Vp/F at 70 kg
LAMIVUDINE_KA        <- 0.432   # /h
LAMIVUDINE_WT_REF    <- 70      # kg
LAMIVUDINE_PMA50     <- 59      # weeks
LAMIVUDINE_HILL      <- 3.02
# Benaboud 2012: pregnant women's CL/F 22% above non-pregnant women's
LAMIVUDINE_PREGNANCY_CL <- 1.22

#' Lamivudine (Bouazza 2011)
#'
#' Two compartments with a first-order absorption, apparent oral parameters,
#' fitted to 580 children from birth to 18 years; allometric weight on every
#' disposition parameter and a postmenstrual-age maturation of clearance.
#' Total plasma lamivudine.  See the header of \code{R/drugs_lamivudine.R}.
#'
#' @inheritParams cefazolin
#' @param gestationalAge gestational age at birth in weeks, or NULL for a
#'   term birth (40 weeks)
#' @param pregnant third trimester or term; clearance x 1.22 (Benaboud 2012)
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
lamivudine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       gestationalAge = NULL, pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  w <- if (isTRUE(adjustToFFM)) size$pkWeight else weight

  pma <- postmenstrualAge(age, gestationalAge)
  maturation <- pma^LAMIVUDINE_HILL /
    (LAMIVUDINE_PMA50^LAMIVUDINE_HILL + pma^LAMIVUDINE_HILL)
  pregnancyCl <- if (isTRUE(pregnant)) LAMIVUDINE_PREGNANCY_CL else 1

  ratio <- w / LAMIVUDINE_WT_REF
  default <- list(
    v1  = LAMIVUDINE_VC * ratio,
    v2  = LAMIVUDINE_VP * ratio,
    v3  = 1,
    cl1 = LAMIVUDINE_CL * ratio^0.75 * maturation * pregnancyCl / 60,
    cl2 = LAMIVUDINE_Q * ratio^0.75 / 60,
    cl3 = 0,
    ka_PO = LAMIVUDINE_KA / 60,
    bioavailability_PO = 1,     # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  gaNote <- if (is.null(gestationalAge) || is.na(gestationalAge))
    "a term birth (gestational age not entered)" else
    sprintf("a gestational age at birth of %s weeks", format(gestationalAge))
  reference <- paste0(
    "Bouazza N, Hirt D, Blanche S, Frange P, Rey E, Treluyer JM, Urien S, ",
    "Antimicrob Agents Chemother 2011;55:3498-3504, Table 1 (580 children, 2 days ",
    "to 18 years): two compartments, CL/F 31 L/h x (WT/70)^0.75 x PMA^3.02/(59^3.02 + ",
    "PMA^3.02), Vc/F 76.4 L x WT/70, Q/F 5.83 L/h x (WT/70)^0.75, Vp/F 129 L x WT/70, ",
    "ka 0.432 /h; PMA ", sprintf("%.1f", pma), " weeks, from ", gaNote,
    "; no renal term (the curve is that of normal renal function for age); doses in ",
    "mg of lamivudine as labelled. https://doi.org/10.1128/AAC.01622-10")
  if (isTRUE(pregnant)) {
    reference <- paste0(reference, "; ", pregnancyReference(
      "CL/F x 1.22",
      paste0("Benaboud S et al., Antimicrob Agents Chemother 2012;56:776-782. ",
             "https://doi.org/10.1128/AAC.00370-11")))
  }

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
