# -----------------------------------------------------------------------------
# Desvenlafaxine extended-release tablets (Pristiq), dosed as the drug
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of desvenlafaxine (base, as the label states the tablet strengths),
# concentrations in ng/mL of plasma desvenlafaxine.  Drafted by Claude Code,
# 2026-12-01, at the request of Steven L. Shafer; the outpatient top-200 list
# of docs/library-expansion/plan.csv, rank 147.  Digest card
# papers/digests/PMID_29228473.md.
#
# The library's `desvenlafaxine` is venlafaxine's metabolite, on venlafaxine's
# apparent scale (R/drugs_desvenlafaxine.R); it cannot be dosed.  This is the
# drug taken as a tablet, a separate entry.
#
# SOURCE
# ======
# Nichols AI, Liao S, Abbas R.  Population pharmacokinetics of desvenlafaxine:
# pharmacokinetics in Korean versus US populations.  Clin Pharmacol Drug Dev
# 2018;7:441-450 (PMID 29228473, doi 10.1002/cpdd.419).  Read on the
# archive's PDF; Table 2 confirmed on the page image (PDF p. 6).  Phase 1 rich
# profiles in healthy adults and sparse samples from patients with major
# depressive disorder (US N 1451, 85.9 kg, 43 years; Korean N 170), 50-200
# mg.  One compartment, parallel first-order and zero-order input, lag:
#
#   CL/F = [7.23 x (CrCl/110) + 12.3 x (liver terms)] x (WT/70)^0.219
#          x (Dose/100)^0.063 x (1 - 0.169 x female) x (1 + 0.09 x PT)  L/h
#   V/F  = 282 x (WT/70)^0.872 x (1 + 0.099 x MD) x (1 + 1.28 x PT)    L
#   ka 0.486 /h, F1 0.727 (first-order share), D2 25.6 h (the zero-order
#   share, 27.3%, at a constant rate), Tlag 0.177 h; ka, F1 and D2 fixed.
#
# CrCl is Cockcroft-Gault (the source's on total weight, here at the
# pharmacokinetic weight; see BODY SIZE), x 0.85 for a woman (Methods), from
# the entered serum creatinine on the adult scale (adultEquivalentCreatinine())
# or an assumed normal one for age and sex.
#
# HEALTHY OR PATIENT (Steven L. Shafer, 2026-12-01, "Healthy values").  PT = 0:
# the healthy volunteers' rich profiles, whose half-life (about 10 h at the
# reference) matches the paper's own 11 h (Introduction).  The patients' V/F, 2.28 times larger,
# came from sparse troughs; with it the half-life would be about 21 h.  The
# help page says so.
#
# HELD AT THE REFERENCE: hepatic status normal and the liver tests (ALK 74,
# ALT 21, TBIL 0.5) at the model's reference, single dose (MD = 0), and the
# dose term at 50 mg, the label's recommended and usual dose (x 0.957 on CL/F
# against the reference 100 mg; at 400 mg it would be x 1.09).
#
# INPUT.  NONMEM's parallel inputs: F1 of each dose into the depot, absorbed
# at ka after the lag, and the rest released into the central compartment at
# a constant rate over D2 (zeroOrderPO, into = "central", as amantadine ER).
# The lag is taken on the first-order share only (ALAG1 on the depot); it is
# 11 minutes.  F is inside the apparent parameters (the label's absolute
# bioavailability is about 80%), so bioavailability_PO is 1.
#
# BODY SIZE: the source's own weight terms, kept as fitted, evaluated at the
# pharmacokinetic weight with the switch on and at total weight with it off.
# The Cockcroft-Gault term takes the same weight, as the library's other
# Cockcroft-Gault models do (docs/adding-a-drug.md; CodeRabbit on #1158), and
# no size factor beside it.
#
# CHECKS (test-drugs-desvenlafaxineER.R).  At 70 kg, CrCl 110, a man, 100 mg:
# CL/F 19.53 L/h and V/F 282 L, the paper's reference; the half-life 10.0 h.
# Against the label: Vss 3.4 L/kg, and this model's 282 L/70 kg x F 0.8 is
# 3.2 L/kg; 45% excreted unchanged in urine, against the model's renal share
# 37% (7.23/19.53).
#
# BAND: Hart 2026 (AGNP update), Table 5, desvenlafaxine 85-380 ng/mL 24 h
# after a dose, the same analyte as the library's desvenlafaxine row.
#
# PREGNANCY.  No pharmacokinetics of desvenlafaxine dosed as the drug in
# pregnancy were found; the renal term takes the rise in filtration
# (pregnancyGfrFactor()), as an assumption.
#
# References
# ----------
# Nichols AI et al., Clin Pharmacol Drug Dev 2018;7:441-450.
#   https://doi.org/10.1002/cpdd.419
# PRISTIQ (desvenlafaxine) extended-release tablets, prescribing information,
#   Wyeth (Pfizer), NDA 021992, revised 6/2025.
# -----------------------------------------------------------------------------

DESVENLAFAXINE_ER_CLR   <- 7.23    # L/h at CrCl 110 mL/min
DESVENLAFAXINE_ER_CLM   <- 12.3    # L/h, nonrenal
DESVENLAFAXINE_ER_CRCL_REF <- 110  # mL/min
DESVENLAFAXINE_ER_CL_WT <- 0.219
DESVENLAFAXINE_ER_CL_FEMALE <- 1 - 0.169
DESVENLAFAXINE_ER_DOSE_EXP <- 0.063
DESVENLAFAXINE_ER_DOSE_HELD <- 50  # mg, the label's dose; reference 100
DESVENLAFAXINE_ER_V     <- 282     # L at 70 kg, healthy, single dose
DESVENLAFAXINE_ER_V_WT  <- 0.872
DESVENLAFAXINE_ER_KA    <- 0.486   # /h
DESVENLAFAXINE_ER_F1    <- 0.727   # first-order share
DESVENLAFAXINE_ER_D2    <- 25.6    # h, zero-order duration
DESVENLAFAXINE_ER_TLAG  <- 0.177   # h

#' Desvenlafaxine extended-release (Pristiq) pharmacokinetics
#'
#' One compartment with parallel first-order and zero-order oral input,
#' apparent parameters, healthy adults (Nichols 2018); see the header of the
#' file.
#'
#' @inheritParams amantadineER
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
desvenlafaxineER <- function(weight, height, age, sex, adjustToFFM = TRUE,
                             creatinine = NULL, pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  w    <- pkW / 70

  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  scr  <- adultEquivalentCreatinine(creatinine, age, sex)
  crcl <- creatinineClearanceCG(pkW, age, sex, scr) * gfrPregnancy

  cl <- (DESVENLAFAXINE_ER_CLR * crcl / DESVENLAFAXINE_ER_CRCL_REF + DESVENLAFAXINE_ER_CLM) *
    w^DESVENLAFAXINE_ER_CL_WT *
    (DESVENLAFAXINE_ER_DOSE_HELD / 100)^DESVENLAFAXINE_ER_DOSE_EXP *
    (if (sex == SEX_FEMALE) DESVENLAFAXINE_ER_CL_FEMALE else 1)          # L/h
  v <- DESVENLAFAXINE_ER_V * w^DESVENLAFAXINE_ER_V_WT                    # L

  default <- list(
    v1 = v, v2 = 1, v3 = 1,
    cl1 = cl / 60, cl2 = 0, cl3 = 0,
    ka_PO = DESVENLAFAXINE_ER_KA / 60,
    bioavailability_PO = 1,          # apparent; the zero-order share is split off
    tlag_PO = DESVENLAFAXINE_ER_TLAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 230, upperTypical = 380, lowerTypical = 85,
    zeroOrderPO = list(duration = DESVENLAFAXINE_ER_D2 * 60, into = "central",
                       fraction = 1 - DESVENLAFAXINE_ER_F1),
    reference = paste0(
      "Nichols 2018 (healthy adults' values): one compartment, CL/F (7.23 x CrCl/110 + ",
      "12.3) L/h x (weight/70)^0.219, x 0.831 for a woman, dose term at 50 mg; V/F 282 L ",
      "x (weight/70)^0.872; 72.7% absorbed at 0.486/h after an 11-min lag and 27.3% at a ",
      "constant rate over 25.6 h; Cockcroft-Gault ", sprintf("%.0f", crcl), " mL/min. ",
      "Band 85-380 ng/mL (AGNP update 2026). https://doi.org/10.1002/cpdd.419",
      if (gfrPregnancy != 1) paste0("; ", pregnancyReference(paste0(
        "CrCl x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)"))) else ""
    )
  )
}
