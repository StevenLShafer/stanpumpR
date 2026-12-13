# -----------------------------------------------------------------------------
# Doxycycline, oral (conventional-release capsule): Hopkins 2017
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of doxycycline (as the labels state the strength), concentrations in mcg/mL
# (mg/L) of total doxycycline in plasma.  Concentration only.  Drafted by
# Claude Code, 2026-12-01, at the request of Steven L. Shafer; the outpatient
# top-200 list of docs/library-expansion/plan.csv, rank 73.
#
# SOURCE
# ======
# Hopkins AM, Wojciechowski J, Abuhelwa AY, Mudge S, Upton RN, Foster DJR.
# Population pharmacokinetic model of doxycycline plasma concentrations using
# pooled study data.  Antimicrob Agents Chemother 2017;61(3):e02401-16 (PMID
# 28052851, doi 10.1128/AAC.02401-16).  Read on the archive's PDF (card
# papers/digests/PMID_28052851.md; Table 3 and Figure 1 on the rendered
# pages).
#
# Eight phase 1 studies of Doryx products, 178 healthy volunteers (120 men, 58
# women; mean 28 years, 75.9 kg, fat-free mass 56.3 kg; Table 1), 7,093
# concentrations, oral doses only (NONMEM 7.3).  Two compartments, absorbed
# through a chain at one rate KTR (Figure 1: the dose's own compartment and
# two transit compartments, T1 and T2, each emptying at KTR, the last into the
# central volume), allometric on Janmahasatian's fat-free mass about 70 kg
# (exponent 0.75 on clearances, 1 on volumes).  Table 3:
#
#     V/F 55.2 L, CL/F 4.63 L/h, VP1/F 49.8 L, CLP1/F 11.3 L/h (per 70 kg FFM)
#     KTR 2 /h
#     relative F: conventional capsule 0.978, Doryx MPC 0.863 (Doryx
#       delayed-release tablet 1)
#     lag 0.115 h (MPC and capsule); food: a further 0.203 h, KTR -20.9%,
#       relative F -10.5%
#     female sex: CL x (1 + 0.144)
#
# THE CHAIN.  Figure 1 draws three arrows at KTR (into T1, T1 to T2, T2 to V),
# so the dose sits in a compartment of its own that empties at KTR: three
# compartments at one rate, an Erlang chain carried exactly by the transit-
# chain engine (R/advanceTransitChain.R; n = 3, the last emptying at ka_PO =
# KTR).  The reading is checked against the Doryx MPC label (Mayne Pharma,
# 2026, sec. 12.3): after 120 mg fasted, Tmax 2.8 h, Cmax 1.6 mcg/mL, AUCinf
# 26.7 mcg.h/mL.  At the cohort's 56.3 kg of FFM this model gives 2.69 h, 1.49
# and 26.3; two compartments at KTR would peak at 2.0 h.
#
# THE STUDY EFFECTS (settled by Steven L. Shafer, 2026-12-01: the reference
# values).
# Table 3 also fits between-study differences: CL x (1 - 0.241) and V x (1 -
# 0.245) in studies 20-80 against the reference study 10; relative F x (1 +
# 0.516) in studies 20, 70 and 80 and x (1 - 0.146) in studies 40 and 60
# against 10, 30 and 50.  They describe the studies, not patients, and the
# model uses the reference values as printed.  The label settles it: its
# MPC-120 AUC of 26.7 is study 10's design (120 mg MPC against a 100 mg
# tablet), and the reference values reproduce it (26.3); the other studies'
# CL and F give about twice that.  The old capsule label's 200 mg figures
# split (its peak matches the reference values, its 24-h level study 70's),
# so the current MPC label decides it (Devin's review of #1120).
#
# THE PRODUCT.  The conventional-release capsule (the source's "Doryx
# capsule"), as the generic doxycycline hyclate capsules are:
# relative F 0.978 and the lag 0.115 h, fasted.  The delayed-release tablets
# (Doryx, F 1, no lag) and Doryx MPC (F 0.863) are not offered separately;
# food (a later and slower absorption, 10.5% less absorbed) is not applied,
# the Patient Profile having no field for it.  The parameters are apparent
# (oral data only), relative to the Doryx tablet.
#
# BODY SIZE.  The model's own covariate, fat-free mass: with the switch on
# from ffmAlSallami(), which equals Janmahasatian's in men and differs by
# 1-3% in women (see R/drugs_acetaminophen.R); with it off from the source's
# own Janmahasatian equation (lbwJanmahasatian()), as published.  The source's
# reference is 70 kg of fat-free mass, a large man; at the reference man's
# 56.1 kg CL/F is 3.89 L/h.
#
# NOT APPLIED.  Renal function was not studied (all volunteers normal); the
# labels say the half-life (18-22 h) does not change in severe renal
# impairment, the kidney excreting about 40% of a dose in 72 h.  Age, race,
# smoking and dose were screened and not retained (Table 2).
#
# THE MIC LINE (Steven L. Shafer, 2026-12-12: "Yes to the MIC lines of ...
# doxycycline").  Free doxycycline at 1 mg/L, the EUCAST v16.1 breakpoint for
# S. pneumoniae and staphylococci, at a free fraction of 0.10 (Pal 2018:
# 'plasma protein binding (~90%)'), so 10 mg/L of total doxycycline
# (antibioticMicTable()), above the whole curve at the usual doses.  Binding
# of the tetracyclines rises with the concentration (in mice for doxycycline,
# in people for tigecycline; reviewed by Portugal 2023, J Vet Pharmacol Ther
# 46:112-118), so the free fraction at the levels that matter may be higher
# and the line lower than drawn; the help page says so.
#
# PREGNANCY.  No pharmacokinetic study in pregnant women was found; nothing
# is applied.  Tetracyclines are generally avoided in pregnancy.
#
# References
# ----------
# Hopkins AM et al., Antimicrob Agents Chemother 2017;61:e02401-16.
#   https://doi.org/10.1128/AAC.02401-16
# DORYX MPC (doxycycline hyclate) delayed-release tablets, US prescribing
#   information, Mayne Pharma, revised 2026.
# -----------------------------------------------------------------------------
DOXYCYCLINE_V       <- 55.2    # L / 70 kg FFM
DOXYCYCLINE_CL      <- 4.63    # L/h / 70 kg FFM
DOXYCYCLINE_VP      <- 49.8    # L / 70 kg FFM
DOXYCYCLINE_Q       <- 11.3    # L/h / 70 kg FFM
DOXYCYCLINE_KTR     <- 2       # /h, every compartment of the chain
DOXYCYCLINE_CHAIN_N <- 3L      # the dose's compartment, T1 and T2 (Figure 1)
DOXYCYCLINE_F_CAP   <- 0.978   # conventional capsule, relative to the Doryx tablet
DOXYCYCLINE_LAG     <- 0.115   # h, capsule
DOXYCYCLINE_FEMALE  <- 0.144   # fractional increase in CL
DOXYCYCLINE_FFM_REF <- 70      # kg

#' Doxycycline, oral capsule (Hopkins 2017)
#'
#' Two compartments, apparent, allometric on fat-free mass, absorbed through
#' three compartments at one rate after a lag.  See the header of
#' \code{R/drugs_doxycycline.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
doxycycline <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  ffm <- if (isTRUE(adjustToFFM)) ffmAlSallami(weight, height, age, sex) else
    lbwJanmahasatian(weight, height, sex)
  fv  <- ffm / DOXYCYCLINE_FFM_REF
  fcl <- fv^0.75
  female <- if (identical(sex, SEX_FEMALE)) 1 + DOXYCYCLINE_FEMALE else 1
  ktr <- DOXYCYCLINE_KTR / 60

  default <- list(
    v1  = DOXYCYCLINE_V * fv,
    v2  = DOXYCYCLINE_VP * fv,
    v3  = 1,
    cl1 = DOXYCYCLINE_CL * fcl * female / 60,
    cl2 = DOXYCYCLINE_Q * fcl / 60,
    cl3 = 0,
    ka_PO = ktr,                              # the last compartment of the chain
    bioavailability_PO = DOXYCYCLINE_F_CAP,   # relative to the Doryx tablet
    tlag_PO = DOXYCYCLINE_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no MBC band (antibioticNoBands())
    upperTypical = 0,
    lowerTypical = 0,
    transitChain = list(n = DOXYCYCLINE_CHAIN_N, ktr = ktr, kMetabolic = 0),
    reference = paste0(
      "Hopkins AM et al., Antimicrob Agents Chemother 2017;61:e02401-16, Table 3 (178 ",
      "healthy volunteers, Doryx products): two compartments, apparent, per 70 kg of ",
      "fat-free mass V/F 55.2 L, CL/F 4.63 L/h (x 1.144 in women), VP/F 49.8 L, Q/F ",
      "11.3 L/h, three compartments at KTR 2 /h after 0.115 h; the conventional capsule, ",
      "relative F 0.978, fasted; the reference study's values. Total plasma doxycycline. ",
      "https://doi.org/10.1128/AAC.02401-16")
  )
}
