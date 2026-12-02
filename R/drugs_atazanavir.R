# -----------------------------------------------------------------------------
# Atazanavir, boosted with ritonavir, oral (Reyataz with Norvir): Hong 2011
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of atazanavir (Reyataz capsules are atazanavir sulfate labelled as
# atazanavir), concentrations in mcg/mL (= mg/L) of total atazanavir in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-12-01, at the
# request of Steven L. Shafer (docs/library-expansion/plan.csv, Antivirals:
# "Boosted; as darunavir").  Every number below was read on the PDF of Hong
# 2011 (the archive's PMID_21930880.pdf).
#
# SOURCE
# ======
# Hong Y, Kowalski KG, Zhang J, Zhu L, Horga M, Bertz R, Pfister M, Roy A.
# Model-based approach for optimization of atazanavir dose recommendations
# for HIV-infected pediatric patients.  Antimicrob Agents Chemother
# 2011;55:5746-5752 (PMID 21930880, doi 10.1128/AAC.00554-11).  227 patients
# with HIV (51 adults 22-64 years from three Bristol-Myers Squibb studies, 176
# children 0.33-21 years from PACTG 1020; 3,939 concentrations; 117 boosted
# with ritonavir); NONMEM VI, FOCE.  One compartment with first-order
# absorption, a lag, and a separate predose term C0 for nonadherence
# (equation 1).  Covariates: power models about 18 years and 70 kg, and
# categorical effects as theta (1 + theta_x).  Table 4:
#
#     ka            2.04 /h x (age / 18)^-0.822
#     V/F           266 L x (weight / 70)^0.706
#     CL/F          34.6 L/h x (weight / 70)^0.600
#                     x (1 + 0.145 Africa) x (1 - 0.115 female)
#                     x (1 - 0.409 with ritonavir)
#     tlag          0.913 h
#     Frel          1 (capsule, unboosted) x (1 - 0.355 powder)
#                     x (1 + 1.32 with ritonavir)
#
# (ke 0.130 /h is CL/F over V/F, 34.6/266.)
#
# BOOSTED ONLY.  The drug is atazanavir taken with ritonavir 100 mg, as the
# label requires in pregnancy, with tenofovir or efavirenz, and in
# treatment-experienced patients; a dose is mg of atazanavir.  Ritonavir
# lowers CL/F by 40.9% and raises Frel 2.32-fold; Frel is carried into the
# apparent parameters, so CL/F = 34.6 x 0.591 / 2.32 = 8.81 L/h and V/F =
# 266 / 2.32 = 114.7 L for a 70 kg man outside Africa (half-life 9.0 h, as
# the paper says for atazanavir with ritonavir).  The booster's own
# concentration is not modelled.  [decision] for Shafer: unboosted
# atazanavir 400 mg once daily (treatment-naive adults without tenofovir) is
# in the same model (CL/F 34.6 L/h, V/F 266 L, half-life 5.3 h) and could be
# a second drug; cobicistat (Evotaz) was not studied by Hong.
#
# COVARIATES APPLIED.  Weight on CL/F and V/F, the source's own terms,
# evaluated at the pharmacokinetic weight with the fat-free-mass switch on
# (at total weight with it off), so neither takes a further size factor;
# sex on CL/F; age on ka, floored at 0.33 years, the youngest patient
# studied (AGENTS.md, *Age terms*).
#
# NOT APPLIED.  Region: CL/F is 14.5% higher in patients studied in Africa
# (91 of 227); held at North America and Europe, the reference.  Region is
# not race and the Patient Profile has no field for it.  The powder
# formulation (Frel 35.5% lower) is not offered: the capsule only.
#
# CHECKS (Reyataz label, NDA 021567, rev. 12/2024, section 12.3, Table 17,
# steady state, fed): 300 mg with ritonavir 100 mg once daily, adults with
# HIV, AUC 46.1 mg.h/L (geometric mean, n = 10; healthy volunteers 57.0,
# n = 28), half-life 8.6 h.  This model gives 300 / 8.81 = 34.0 mg.h/L for a
# 70 kg man, 26% below the label's patients; Hong's patients were a pooled
# outpatient population (the C0 term absorbing nonadherence).  Pinned in
# tests/testthat/test-drugs-atazanavir.R.
#
# NOT MODELLED.  The nonlinearity the label describes (more than
# dose-proportional exposure over 200-800 mg), food (the label: take with
# food; a light meal raised AUC by a third), unbound atazanavir (86% bound),
# interactions (acid suppressants and CYP3A inducers lower it), hepatic
# impairment.
#
# PREGNANCY.  Not applied (unquantified; see the pregnancy registry): the
# label's third-trimester AUC is 0.55 of postpartum, but its postpartum
# exposure is 28-43% above non-pregnant patients, so the ratio to a
# non-pregnant woman is about 0.7-0.8 and not a measured factor.
#
# BAND.  None: the label states no therapeutic range, and Hong's dosing
# targets are adult exposures (Cmin, Cmax, AUC), not a range on the curve
# (therapeuticRanges.csv).
#
# References
# ----------
# Hong Y et al., Antimicrob Agents Chemother 2011;55:5746-5752.
#   https://doi.org/10.1128/AAC.00554-11
# Reyataz (atazanavir) capsules and oral powder, US prescribing information,
#   E.R. Squibb & Sons.
# -----------------------------------------------------------------------------
ATAZANAVIR_KA          <- 2.04    # /h at 18 years
ATAZANAVIR_KA_AGE      <- -0.822
ATAZANAVIR_MIN_AGE     <- 0.33    # years, youngest studied
ATAZANAVIR_V           <- 266     # L at 70 kg, unboosted capsule
ATAZANAVIR_V_WT        <- 0.706
ATAZANAVIR_CL          <- 34.6    # L/h at 70 kg, male, outside Africa, unboosted
ATAZANAVIR_CL_WT       <- 0.600
ATAZANAVIR_FEMALE      <- -0.115  # on CL/F
ATAZANAVIR_RTV_CL      <- -0.409  # ritonavir on CL/F
ATAZANAVIR_RTV_F       <- 1.32    # ritonavir on Frel
ATAZANAVIR_TLAG        <- 0.913   # h

#' Atazanavir, boosted with ritonavir, oral (Hong 2011)
#'
#' One compartment with a lagged first-order absorption, children and adults,
#' weight on CL/F and V/F, sex on CL/F and age on ka; see the header of
#' \code{R/drugs_atazanavir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
atazanavir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  female <- identical(tolower(as.character(sex)), "female")

  frel <- 1 + ATAZANAVIR_RTV_F
  clF <- ATAZANAVIR_CL * (pkW / 70)^ATAZANAVIR_CL_WT *
    (1 + if (female) ATAZANAVIR_FEMALE else 0) * (1 + ATAZANAVIR_RTV_CL) / frel
  vF <- ATAZANAVIR_V * (pkW / 70)^ATAZANAVIR_V_WT / frel
  ka <- ATAZANAVIR_KA * (max(age, ATAZANAVIR_MIN_AGE) / 18)^ATAZANAVIR_KA_AGE

  default <- list(
    v1  = vF,
    v2  = 1,
    v3  = 1,
    cl1 = clF / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = ka / 60,
    bioavailability_PO = 1,     # apparent parameters, Frel carried in
    tlag_PO = ATAZANAVIR_TLAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Hong Y et al., Antimicrob Agents Chemother 2011;55:5746-5752 (227 ",
    "children and adults with HIV): one compartment, boosted with ritonavir: ",
    "CL/F 34.6 L/h x (WT/70)^0.6 x 0.591 (ritonavir), 11.5% lower in women, ",
    "V/F 266 L x (WT/70)^0.706, both over Frel 2.32 (ritonavir); ka 2.04 /h x ",
    "(age/18)^-0.822; lag 0.913 h. https://doi.org/10.1128/AAC.00554-11")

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
