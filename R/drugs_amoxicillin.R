# -----------------------------------------------------------------------------
# Amoxicillin, oral: Dalla Rosa 2025, non-obese, obese and post-gastric-bypass
# adults
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma amoxicillin.  Drafted by
# Claude Code, 2026-12-01, at the request of Steven L. Shafer; read on the PDF
# and the Word supplement (its Monolix code) he supplied that day
# (papers/pending-work.csv).
#
# SOURCE
# ======
# Dalla Rosa GMLL, Yamamoto PA, Melo MMC, Sakamoto GF, Montanha MC, Paixao P,
# Diniz A, de Moraes NV, Kimura E.  Optimal dosing of amoxicillin in obese and
# post-gastric bypass patients using a population pharmacokinetics-
# pharmacodynamics model approach.  J Antimicrob Chemother 2025;80:1893-1901
# (doi 10.1093/jac/dkaf144, PMID 40357730).  50 adults from two Brazilian
# studies (Table 1: 35 years, 24-50; 83.6 kg, 47.9-115.8; 164 cm; 39 women
# and 11 men; 30 without surgery, 20 after Roux-en-Y gastric bypass; serum
# creatinine 0.68 mg/dL), oral amoxicillin, 414 concentrations, Monolix
# SAEM.  Table 2 and the supplement's structural code:
#
#     one compartment, CL/F = 27.01 L/h x (ABW/66) x (age/35.7727)^-0.67
#                      V/F  = 23.57 L   x (ABW/66)
#     F1 = 0.49 of the dose zero-order into the central compartment over
#          Tk01 = 1.1 h, after Tlag1 = 0.39 h;
#     1 - F1 = 0.51 first-order, ka2 = 0.98 /h, after Tlag2 = Tlag1 + Tk01
#          = 1.49 h;
#     relative F 1 (no surgery, BMI < 30), 0.92 obese (BIOOB), 0.57 after
#          bypass (BIOBC); F1 0.27 after bypass (logit shift -0.95).
#
# ABW is adjusted body weight, normalised to the cohort's weighted mean of
# 66 kg, with an exponent of 1 on both CL and V (the authors' choice for a
# hydrophilic drug).  The paper does not print its ideal-weight formula;
# Devine's (idealBodyWeightDevine(), R/drugs_metronidazole.R) with
# ABW = IBW + 0.4 (TBW - IBW) is used, the usual construction.  The age term
# is log age centred at 35.7727 years, so CL x (age/35.7727)^-0.67.
# Eleven of the 50 were men, so the parameters lean to women; no sex term was
# retained.
#
# THE ENGINE: the zero-order share rides on zeroOrderPO with into = "central"
# and its own lag (R/subcutaneous.R, the lag added for this drug), the
# first-order share on the oral depot at its later lag, Tlag2.  Both are
# exact.
#
# COVARIATES APPLIED: ABW (size), age, and the obese group's relative
# bioavailability for a BMI of 30 or more, the source's own categorical
# definition.  NOT APPLIED: gastric bypass (no Patient Profile field; the
# default patient has had no surgery), and renal function (tested as
# Cockcroft-Gault, MDRD and CKD-EPI and not retained in a cohort whose eGFR
# was 79-133; the label reduces the dose only below a GFR of 30 mL/min).
# [decision] for Shafer: a renal term from another source, since about 60%
# of a dose is excreted unchanged in the urine (label sec. 12.3).
#
# AGE: a negative power of age, floored at ADULT_AGE_TERM_FLOOR (18) by the
# library's rule; the source studied 24-50 years, so the term is extrapolated
# above 50 (x 0.54 at 90).
#
# BODY SIZE: the source's own ABW term, read at the pharmacokinetic weight
# with the switch on and total weight with it off (as tolcapone carries its
# lean body weight), so no cohort anchoring.  Under 18 years, or where
# Devine's ideal weight is not positive, total (or pharmacokinetic) weight
# takes the place of ABW, as metronidazole's volume does: the adult construct
# has no meaning there.  A child is extrapolated linearly in weight from a
# model fitted in adults; the plan's neonatal models (Keij 2023, Tang 2019,
# Mukap 2025) have not been read.
#
# CROSS-CHECKS (tests): the label (Sandoz, ANDA 064076 and others, 2026,
# sec. 12.3): 875 mg tablet AUC0-inf 35.4 +/- 8.1 mg h/L; the model 32.4 for
# a 66 kg ABW, 35.8-year-old.  de Velde F et al., J Antimicrob Chemother
# 2016;71:2909-2917 (PMID 27330071, read on the PDF Shafer supplied
# 2026-12-01): 28 healthy men, transit compartments then Michaelis-Menten
# absorption (Vm 1220 mg/h, Km 287 mg), CL 21.3 L/h with F fixed at 0.7;
# Table 2 measures AUC0-24 of 34.33 mg h/L for 500 mg twice daily, 17.2 per
# dose, an apparent clearance of 29 L/h against this model's 27.  De Velde's
# saturable absorption (875 mg gives a dose-normalised AUC 14% below 500 mg)
# is not in this model, whose absorption is linear.
#
# An UNFITTED check in obese adults: Mellon G et al., J Antimicrob Chemother
# 2020;75:3611-3618 (PMID 32888018, read on the PDF and supplement Shafer
# supplied 2026-12-01): 27 obese adults (median 109.3 kg, BMI 40.6, 51.7
# years, 23 women) given co-amoxiclav intravenously and then orally; two
# compartments, CL 14.6 L/h, V1 9.0 L, Q 4.2 L/h, V2 6.4 L, F 0.797 (Table
# 2), so CL/F 18.3 L/h and Vss/F 19.3 L.  For their median woman (164.1 cm
# from the BMI) this model gives an effective CL/F (CL/F over the relative F
# 0.92) of 21.5 L/h and V/F 22.1 L with the switch on, 17% and 14% above
# Mellon, and 26.9 L/h with it off, 47% above: the fat-free-mass reading of
# ABW is the closer one in the very obese.  Mellon is not a candidate model:
# its oral input is a Savic transit with about 0.6 compartments
# (Mtt 1.0 h x Ktr 1.6 /h - 1), which the transit-chain engine (an integer
# n) does not carry, and its absorption rate falls as weight^-3.1.  Its
# absolute clearance does give the scale of an intravenous route, which no
# US product has.
#
# PREGNANCY: unchanged (Muller 2008, 2008, 2009: intravenous clearance in
# pregnancy 19.7-22.8 L/h, "similar to values in nonpregnant individuals").
# THRESHOLD: R/antibioticThresholds.R (S. pneumoniae, EUCAST oral 1 mg/L
# free); no band (R/antibioticMbc.R).  DOSE BASIS: mg of amoxicillin, as the
# trihydrate products are labelled.
#
# Reference: https://doi.org/10.1093/jac/dkaf144
# -----------------------------------------------------------------------------

AMOXICILLIN_DALLA_ROSA <- list(cl = 27.01, v = 23.57, abwRef = 66, ageRef = 35.7727,
                               clAge = -0.67, f1 = 0.49, tk01 = 1.1, tlag1 = 0.39,
                               ka2 = 0.98, bioObese = 0.92)

# The source's size descriptor: adjusted body weight on Devine's ideal weight,
# or the weight itself where that adult construct has no meaning
amoxicillinSizeWeight <- function(weight, height, age, sex)
{
  if (age < 18 || idealBodyWeightDevine(height, sex) <= 0) return(weight)
  adjustedBodyWeight(weight, height, sex)
}

#' Amoxicillin (Dalla Rosa 2025)
#'
#' Oral amoxicillin: one compartment scaled by adjusted body weight, age on
#' clearance, parallel zero- and first-order absorption.  See the header of
#' \code{R/drugs_amoxicillin.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
amoxicillin <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- AMOXICILLIN_DALLA_ROSA
  w <- if (isTRUE(adjustToFFM))
    pkSizeFactors(weight, height, age, sex, adjustToFFM)$pkWeight else weight
  abw <- amoxicillinSizeWeight(w, height, age, sex)
  obese <- isTRUE(weight / (height / 100)^2 >= 30)
  ageTerm <- (max(age, ADULT_AGE_TERM_FLOOR) / p$ageRef)^p$clAge
  default <- list(
    v1 = p$v * abw / p$abwRef, v2 = 1, v3 = 1,
    cl1 = p$cl * abw / p$abwRef * ageTerm / 60, cl2 = 0, cl3 = 0,
    ka_PO = p$ka2 / 60,
    bioavailability_PO = if (obese) p$bioObese else 1,
    tlag_PO = (p$tlag1 + p$tk01) * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Dalla Rosa 2025 (50 adults 24-50 years, oral): one compartment, CL/F 27.01 L/h x ",
    "(ABW/66) x (age/35.8)^-0.67, V/F 23.57 L x (ABW/66) (", signif(abw, 3), " kg); ",
    "49% of each dose zero-order over 1.1 h after 0.39 h, 51% first order at 0.98 /h ",
    "after 1.49 h", if (obese) "; relative F 0.92 (BMI 30 or more)" else "",
    ". Total amoxicillin. https://doi.org/10.1093/jac/dkaf144")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       zeroOrderPO = list(duration = p$tk01 * 60, into = "central", fraction = p$f1,
                          lag = p$tlag1 * 60),
       reference = reference)
}
