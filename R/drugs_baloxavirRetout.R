# -----------------------------------------------------------------------------
# Baloxavir, oral (Xofluza): Retout 2026, children and adults (the children's
# candidate of the baloxavir group, R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of baloxavir marboxil as dosed, concentrations in ng/mL of baloxavir in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-12-01, at the
# request of Steven L. Shafer (docs/library-expansion/plan.csv, row
# baloxavir).  Read on the PDF (Table 1 and its footnote d).
#
# SOURCE
# ======
# Retout S, De Buck S, Gaudreault J, et al.  Population pharmacokinetic and
# exposure-efficacy analysis of baloxavir marboxil for influenza treatment and
# post-exposure prophylaxis in children.  Clin Pharmacol Ther 2026;119:1047-1056
# (PMID 41566882, doi 10.1002/cpt.70204).  Six studies, 1795 patients aged 1
# year and over (104 under 6 years, 141 aged 6 to under 12, 1550 aged 12 and
# over), 6399 concentrations; single oral doses (2 mg/kg under 20 kg, 40 mg,
# 80 mg from 80 kg); NONMEM 7.4, SAEM.  Table 1, footnote d:
#
#     two compartments, first-order absorption after a lag
#     CL/F 11.02 L/h x (BW/70)^0.467 x (1 - 0.504 x Asian)
#     Vc/F 735 L x (BW/70)^0.887 x (1 - 0.335 x Asian)
#     Q/F  2.12 L/h x (BW/70)^0.467 x (1 - 0.391 x Asian)
#     Vp/F 260 L x (BW/70)^0.887
#     ka   1.39 /h x (1 - 0.205 x female) x (age/37)^0.242;  lag 0.223 h
#
# Fixing the weight exponents at 0.75 and 1 worsened the fit significantly, so
# the estimated ones were kept; the half-life is therefore shorter in lighter
# patients.  No maturation term (no patient was under 1 year).
#
# AGE.  The age term on ka is held at 1 year below, the youngest patient
# studied (AGENTS.md, Age terms).
#
# RACE (R/race.R).  Any Asian category takes the source's Asian factors; not
# entered, or any other, is the non-Asian reference.
#
# BODY SIZE.  The weight terms are the source's own on every volume and
# clearance, read at the fat-free-mass equivalent weight when the switch is on
# and at total weight when it is off; nothing is anchored at the cohort.
#
# CHECKS (pinned in tests/testthat/test-drugs-baloxavir.R).  Against Retout's
# own Table 3 (Asian adolescents and adults under 80 kg given 40 mg, CAPSTONE-1,
# mean individual AUC 6350 ng.h/mL) and the Xofluza label's Table 7 (children 5
# to under 12 years, 2 mg/kg under 20 kg: AUC 5830 ng.h/mL; 40 mg from 20 kg:
# 4360).
#
# PREGNANCY.  Unknown (data-raw/pregnancyRegistry.R, the baloxavir row).
#
# References
# ----------
# Retout S et al., Clin Pharmacol Ther 2026;119:1047-1056.
#   https://doi.org/10.1002/cpt.70204
# -----------------------------------------------------------------------------
BALOXAVIR_RETOUT <- list(
  cl = 11.02, vc = 735, q = 2.12, vp = 260,       # L/h, L
  ka = 1.39, lag = 0.223,                          # /h, h
  weightRef = 70, clWt = 0.467, vWt = 0.887,
  asianCl = 0.504, asianVc = 0.335, asianQ = 0.391,
  femaleKa = 0.205, ageRef = 37, agePower = 0.242, ageMin = 1
)

#' Baloxavir, oral (Retout 2026), a candidate of the baloxavir group
#'
#' Two compartments after a lagged first-order absorption; see the header of
#' \code{R/drugs_baloxavirRetout.R}.
#'
#' @inheritParams baloxavirKoshimichi
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
baloxavirRetout <- function(weight, height, age, sex, adjustToFFM = TRUE,
                            race = RACE_DEFAULT)
{
  p <- BALOXAVIR_RETOUT
  race <- checkRace(race)
  asian <- raceIsAsian(race)
  female <- identical(tolower(as.character(sex)), "female")
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wCl <- (pkW / p$weightRef)^p$clWt
  wV <- (pkW / p$weightRef)^p$vWt
  a <- if (asian) 1 else 0

  default <- list(
    v1  = p$vc * wV * (1 - p$asianVc * a),
    v2  = p$vp * wV,
    v3  = 1,
    cl1 = p$cl * wCl * (1 - p$asianCl * a) / 60,
    cl2 = p$q * wCl * (1 - p$asianQ * a) / 60,
    cl3 = 0,
    ka_PO = p$ka * (1 - p$femaleKa * (if (female) 1 else 0)) *
      (max(age, p$ageMin) / p$ageRef)^p$agePower / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = p$lag * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Retout S et al., Clin Pharmacol Ther 2026;119:1047-1056 (1795 patients aged ",
    "1 year and over): baloxavir after baloxavir marboxil, two compartments, ",
    "CL/F 11.02 L/h x (BW/70)^0.467, Vc/F 735 L x (BW/70)^0.887, Q/F 2.12 L/h, ",
    "Vp/F 260 L, ",
    if (asian) "the Asian factors applied (Race field), " else "non-Asian (the Race field), ",
    "ka 1.39 /h x (1 - 0.205 if female) x (age/37)^0.242, lag 0.223 h. ",
    "https://doi.org/10.1002/cpt.70204")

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
