# -----------------------------------------------------------------------------
# Baloxavir, oral (Xofluza): Koshimichi 2020, adolescents and adults (the
# adolescents' and adults' candidate of the baloxavir group, R/modelSelection.R)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of baloxavir marboxil as dosed, concentrations in ng/mL of baloxavir
# (baloxavir acid, the active metabolite) in plasma.  Concentration only.
# Drafted by Claude Code, 2026-12-01, at the request of Steven L. Shafer (the
# antivirals of docs/library-expansion/plan.csv, row baloxavir).  Read on the
# PDF (Table 2 and its footnote; Table 1 for the cohort).
#
# Baloxavir marboxil is a prodrug almost completely converted to baloxavir
# (label section 12.3).  The model is of baloxavir after doses of the prodrug in
# mg, with every parameter apparent, so a dose is entered as labelled.
#
# SOURCE
# ======
# Koshimichi H, Retout S, Cosson V, et al.  Population pharmacokinetics and
# exposure-response relationships of baloxavir marboxil in influenza patients
# at high risk of complications.  Antimicrob Agents Chemother 2020;64:e00119-20
# (PMID 32312784, doi 10.1128/AAC.00119-20).  13 studies, 1827 healthy
# subjects and patients (664 at high risk), 12 to 85 years, 36.0 to 217.3 kg;
# single oral doses; NONMEM 7.3.  Table 2, the final model:
#
#     three compartments, first-order absorption after a lag
#     CL/F  10.8 L/h x (WT/67.7)^0.362 x 0.519 if Asian
#     Vc/F  565 L x (WT/67.7)^0.833 x 0.564 if Asian
#     Q1/F  12.4 L/h, Q2/F 1.43 L/h, each x (WT/67.7)^0.362
#     Vp1/F 141 L, Vp2/F 139 L, each x (WT/67.7)^0.833
#     ka    1.03 /h x 0.682 in women;  lag 0.345 h
#
# (Table 2 prints the unit of Ka as "liters/h"; its footnote gives "/h".)  Age,
# organ function, food and the risk factors were tested and not kept.
#
# RACE (R/race.R).  Any Asian category of the Patient Profile's Race takes the
# source's Asian factors on CL/F and Vc/F; not entered, or any other, is the
# non-Asian reference.  The authors note that the two factors are alike, so they
# may reflect bioavailability rather than clearance.
#
# BODY SIZE.  The weight terms are the source's own on every volume and
# clearance, read at the fat-free-mass equivalent weight when the switch is on
# (pkSizeFactors()$pkWeight) and at total weight when it is off; nothing is
# anchored at the cohort.  ka and the lag carry none.
#
# CHECKS (pinned in tests/testthat/test-drugs-baloxavir.R).  A 70 kg
# non-Asian man given 40 mg: AUC 40/CL/F = 3660 ng.h/mL, within 1% of Retout
# 2026's adult model (3630).  The Xofluza label's Table 5 (trial T0831, 40 mg,
# healthy adults and adolescents, mean) is 5520 ng.h/mL, a population whose race
# the label does not give; an Asian patient here is 7050.
#
# PREGNANCY.  Unknown (data-raw/pregnancyRegistry.R, the baloxavir row).
#
# References
# ----------
# Koshimichi H et al., Antimicrob Agents Chemother 2020;64:e00119-20.
#   https://doi.org/10.1128/AAC.00119-20
# -----------------------------------------------------------------------------
BALOXAVIR_KOSHIMICHI <- list(
  cl = 10.8, vc = 565, q1 = 12.4, vp1 = 141, q2 = 1.43, vp2 = 139,  # L/h, L
  ka = 1.03, lag = 0.345,                                          # /h, h
  weightRef = 67.7, clWt = 0.362, vWt = 0.833,
  asianCl = 0.519, asianVc = 0.564, femaleKa = 0.682
)

#' Baloxavir, oral (Koshimichi 2020), a candidate of the baloxavir group
#'
#' Three compartments after a lagged first-order absorption; see the header
#' of \code{R/drugs_baloxavirKoshimichi.R}.
#'
#' @inheritParams cefazolin
#' @param race the Patient Profile's race, one of \code{RACE_VALUES}: any Asian
#'   category takes the source's Asian factors; see \code{R/race.R}
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
baloxavirKoshimichi <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                race = RACE_DEFAULT)
{
  p <- BALOXAVIR_KOSHIMICHI
  race <- checkRace(race)
  asian <- raceIsAsian(race)
  female <- identical(tolower(as.character(sex)), "female")
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wCl <- (pkW / p$weightRef)^p$clWt
  wV <- (pkW / p$weightRef)^p$vWt

  default <- list(
    v1  = p$vc * wV * (if (asian) p$asianVc else 1),
    v2  = p$vp1 * wV,
    v3  = p$vp2 * wV,
    cl1 = p$cl * wCl * (if (asian) p$asianCl else 1) / 60,
    cl2 = p$q1 * wCl / 60,
    cl3 = p$q2 * wCl / 60,
    ka_PO = p$ka * (if (female) p$femaleKa else 1) / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = p$lag * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Koshimichi H et al., Antimicrob Agents Chemother 2020;64:e00119-20 (1827 ",
    "subjects, 12-85 years): baloxavir after baloxavir marboxil, three ",
    "compartments, CL/F 10.8 L/h x (WT/67.7)^0.362, Vc/F 565 L x (WT/67.7)^0.833, ",
    if (asian) "the Asian factors 0.519 on CL/F and 0.564 on Vc/F applied (Race field), "
    else "non-Asian (the Race field), ",
    "Q1/F 12.4, Q2/F 1.43 L/h, Vp1/F 141, Vp2/F 139 L, ka 1.03 /h (x 0.682 in ",
    "women), lag 0.345 h. https://doi.org/10.1128/AAC.00119-20")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
