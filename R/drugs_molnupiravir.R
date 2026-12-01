# -----------------------------------------------------------------------------
# Molnupiravir, oral (Lagevrio), plotted as NHC: Bihorel 2023
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of molnupiravir as dosed, concentrations in ng/mL of NHC (beta-D-N4-
# hydroxycytidine) in plasma (the CSV's Concentration.Units "ng").
# Concentration only.  Drafted by Claude Code, 2026-12-01, at the request of
# Steven L. Shafer (the antivirals of docs/library-expansion/plan.csv, row
# molnupiravir).  Every number below was read on the PDF (Table 2 in the text
# layer, checked against the card's reading of the page image, which agrees;
# Table 1 for the cohort).
#
# Molnupiravir is a 5'-isobutyrate prodrug hydrolysed during or after
# absorption; the parent is not detectable in plasma, and NHC is what
# circulates (label section 12.3).  NHC is taken up by cells and phosphorylated
# to the active NHC triphosphate, which is not modelled.
#
# SOURCE
# ======
# Bihorel S, Cao Y, Chawla A, et al.  Population pharmacokinetics of
# molnupiravir in adults with COVID-19: lack of clinically important exposure
# variation across individuals.  CPT Pharmacometrics Syst Pharmacol
# 2023;12:1859-1871 (PMID 37798914, doi 10.1002/psp4.13031).  1207 adults,
# 100 healthy and 1107 with COVID-19 (MOVe-IN, MOVe-OUT, MK-4482-006), 4202
# NHC concentrations, LC-MS/MS; doses 50 to 1600 mg; NONMEM 7.3.  Table 1: 624
# men and 583 women, median 46 years (18-91), 85 kg (36.1-172), BMI 30.4.  The
# model is MOLAR: doses and concentrations were converted with molecular
# weights 329.31 (molnupiravir) and 259.2 (NHC).  Table 2, the final (stage 3)
# model, all apparent (F1 fixed to 1):
#
#     two compartments, linear elimination
#     CL/F  70.6 L/h x (WT/80)^0.412
#     Vc/F  63.9 L x (BMI/28)^0.997 x (1 - 0.330 in women)
#     Q/F   2.99 L/h;  Vp/F 68.3 L
#     ka    0.797 /h, after a chain of NN = 7.84 transit compartments with a
#           mean absorption transit time MTT 0.435 h (x 5.22 after a
#           high-fat meal; x 0.384 for the oral solution)
#
# The stage-3 absorption is "a mathematical approximation of a series of
# transit compartments" (Figure 1a): Savic's, whose input to the depot is a
# gamma density of shape NN + 1 = 8.84 and mean MTT.
#
# THE TRANSIT CHAIN.  No integer chain carries a shape of 8.84.  It is
# carried, as abacavir's is (R/drugs_abacavir.R), as an Erlang of shape 9 with
# the same mean: 9 compartments emptied at 9/MTT, then the depot at ka
# (transitChain n = 10, solved exactly by advanceTransitChain()).  Against an
# independent integration of the shape-8.84 input after one 800 mg dose
# (test-drugs-molnupiravir.R), the largest difference on the curve is 0.1%
# of the peak, and the peak agrees to 0.02%.
#
# What is applied.  A capsule, fasted or with a standard meal (MTT 0.435 h);
# the label gives Lagevrio with or without food, and a high-fat meal, which
# lengthens the transit, lowers the peak by about a third without changing
# the AUC (label: "35% reduction in Cmax, no effect on AUC").  A mg of
# molnupiravir is 259.2/329.31 = 0.787 mg of NHC (bioavailability_PO, the
# molar conversion: F1 is 1 on the molar scale).
#
# BODY SIZE.  The source's weight term on CL/F and BMI term on Vc/F are its
# own size covariates, read at the fat-free-mass equivalent weight
# (pkSizeFactors()$pkWeight, and the BMI from it) when the switch is on and at
# total weight when it is off; the sex term on Vc/F is the source's own.  Q/F
# and Vp/F carry no size term (the authors say this is why the model is not
# for children), so they take the fat-free-mass factors anchored at the
# cohort (624 men and 583 women, 85 kg, 46 years, BMI 30.4; AGENTS.md, *Every
# parameter is scaled*).  Age, race, renal and hepatic function were tested
# and had no clinically important effect.
#
# CHECKS (pinned in tests/testthat/test-drugs-molnupiravir.R)
#   * Lagevrio EUA fact sheet (revised 6/2024), section 12.3, Table 2, 800 mg
#     every 12 hours, patients, from the population analysis: NHC AUC0-12h
#     8260 ng.h/mL (geometric mean), Cmax 2330 ng/mL; apparent clearance 76.9
#     L/h.  At 80 kg this model's AUC is 800 x 0.787 / 70.6 = 8.92 ug.h/mL.
#   * Bihorel's reference man (78 kg, BMI 28, 800 mg q12h): a peak of about
#     11,400 nmol/L (2950 ng/mL) about 1.5 h after the dose; half-lives 0.6
#     and 16.5 h.
#
# PREGNANCY.  Unknown: no pharmacokinetics in pregnancy have been published;
# the fact sheet does not recommend it in pregnancy (embryo-fetal toxicity).
#
# NOT APPROVED.  Lagevrio is authorised in the United States under an
# Emergency Use Authorization (12/2021, revised 6/2024), not approved; its
# fact sheet is in papers/labels.
#
# References
# ----------
# Bihorel S et al., CPT Pharmacometrics Syst Pharmacol 2023;12:1859-1871.
#   https://doi.org/10.1002/psp4.13031
# LAGEVRIO (molnupiravir) capsules, Fact Sheet for Healthcare Providers,
#   Emergency Use Authorization, Merck Sharp & Dohme, revised 6/2024.
# -----------------------------------------------------------------------------
MOLNUPIRAVIR_BIHOREL <- list(
  cl = 70.6, clWeightRef = 80, clWeightPower = 0.412,    # L/h, kg
  vc = 63.9, vcBmiRef = 28, vcBmiPower = 0.997, vcFemale = -0.330,
  q = 2.99, vp = 68.3,                                   # L/h, L
  ka = 0.797, mtt = 0.435, nn = 7.84,                    # /h, h
  mwRatio = 259.2 / 329.31                               # NHC over molnupiravir
)
MOLNUPIRAVIR_SHAPE <- 9L     # Erlang shape standing for the source's NN + 1 = 8.84
MOLNUPIRAVIR_COHORT <- list(weight = 85, age = 46, men = 624, women = 583, bmi = 30.4)

#' Molnupiravir, oral (Bihorel 2023), plotted as NHC
#'
#' Two compartments, apparent oral parameters, absorbed through a transit
#' chain; see the header of \code{R/drugs_molnupiravir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
molnupiravir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- MOLNUPIRAVIR_BIHOREL
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, MOLNUPIRAVIR_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  bmi <- pkW / (height / 100)^2
  female <- identical(tolower(as.character(sex)), "female")

  cl <- p$cl * (pkW / p$clWeightRef)^p$clWeightPower                         # L/h
  vc <- p$vc * (bmi / p$vcBmiRef)^p$vcBmiPower * (1 + if (female) p$vcFemale else 0)
  default <- list(
    v1  = vc,
    v2  = p$vp * size$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = p$q * size$clearance / 60,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = p$mwRatio,   # mg of NHC per mg of molnupiravir; F1 = 1
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Bihorel S et al., CPT Pharmacometrics Syst Pharmacol 2023;12:1859-1871 ",
    "(1207 adults, 1107 with COVID-19): NHC in two compartments, CL/F 70.6 L/h x ",
    "(WT/80)^0.412, Vc/F 63.9 L x (BMI/28)^0.997, 33% smaller in women, Q/F 2.99 ",
    "L/h, Vp/F 68.3 L, ka 0.797 /h after 7.84 transit compartments in 0.435 h ",
    "(carried as 9), capsule fasted; molar, 259.2/329.31 mg NHC per mg ",
    "molnupiravir. https://doi.org/10.1002/psp4.13031")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    # 9 transit compartments at 9/MTT, then the depot at ka_PO
    transitChain = list(n = MOLNUPIRAVIR_SHAPE + 1L,
                        ktr = MOLNUPIRAVIR_SHAPE / (p$mtt * 60), kMetabolic = 0),
    reference = reference
  )
}
