# -----------------------------------------------------------------------------
# Oseltamivir, oral (Tamiflu), forming oseltamivir carboxylate: Kamal 2013
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of oseltamivir as labelled (each capsule's strength is oseltamivir, given
# as the phosphate), concentrations in ng/mL of oseltamivir and of oseltamivir
# carboxylate (OC) in plasma (the CSV's Concentration.Units "ng").
# Concentration only.  Drafted by Claude Code, 2026-12-01, at the request of
# Steven L. Shafer (the antivirals of docs/library-expansion/plan.csv, row
# oseltamivir: "Prodrug; oseltamivir carboxylate is the active moiety").  Every
# number below was read on the PDF (Methods; Table 2, checked against the
# card's reading of the page image).
#
# SOURCE
# ======
# Kamal MA, Van Wart SA, Rayner CR, et al.  Population pharmacokinetics of
# oseltamivir: pediatrics through geriatrics.  Antimicrob Agents Chemother
# 2013;57:3470-3477 (PMID 23669384, doi 10.1128/AAC.02438-12).  13 Roche
# studies: 390 subjects (241 male, 149 female), healthy, inoculated or with
# influenza, 1 to 78 years (median 21), 8 to 115 kg (median 64.5), creatinine
# clearance 13.9-178 (median 95.1) mL/min/1.73 m2; 3881 oseltamivir and 4402
# OC concentrations, HPLC/MS/MS; NONMEM 7.1.2.  Table 2, all apparent (oral
# only; the OC terms also conditioned on the fraction converted):
#
#     oseltamivir: ka 0.775 /h; two compartments
#         CLp/F 519 L/h x (WT/70)^0.838, all of it forming OC
#         Vcp/F 421 L;  CLd/F 120 L/h;  Vp/F 2800 L
#     OC: one compartment
#         CLm/F 20.7 L/h x (WT/70)^0.560 x (CLCR/95)^0.487
#         Vcm/F 238 L x (WT/70)^0.830 - 2.25 x (age - 21)   (an additive term)
#
# The model was fitted in mass: nothing in the Methods converts doses or
# concentrations to moles, so a mg of oseltamivir cleared becomes a mg of OC
# (mwRatio 1), and the ratio of molecular weights sits inside CLm/F and Vcm/F
# with the fraction converted.
#
# CLCR (Methods): from 18 years, Cockcroft-Gault with ideal body weight
# (Devine, idealBodyWeightDevine(), Pai and Paloucek's reference 15) in place
# of weight when weight exceeds it, normalised to 1.73 m2 (BSA by Mosteller:
# the paper does not name its formula), the serum creatinine floored at 0.7
# mg/dL; from 1 to 17 years, the revised (bedside) Schwartz 0.413 x height /
# SCr on the child's own creatinine, floored at 0.2.  The Patient Profile's
# serum creatinine, or the assumed normal value for age and sex when blank.
#
# AGE.  The source studied 1 to 78 years.  The age term is held within that
# range (AGENTS.md, Age terms), and neonates and infants under 1 year, whom the
# label doses from 2 weeks, are an extrapolation: Kamal had none.  The
# additive age term can make Vcm/F zero or negative for a small elderly
# patient (at 78 years below about 33 kg), so Vcm/F is held at no less than a
# quarter of its weight term (a 70 kg 78-year-old keeps 46% of it).
# [decision] for Shafer: that floor is Claude's choice, made only to keep
# every legal patient finite (AGENTS.md, No infinity); no patient the source
# studied reaches it.
#
# BODY SIZE.  The weight terms on CLp/F, CLm/F and Vcm/F are the source's own
# size covariates (estimated exponents, centred on 70 kg), read at the
# fat-free-mass equivalent weight when the switch is on (pkSizeFactors()$
# pkWeight) and at total weight when it is off.  Vcp/F, CLd/F and Vp/F carry
# none, so they take the fat-free-mass factors.  BODY SIZE ANCHOR: they are
# anchored at the reference man, not at the cohort, because the cohort is
# children and adults together (1 to 78 years, median 21) with no height,
# BMI or BSA printed; the source centred its own weights on 70 kg.
#
# CHECKS (pinned in tests/testthat/test-drugs-oseltamivir.R)
#   * Tamiflu label (revised 8/2019), section 12.3: 75 mg twice daily, OC
#     Cmax 348 ng/mL and AUC0-12 2719 ng.h/mL (Table 6, n = 20 healthy);
#     the population-simulated median AUC48 11224 ng.h/mL (2806 over 12 h)
#     at a creatinine clearance of 90-140 mL/min (Table 7).  Kamal's typical
#     patient (70 kg, 21 years, CLCR 95) has an AUC0-12 of 75/20.7 = 3620,
#     33% above Table 6; at CLCR 120 it is 3230, 15% above Table 7.  The
#     label also says that at least 75% of a dose reaches the circulation as
#     OC and that OC's renal clearance is 18.8 L/h, which together allow a
#     CLm/F up to about 25 L/h; Kamal's 20.7 is within that.
#   * Label: oseltamivir half-life 1 to 3 hours, OC 6 to 10 hours.
#
# PREGNANCY.  Unquantified: Pillai 2015 (Br J Clin Pharmacol 80:1042,
# abstract) and Beigi 2011 (Am J Obstet Gynecol 204:S84, abstract) found OC's
# CL/F about 45% higher and its exposure about 30% lower in pregnancy; the
# full texts are needed (data-raw/pregnancyRegistry.R).
#
# References
# ----------
# Kamal MA et al., Antimicrob Agents Chemother 2013;57:3470-3477.
#   https://doi.org/10.1128/AAC.02438-12
# TAMIFLU (oseltamivir phosphate) capsules and oral suspension, US
#   prescribing information, Genentech, NDA 021087 and 021246.
# -----------------------------------------------------------------------------
OSELTAMIVIR_KAMAL <- list(
  ka = 0.775,                                        # /h
  clp = 519, clpWt = 0.838, vcp = 421, cld = 120, vp = 2800,
  clm = 20.7, clmWt = 0.560, clmCrcl = 0.487, crclRef = 95,
  vcm = 238, vcmWt = 0.830, vcmAgeSlope = -2.25, ageRef = 21,
  ageMin = 1, ageMax = 78, vcmFloorShare = 0.25,
  weightRef = 70,
  scrFloorAdult = 0.7, scrFloorChild = 0.2
)

# Kamal's creatinine clearance, mL/min/1.73 m2
oseltamivirCrcl <- function(weight, height, age, sex, creatinine)
{
  p <- OSELTAMIVIR_KAMAL
  if (age < 18) {
    scr <- max(patientCreatinine(creatinine, age, sex), p$scrFloorChild)
    return(egfrBedsideSchwartz(height, scr))
  }
  scr <- max(adultEquivalentCreatinine(creatinine, age, sex), p$scrFloorAdult)
  w <- min(weight, max(idealBodyWeightDevine(height, sex), 1))
  creatinineClearanceCG(w, age, sex, scr) * 1.73 / bsaMosteller(weight, height)
}

#' Oseltamivir, oral (Kamal 2013)
#'
#' Two compartments, apparent oral parameters, all of its clearance forming
#' oseltamivir carboxylate; see the header of \code{R/drugs_oseltamivir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
oseltamivir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- OSELTAMIVIR_KAMAL
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  v1 <- p$vcp * size$volume
  cl1 <- p$clp * (pkW / p$weightRef)^p$clpWt / 60
  default <- list(
    v1  = v1,
    v2  = p$vp * size$volume,
    v3  = 1,
    cl1 = cl1,
    cl2 = p$cld * size$clearance / 60,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = 1,     # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Kamal MA et al., Antimicrob Agents Chemother 2013;57:3470-3477 (390 subjects, ",
    "1-78 years): oseltamivir two compartments, CLp/F 519 L/h x (WT/70)^0.838, ",
    "Vcp/F 421 L, CLd/F 120 L/h, Vp/F 2800 L, ka 0.775 /h, all of CLp forming ",
    "oseltamivir carboxylate (one compartment, CLm/F 20.7 L/h x (WT/70)^0.560 x ",
    "(CLCR/95)^0.487, Vcm/F 238 L x (WT/70)^0.830 - 2.25 x (age - 21)). ",
    "https://doi.org/10.1128/AAC.02438-12")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    metabolite = list(
      name              = "oseltamivirCarboxylate",
      kFormation        = cl1 / v1,     # all of CLp/F forms OC
      firstPassFraction = 0,
      mwRatio           = 1             # fitted in mass
    )
  )
}

#' Oseltamivir carboxylate, the active metabolite of oseltamivir (Kamal 2013)
#'
#' One compartment, weight and creatinine clearance on clearance, weight and
#' age on volume; formed by \code{oseltamivir()}.  See the header of
#' \code{R/drugs_oseltamivir.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed
#'   normal value for the patient's age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
oseltamivirCarboxylate <- function(weight, height, age, sex, adjustToFFM = TRUE,
                                   creatinine = NULL)
{
  p <- OSELTAMIVIR_KAMAL
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  crcl <- oseltamivirCrcl(pkW, height, age, sex, creatinine)
  clm <- p$clm * (pkW / p$weightRef)^p$clmWt * (crcl / p$crclRef)^p$clmCrcl
  ageHeld <- min(max(age, p$ageMin), p$ageMax)
  weightTerm <- p$vcm * (pkW / p$weightRef)^p$vcmWt
  vcm <- max(weightTerm + p$vcmAgeSlope * (ageHeld - p$ageRef),
             p$vcmFloorShare * weightTerm)
  default <- list(
    v1  = vcm,
    v2  = 1,
    v3  = 1,
    cl1 = clm / 60,
    cl2 = 0,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Kamal MA et al., Antimicrob Agents Chemother 2013 (oseltamivir carboxylate ",
      "formed from oseltamivir: one compartment, CLm/F 20.7 L/h x (WT/70)^0.560 x ",
      "(CLCR/95)^0.487, CLCR ", sprintf("%.0f", crcl), " mL/min/1.73 m2 here",
      if (is.null(creatinine)) " from an assumed normal serum creatinine" else "",
      " (Cockcroft-Gault on ideal weight per 1.73 m2 from 18 years, bedside ",
      "Schwartz below); Vcm/F 238 L x (WT/70)^0.830 - 2.25 x (age - 21), age held ",
      "within the 1-78 years studied). https://doi.org/10.1128/AAC.02438-12")
  )
}
