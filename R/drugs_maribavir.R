# -----------------------------------------------------------------------------
# Maribavir, oral (Livtencity): Sun 2025
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (ug/mL) of maribavir in plasma.  Concentration
# only.  Drafted by Claude Code, 2026-12-01, at the request of Steven L.
# Shafer (the antivirals of docs/library-expansion/plan.csv, row maribavir).
# Read on the PDF (Table 2 and its note, read on the page image; Table 3).
#
# SOURCE
# ======
# Sun K, Jomphe C, Gosselin NH, et al.  Population pharmacokinetics and
# exposure-response relationships of maribavir in transplant recipients with
# first episode or refractory cytomegalovirus.  CPT Pharmacometrics Syst
# Pharmacol 2025;14:1346-1358 (PMID 40614126, doi 10.1002/psp4.70054).  7431
# concentrations from 930 people: 206 healthy volunteers and 724 transplant
# recipients with CMV; 36.1 to 141 kg (mean 74.2), one under 18 years; NONMEM
# 7.5.1.  Table 2, all apparent (oral only):
#
#     two compartments, first-order absorption after a lag
#     CL/F 3.94 L/h x (WT/70)^0.301 x 0.678 in CMV patients
#          (x 0.709 with a strong CYP3A4 inhibitor, x 2.27 with an inducer)
#     Vc/F 17.8 L x (WT/70)^0.536;  Q/F 1.24 L/h x (WT/70)^0.301
#     Vp/F 7.10 L x (WT/70)^0.536
#     ka   0.697 /h x (DOSE/800)^-1.02 (x 0.457 with a PPI);  lag 0.212 h
#     F    1 (x 0.905 with a PPI)
#
# CMV.  The factor 0.678 is applied to every patient: maribavir is given only
# to transplant recipients with CMV, whom the factor describes; the source's
# reference is the healthy volunteers.  [decision] for Shafer, as for IV
# zanamivir's influenza factor.
#
# NOT APPLIED.  Strong CYP3A4 inhibitors and inducers, and proton-pump
# inhibitors: stanpumpR models no drug interactions here, so the curve is a
# patient on none.  The label says to avoid strong inducers other than a few
# anticonvulsants, with whose use the dose is raised.
#
# DOSE SIZE.  ka depends on the size of each dose, so the model takes `dose`
# (mg) and declares doseDependent: simCpCe() runs each dose size as its own
# linear system (doseSizePK(), R/getDrugPK.R).  With no dose the reference is
# 400 mg, the label's dose.  The dose is held to 50 to 1600 mg, the single
# doses studied (Introduction; label section 12.3).
#
# BODY SIZE.  The weight terms are the source's own, on every volume and
# clearance, read at the fat-free-mass equivalent weight when the switch is
# on (pkSizeFactors()$pkWeight) and at total weight when it is off.
#
# CHECKS (pinned in tests/testthat/test-drugs-maribavir.R).  Table 3, 400 mg
# twice daily at steady state with no co-medication: AUCss geometric mean 142
# ug.h/mL in transplant recipients with CMV (97.0 in healthy volunteers), Cmax
# 20.1 ug/mL; the Livtencity label's Table 6 prints the same numbers.  A 70 kg
# patient here has 400 / (3.94 x 0.678) = 150 ug.h/mL.
#
# PREGNANCY.  Unknown (data-raw/pregnancyRegistry.R, the maribavir row).
#
# References
# ----------
# Sun K et al., CPT Pharmacometrics Syst Pharmacol 2025;14:1346-1358.
#   https://doi.org/10.1002/psp4.70054
# LIVTENCITY (maribavir) tablets, US prescribing information, Takeda,
#   NDA 215596.
# -----------------------------------------------------------------------------
MARIBAVIR_SUN <- list(
  cl = 3.94, vc = 17.8, q = 1.24, vp = 7.10,      # L/h, L
  cmv = 0.678,
  ka = 0.697, kaDoseRef = 800, kaDose = -1.02,    # /h, mg
  lag = 0.212,                                     # h
  weightRef = 70, clWt = 0.301, vWt = 0.536,
  doseRef = 400, doseRange = c(50, 1600)           # mg
)

#' Maribavir, oral (Sun 2025)
#'
#' Two compartments after a lagged first-order absorption whose rate depends
#' on the size of the dose; see the header of \code{R/drugs_maribavir.R}.
#'
#' @inheritParams cefazolin
#' @param dose the size of one oral dose, mg (NULL: 400 mg)
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
maribavir <- function(weight, height, age, sex, adjustToFFM = TRUE, dose = NULL)
{
  p <- MARIBAVIR_SUN
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  d <- if (is.null(dose)) p$doseRef else dose
  d <- min(max(d, p$doseRange[1]), p$doseRange[2])
  wCl <- (pkW / p$weightRef)^p$clWt
  wV <- (pkW / p$weightRef)^p$vWt

  default <- list(
    v1  = p$vc * wV,
    v2  = p$vp * wV,
    v3  = 1,
    cl1 = p$cl * wCl * p$cmv / 60,
    cl2 = p$q * wCl / 60,
    cl3 = 0,
    ka_PO = p$ka * (d / p$kaDoseRef)^p$kaDose / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = p$lag * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    doseDependent = TRUE,
    reference = paste0(
      "Sun K et al., CPT Pharmacometrics Syst Pharmacol 2025;14:1346-1358 (930 healthy ",
      "volunteers and transplant recipients with CMV): two compartments, CL/F 3.94 L/h ",
      "x (WT/70)^0.301 x 0.678 (CMV), Vc/F 17.8 L x (WT/70)^0.536, Q/F 1.24 L/h x ",
      "(WT/70)^0.301, Vp/F 7.10 L x (WT/70)^0.536, ka 0.697 /h x (dose/800)^-1.02 (each dose size its own system, the dose ",
      "held to 50-1600 mg), lag 0.212 h; no CYP3A4 inhibitor or inducer, no proton-pump ",
      "inhibitor. https://doi.org/10.1002/psp4.70054")
  )
}
