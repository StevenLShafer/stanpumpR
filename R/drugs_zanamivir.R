# -----------------------------------------------------------------------------
# Zanamivir, intravenous: Zuo 2020
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (ug/mL) of zanamivir in serum.  Concentration
# only.  Drafted by Claude Code, 2026-12-01, at the request of Steven L.
# Shafer (the antivirals of docs/library-expansion/plan.csv, row zanamivir).
# Every number below was read on the PDF (Table 2 and the Results' text on
# printed page 162; the Methods on page 161).
#
# SOURCE
# ======
# Zuo P, Collins J, Okour M, et al.  Population pharmacokinetic/
# pharmacodynamic analysis of intravenous zanamivir in healthy adults and
# hospitalized adult and pediatric subjects with influenza.  Clin Transl Sci
# 2020;13:157-168 (PMID 31664778, doi 10.1111/cts.12697).  Eight GSK studies:
# 125 healthy adults and 533 hospitalised adults and children with influenza
# (58 under 18 years), 7.1 to 188 kg, 5273 serum samples by LC-MS/MS; single
# intravenous doses of 100 to 1200 mg and 300 or 600 mg twice daily; NONMEM
# 7.2, a full covariate model.  Table 2, the final model:
#
#     two compartments
#     CL  6.82 L/h x FLU x f(CrCL),  FLU 0.756 with influenza
#         f = 1 above 97 mL/min, 1 + (CrCL - 97) x 0.00929 below it
#     V1  12.3 L x (WT/70)^0.711;  V2 6.52 L x (WT/70)^0.711
#     Q   4.82 L/h x (WT/70)^0.658
#
# The text gives the slope as 0.00923, the full model's value; Table 2's
# final model gives 0.00929, which is used.  The study effect on V1 and V2
# (one healthy-volunteer study) is held at the reference; RRT and ECMO were
# dropped from the model.
#
# CRCL (Methods).  Cockcroft-Gault from 13 years, on total weight (the
# paper names no other) and on the patient's own creatinine
# (patientCreatinine()): the source applied it to its adolescents' measured
# values, so a 13-17-year-old's creatinine is not put on the adult scale;
# under 13, Schwartz 1987 (the paper's reference 15: k 0.45 under 1 year,
# 0.55 from 1, egfrSchwartz()), also on the child's own creatinine.  The Patient Profile's serum creatinine, or the
# assumed normal value for age and sex when blank.
# [decision] for Shafer: Schwartz gives mL/min per 1.73 m2 and Cockcroft-
# Gault mL/min, and the paper does not say whether the children's value was
# de-indexed.  It is de-indexed here (x Mosteller BSA / 1.73), so that a
# child's clearance falls with size, as the abstract says the model found
# ("a decreased zanamivir clearance in pediatric ... subjects"); indexed, a
# 10 kg child with normal kidneys would clear the drug as fast as an adult.
#
# INFLUENZA.  The factor 0.756 is applied to every patient: intravenous
# zanamivir is given only for influenza, so the source's healthy reference
# is not a patient the drug is given to (as a drug given for pulmonary
# hypertension alone does not read that field).  The Patient Profile's
# Infection is not read.  [decision] for Shafer.
#
# BODY SIZE.  The weight terms on V1, V2 and Q are the source's own,
# estimated, read at the fat-free-mass equivalent weight when the switch is
# on (pkSizeFactors()$pkWeight) and at total weight when it is off.
# Clearance carries no size term of its own: it follows the creatinine
# clearance, which has weight inside it, so it takes no fat-free-mass factor
# (AGENTS.md, Body size scaling).  The creatinine clearance is read at the
# same weight as the volumes.
#
# CHECKS (pinned in tests/testthat/test-drugs-zanamivir.R).  The source's own
# numbers: CL 5.16 L/h for an infected 70 kg patient with normal kidneys,
# Vss 18.8 L, and a half-life of 3.2 h with normal renal function (the
# median of the individual estimates, Results).
#
# PREGNANCY.  Unknown (data-raw/pregnancyRegistry.R, the zanamivir row).
#
# References
# ----------
# Zuo P et al., Clin Transl Sci 2020;13:157-168.
#   https://doi.org/10.1111/cts.12697
# Schwartz GJ, Brion LP, Spitzer A.  Pediatr Clin North Am 1987;34:571-590.
# -----------------------------------------------------------------------------
ZANAMIVIR_ZUO <- list(
  cl = 6.82, v1 = 12.3, q = 4.82, v2 = 6.52,      # L/h, L
  flu = 0.756,
  crclBreak = 97, crclSlope = 0.00929,            # mL/min, per mL/min
  weightRef = 70, vWt = 0.711, qWt = 0.658,
  childAge = 13                                   # Schwartz below, Cockcroft-Gault from
)

# Zuo's creatinine clearance, mL/min
zanamivirCrcl <- function(weight, height, age, sex, creatinine)
{
  if (age < ZANAMIVIR_ZUO$childAge) {
    scr <- patientCreatinine(creatinine, age, sex)
    return(egfrSchwartz(height, age, scr) * bsaMosteller(weight, height) / 1.73)
  }
  creatinineClearanceCG(weight, age, sex, patientCreatinine(creatinine, age, sex))
}

#' Zanamivir, intravenous (Zuo 2020)
#'
#' Two compartments, clearance by creatinine clearance, in a patient with
#' influenza; see the header of \code{R/drugs_zanamivir.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed
#'   normal value for the patient's age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
zanamivir <- function(weight, height, age, sex, adjustToFFM = TRUE, creatinine = NULL)
{
  p <- ZANAMIVIR_ZUO
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  crcl <- max(zanamivirCrcl(pkW, height, age, sex, creatinine), 0)
  renal <- if (crcl >= p$crclBreak) 1 else 1 + (crcl - p$crclBreak) * p$crclSlope
  wV <- (pkW / p$weightRef)^p$vWt
  default <- list(
    v1  = p$v1 * wV,
    v2  = p$v2 * wV,
    v3  = 1,
    cl1 = p$cl * p$flu * renal / 60,
    cl2 = p$q * (pkW / p$weightRef)^p$qWt / 60,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Zuo P et al., Clin Transl Sci 2020;13:157-168 (658 healthy adults and ",
    "hospitalised adults and children): two compartments, CL 6.82 L/h x 0.756 ",
    "(influenza) x (1 + (CrCL - 97) x 0.00929 below 97 mL/min), CrCL ",
    sprintf("%.0f", crcl), " mL/min here",
    if (is.null(creatinine)) " from an assumed normal serum creatinine" else "",
    " (Cockcroft-Gault from 13 years, Schwartz per BSA below); V1 12.3 L and ",
    "V2 6.52 L x (WT/70)^0.711, Q 4.82 L/h x (WT/70)^0.658. ",
    "https://doi.org/10.1111/cts.12697")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic serum range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
