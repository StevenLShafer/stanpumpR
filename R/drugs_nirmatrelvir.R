# -----------------------------------------------------------------------------
# Nirmatrelvir, oral, boosted by ritonavir, drawn for Paxlovid: Chan 2023
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of nirmatrelvir, concentrations in ng/mL of nirmatrelvir in plasma (the
# CSV's Concentration.Units "ng").  Concentration only.  Drafted by Claude
# Code, 2026-12-01, at the request of Steven L. Shafer (the antivirals of
# docs/library-expansion/plan.csv, row Paxlovid).  Every number below was
# read in the full text (the PDF; Table 3 and Table 4 on the page images).
#
# A COMPONENT OF PAXLOVID.  Nirmatrelvir is given only co-packaged with
# ritonavir (docs/library-expansion/combination-only.csv), so this model has
# no dose units of its own and no Category: a Paxlovid dose reaches it mg for
# mg (R/combination-products.R, COMBINATION_PRODUCTS$Paxlovid).  Ritonavir is
# not drawn (Steven L. Shafer, 2026-11-24: "paxlovid should only show
# nirmatrelvir, not ritonivir"): it is there to inhibit CYP3A4, and the
# source's disposition is the boosted one, every subject having taken
# ritonavir 100 mg with each dose.
#
# SOURCE
# ======
# Chan PLS, Singh RSP, Cox DS, Shi H, Damle B, Nicholas T.  Dosing
# recommendation of nirmatrelvir/ritonavir using an integrated population
# pharmacokinetic analysis.  CPT Pharmacometrics Syst Pharmacol
# 2023;12:1897-1910 (PMID 37803876, doi 10.1002/psp4.13039).  Eight Pfizer
# studies, seven phase I and EPIC-HR (phase II/III): 1237 adults (1087 with
# COVID-19, 150 healthy; 53.1% men), median 79.4 kg (42-158), 45 years
# (18-86), BSA-normalised creatinine clearance 119 mL/min/1.73 m2
# (15.8-318); 5149 plasma samples, LC-MS/MS, LLOQ 10 ng/mL; NONMEM 7.5.
# Doses 75 to 750 mg, as a suspension and as 100-mg and 150-mg tablets.
# Table 3, the final model (apparent, F1 fixed to 1 at 300 mg):
#
#     two compartments, first-order absorption and elimination
#     CL/F  9.09 L/h x (WT/70)^0.75 x (nCLCR/70.1)^1.05 below an nCLCR of
#           70.1 mL/min/1.73 m2 (1 above it) x (1 - 0.341) with COVID-19
#     V2/F  56.9 L x (WT/70) x (age/45)^-0.425
#     Q/F   1.28 L/h x (WT/70)^0.75
#     V3/F  12.8 L x (WT/70)
#     ka    0.873 /h
#     F1    (dose/300 mg)^-0.409 x (1 - 0.379) for the 150-mg tablet
#     carbamazepine +0.740 and itraconazole -0.308 on CL (not applied)
#
# What is applied.  The patient is one with COVID-19 taking the marketed
# 150-mg tablets, which is how Paxlovid is given and how the source's own
# simulations were made (Table 4, footnote b: "Nirmatrelvir 150-mg tablet
# b.i.d."; "simulated subjects with COVID-19").  Both effects are applied.
# The authors note (p1906) that the tablet's effect was estimated only in
# healthy volunteers given one dose, so the two partly offset each other:
# together they change the exposure by 0.621/0.659 = 0.94.  The weight terms
# are the source's own size covariate, read at the fat-free-mass equivalent
# weight when the switch is on (pkSizeFactors()$pkWeight) and at total weight
# when it is off; every parameter but ka carries one, so nothing is anchored
# at the cohort.  Age on V2/F is held at 18 years below, the youngest patient
# studied (AGENTS.md, Age terms); the label is for adults (section 8.4: the optimal dose in children has not
# been established); use from 12 years and 40 kg has been under a separate EUA.
#
# The dose term.  F1 = (dose/300)^-0.409 makes a smaller dose relatively
# better absorbed (150 mg: 1.33).  It is the power form of oralSaturation
# (R/routes.R), with the dose held within the 75 to 750 mg the source
# studied (doseRange), since a negative power grows without bound as the
# dose falls.  It acts on each dose in mg.
#
# The renal term.  nCLCR is "body surface area-normalized creatinine CL"; the
# paper does not name the equations (they are in Data S1, not read), so it is
# Cockcroft-Gault x 1.73/BSA with Mosteller's BSA, as stanpumpR computes it
# elsewhere (R/drugs_ceftazidime.R), from the Patient Profile's serum
# creatinine or the assumed normal value for age and sex when it is blank
# (adultEquivalentCreatinine()).  Above 70.1 the clearance does not depend on
# it, so a patient with normal renal function does not depend on the choice.
# Below the 15.8 studied the power is extrapolated.  The label halves the
# dose below an eGFR of 60 and gives 300 mg on day 1 and then 150 mg once
# daily below 30, dialysis included.
#
# CHECKS (pinned in tests/testthat/test-drugs-nirmatrelvir.R)
#   * Chan Table 4, adults with COVID-19 and normal renal function, 300 mg
#     b.i.d. with the 150-mg tablet: median trough 827 ng/mL after the first
#     dose and 1417 on day 5.  The typical patient here (70 kg, 45 years)
#     gives about 950 and 1510, within 15% of medians over a population.
#   * Paxlovid label (NDA 217188, revised 2/2026), section 12.3, Table 4,
#     the post hoc predictions for 1017 patients in EPIC-HR at 300 mg b.i.d.,
#     day 5, geometric means: Cmax 3.29 ug/mL, AUCtau 28.3 ug.h/mL, Cmin
#     1.40 ug/mL.  The typical patient here gives about 3.6, 31 and 1.5.
#   * The label's table of healthy subjects on the oral suspension: CL/F
#     8.99 L/h, against the model's 9.09 without COVID-19 or the tablet.
#
# PREGNANCY.  Unknown: no pharmacokinetics of nirmatrelvir in pregnancy have
# been published (label section 8.1; the registry row says what was found).
#
# References
# ----------
# Chan PLS et al., CPT Pharmacometrics Syst Pharmacol 2023;12:1897-1910.
#   https://doi.org/10.1002/psp4.13039
# PAXLOVID (nirmatrelvir tablets; ritonavir tablets), US prescribing
#   information, Pfizer, NDA 217188.
# -----------------------------------------------------------------------------
NIRMATRELVIR_CHAN <- list(
  cl = 9.09, v2 = 56.9, q = 1.28, v3 = 12.8, ka = 0.873,  # L/h, L, /h
  weightRef = 70,
  crclBreakpoint = 70.1, crclPower = 1.05,                # mL/min/1.73 m2
  covid = -0.341,                                         # on CL
  ageRef = 45, agePower = -0.425, ageFloor = 18,          # on V2
  tablet150 = -0.379,                                     # on F1
  doseRef = 300, dosePower = -0.409, doseRange = c(75, 750)  # mg
)

#' Nirmatrelvir with ritonavir, oral (Chan 2023), a component of Paxlovid
#'
#' Two compartments with first-order absorption, boosted by ritonavir; a
#' component of Paxlovid, see the header of \code{R/drugs_nirmatrelvir.R}.
#'
#' @inheritParams cefazolin
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed
#'   normal value for the patient's age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
nirmatrelvir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                         creatinine = NULL)
{
  p <- NIRMATRELVIR_CHAN
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  scr <- adultEquivalentCreatinine(creatinine, age, sex)
  ncrcl <- creatinineClearanceCG(pkW, age, sex, scr) * 1.73 / bsaMosteller(pkW, height)
  renal <- min(1, ncrcl / p$crclBreakpoint)^p$crclPower
  w <- pkW / p$weightRef

  cl <- p$cl * w^0.75 * renal * (1 + p$covid)                       # L/h
  v2 <- p$v2 * w * (max(age, p$ageFloor) / p$ageRef)^p$agePower
  default <- list(
    v1  = v2,
    v2  = p$v3 * w,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = p$q * w^0.75 / 60,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = 1 + p$tablet150,  # apparent parameters, F1 = 1 at 300 mg
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Chan PLS et al., CPT Pharmacometrics Syst Pharmacol 2023;12:1897-1910 ",
    "(1237 adults, 1087 with COVID-19, boosted by ritonavir 100 mg): two ",
    "compartments, CL/F 9.09 L/h x (WT/70)^0.75 x 0.659 with COVID-19, x ",
    "(nCLCR/70.1)^1.05 below 70.1 mL/min/1.73 m2 (Cockcroft-Gault x 1.73/BSA, ",
    sprintf("%.0f here", ncrcl), if (is.null(creatinine))
      ", from an assumed normal serum creatinine" else "",
    "), V2/F 56.9 L x (WT/70) x (age/45)^-0.425, Q/F 1.28 L/h, V3/F 12.8 L, ",
    "ka 0.873 /h, F1 (dose/300 mg)^-0.409 x 0.621 for the 150-mg tablet; ",
    "carbamazepine and itraconazole not applied. ",
    "https://doi.org/10.1002/psp4.13039")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    oralSaturation = list(
      form = ORAL_SATURATION_POWER, exponent = p$dosePower, Dref = p$doseRef,
      doseRange = p$doseRange, exampleDoses = c(75, 150, 300, 600)),
    reference = reference
  )
}
