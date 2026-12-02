# -----------------------------------------------------------------------------
# Letermovir, intravenous and oral (Prevymis): Prohn 2021, the HSCT-recipient
# model
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in ng/mL of letermovir in plasma.  Concentration only.
# Drafted by Claude Code, 2026-12-01, at the request of Steven L. Shafer (the
# antivirals of docs/library-expansion/plan.csv, row letermovir).  Read on the
# PDF (Table 3 and Table 1, on the page images).
#
# SOURCE
# ======
# Prohn M, Viberg A, Zhang D, et al.  Population pharmacokinetics of
# letermovir following oral and intravenous administration in healthy
# participants and allogeneic hematopoietic cell transplantation recipients.
# CPT Pharmacometrics Syst Pharmacol 2021;10:255-267 (PMID 33440077, doi
# 10.1002/psp4.12593).  The HSCT-recipient (phase III) model: 2888
# concentrations from 399 people (363 HSCT recipients, 36 healthy), 190 women
# and 209 men, 18 to 75 years (median 51), 35 to 142 kg (median 75); 240 to
# 480 mg once daily, intravenous and oral, at steady state.  Table 3:
#
#     two compartments, first-order absorption after a lag, linear elimination
#     CL 4.84 L/h (3.38 with ciclosporin)
#     V1 19.7 L;  V2 25.8 L (x 0.609 in Asian patients);  Q 1.54 L/h
#     F  0.346 in HSCT recipients (0.849 with ciclosporin; 1 in healthy people)
#     ka 0.150 /h in HSCT recipients (1.26 in healthy people);  lag 0.674 h
#
# The model is of patients after transplantation, whom letermovir is given
# to, so the HSCT values of F and ka are used.  (Royston 2025's Table 1, a
# secondary source, prints the two values of F the other way round; Prohn's
# own Table 3 is followed.)  Letermovir's phase I kinetics are nonlinear
# (more than proportional to dose over 30 to 960 mg); this linear model is for
# the clinical doses, 240 and 480 mg.
#
# CICLOSPORIN.  Not applied: stanpumpR models no drug interactions here, so
# the curve is a patient not taking ciclosporin, at the label's 480 mg.  With
# ciclosporin the label gives 240 mg, and clearance falls to 3.38 L/h and F
# rises to 0.849; the help page says so.
#
# RACE (R/race.R).  Any Asian category takes the source's factor on V2; not
# entered, or any other, is the non-Asian reference.
#
# BODY SIZE.  No parameter carries a size term (weight on CL did not improve
# the fit), so every volume and clearance takes the fat-free-mass factors,
# anchored at the source's cohort (docs/weight-adjustment.md, *Anchoring at
# the source's cohort*): 75 kg, 51 years, 209 men and 190 women (Table 1).  No
# height, BMI or BSA is printed, so each sex's height is NCD-RisC's mean
# height at 18 for the United States, interpolated between the birth years
# 1953 and 1976 that R/drugs_amlodipine.R records to 1964 (men 177.35, women
# 163.70 cm), less 0.2 cm (men) and 0.3 cm (women) per decade after 18: 176.7
# and 162.7 cm.  With the switch off the published values are used as printed.
#
# CHECKS (pinned in tests/testthat/test-drugs-letermovir.R).  The Prevymis
# label's Table 12, from this model: steady-state median AUC 34,400 ng.h/mL
# after 480 mg oral once daily and 100,000 after 480 mg IV, without
# ciclosporin.  Here, at the cohort's typical patient, 0.346 x 480 / 4.84 =
# 34,300 and 480 / 4.84 = 99,200.  Royston 2025 (PMID 40844477) found
# real-world troughs in 40 adults about 1.8-fold below this model's
# prediction; the help page says so.
#
# PREGNANCY.  Unquantified (data-raw/pregnancyRegistry.R, the letermovir row).
#
# References
# ----------
# Prohn M et al., CPT Pharmacometrics Syst Pharmacol 2021;10:255-267.
#   https://doi.org/10.1002/psp4.12593
# PREVYMIS (letermovir) tablets, injection and oral pellets, US prescribing
#   information, Merck, NDA 209939, 209940, 219104.
# -----------------------------------------------------------------------------
LETERMOVIR_PROHN <- list(
  cl = 4.84, v1 = 19.7, v2 = 25.8, q = 1.54,      # L/h, L
  asianV2 = 0.609,
  f = 0.346, ka = 0.150, lag = 0.674               # -, /h, h
)

# Prohn's phase III cohort (Table 1), each sex at its NCD-RisC height
LETERMOVIR_COHORT <- list(groups = list(
  list(weight = 75, height = 176.7, age = 51, men = 209, women = 0),
  list(weight = 75, height = 162.7, age = 51, men = 0, women = 190)))

#' Letermovir, intravenous and oral (Prohn 2021)
#'
#' Two compartments, the HSCT-recipient model; see the header of
#' \code{R/drugs_letermovir.R}.
#'
#' @inheritParams cefazolin
#' @param race the Patient Profile's race, one of \code{RACE_VALUES}: any Asian
#'   category takes the source's factor on V2; see \code{R/race.R}
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
letermovir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       race = RACE_DEFAULT)
{
  p <- LETERMOVIR_PROHN
  race <- checkRace(race)
  asian <- raceIsAsian(race)
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, LETERMOVIR_COHORT))

  default <- list(
    v1  = p$v1 * size$volume,
    v2  = p$v2 * size$volume * (if (asian) p$asianV2 else 1),
    v3  = 1,
    cl1 = p$cl * size$clearance / 60,
    cl2 = p$q * size$clearance / 60,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = p$f,
    tlag_PO = p$lag * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Prohn M et al., CPT Pharmacometrics Syst Pharmacol 2021;10:255-267, the ",
    "HSCT-recipient model (399 people, 18-75 years): two compartments, CL 4.84 L/h, ",
    "V1 19.7 L, Q 1.54 L/h, V2 25.8 L",
    if (asian) " x 0.609 (Asian, the Race field)" else "",
    ", F 0.346, ka 0.150 /h, lag 0.674 h; without ciclosporin. ",
    "https://doi.org/10.1002/psp4.12593")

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
