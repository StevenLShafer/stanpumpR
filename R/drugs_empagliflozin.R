# -----------------------------------------------------------------------------
# Empagliflozin: two compartments, oral
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in ng/mL.  Concentration only: the source's fasting glucose
# and HbA1c models, and urinary glucose excretion, are not plotted.  Drafted
# by Claude Code, 2026-10-17, at the request of Steven L. Shafer; see the
# antidiabetic registry, inst/extdata/antidiabeticRegistry.csv.
#
# SOURCE
# ======
# Baron KT, Macha S, Broedl UC, Nock V, Retlich S, Riggs M.  Population
# pharmacokinetics and exposure-response (efficacy and safety/tolerability)
# of empagliflozin in patients with type 2 diabetes.  Diabetes Ther
# 2016;7:455-471 (PMC5014782).  2761 patients, 1-100 mg (mostly 10 and 25 mg
# once daily).  "A two-compartment model with a lagged first-order absorption
# and first-order elimination"; "the absorption lag time was fixed to 0.5 h".
# Typical values for the reference patient:
#
#     CL/F = 10.6 L/h    Vc/F = 3.14 L (95% CI 0.00128-4.03)
#     Q/F  = 6.34 L/h    Vp/F = 70.6 L    ka = 0.196 /h    lag 0.5 h, fixed
#
# The paper prints ka in "L/h", a typographical error for /h.  Vc/F is poorly
# identified (its interval runs almost to zero); the early curve is uncertain.
#
# COVARIATES: Table S1 of the supplement (supplied by Steven L. Shafer) and
# its equations.  The reference patient is a 50-year-old non-smoking,
# non-Asian man, BMI 25 kg/m^2, eGFR 100 mL/min/1.73 m^2 (MDRD), total
# protein 70 g/L, ALT and AST 20, AP 70 and LDH 160 U/L:
#
#     CL/F = 10.6 x (age/50)^-0.241 x (BMI/25)^0.320 x (eGFR/100)^0.333
#            x 0.886 (female) x 0.880 (Asian) x [smoking, total protein,
#            liver enzymes]
#     Vc/F = 3.14 x (age/50)^0.795 x (BMI/25)^1.04 x 1.25 (female) x 1.27 (Asian) x [...]
#     Vp/F = 70.6 x (age/50)^0.135 x (BMI/25)^0.672 x 0.831 (female) x 0.959 (Asian) x [...]
#     ka   = 0.196 x (age/50)^0.108 x 1.17 (female) x 1.23 (Asian)
#     Q/F  = 6.34 L/h, no covariate; lag 0.5 h, fixed
#
# The eGFR exponent, 0.333, is the one this model had derived from the
# paper's AUCs at eGFR 60, 30 and 15 before the table was in hand.  Table S1
# writes Vc/F's BMI term as (BMI/20)^1.04 while the equation below it writes
# (BMI/25); the equation, which the other BMI terms share, is followed (Vc/F
# is poorly identified in any case: its interval runs almost to zero).
# Applied: age, sex, BMI, eGFR and race, the covariates the Patient Profile
# carries.  At their reference values, with no field: smoking, total
# protein, ALT, AST, alkaline phosphatase and LDH (each changes exposure by
# less than 25%, the paper's Figure 1).  Age is held at 18 and above (an
# adult model) and BMI within 20.8 to 42.4 kg/m^2, the widest of the 95%
# intervals the paper reports for its populations (Table 2).
#
# RACE (Table S1 of the supplement, supplied by Steven L. Shafer on 2026-11-30
# and read then; applied from the Patient Profile's Race field, R/race.R).
# The source fitted one "Asian" level (its cohort is 42% Asian, with a Japanese
# study), non-Asian the reference, on four parameters:
#     CL/F x 0.880 (theta7; 95% CI 0.843-0.924), 12% lower
#     Vc/F x 1.27  (theta17; 95% CI 0.930-1480, poorly identified as Vc/F is)
#     Vp/F x 0.959 (theta22; 95% CI 0.865-1.07, the text says "did not affect
#                   V3/F", but it is retained in the final model)
#     ka   x 1.23  (theta25; 95% CI 1.18-1.29), 23% higher
# All four are the published final model's, so all are applied; every non-Asian
# category and Not entered take the reference, the curve the model showed before
# the field existed.  The exposure effect is small: CL/F is the only strong one
# (0.880), and the exposure (1/0.880) is 14% higher in an Asian patient.
#
# RENAL FUNCTION: eGFR is the four-variable MDRD (egfrMDRD(),
# R/renalFunction.R) at the patient's creatinine (a child's on the adult
# scale) or an assumed normal creatinine for age and sex.
#
# BODY SIZE (docs/weight-adjustment.md): CL/F, Vc/F and Vp/F carry the
# source's own BMI terms (with its age, sex and eGFR terms), kept exactly as
# fitted, with BMI from the pharmacokinetic weight with the switch on and
# from total weight with it off; they take no further scaling.  Q/F (6.34
# L/h) has no covariate in the source.  Under Steven L. Shafer's
# first-principles rule of 2026-11-19 (a covariate not detected is not
# evidence that size does not matter), with the switch on Q/F is now
# multiplied by the fat-free-mass clearance factor, size$clearance (the
# fat-free-mass ratio to the 0.75 power).  ka and the lag are not scaled.
# With the switch off Q/F is the published value, as before.
#
# BODY SIZE ANCHOR (Steven L. Shafer, 2026-11-18 and 2026-11-19;
# docs/weight-adjustment.md, Anchoring at the source's cohort): the paper
# prints no weight or height for its patients.  Table 2 (p464) gives only
# medians of age (58.0 years) and BMI (29.1 kg/m2), and the supplement's
# Table S2 the sexes (2217 men, 1848 women), and both are of the PK/PD
# dataset of 4065 patients, not the 2761 of the PK model; the cohort is also
# multinational (42% Asian, Table S2; Japanese study 5, Table 1).  A BMI
# without a weight does not give a fat-free mass, so Q/F stays anchored at
# the 70 kg, 170 cm reference man (factor 1, no cohort constant), close to
# the source's own reference patient (a 50-year-old man of BMI 25).
#
# References
# ----------
# Baron KT et al., Diabetes Ther 2016;7:455-471.
#   https://doi.org/10.1007/s13300-016-0174-y
# -----------------------------------------------------------------------------

# The exponent of (eGFR / 100) on CL/F, Table S1
EMPAGLIFLOZIN_EGFR_EXPONENT <- 0.333
EMPAGLIFLOZIN_BMI_RANGE <- c(20.8, 42.4)   # kg/m^2; see the header
# Asian factors from Table S1 (non-Asian the reference); see RACE in the header
EMPAGLIFLOZIN_CL_ASIAN <- 0.880   # theta7
EMPAGLIFLOZIN_VC_ASIAN <- 1.27    # theta17 (central, the source's V2/F; v1 here)
EMPAGLIFLOZIN_VP_ASIAN <- 0.959   # theta22 (peripheral, the source's V3/F; v2 here)
EMPAGLIFLOZIN_KA_ASIAN <- 1.23    # theta25

#' Empagliflozin pharmacokinetics (oral)
#'
#' Two compartments, lagged first-order absorption (Baron 2016); see the
#' header of the file.
#'
#' @inheritParams cefazolin
#' @param race the Patient Profile's Race category (\code{RACE_VALUES}): an
#'   Asian patient has CL/F x 0.880, central volume x 1.27, peripheral volume
#'   x 0.959 and ka x 1.23 (Table S1); every other category and Not entered
#'   take the non-Asian reference.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
empagliflozin <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          creatinine = NULL, race = RACE_DEFAULT)
{
  race <- checkRace(race)
  asian <- raceIsAsian(race)           # Race field; the source's single Asian level
  # Q/F, with no covariate in the source, takes the fat-free-mass clearance
  # factor, anchored at the reference man (BODY SIZE ANCHOR in the header);
  # the BMI terms are the source's own size model.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  bmi  <- pkW / (height / 100)^2
  bmi  <- min(max(bmi, EMPAGLIFLOZIN_BMI_RANGE[1]), EMPAGLIFLOZIN_BMI_RANGE[2])
  a    <- max(age, 18) / 50
  b    <- bmi / 25
  fem  <- sex == SEX_FEMALE
  egfr <- egfrMDRD(age, sex, adultEquivalentCreatinine(creatinine, age, sex))
  renal <- (egfr / 100)^EMPAGLIFLOZIN_EGFR_EXPONENT

  default <- list(
    v1  = 3.14 * a^0.795 * b^1.04 * (if (fem) 1.25 else 1) *
      (if (asian) EMPAGLIFLOZIN_VC_ASIAN else 1),
    v2  = 70.6 * a^0.135 * b^0.672 * (if (fem) 0.831 else 1) *
      (if (asian) EMPAGLIFLOZIN_VP_ASIAN else 1),
    v3  = 1,
    cl1 = 10.6 * a^-0.241 * b^0.320 * renal * (if (fem) 0.886 else 1) *
      (if (asian) EMPAGLIFLOZIN_CL_ASIAN else 1) / 60,
    cl2 = 6.34 / 60 * size$clearance, cl3 = 0,
    ka_PO = 0.196 * a^0.108 * (if (fem) 1.17 else 1) *
      (if (asian) EMPAGLIFLOZIN_KA_ASIAN else 1) / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = 0.5 * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Baron 2016 (2761 adults with type 2 diabetes): two compartments, CL/F 10.6 ",
      "L/h x (age/50)^-0.241 x (BMI/25)^0.320 x (MDRD eGFR/100)^0.333 from the ",
      "entered or an assumed normal creatinine x 0.886 in women, Vc/F 3.14 L, ",
      "Q/F 6.34 L/h, Vp/F 70.6 L, ka 0.196/h, lag 0.5 h, with Table S1's age, sex ",
      "and BMI terms on the volumes and ka",
      if (raceIsAsian(race))
        "; Asian race (CL/F x 0.880, Vc/F x 1.27, Vp/F x 0.959, ka x 1.23)"
        else "; non-Asian race",
      "; smoking, protein and liver enzymes at reference; concentration only. ",
      "https://doi.org/10.1007/s13300-016-0174-y"
    )
  )
}
