# -----------------------------------------------------------------------------
# Doravirine, oral (Pifeltro 100 mg film-coated tablet): Vaddady 2020
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of doravirine (the label's basis: "Each tablet contains 100 mg doravirine";
# doravirine is not a salt), concentrations in mcg/mL of total doravirine in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-11-30, at the
# request of Steven L. Shafer ("go on to the next antiviral";
# docs/library-expansion/plan.csv, Antivirals).  Every number below was read
# on the supplement's PDF (Europe PMC, PMC7577165), and the text from the
# article's full text there.
#
# SOURCE
# ======
# Vaddady P, Kandala B, Yee KL.  Population pharmacokinetic and
# pharmacodynamic analysis to evaluate a switch to doravirine/lamivudine/
# tenofovir disoproxil fumarate in people living with HIV-1.  Antimicrob
# Agents Chemother 2020;64:e00590-20 (PMID 32868326; card
# papers/digests/PMID_32868326.md).  The model of Yee 2019 (Antimicrob Agents
# Chemother 63:e02502-18, PMID 30745394) re-estimated with DRIVE-SHIFT's
# switch group added: 341 healthy volunteers (phase 1), 959 treatment-naive
# adults with HIV-1 (phase 1b, 2b and 3) and 443 virologically suppressed
# adults with HIV-1, 1743 in all.  One compartment, first-order absorption,
# linear apparent clearance.  Supplemental Table 1 and its equations:
#
#     CL/F = 6.21 L/h x (1 - 0.00540 x (Age - 34))
#     V/F  = 159 L    x (1 + 0.00788 x (Weight - 75)) x (status term)
#     ka   = 1.42 /h
#     F1   = 1.20 below 30 mg; 1 from 30 to 120 mg; 0.882 above 120 mg
#            (relative bioavailability by dose, the oralSaturation "step"
#            form, R/routes.R)
#     subject status on V: -0.205
#
# THE STATUS TERM.  The supplement prints the age and weight equations but
# not the status one, and Vaddady's text gives only "healthy versus HIV-1
# infection status".  It is read here as people with HIV the reference (V/F
# 159 L) and healthy volunteers 20.5% smaller, and the curve is a person
# with HIV's, so the term is not applied.  The evidence: the Pifeltro label's
# Table 7 gives steady state on 100 mg daily in people with HIV as Cmax 0.962
# and C24 0.396 mcg/mL (geometric means); at the source's reference patient
# (34 y, 75 kg) V/F 159 L gives 0.947 and 0.416 (-1.6% and +5%), 126 L gives
# 1.026 and 0.364 (+6.7% and -8%).  The label also says pharmacokinetics "are
# similar in healthy participants and participants living with HIV".
# [decision] Confirm on Yee 2019's own equation (papers/pending-work.csv),
# which this reading would need to be changed to if it says otherwise.
#
# AGE.  The age term is held at 18 below 18 (ADULT_AGE_TERM_FLOOR): the
# source fitted it in adults, and the label's children of at least 35 kg had
# adult exposures.
#
# NOT APPLIED.  CYP3A inducers and inhibitors (the label's section 7 and
# Thoueille 2024's real-world model, which found potent CYP3A4 inhibitors
# halve the clearance; abstract read) are interactions stanpumpR does not
# model.  Renal function, sex, race and BMI were tested and not retained.
#
# BODY SIZE.  Weight is the source's own covariate on V/F, kept as fitted and
# evaluated at the pharmacokinetic weight with the switch on (total weight
# with it off).  CL/F has no size term (weight was not retained on it, which
# by AGENTS.md, *Every parameter is scaled*, is no reason to leave it fixed),
# so it takes the fat-free-mass clearance factor.
# BODY SIZE ANCHOR: left at the library's reference man, because neither
# Vaddady's article nor its supplement prints the cohort's sex split or
# heights (only the reference age, 34 y, and weight, 75 kg, in the
# equations).  [decision] Anchor at the cohort once Yee 2019's demographics
# are read (papers/pending-work.csv).
#
# CHECKS (100 mg once daily, steady state, the source's reference patient, a
# 75 kg, 34-year-old man, switch off)
#   * This model: AUC0-24 16.1 mg.h/L, Cmax 0.947 mg/L, C24 0.416 mg/L,
#     half-life 17.7 h.
#   * Pifeltro label Table 7 (people with HIV, geometric means): AUC0-24 16.1
#     mcg.h/mL, Cmax 0.962, C24 0.396; CL/F 106 mL/min (6.36 L/h); t1/2 15 h.
#   * Vaddady Table 1, phase 3 treatment-naive (n = 730): AUC0-24 38.1 uM.h =
#     16.2 mg.h/L, Cmax 2290 nM = 0.975 mg/L, C24 932 nM = 0.397 mg/L (MW
#     425.75).
#
# PREGNANCY.  Unknown, and not changed.  Nothing read here establishes a
# third-trimester change: Poliseno 2026 (J Infect Dis, PMID 42800047; its abstract
# prints no results) gave single doses to 5 evaluable women in the second
# and third trimesters and postpartum, and Bukkems 2022 is a PBPK prediction.
#
# References
# ----------
# Vaddady P et al., Antimicrob Agents Chemother 2020;64:e00590-20.
#   https://doi.org/10.1128/AAC.00590-20
# Yee KL et al., Antimicrob Agents Chemother 2019;63:e02502-18.
#   https://doi.org/10.1128/AAC.02502-18
# Pifeltro (doravirine) tablets, US prescribing information, Merck Sharp &
#   Dohme, NDA 210806.
# -----------------------------------------------------------------------------
DORAVIRINE_KA        <- 1.42      # /h
DORAVIRINE_CL        <- 6.21      # L/h at 34 years
DORAVIRINE_V         <- 159       # L at 75 kg, a person with HIV
DORAVIRINE_AGE_REF   <- 34        # years
DORAVIRINE_AGE_CL    <- -0.00540  # per year, on CL/F
DORAVIRINE_WT_REF    <- 75        # kg
DORAVIRINE_WT_V      <- 0.00788   # per kg, on V/F
# Supplemental Table 1: F1 1.20 below 30 mg, 1 from 30 to 120, 0.882 above
DORAVIRINE_F1 <- list(form = "step", breaks = c(30, 120),
                      fractions = c(1.20, 1, 0.882),
                      exampleDoses = c(25, 50, 100, 200))

#' Doravirine, oral, Pifeltro 100 mg tablet (Vaddady 2020)
#'
#' One compartment, apparent oral parameters; see the header of
#' \code{R/drugs_doravirine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
doravirine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  # the source studied adults, so the age term floors at 18 (AGENTS.md, Age
  # terms); the size factors keep the patient's own age
  ageTerm <- max(age, ADULT_AGE_TERM_FLOOR)
  cl <- DORAVIRINE_CL * (1 + DORAVIRINE_AGE_CL * (ageTerm - DORAVIRINE_AGE_REF)) *
    size$clearance
  v  <- DORAVIRINE_V * (1 + DORAVIRINE_WT_V * (pkW - DORAVIRINE_WT_REF))

  default <- list(
    v1  = v,
    v2  = 1,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = DORAVIRINE_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Vaddady P et al., Antimicrob Agents Chemother 2020;64:e00590-20 (1743 ",
    "participants, re-estimating Yee 2019): one compartment, ka 1.42 /h, CL/F ",
    "6.21 L/h x (1 - 0.0054 (age - 34)), V/F 159 L x (1 + 0.00788 (weight - 75)) ",
    "in people with HIV; relative F 1.20 below 30 mg and 0.882 above 120 mg. ",
    "Total plasma doravirine. https://doi.org/10.1128/AAC.00590-20")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    oralSaturation = DORAVIRINE_F1,
    reference = reference
  )
}
