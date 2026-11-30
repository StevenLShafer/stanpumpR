# -----------------------------------------------------------------------------
# Cabotegravir, oral and long-acting intramuscular: Han 2022
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of cabotegravir (the labels' basis: a Vocabria tablet "contains 30 mg of
# cabotegravir (equivalent to 31.62 mg cabotegravir sodium)", and Apretude
# and Cabenuva are labelled in mg of cabotegravir; the source dosed the same
# labelled amounts, so doses are entered as labelled with no conversion),
# concentrations in mcg/mL of total cabotegravir in plasma.  Concentration
# only.  Drafted by Claude Code, 2026-11-30, at the request of Steven L.
# Shafer ("go on to the next antimicrobial"; docs/library-expansion/
# plan.csv, Antivirals).  Every number below was read in the full text (PubMed
# Central PMC9543358; the archive's PDF is too large for the connector).
#
# PRODUCTS.  Vocabria (30 mg tablets, an oral lead-in or bridge), Apretude
# (600 mg/3 mL extended-release injectable suspension for PrEP: 600 mg IM, a
# month later 600 mg, then every 2 months) and Cabenuva (cabotegravir with
# rilpivirine, two separate gluteal injections: 600 mg then 400 mg monthly, or
# 600 mg every 2 months).  Each injection is entered as its own mg IM dose.
#
# SOURCE
# ======
# Han K, Baker M, Lovern M, Paul P, Xiong Y, Patel P, Moore KP, Seal CS,
# Cutrell AG, D'Amico RD, Benn PD, Landovitz RJ, Marzinke MA, Spreen WR, Ford
# SL.  Population pharmacokinetics of cabotegravir following administration of
# oral tablet and long-acting intramuscular injection in adult HIV-1-infected
# and uninfected subjects.  Br J Clin Pharmacol 2022;88:4607-4622 (PMID
# 35695476; card papers/digests/PMID_35695476.md).  1647 adults in 16 studies
# (Table 2: median age 36 y, 18-74; weight 76.6 kg, 41.2-168.3; BMI 25.37;
# 424 women, 25.7%; 72.2% with HIV-1), 23,926 concentrations after 10, 30 or
# 60 mg orally and 12,169 injections of 200-800 mg, gluteal.
#
# Two compartments, first-order oral and first-order IM absorption; the
# clearances and volumes are apparent, divided by the IM bioavailability.
# Table 3, final model:
#
#     KAoral = 1.41 /h
#     KALA   = 0.000733 /h x (1 - 0.509 if female) x (1 + 0.478 if split)
#                x (BMI/25.4)^-0.766 x (needle length/1.5 inch)^0.478
#     CL/F   = 0.151 L/h x (BWT/76.6)^0.618 x (1 + 0.174 if current smoker)
#     V2/F   = 5.27 L    x (BWT/76.6)^0.702
#     Q/F    = 0.507 L/h x (BWT/76.6)^0.618
#     V3/F   = 2.43 L    x (BWT/76.6)^0.702
#     F1     = 0.756, the oral tablet relative to the IM injection
#
# NOT APPLIED, HELD AT THE SOURCE'S REFERENCE.  Smoking (the Patient Profile
# has no smoking field; a current smoker clears 17.4% faster), a split
# injection (the labels give one injection of 2 or 3 mL) and the needle
# length (1.5 inch, 88.5% of the injections studied).  Race and age were
# tested and not retained.
#
# BODY SIZE.  Weight is the source's own covariate on every clearance and
# volume, kept as fitted and evaluated at the pharmacokinetic weight with the
# switch on (at total weight with it off); nothing more is applied.  BMI on
# the IM absorption rate is the patient's own, from weight and height.
#
# CHECKS (label tables at the typical 76.6 kg man, BMI 25.4)
#   * Apretude Table 10, oral 30 mg once daily at steady state: AUC0-24 145
#     mcg.h/mL; this model 30 x 0.756 / 0.151 = 150.
#   * Every-2-month injection of 600 mg at steady state: AUC over 2 months
#     3,764 mcg.h/mL; this model 600 / 0.151 = 3,974.
#   * Han's own terminal half-lives: oral 36.5 h (nonsmoker); IM 5.6 weeks in
#     men and 11.5 weeks in women (absorption-limited, flip-flop).
#
# PREGNANCY.  Unknown, and not changed.  Delany-Moretlwe 2025 (HPTN 084) found the IM
# tail's apparent half-life 52.8 days in pregnant women and 60.3 in
# non-pregnant women (p = 0.66), and Patel 2023 found washout concentrations
# in pregnancy within the non-pregnant range; neither measured a clearance.
#
# References
# ----------
# Han K et al., Br J Clin Pharmacol 2022;88:4607-4622.
#   https://doi.org/10.1111/bcp.15439
# Vocabria (cabotegravir) tablets, NDA 212887; Apretude (cabotegravir
#   extended-release injectable suspension), NDA 215499; ViiV Healthcare.
# -----------------------------------------------------------------------------
CABOTEGRAVIR_KA_ORAL   <- 1.41      # /h
CABOTEGRAVIR_KA_IM     <- 0.000733  # /h, man, BMI 25.4, unsplit, 1.5-inch needle
CABOTEGRAVIR_KA_FEMALE <- 1 - 0.509
CABOTEGRAVIR_KA_BMI_EXP <- -0.766
CABOTEGRAVIR_BMI_REF   <- 25.4
CABOTEGRAVIR_CL        <- 0.151     # L/h at 76.6 kg, nonsmoker
CABOTEGRAVIR_V2        <- 5.27      # L
CABOTEGRAVIR_Q         <- 0.507     # L/h
CABOTEGRAVIR_V3        <- 2.43      # L
CABOTEGRAVIR_WT_REF    <- 76.6      # kg
CABOTEGRAVIR_CL_WT_EXP <- 0.618
CABOTEGRAVIR_V_WT_EXP  <- 0.702
CABOTEGRAVIR_F_ORAL    <- 0.756     # relative to the IM injection

#' Cabotegravir, oral and long-acting intramuscular (Han 2022)
#'
#' Two compartments, apparent parameters; see the header of
#' \code{R/drugs_cabotegravir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cabotegravir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wCL  <- (pkW / CABOTEGRAVIR_WT_REF)^CABOTEGRAVIR_CL_WT_EXP
  wV   <- (pkW / CABOTEGRAVIR_WT_REF)^CABOTEGRAVIR_V_WT_EXP
  bmi  <- weight / (height / 100)^2
  kaIM <- CABOTEGRAVIR_KA_IM *
    (if (sex == SEX_FEMALE) CABOTEGRAVIR_KA_FEMALE else 1) *
    (bmi / CABOTEGRAVIR_BMI_REF)^CABOTEGRAVIR_KA_BMI_EXP

  default <- list(
    v1  = CABOTEGRAVIR_V2 * wV,
    v2  = CABOTEGRAVIR_V3 * wV,
    v3  = 1,
    cl1 = CABOTEGRAVIR_CL * wCL / 60,
    cl2 = CABOTEGRAVIR_Q * wCL / 60,
    cl3 = 0,
    ka_PO = CABOTEGRAVIR_KA_ORAL / 60,
    bioavailability_PO = CABOTEGRAVIR_F_ORAL,
    tlag_PO = 0,
    ka_IM = kaIM / 60,
    bioavailability_IM = 1,      # apparent parameters
    tlag_IM = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Han K et al., Br J Clin Pharmacol 2022;88:4607-4622 (1647 adults): two ",
    "compartments, oral ka 1.41 /h with F 0.756 relative to IM, IM ka 0.000733 /h ",
    "x 0.491 in women x (BMI/25.4)^-0.766, CL/F 0.151 L/h, V2/F 5.27 L, Q/F ",
    "0.507 L/h, V3/F 2.43 L at 76.6 kg (exponents 0.618 and 0.702); nonsmoker, ",
    "unsplit injection, 1.5-inch needle. Total plasma cabotegravir. ",
    "https://doi.org/10.1111/bcp.15439")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
