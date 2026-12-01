# -----------------------------------------------------------------------------
# Abacavir, oral (Ziagen tablets and oral solution): Tikiso 2022
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of abacavir (the label's basis: "abacavir sulfate equivalent to 300 mg of
# abacavir"; the source dosed the same labelled amounts, so doses are entered
# as labelled with no conversion), concentrations in mcg/mL of total abacavir
# in plasma.  Concentration only.  Drafted by Claude Code, 2026-11-30, at the
# request of Steven L. Shafer ("go on to abacavir"; docs/library-expansion/
# plan.csv, Antivirals).  Every number below was read on the archive's PDF
# (PMID_34260082.pdf, Table 4 and the Methods).
#
# SOURCE
# ======
# Tikiso T, McIlleron H, Burger D, Gibb D, Rabie H, Lee J, Lallemant M, Cotton
# MF, Archary M, Hennig S, Denti P.  Abacavir pharmacokinetics in African
# children living with HIV: a pooled analysis describing the effects of age,
# malnutrition and common concomitant medications.  Br J Clin Pharmacol
# 2022;88:403-415 (PMID 34260082; card papers/digests/PMID_34260082.md).  230
# children in four studies (ARROW, CHAPAS-3, DNDi, MATCH), 2760
# concentrations; age 0.1-12.8 y (median 2.1), weight 2.5-30.0 kg (median
# 9.8).  Two compartments, first-order elimination, absorption through
# transit compartments (Savic) into a depot emptied at first order.  Table 4,
# for a 9.8 kg child on lopinavir/ritonavir 4:1 at steady state:
#
#     CL/F = 10.7 L/h  x (WT/9.8)^0.75 x maturation
#     V1/F = 11.0 L    x (WT/9.8)
#     Q/F  = 1.10 L/h  x (WT/9.8)^0.75
#     V2/F = 3.33 L    x (WT/9.8)
#     ka   = 2.29 /h; mean transit time 6.24 min through 11.9 compartments
#     maturation = PMA^2.57 / (8.10^2.57 + PMA^2.57), PMA in months, taken as
#                  postnatal age + 9 months (the source assumed 9 months of
#                  gestation for every child, having no gestational ages)
#
# The source's text says clearance is 54% of mature at birth and 90% at 10
# months.  Equation 1 with Table 4's values gives 90% at 10 months but 57% at
# birth (PMA 9 months); the 54% would need a PMA of about 8.6 months.  The
# equation is used as printed.  Below 0.1 years, the youngest child studied,
# the age in the maturation is held at 0.1 (64% of mature), by the rule that
# an age term floors at the youngest patient its source fitted.
#
# THE TRANSIT CHAIN.  The Savic input to the depot is a gamma density of
# shape n + 1 = 12.9 and mean 6.24 min, which no integer chain carries.  It
# is carried as an Erlang of shape 13 with the same mean (13 compartments
# emptied at 13/6.24 per min, then the depot at ka; transitChain n = 14,
# solved exactly by advanceTransitChain()).  Against a numerical integration
# of the shape-12.9 input, on 300 mg twice daily at steady state in a 70 kg
# patient, the largest difference anywhere on the curve is 0.01% of the peak
# and the peak itself agrees to 1e-5.  A plain lag of 6.24 min was 4.1% of
# the peak off on the upstroke, and no lag 30%.
#
# THE REFERENCE TREATMENT.  The typical values are a child taking
# lopinavir/ritonavir 4:1, which induces abacavir's glucuronidation (Waters
# 2007, cited by the source: about 30% lower exposure in adults).  Patients
# today mostly take abacavir with dolutegravir, which the source expects to
# give HIGHER exposure.  Scaled to 70 kg the model's CL/F is 46.8 L/h, and the
# Ziagen label's adults (300 mg twice daily, AUC0-12 6.02 mcg.h/mL) imply 49.8
# L/h, so the reference is used as published.  [decision] Whether to remove
# the lopinavir/ritonavir induction for a patient on dolutegravir, which
# would need a measured ratio the source does not give.
#
# NOT APPLIED, HELD AT THE REFERENCE.  Efavirenz (CL +12%), rifampicin with
# super-boosted lopinavir (F -29.4%), the first dose (CL -18.4%),
# malnutrition (F +115% and CL -64% at the start of rehabilitation, waning
# with a 12.2-day half-life), the fixed-dose tablet's 24.9% slower absorption
# (the reference is the oral solution, and the source does not say on which
# absorption parameter the change acts) and the 2.52-h delay of the evening
# dose's absorption.  None has a Patient Profile field.
#
# BODY SIZE.  Weight (allometric, 0.75 on the clearances and 1 on the volumes,
# fixed) is the source's own covariate on every clearance and volume, kept as
# fitted and evaluated at the pharmacokinetic weight with the switch on (total
# weight with it off); nothing more is applied.  The source's children weighed
# up to 30 kg, so an adult is an extrapolation by weight, checked against the
# label below.
#
# CHECKS (Ziagen label, adults)
#   * 300 mg twice daily at steady state: AUC0-12 6.02 +/- 1.73 mcg.h/mL,
#     Cmax 3.0 +/- 0.89 mcg/mL.  This model at 70 kg: AUC0-12 6.41 (+6.5%),
#     Cmax 2.34 (22% below the label's mean, within its SD).
#   * 600 mg once: Cmax 4.26 +/- 1.19, AUC 11.95 +/- 2.51; this model 4.63
#     and 12.8.
#   * Jullien 2005 (Br J Clin Pharmacol 59:183-188, abstract read; 188
#     adults): CL/F 47.5 L/h, against this model's 46.8 L/h at 70 kg.
#
# PREGNANCY.  Unchanged in area: Best 2006 (paired, n = 17) and Schalkwijk
# 2016 (paired, n = 14) found third-trimester to postpartum AUC ratios of
# 1.04 and 1.05.  Best also found a 21% lower peak (ratio 0.79), Schalkwijk
# none (1.00).  Nothing is applied with Pregnant ticked.
#
# References
# ----------
# Tikiso T et al., Br J Clin Pharmacol 2022;88:403-415.
#   https://doi.org/10.1111/bcp.14984
# Ziagen (abacavir sulfate) tablets and oral solution, US prescribing
#   information, ViiV Healthcare, NDA 020977 and 020978.
# -----------------------------------------------------------------------------
ABACAVIR_CL       <- 10.7     # L/h at 9.8 kg, mature
ABACAVIR_V1       <- 11.0     # L
ABACAVIR_Q        <- 1.10     # L/h
ABACAVIR_V2       <- 3.33     # L
ABACAVIR_WT_REF   <- 9.8      # kg
ABACAVIR_KA       <- 2.29     # /h, the depot
ABACAVIR_MTT      <- 6.24     # min, mean transit time
ABACAVIR_SHAPE    <- 13L      # Erlang shape standing for the source's 12.9
ABACAVIR_PMA50    <- 8.10     # months
ABACAVIR_HILL     <- 2.57
ABACAVIR_GESTATION_MONTHS <- 9
ABACAVIR_MIN_AGE  <- 0.1      # years, the youngest child in Tikiso 2022

#' Abacavir, oral (Tikiso 2022)
#'
#' Two compartments, apparent oral parameters, absorbed through a transit
#' chain; see the header of \code{R/drugs_abacavir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
abacavir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wCL <- (pkW / ABACAVIR_WT_REF)^0.75
  wV  <- pkW / ABACAVIR_WT_REF
  # the age term floors at the youngest child studied, 0.1 years (AGENTS.md,
  # Age terms); the size factors keep the patient's own age
  pma <- max(age, ABACAVIR_MIN_AGE) * 12 + ABACAVIR_GESTATION_MONTHS
  maturation <- pma^ABACAVIR_HILL / (ABACAVIR_PMA50^ABACAVIR_HILL + pma^ABACAVIR_HILL)

  default <- list(
    v1  = ABACAVIR_V1 * wV,
    v2  = ABACAVIR_V2 * wV,
    v3  = 1,
    cl1 = ABACAVIR_CL * wCL * maturation / 60,
    cl2 = ABACAVIR_Q * wCL / 60,
    cl3 = 0,
    ka_PO = ABACAVIR_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Tikiso T et al., Br J Clin Pharmacol 2022;88:403-415 (230 African children, ",
    "on lopinavir/ritonavir 4:1): two compartments, CL/F 10.7 L/h x (WT/9.8)^0.75 x ",
    "maturation (PMA50 8.10 months, Hill 2.57), V1/F 11.0 L, Q/F 1.10 L/h, V2/F ",
    "3.33 L x WT/9.8, ka 2.29 /h after a 6.24-min transit chain. Adults by weight. ",
    "Total plasma abacavir. https://doi.org/10.1111/bcp.14984")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    # 13 transit compartments at 13/MTT, then the depot at ka_PO
    transitChain = list(n = ABACAVIR_SHAPE + 1L,
                        ktr = ABACAVIR_SHAPE / ABACAVIR_MTT, kMetabolic = 0),
    reference = reference
  )
}
