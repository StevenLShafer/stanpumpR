# -----------------------------------------------------------------------------
# Primaquine, oral: Chotsiri 2024, African men
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of primaquine base as dosed, concentrations in ng/mL of total (racemic)
# primaquine in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-29, at the request of Steven L. Shafer (docs/library-expansion/
# plan.csv, Antimalarials; "Go on to the next antimicrobial in the plan").
# Every number below was read on the PDF.
#
# SOURCE
# ======
# Chotsiri P, Mahamar A, Diawara H, Fasinu PS, Diarra K, Sanogo K, Bousema T,
# Walker LA, Brown JM, Dicko A, Gosling R, Chen I, Tarning J.  Population
# pharmacokinetics of primaquine and its metabolites in African males.  Malar
# J 2024;23:159 (PMID 38773528; card papers/digests/PMID_38773528.md).  28 men
# in Mali, 18-50 years, 44.0-83.0 kg (group medians 57.9-64.1), G6PD-normal
# and G6PD-deficient, without malaria by microscopy, given ONE oral dose of
# 0.40, 0.45 or 0.50 mg/kg (17.6-41.5 mg) from a crushed 15 mg tablet after a
# fatty snack; venous plasma to 24 h and capillary plasma at 2, 4 and 6 h;
# LC-MS.
#
# Table 2 (apparent oral parameters at 62.5 kg; F fixed at 1):
#
#     MTT  = 0.563 h, five transit compartments
#     CL/F = 15.4 L/h x (WT/62.5)^0.75
#     V/F  = 163 L    x WT/62.5
#
# One compartment.  The weight terms are the source's own, fixed allometry
# centred at the cohort's median, 62.5 kg (Methods).  Age, malaria, the G6PD
# genotype and phenotype and the CYP2D6 phenotype were tested and none was
# retained.  The capillary-to-venous factor (32.9%) is not applied: venous
# plasma is the reference.
#
# THE TRANSIT CHAIN.  The paper prints the number of transit compartments
# (five) and the mean transit time, but not how the transit rate is defined.
# The Tarning group's convention, used here as for artemether (Ding 2026,
# R/drugs_artemether.R), is Savic's: the dose depot and the transit
# compartments in series, every step at ktr = (n + 1)/MTT = 6/0.563 =
# 10.66 /h, the last emptying into the central compartment at the same rate
# (transitChain n = 6, ka_PO = ktr, solved exactly by the transit-chain
# engine).  The typical patient's plasma peak is then at 1.19 h (5 steps at
# 5/MTT: 1.25 h).  Table 3's post hoc median Tmax, 0.872 h (0.237-1.77), is
# earlier than either; with 63% IIV on MTT a median of individuals is not the
# typical patient's, so it cannot settle the convention.
#
# DOSE BASIS.  The US product is primaquine phosphate 26.3 mg, equivalent to
# 15 mg of base, and its label doses "in terms of the base"; the paper's
# doses (0.40-0.50 mg/kg, 17.6-41.5 mg from a 15 mg tablet) are base.  So a
# dose is entered in mg of base, as labelled, with no conversion.
#
# CHECKS
#   * Half-life: ln 2 x 163/15.4 = 7.34 h; Table 3's post hoc median 7.42 h.
#   * Table 3 prints the primaquine AUC24 as 130 h.ng/mL, which cannot be:
#     a 32 mg dose over 15.4 L/h is about 2000 h.ng/mL.  A misprint.
#   * Mihaly 1985 (PMID 4027117; Br J Clin Pharmacol 19:745-750; abstract
#     read), not fitted: five healthy men, an intravenous [14C] tracer with a
#     45 mg oral dose, F 0.96, CL 24.2 +/- 7.4 L/h, V 242.9 L.  At 70 kg this
#     model's CL/F is 16.8 L/h, 31% lower.
#   * The US label (Sanofi, NDA 008316, 2026-02-23, Table 1, adults with P.
#     vivax given 15 mg daily) gives CL/F 37.6 +/- 14.7 L/h and a half-life of
#     5.6 h, more than twice this model's clearance; Sridharan 2019 (PMID
#     31031463, 53 Indian adults, 31 with hepatic or renal dysfunction) gives
#     39.1 L/h.  Steven L. Shafer chose Chotsiri on 2026-11-29 with both in
#     front of him ("Keep Chotsiri"): the better-identified model, the
#     difference stated on the help page.  The food it was taken with raises
#     exposure only 14% (label Table 1), so it does not account for the gap.
#
# POPULATION.  Men 18-50 years.  The model is offered at every age and to
# women with its own weight terms; there is no children's model in the
# archive (papers/pending-work.csv: Goncalves 2017, children 2-14 years).
#
# BODY SIZE.  The model's own allometric weight terms are kept as fitted and
# evaluated at the pharmacokinetic weight with the switch on and at total
# weight with it off.  The mean transit time is not a size quantity.
#
# PREGNANCY.  Primaquine is contraindicated in pregnancy (US label); no
# pharmacokinetics in pregnancy were found (inst/extdata/pregnancyRegistry.csv).
#
# References
# ----------
# Chotsiri P et al., Malar J 2024;23:159. https://doi.org/10.1186/s12936-024-04979-y
# Mihaly GW et al., Br J Clin Pharmacol 1985;19:745-750.
#   https://doi.org/10.1111/j.1365-2125.1985.tb02709.x
# -----------------------------------------------------------------------------
PRIMAQUINE_WT_REF  <- 62.5    # kg, the cohort's median
PRIMAQUINE_MTT     <- 0.563   # h
PRIMAQUINE_TRANSITS <- 5L     # transit compartments, besides the dose depot
PRIMAQUINE_CL      <- 15.4    # L/h
PRIMAQUINE_V       <- 163     # L

#' Primaquine, oral (Chotsiri 2024, African men)
#'
#' One compartment absorbed through five transit compartments; see the
#' header of the file.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
primaquine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM)
  w <- (if (isTRUE(adjustToFFM)) size$pkWeight else weight) / PRIMAQUINE_WT_REF
  ktr <- transitRateConstant(PRIMAQUINE_MTT, PRIMAQUINE_TRANSITS)   # /h

  default <- list(
    v1  = PRIMAQUINE_V * w,
    v2  = 1,
    v3  = 1,
    cl1 = PRIMAQUINE_CL * w^0.75 / 60,
    cl2 = 0,
    cl3 = 0,
    # The last compartment of the chain empties at the same rate as the
    # others (see the header).
    ka_PO = ktr / 60,
    bioavailability_PO = 1,      # apparent parameters, F fixed at 1
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    transitChain = list(
      # The dose depot and the five transit compartments, every one at ktr.
      n   = PRIMAQUINE_TRANSITS + 1L,
      ktr = ktr / 60,
      kMetabolic = 0
    ),
    reference = paste0(
      "Chotsiri P et al., Malar J 2024;23:159, Table 2 (28 men in Mali, one oral dose): ",
      "one compartment absorbed through five transit compartments (MTT 0.563 h, each step ",
      "6/MTT), CL/F 15.4 L/h x (WT/62.5)^0.75, V/F 163 L x WT/62.5; doses in mg of base, as ",
      "labelled; total plasma primaquine. https://doi.org/10.1186/s12936-024-04979-y")
  )
}
