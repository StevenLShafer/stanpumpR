# -----------------------------------------------------------------------------
# Lopinavir, oral, boosted by ritonavir, drawn for Kaletra: Schipani 2012
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of lopinavir, concentrations in mcg/mL (= mg/L) of total lopinavir in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-12-01, at the
# request of Steven L. Shafer (docs/library-expansion/plan.csv, row Kaletra),
# who chose Schipani's model read as its card reads it (2026-12-01).
#
# A COMPONENT OF KALETRA.  Lopinavir is given only co-formulated with
# ritonavir (Kaletra and generics), so it has no dose units of its own and no
# Category: a Kaletra dose reaches it mg for mg (R/combination-products.R,
# COMBINATION_PRODUCTS$Kaletra).  Ritonavir, there to block lopinavir's CYP3A
# metabolism, is not drawn (docs/library-expansion/README.md, *Which moieties
# a combination product draws*; Shafer, 2026-11-24, for Paxlovid); every
# patient in the source took it with each dose, so its effect is part of the
# lopinavir model.
#
# SOURCE
# ======
# Schipani A, Egan D, Dickinson L, Davies G, Boffito M, Youle M, Khoo SH, Back
# DJ, Owen A.  Estimation of the effect of SLCO1B1 polymorphisms on lopinavir
# plasma concentration in HIV-infected adults.  Antivir Ther 2012;17:861-868
# (PMID 22477766, doi 10.3851/IMP2095; read on the PDF, Methods and Table 1;
# card papers/digests/PMID_22477766.md).  375 adults with HIV from the
# Liverpool Therapeutic Drug Monitoring Registry on lopinavir/ritonavir
# 400/100 mg tablets, all with viral load < 50 copies/mL; 82% men, median 40
# years (19-66), median 72 kg (45-117); 594 samples at random times after a
# dose; NONMEM.  Table 1, the final model:
#
#     one compartment, first-order absorption, no lag
#     CL/F 5.67 L/h at the median weight in SLCO1B1 521TT
#          + 0.0457 L/h per kg (WT - 72)        (Methods, equation 2)
#          - 0.791 L/h in 521TC, - 2.09 L/h in 521CC
#     V/F 45.5 L    ka 0.20 /h
#
# The paper never writes the final equation out; Methods give weight as an
# additive term per kg about the median (equation 2) and the genotype as
# additive shifts.  Read that way at Shafer's decision of 2026-12-01 (the
# card's [decision]).  The Results text gives CL/F 5.7, V/F 45.5 and ka 0.2 for
# the basic model, which are the final model's rounded; Table 1 is used.
#
# SLCO1B1.  There is no SLCO1B1 field, so the curve is the 521TT clearance,
# 78% of Schipani's cohort (295 of 375).  TC (20%) is 14% lower and CC (2%)
# 37% lower; recorded, not applied.
#
# BODY SIZE ([decision]).  Weight is the source's own covariate on clearance,
# linear, evaluated at the pharmacokinetic weight with the switch on (total
# weight with it off) and held to the studied 45-117 kg.  Below 45 kg the
# clearance is the 45 kg value times (WT/45)^0.75, as nevirapine's linear term
# from the same registry is (R/drugs_nevirapine.R): the source studied no one
# lighter.  The volume has no size term in the source, so it is scaled by
# fat-free mass, anchored at Schipani's cohort (308 men and 67 women, 82% of
# 375, at 72 kg and 40 years; no height printed: NCD-RisC's mean UK height
# at 18 for the birth year 1969, 176.97 cm for men and 163.62 cm for women,
# less the 0.2 and 0.3 cm a cohort loses per decade after 18, 176.5 and
# 163.0 cm; the sampling years are not printed, and 1969 takes them as about
# 2009).  With the switch off the published values are used.
#
# NOT APPLIED.  SLCO1B1 (above); age and sex (tested, not kept); the CYP3A
# inducers (an exclusion criterion) and every other interaction; food (the
# label: a meal raises the tablet's AUC 19%).
#
# PREGNANCY.  CL/F x 1.39 under `pregnant` (Bouillon-Pichault 2009, 145
# women, and Fauchet 2015, 208 women: each population model found a 39% rise
# in apparent clearance in pregnancy; data-raw/pregnancyRegistry.R, row
# Kaletra).  Total lopinavir; Fauchet found the unbound concentration little
# changed.
#
# CHECKS (pinned in tests/testthat/test-drugs-lopinavir.R; switch off, 72 kg)
#   * Kaletra label (revised 7/2026), section 12.3, Table 14: 19 patients on
#     400/100 mg twice daily at steady state, AUCtau 92.6 +/- 36.7 mcg.h/mL,
#     Cmax 9.8 +/- 3.7 and Cmin 5.5 +/- 2.7 mcg/mL.  This model: AUCtau
#     400/5.67 = 70.5 mcg.h/mL (24% below), peak 6.7 (31% below) and trough
#     4.4 mcg/mL (20% below).  Schipani's patients were sampled at random in
#     routine care, few in the absorption phase, so the peak is the least
#     identified number (the card's caveat); the label's 19 were in a trial.
#     The AUC and trough are within one SD of the label's.
#   * The label's terminal half-life, 6.9 +/- 2.2 h; this model 45.5 x
#     ln 2 / 5.67 = 5.6 h.
#
# References
# ----------
# Schipani A et al., Antivir Ther 2012;17:861-868.
#   https://doi.org/10.3851/IMP2095
# KALETRA (lopinavir and ritonavir) prescribing information, AbbVie, NDA
#   021906 (tablets) and 021251 (oral solution), revised 7/2026 (DailyMed
#   2026-11-19).
# -----------------------------------------------------------------------------
LOPINAVIR_SCHIPANI <- list(
  cl = 5.67, clWeight = 0.0457, weightRef = 72,   # L/h, L/h per kg, kg
  weightMin = 45, weightMax = 117,                # the studied range, kg
  v = 45.5, ka = 0.20                             # L, /h
)
# Pregnancy: CL/F x 1.39 (Bouillon-Pichault 2009; Fauchet 2015)
LOPINAVIR_PREGNANCY_CL <- 1.39
# Schipani's cohort: 82% of 375 men, median 72 kg and 40 years; heights from
# NCD-RisC (UK, born 1969) less their loss with age
LOPINAVIR_COHORT <- list(groups = list(
  list(weight = 72, age = 40, men = 308, women = 0, height = 176.5),
  list(weight = 72, age = 40, men = 0, women = 67, height = 163.0)))

#' Lopinavir with ritonavir, oral (Schipani 2012), a component of Kaletra
#'
#' One compartment, apparent oral parameters, boosted by ritonavir; a
#' component of Kaletra, see the header of \code{R/drugs_lopinavir.R}.
#'
#' @inheritParams cefazolin
#' @param pregnant TRUE for a woman in late pregnancy
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
lopinavir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                      pregnant = FALSE)
{
  p <- LOPINAVIR_SCHIPANI
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, LOPINAVIR_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wHeld <- min(max(pkW, p$weightMin), p$weightMax)
  cl <- p$cl + p$clWeight * (wHeld - p$weightRef)               # L/h
  if (pkW < p$weightMin) cl <- cl * (pkW / p$weightMin)^0.75
  if (isTRUE(pregnant)) cl <- cl * LOPINAVIR_PREGNANCY_CL

  default <- list(
    v1  = p$v * size$volume,
    v2  = 1,                                 # placeholder: one compartment
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = 1,                  # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Schipani A et al., Antivir Ther 2012;17:861-868 (375 adults with HIV on ",
    "lopinavir/ritonavir 400/100 mg): one compartment, CL/F 5.67 L/h + 0.0457 ",
    "L/h/kg x (WT - 72) in SLCO1B1 521TT, V/F 45.5 L, ka 0.20 /h. ",
    "https://doi.org/10.3851/IMP2095")
  if (isTRUE(pregnant))
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("CL/F x ", LOPINAVIR_PREGNANCY_CL),
      paste0("Bouillon-Pichault M et al., J Antimicrob Chemother 2009;63:1223-1232; ",
             "Fauchet F et al., Antimicrob Agents Chemother 2015;59:5727-5735. ",
             "https://doi.org/10.1128/AAC.00863-15")))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no verified therapeutic range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
