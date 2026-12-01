# -----------------------------------------------------------------------------
# Zidovudine, intravenous and oral (Retrovir): Fauchet 2014
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of zidovudine (the label's and the source's basis; no salt), concentrations
# in mcg/mL (= mg/L) of zidovudine in plasma.  Concentration only.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer ("go on to
# zidovudine"; docs/library-expansion/plan.csv, Antivirals: "IV zidovudine in
# labour").  Every number below was read on the PDF Shafer supplied
# (2026-11-30): Table 1, Figure 1 and the Methods and Results.
#
# SOURCE
# ======
# Fauchet F, Treluyer JM, Valade E, Benaboud S, Pannier E, Firtion G, Foissac
# F, Bouazza N, Urien S, Hirt D.  Maternal and fetal zidovudine
# pharmacokinetics during pregnancy and labour: too high dose infused at
# labour?  Br J Clin Pharmacol 2014;78:1387-1396 (PMID 25040510, doi
# 10.1111/bcp.12459).  195 HIV-infected women aged 16-59 years (median 33),
# weighing 41-110 kg (median 72), in Paris: 74 in active labour (median 38
# weeks; 2 mg/kg intravenously over the first hour of labour, then 1 mg/kg/h
# to delivery), 56 pregnant (median 27 weeks) and 89 not pregnant, both on
# 250 or 300 mg twice daily by mouth; 273 maternal and 79 cord-blood
# concentrations; NONMEM, FOCE-I.  Table 1, final model:
#
#     one compartment, first-order absorption and elimination
#     CL    131 L/h    (absolute: oral and intravenous data together)
#     V     188 L
#     F     0.56       (FRAC, the oral bioavailability)
#     ka    2.86 /h    (fixed, from Panhard 2007, Eur J Clin Pharmacol
#                       63:1019-1029, Table 5's final model, read on the PDF
#                       Shafer supplied)
#
# Body weight, age, gestational age, pregnancy and delivery (labour) were
# tested on CL and V and none was significant; an allometric model did not
# improve the fit.  So pregnancy, labour and the non-pregnant state share one
# set of parameters, and the model applies with Pregnant ticked or not.
#
# The cord blood was modelled as a virtual compartment of negligible volume
# (k1F 1.21 /h, kF1 0.946 /h, a steady-state fetal-to-maternal ratio of 1.28),
# which does not change the mother's curve.  It is not plotted.
#
# BODY SIZE.  The source has no size covariate, so its clearance and volume
# are scaled by fat-free mass (AGENTS.md, Every parameter is scaled), anchored at the
# cohort: 195 women at the median 72 kg and 33 years, height 164.1 cm
# (NCD-RisC, French women born in 1981, less their loss with age).  With the
# switch off the published values are used at every weight.  Children are an
# extrapolation by fat-free mass: Fauchet 2013 (Antimicrob Agents Chemother
# 57:4801-4808, 247 children 0.15-18 years, oral only) is the children's
# model, a [decision] for Shafer whether to make the two a model group
# (R/modelSelection.R), which would need an intravenous route for children
# that Fauchet 2013 does not have.  Neither covers neonates.
#
# CHECKS
#   * The source's own: 300 mg twice daily gives AUC(0-24 h) 2 x 300 x 0.56 /
#     131 = 2.56 mg.h/L; the source reports a median individual AUC(0-24 h)
#     of 2.77 in non-pregnant women and 2.50 in pregnant women.  Half-life
#     188 ln 2 / 131 = 0.99 h; the source's median individual half-life 1 h.
#   * The labour infusion (2 mg/kg over 1 h, then 1 mg/kg/h) at 72 kg reaches
#     72 / 131 = 0.55 mg/L, the plateau of the source's Figure 3A.
#   * The Retrovir label (section 12.3, Table 7): systemic clearance 1.6 +/-
#     0.6 L/h/kg (this model 1.82 at 72 kg), volume 1.6 +/- 0.6 L/kg (this
#     model 2.6), oral bioavailability 64 +/- 10% (this model 56%),
#     elimination half-life 0.5 to 3 h.
#   * Panhard 2007's adults on indinavir: CL/F 124 L/h, against this model's
#     131 / 0.56 = 234 L/h; Panhard's patients on nelfinavir cleared it 2.24
#     times faster (Table 5), so the difference is in the co-treatment, which
#     neither model applies to a patient here.
#   All pinned in tests/testthat/test-drugs-zidovudine.R.
#
# NOT MODELLED.  The intracellular triphosphate (the active moiety), the
# glucuronide, renal impairment (the label: clearance falls, dose 100 mg every
# 6 to 8 hours below a creatinine clearance of 15 mL/min) and interactions.
#
# PREGNANCY.  Fitted in pregnant and labouring women with no pregnancy
# effect; see the pregnancy registry.
#
# References
# ----------
# Fauchet F et al., Br J Clin Pharmacol 2014;78:1387-1396.
#   https://doi.org/10.1111/bcp.12459
# Panhard X et al., Eur J Clin Pharmacol 2007;63:1019-1029.
#   https://doi.org/10.1007/s00228-007-0337-x
# Retrovir (zidovudine) capsules, oral solution and injection, US prescribing
#   information, ViiV Healthcare.
# -----------------------------------------------------------------------------
ZIDOVUDINE_CL  <- 131     # L/h
ZIDOVUDINE_V   <- 188     # L
ZIDOVUDINE_F   <- 0.56
ZIDOVUDINE_KA  <- 2.86    # /h
ZIDOVUDINE_COHORT <- list(weight = 72, age = 33, men = 0, women = 195, height = 164.1)

#' Zidovudine, intravenous and oral (Fauchet 2014)
#'
#' One compartment with first-order absorption; see the header of
#' \code{R/drugs_zidovudine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
zidovudine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, ZIDOVUDINE_COHORT))
  default <- list(
    v1  = ZIDOVUDINE_V * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = ZIDOVUDINE_CL * size$clearance / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = ZIDOVUDINE_KA / 60,
    bioavailability_PO = ZIDOVUDINE_F,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Fauchet F et al., Br J Clin Pharmacol 2014;78:1387-1396 (195 women, pregnant, ",
    "not pregnant and in labour): one compartment, CL 131 L/h, V 188 L, F 0.56, ka ",
    "2.86 /h (Panhard 2007); no covariates. https://doi.org/10.1111/bcp.12459")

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
