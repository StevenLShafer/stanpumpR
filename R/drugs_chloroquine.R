# -----------------------------------------------------------------------------
# Chloroquine: oral, two compartments, whole blood (Abd-Rahman 2020)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg,
# concentrations in ng/mL of chloroquine (base) in WHOLE BLOOD.  Concentration
# only: no effect is plotted.  Drafted by Claude Code, 2026-11-29, on the
# weekly library-expansion run requested by Steven L. Shafer
# (docs/library-expansion/plan.csv, Antimalarials).  The candidate came through
# the nlmixr2lib cross-check (docs/nlmixr2lib/); nlmixr2lib's files were not
# used, and every number below was read on the PDF.
#
# SOURCE
# ======
# Abd-Rahman AN, Marquart L, Gobeau N, Kummel A, Simpson JA, Chalon S, Mohrle
# JJ, McCarthy JS.  Population pharmacokinetics and pharmacodynamics of
# chloroquine in a Plasmodium vivax volunteer infection study.  Clin Pharmacol
# Ther 2020;108:1055-1066 (PMID 32415986; card papers/digests/PMID_32415986.md;
# read on the PDF, Table 2 on the page image).  24 healthy adults in Brisbane
# (13 men, 11 women; Table 1: 25.6 years, 73.3 kg, 175.8 cm, BMI 23.7)
# inoculated with blood-stage P. vivax and given chloroquine phosphate
# (Avloclor) by mouth over 3 days: 620 mg base, then 310 mg base at 6, 24 and
# 48 hours (Table 1).  Chloroquine was measured by LC-MS/MS in plasma and in
# whole blood at 13 times to 480 hours; the two matrices were modelled
# separately (Monolix).
#
# Table 2, whole blood (typical values; F fixed at 100%, so every value is
# apparent, per F):
#
#     ka      = 0.574 /h     (RSE 18%)
#     CL/F    = 8.96 L/h     (RSE 5%)
#     Vc/F    = 560 L        (RSE 9%)
#     Q1/F    = 38.5 L/h     (RSE 11%)
#     Vp1/F   = 1230 L       (RSE 6%)
#
# and in plasma ka 0.943 /h, CL/F 54.6 L/h, Vc/F 2930 L, Q1/F 47.2 L/h, Vp1/F
# 4700 L.  Whole-blood concentrations were about 5.9 times those in plasma (the
# Results), which is why every whole-blood volume and clearance is about a
# sixth of the plasma one.  No covariate (age, sex, weight) was retained.  CL/F
# is the parent's whole clearance: 18% of it is assumed to form
# desethylchloroquine (FM, fixed from urinary recovery for identifiability).
#
# WHICH MATRIX.  Whole blood, for three reasons: the WHO recommends whole blood
# for measuring chloroquine (the paper's Discussion), the library's other
# 4-aminoquinoline, hydroxychloroquine (Carmichael 2003), is in whole blood, so
# the two can be compared on one scale, and the paper's own EC50 for parasite
# killing is a whole-blood value taken from the literature (0.28 umol/L, the
# plasma one being assumed to be a sixth of it).  The curve must not be
# compared with a plasma or serum level.
#
# WHICH SOURCE.  nlmixr2lib's largest chloroquine model is Hoglund 2016 (75
# patients with vivax malaria on the Thai-Myanmar border, PMID 26928448).  Its
# card records three unresolved problems: its dose basis (phosphate in the
# abstract, base in the Methods), its matrix (plasma in the Methods, whole blood
# in the abstract and assay) and a misaligned Table 1 for the metabolite.  The
# parent model of Abd-Rahman 2020 has none of these: every dose is stated in
# base, each matrix was fitted on its own, and Table 2 is unambiguous.  So the
# program uses it.  Its subjects were healthy volunteers with a low, induced
# parasitaemia, not patients with clinical malaria.
#
# WHAT THE MODEL CAN AND CANNOT SHOW.  Chloroquine's terminal half-life is one
# to two months (White 1985, Clin Pharmacokinet 10:187, a review: "6 to 50
# days").  Sampling ended at 480 hours (20 days), so the model sees the
# distribution phase and a middle phase, and its terminal half-life is 154 h,
# 6.4 days (the paper's own post hoc median in whole blood, 156 h).  Over a 3-day
# course and the weeks after it, the curve is the cohort's; for weekly
# prophylaxis over months it reaches steady state too soon and too low, and
# after the last dose it falls too fast.  The help page says so.
#
# DOSE BASIS.  The paper states its basis: the phosphate doses were multiplied
# by 0.62 to give base, and every dose in Table 1 is base.  The US products are
# labelled as chloroquine phosphate ("500 mg of chloroquine phosphate USP,
# equivalent to 300 mg chloroquine base", the label's arithmetic rounding 0.62
# to 0.60), and adults are dosed in mg of the phosphate.  So doses are entered
# as the phosphate, as labelled (AGENTS.md, Dose basis), and the model runs in
# base: each dose x 0.62, the paper's own factor, carried in the oral
# bioavailability.  The concentrations are of the base, as the assay's are.
# The label doses children in mg of BASE per kg; no per-kg unit is offered,
# because a unit of the phosphate per kg would be misread as the label's base
# per kg (a 1.6-fold error), and the help page says how to enter a child's dose.
#
# ROUTE.  Oral only, the only US product.
#
# BODY SIZE ANCHOR.  No size covariate was retained (weight, as an allometric
# term, was tested), so CL, Vc, Q and Vp take the fat-free-mass factors
# anchored at the source's cohort (Steven L. Shafer, 2026-11-18 and 2026-11-19,
# docs/weight-adjustment.md): Table 1's 13 men and 11 women, 73.3 kg, 175.8
# cm, 25.6 years (one mean height printed for both sexes, used for both).  With
# the switch off the published values are used for every patient.  ka is not a
# size quantity.
#
# RENAL AND HEPATIC FUNCTION: the label says that slightly more than half of
# the urinary drug products are unchanged chloroquine, and warns of
# accumulation in hepatic and renal disease without a number.  The model has no
# term for either.
#
# PREGNANCY: recorded, not applied (inst/extdata/pregnancyRegistry.csv).  Three
# controlled studies disagree (Salman 2017 and Karunajeewa 2010 read in full,
# Lee 2008 in its abstract), and the two population models with a pregnancy
# covariate are of plasma in parasitemic women given a partner drug, where this
# model is whole blood in healthy volunteers.
#
# CHECKS (the published values, switch off)
# =========================================
# The paper's regimen (620 mg base, then 310 mg at 6, 24 and 48 hours, i.e.
# 1000 mg and 500 mg of the phosphate), against Table 2's post hoc medians in
# whole blood (not an independent check: the same data): AUC to infinity 1550
# mg / 8.96 L/h = 173 mg.h/L = 541 umol.h/L at 319.8 g/mol, against the median
# 509 (range 326-856); the model's terminal half-life 154 h against the median
# 156 h (124-212); the first dose's peak 802 ng/mL at 4.0 h against the median
# tmax 4.0 h (2.0-5.5); the course's highest level 1029 ng/mL (3.22 umol/L) at
# 8.4 h, after the second dose, against the median Cmax 2.83 umol/L
# (1.29-4.49).  The medians of individual estimates are not the typical
# patient's values, so these agree as closely as they can be expected to.
#
# References
# ----------
# Abd-Rahman AN et al.  Clin Pharmacol Ther 2020;108:1055-1066.
#   https://doi.org/10.1002/cpt.1893
# CHLOROQUINE PHOSPHATE tablets, prescribing information, Rising Pharma, ANDA
#   090612 (DailyMed setid 06c69e2b-211b-4746-9f3a-f86d36520570, 2026-11-02).
# -----------------------------------------------------------------------------
CHLOROQUINE_KA  <- 0.574    # /h, Table 2, whole blood
CHLOROQUINE_CL  <- 8.96     # L/h
CHLOROQUINE_VC  <- 560      # L
CHLOROQUINE_Q   <- 38.5     # L/h
CHLOROQUINE_VP  <- 1230     # L
# mg of chloroquine base in a mg of the phosphate: the paper's own factor (the
# label's 300 mg in a 500 mg tablet rounds it to 0.60)
CHLOROQUINE_BASE_PER_PHOSPHATE <- 0.62

# Abd-Rahman 2020, Table 1 (see BODY SIZE ANCHOR)
CHLOROQUINE_COHORT <- list(weight = 73.3, height = 175.8, age = 25.6,
                           men = 13, women = 11)

#' Chloroquine pharmacokinetics (oral)
#'
#' Two compartments with first-order absorption, in whole blood (Abd-Rahman
#' 2020, healthy adults in a Plasmodium vivax volunteer infection study); see
#' the header of the file.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
chloroquine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, CHLOROQUINE_COHORT))

  default <- list(
    v1  = CHLOROQUINE_VC * size$volume,
    v2  = CHLOROQUINE_VP * size$volume,
    v3  = 1,
    cl1 = CHLOROQUINE_CL * size$clearance / 60,
    cl2 = CHLOROQUINE_Q * size$clearance / 60,
    cl3 = 0,
    ka_PO = CHLOROQUINE_KA / 60,
    bioavailability_PO = CHLOROQUINE_BASE_PER_PHOSPHATE,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Abd-Rahman AN, Marquart L, Gobeau N, et al., Clin Pharmacol Ther 2020;108:1055-1066, ",
      "Table 2, whole blood (24 healthy adults in a P. vivax volunteer infection study): ",
      "two compartments, CL/F 8.96 L/h, Vc/F 560 L, Q/F 38.5 L/h, Vp/F 1230 L, ka 0.574 /h; ",
      "no covariates; doses as chloroquine phosphate, the model in base (x 0.62); ",
      "whole blood, not plasma or serum (about six times higher); sampled to 20 days, so ",
      "the terminal half-life of one to two months is not seen and the curve falls too ",
      "fast after weeks of dosing. https://doi.org/10.1002/cpt.1893")
  )
}
