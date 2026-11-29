# -----------------------------------------------------------------------------
# Alteplase: two compartments, intravenous (Activase)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg,
# concentrations in mcg/mL (mg/L).  Concentration only: no fibrinogen,
# plasminogen or clot-lysis endpoint is plotted, and the patient's own t-PA
# (a few ng/mL) is not: the curve is the infused alteplase alone.  Drafted by
# Claude Code, 2026-11-29, at the request of Steven L. Shafer
# (docs/library-expansion/plan.csv, Biologics (surgery)); his decisions of
# 2026-11-29: Tanswell 1992 as the source, the antigen assay, the infused drug
# only.  Filed as a thrombolytic under Anticoagulants, as tenecteplase is.
#
# SOURCE
# ======
# Tanswell P, Tebbe U, Neuhaus KL, Glasle-Schwarz L, Wojcik J, Seifried E.
# Pharmacokinetics and fibrin specificity of alteplase during accelerated
# infusions in acute myocardial infarction.  J Am Coll Cardiol 1992;19:1071-5
# (PMID 1372625).  Ten patients with acute myocardial infarction (9 men and
# 1 woman, Gottingen and Ulm), given the accelerated ("front-loaded") regimen:
# 15 mg bolus, 50 mg over 30 min, 35 mg over 60 min.  Each patient's plasma
# curve was fitted by two compartments, baseline subtracted.  Read on the PDF
# (Table 1 on the page image), 2026-11-29.  No population model of alteplase
# was found (PubMed, 2026-11-29); the model is the mean of the individual fits.
#
# Table 1, antigen (ELISA) and activity (chromogenic), mean +/- SD:
#
#                      antigen        activity
#     CL (mL/min)      572 +/- 132    829 +/- 183
#     t1/2 alpha (min) 3.5 +/- 1.4    3.3 +/- 0.9
#     t1/2 beta (min)  72 +/- 68      88 +/- 68
#     AUC alpha (%)    85 +/- 15      88 +/- 19
#     V1 (L)           3.4 +/- 1.5    4.4 +/- 1.1
#     Vss (L)          8.4 +/- 5      9.2 +/- 5.3
#
# THE ANTIGEN ASSAY (Shafer, 2026-11-29): the ELISA reads alteplase bound to
# its plasma inhibitors (alpha2-antiplasmin, PAI-1) as well as free, the
# activity assay only the free, active enzyme, so the activity curve clears
# faster.  The antigen is what the label's clearance (12.3) and the other
# studies report.
#
# DERIVATION: V1, Vss, CL and the terminal half-life close two compartments
# exactly (twoCompartmentFromTerminal(), R/prothrombinComplex.R):
#
#     k10 = CL/V1 = 0.168 /min, r = Vss/V1, beta = ln2/72 min
#     k21 = beta (k10 - beta)/(k10 - beta r) = 0.0106 /min
#     k12 = k21 (r - 1) = 0.0155 /min
#
# giving V1 3.4 L, V2 5.0 L, CL 0.572 L/min, Q 0.0529 L/min.  The model then
# predicts what it was not told: an alpha half-life of 3.75 min (printed 3.5)
# and an alpha share of the bolus area of 91% (printed 85 +/- 15).  The four
# means come from ten separate fits, so the derived set is the model of a
# patient with mean parameters, not the mean of the patients' curves.
#
# CLEARANCE DEPENDS ON THE REGIMEN (the paper's own finding, p. 1074): the
# same assays gave 380 mL/min during the standard regimen (100 mg over 3 h,
# Seifried 1989), 572 during the accelerated, p < 0.001, in patients with
# similar baseline characteristics; the authors could not explain it ("other
# yet undetermined factors ... through specific uptake in the liver").  The
# label (12.3) gives the range, 380-570 mL/min.  So this model, fitted to the
# accelerated regimen, will under-predict the concentrations of the slower
# regimens (the stroke and pulmonary embolism doses) by up to a third.  Not
# corrected: nothing says which regimen a patient's clearance follows, and the
# accelerated regimen's concentrations are the highest a patient reaches.
#
# CROSS-CHECK: Tanswell 1989 (PMID 2503283, read on the PDF 2026-11-29),
# 18 healthy men given 0.25 or 0.5 mg/kg over 30 min, antigen, pooled: CL
# 620 mL/min, Vc 4.4 L, Vss 8.1 L, alpha half-life 4.4 min, beta 35-40 min.
# The clearances agree within 8%.  The volumes and the terminal half-life
# differ the way AGENTS.md says to expect (comparing sources: only clearance
# is real); 1989's later samples were below its assay's limit sooner.
#
# BODY SIZE: the published values are absolute and carry no size covariate,
# so they belong to the source's cohort (Steven L. Shafer, 2026-11-18;
# docs/weight-adjustment.md, Anchoring at the source's cohort): 79 kg, 56
# years, 9 men and 1 woman.  No height or BMI is printed.  Each sex's is
# taken from the German heights already recorded for droperidol (NCD-RisC,
# eLife 2016, born 1942, less the loss with age): 174.3 cm for men, 162.2 for
# women.  Tanswell's patients were born about 1934, and NCD-RisC's 1934
# German heights could not be reached here (papers/pending-work.csv); a
# cohort 2 cm shorter moves the factors by 1.2% (volume) and 0.9%
# (clearance).  With the switch off the published values are used as printed
# (legacy factors 1).
#
# PREGNANCY: no pharmacokinetic study (inst/extdata/pregnancyRegistry.csv);
# the label (8.1) says the published data are insufficient.
# BAND AND THRESHOLD: none; alteplase is dosed by weight, and no therapeutic
# range is established for its plasma concentration.
# DOSE BASIS: alteplase, mg, as Activase is labelled (100 mg = 58 million IU)
# and as the paper dosed it.
#
# References
# ----------
# Tanswell P et al., J Am Coll Cardiol 1992;19:1071-5.
#   https://doi.org/10.1016/0735-1097(92)90297-z
# Tanswell P et al., Clin Pharmacol Ther 1989;46:155-62.
#   https://doi.org/10.1038/clpt.1989.120
# ACTIVASE (alteplase) prescribing information, BLA 103172.
# -----------------------------------------------------------------------------

ALTEPLASE_CL  <- 0.572   # L/min, antigen (Table 1)
ALTEPLASE_V1  <- 3.4     # L
ALTEPLASE_VSS <- 8.4     # L
ALTEPLASE_HALF_LIFE <- 72  # min, terminal
ALTEPLASE_COHORT <- list(groups = list(
  list(weight = 79, height = 174.3, age = 56, men = 9, women = 0),
  list(weight = 79, height = 162.2, age = 56, men = 0, women = 1)))

#' Alteplase pharmacokinetics (intravenous)
#'
#' Two compartments derived from the mean antigen parameters of ten patients
#' with acute myocardial infarction (Tanswell 1992); see the header of the
#' file.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
alteplase <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, ALTEPLASE_COHORT))
  set <- twoCompartmentFromTerminal(ALTEPLASE_V1, ALTEPLASE_VSS, ALTEPLASE_CL,
                                    ALTEPLASE_HALF_LIFE)
  default <- list(
    v1  = set$v1 * size$volume, v2 = set$v2 * size$volume, v3 = 1,
    cl1 = set$cl * size$clearance, cl2 = set$q * size$clearance, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Tanswell 1992 (accelerated regimen in 10 patients with acute myocardial ",
    "infarction, antigen ELISA): two compartments derived from the mean CL ",
    "572 mL/min, V1 3.4 L, Vss 8.4 L and terminal half-life 72 min (V2 5.0 L, ",
    "Q 52.9 mL/min), at the cohort's 79 kg. The clearance during the slower ",
    "standard regimen was 380 mL/min (label 380-570). Infused alteplase only, ",
    "concentration only. https://doi.org/10.1016/0735-1097(92)90297-z")

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = reference
  )
}
