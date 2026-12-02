# -----------------------------------------------------------------------------
# Clopidogrel (Plavix), oral, and its active thiol metabolite H4:
# Danielak 2017
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of clopidogrel (the label's strength, as the base), concentrations in ng/mL
# of clopidogrel and of the H4 thiol metabolite in plasma.  Concentration
# only: the irreversible inhibition of the platelet P2Y12 receptor, and the
# platelet turnover that ends it, are not modelled.  Drafted by Claude Code,
# 2026-12-02, at the request of Steven L. Shafer; the outpatient top-200 list
# of docs/library-expansion/plan.csv, rank 45.
#
# SOURCE
# ======
# Danielak D, Karazniewicz-Lada M, Komosa A, Burchardt P, Lesiak M, Kruszyna
# L, Graczyk-Szuster A, Glowka F.  Influence of genetic co-factors on the
# population pharmacokinetic model for clopidogrel and its active thiol
# metabolite.  Eur J Clin Pharmacol 2017;73:1623-1632 (PMID 28914344, doi
# 10.1007/s00228-017-2334-z).  Read on the PDF from the archive on
# 2026-12-02 (pages 4 and 5, Table 1, Fig. 1 and Table 2, on the page
# images); carded (papers/digests/PMID_28914344.md).  The Online Resource
# (covariate steps, diagnostic plots) was not read; no number below comes
# from it.
#
# 63 Polish patients before elective coronarography or PCI, on clopidogrel
# 75 mg daily for at least 7 days (steady state), sampled 0.5-4 h after the
# morning dose on the day of the procedure; 42 men and 21 women, age 65.4 +/-
# 10.5 years, weight 79.1 +/- 14.0 kg, BMI 28.4; 73% on a proton pump
# inhibitor (93.5% of them pantoprazole), 95% on a statin (Table 1).  HPLC-
# MS/MS of total plasma clopidogrel and the derivatised H4 isomer, "adjusted
# to the mass equivalent of the parent compound" (p. 1626).
#
# Structure (Fig. 1 and the text): a depot absorbed at k12 into one
# compartment of clopidogrel (V2/F), eliminated at CL/F; the fraction FM of
# that clearance forms H4, one compartment (V3/F) cleared at Q2/F.  F is a
# relative bioavailability fixed at 1, so every parameter is apparent.
# Table 2, final model:
#
#     k12  = 0.592 /h        V2/F = 7660 L      CL/F = 14,500 L/h
#     FM   = 0.045           V3/F = 4.89 L      Q2/F = 252 L/h  (H4's clearance)
#     FM x (1 - 0.45) in a carrier of CYP2C19*2
#
# Fig. 1 labels the branches the other way round (FM x CL to "Elimination",
# (1 - FM) x CL/F to H4), but the text defines FM as "a fraction of
# clopidogrel converted to H4" and its AUC equation, AUC_H4 = FM F D / CL_H4,
# reproduces the paper's own H4 exposure only that way: 0.045 x 75 mg / 252
# L/h = 13.4 ng.h/mL against the 13.58 +/- 7.10 ng.h/mL of the patients
# without CYP2C19*2 (Results), where (1 - FM) would give 284.  So the text is
# followed and the figure taken as mislabelled.
#
# H4 IS IN CLOPIDOGREL EQUIVALENTS.  The H4 concentrations were adjusted to
# the parent's mass, so the model was fitted in mass with no molecular-weight
# ratio (mwRatio 1), and the H4 curve is in ng/mL of clopidogrel equivalents
# (H4 itself, C16H16ClNO4S at about 355.8 g/mol against clopidogrel's 321.8,
# would read about 11% higher).
#
# THE LABEL'S PEAKS ARE HIGHER (the unfitted check; a [decision] for Shafer
# on the card).  PLAVIX (NDA 020839, revised 5/2025), Table 3: in healthy
# normal metabolisers the active metabolite's Cmax is 13 (SD 7) ng/mL on day
# 5 of 75 mg daily and 32 (21) ng/mL in the 24 h after a 300 mg loading dose.
# This model gives 4.7 and 18.7 ng/mL (2.8- and 1.7-fold lower), with its
# H4 peak at 0.9 h, where the label says 30 to 60 minutes.  Its AUC is its
# source's (above); the label prints no AUC to compare.  The label also says
# that the active metabolite is not dose-proportional (4-fold the dose, 2.0-
# fold the Cmax and 2.7-fold the AUC), which a linear model fitted at 75 mg
# cannot carry.  Danielak's patients were older, on chronic therapy and most
# on a PPI; its sampling (17 full profiles, 46 patients with two samples
# within 4 h) constrains the absorption rate weakly.  The difference is
# stated here and on the help page, not absorbed into a parameter.
#
# COVARIATES
# ==========
# CYP2C19.  The source fitted the presence of a *2 allele (20 carriers, all
# *1/*2; no poor metaboliser was studied, Table 1) on FM.  The Patient
# Profile's CYP 2C19 field is a phenotype: "intermediate" takes the carrier
# factor 0.55, and "normal", "rapid" and "ultrarapid" none (*17 was tested
# and not retained).  A poor metaboliser (two non-functional alleles), whom
# the source did not study, takes a third of the normal FM, from the label
# (Steven L. Shafer, 2026-12-02: "Give poor metabolisers a third, as the
# label says"): PLAVIX Table 3, ten healthy subjects per phenotype, has the
# poor metabolisers' active-metabolite Cmax at 11/32, 17/44, 4/13 and 7/19
# of the normal metabolisers' (0.34, 0.39, 0.31, 0.37) after 300 and 600 mg
# loading doses and on day 5 of 75 and 150 mg.  H4's own disposition is
# taken as unchanged, so a third of FM is a third of the H4 peak and AUC.
# The label's intermediate metabolisers sit at 0.72 to 0.95 of normal, above
# Danielak's 0.55, which is kept as the fitted value.
#
# BODY SIZE ANCHOR.  No size covariate was retained (age, weight, BMI and
# sex were tested), so every volume and clearance takes the fat-free-mass
# factors anchored at Danielak's cohort (docs/weight-adjustment.md):  the
# men and women entered separately at the group means the paper used to
# impute the missing weights (82.3 kg and BMI 26.90 for the men, 73.5 kg
# and 29.88 for the women, p. 1626), heights from those BMIs, and the
# cohort's mean age of 65.4 years.  The absorption rate and FM are not
# scaled.  With the switch off the published values are used as printed.
#
# CATEGORY.  Listed with the anticoagulants as an antiplatelet drug (Steven
# L. Shafer, 2026-12-02), so it carries their research-use caution and a row
# in inst/extdata/anticoagulantRegistry.csv (data-raw/anticoagulantRegistry.R).
#
# PREGNANCY.  No pharmacokinetic study of clopidogrel in pregnant women was
# found; nothing is applied (pregnancyRegistry).
#
# References
# ----------
# Danielak D et al., Eur J Clin Pharmacol 2017;73:1623-1632.
#   https://doi.org/10.1007/s00228-017-2334-z
# PLAVIX (clopidogrel bisulfate) tablets, US prescribing information,
#   Sanofi-Aventis, NDA 020839, revised 5/2025.
# -----------------------------------------------------------------------------
CLOPIDOGREL_KA      <- 0.592    # /h, k12
CLOPIDOGREL_V       <- 7660     # L, V2/F
CLOPIDOGREL_CL      <- 14500    # L/h, CL/F
CLOPIDOGREL_FM      <- 0.045    # fraction of CL/F forming H4
CLOPIDOGREL_FM_CYP2C19_STAR2 <- -0.45   # FM x (1 + COV) in a *2 carrier
CLOPIDOGREL_FM_CYP2C19_POOR  <- 1 / 3   # FM x 1/3 in a poor metaboliser (label)
CLOPIDOGREL_H4_V    <- 4.89     # L, V3/F
CLOPIDOGREL_H4_CL   <- 252      # L/h, Q2/F

# Danielak's cohort by sex (Table 1 and the imputation means, p. 1626)
CLOPIDOGREL_COHORT <- list(groups = list(
  list(weight = 82.3, bmi = 26.90, age = 65.4, men = 42, women = 0),
  list(weight = 73.5, bmi = 29.88, age = 65.4, men = 0, women = 21)))

clopidogrelSize <- function(weight, height, age, sex, adjustToFFM)
  pkSizeFactors(weight, height, age, sex, adjustToFFM,
                legacyVolume = 1, legacyClearance = 1,
                cohort = do.call(cohortSizeFactors, CLOPIDOGREL_COHORT))

#' Clopidogrel, oral, forming its active thiol metabolite H4 (Danielak 2017)
#'
#' One compartment of clopidogrel with first-order absorption, 4.5\% of
#' whose clearance forms the H4 thiol metabolite (\code{clopidogrelH4}),
#' less in an intermediate or poor CYP2C19 metaboliser.  See the header of
#' \code{R/drugs_clopidogrel.R}.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM when \code{TRUE}, scale the volumes and clearances by
#'   fat-free mass, anchored at the source's cohort
#' @param cyp2c19 CYP2C19 phenotype, one of \code{CYP2C19_VALUES};
#'   "intermediate" takes the source's CYP2C19*2 carrier factor (0.55),
#'   "poor" a third, from the label
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
clopidogrel <- function(weight, height, age, sex, adjustToFFM = TRUE,
                        cyp2c19 = CYP2C19_DEFAULT)
{
  if (!(length(cyp2c19) == 1 && cyp2c19 %in% CYP2C19_VALUES))
    stop("Invalid cyp2c19 for clopidogrel: ", paste(cyp2c19, collapse = ", "))
  size <- clopidogrelSize(weight, height, age, sex, adjustToFFM)
  fm <- CLOPIDOGREL_FM * (
    if (identical(cyp2c19, CYP2C19_POOR)) CLOPIDOGREL_FM_CYP2C19_POOR
    else if (identical(cyp2c19, CYP2C19_INTERMEDIATE)) 1 + CLOPIDOGREL_FM_CYP2C19_STAR2
    else 1)

  v1  <- CLOPIDOGREL_V * size$volume
  cl1 <- CLOPIDOGREL_CL * size$clearance / 60
  default <- list(
    v1  = v1,
    v2  = 1,
    v3  = 1,
    cl1 = cl1,
    cl2 = 0,
    cl3 = 0,
    ka_PO = CLOPIDOGREL_KA / 60,
    bioavailability_PO = 1,     # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Danielak D et al., Eur J Clin Pharmacol 2017;73:1623-1632 (63 patients ",
      "before coronarography or PCI on clopidogrel 75 mg daily): one compartment, ",
      "ka 0.592 /h, CL/F 14,500 L/h, V/F 7660 L; FM ", sprintf("%.4g", fm),
      " of CL/F forms the H4 thiol metabolite (0.045, x 0.55 in a carrier of ",
      "CYP2C19*2, taken for intermediate metabolisers; x 1/3 in poor metabolisers, ",
      "from the Plavix label); volumes ",
      "and clearances anchored at the cohort by fat-free mass. ",
      "https://doi.org/10.1007/s00228-017-2334-z"),
    metabolite = list(
      name              = "clopidogrelH4",
      kFormation        = fm * cl1 / v1,
      firstPassFraction = 0,
      mwRatio           = 1             # H4 fitted in clopidogrel equivalents
    )
  )
}

#' Clopidogrel's active thiol metabolite H4 (Danielak 2017)
#'
#' Formed from \code{clopidogrel} and not dosed: one compartment, V/F 4.89 L
#' and CL/F 252 L/h at Danielak's cohort, in ng/mL of clopidogrel
#' equivalents.  See the header of \code{R/drugs_clopidogrel.R}.
#'
#' @inheritParams clopidogrel
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
clopidogrelH4 <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- clopidogrelSize(weight, height, age, sex, adjustToFFM)
  default <- list(
    v1  = CLOPIDOGREL_H4_V * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = CLOPIDOGREL_H4_CL * size$clearance / 60,
    cl2 = 0,
    cl3 = 0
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
      "Danielak D et al., Eur J Clin Pharmacol 2017;73:1623-1632 (the H4 thiol ",
      "metabolite formed from clopidogrel: one compartment, V/F 4.89 L, CL/F ",
      "252 L/h, anchored at the cohort by fat-free mass; in ng/mL of clopidogrel ",
      "equivalents). https://doi.org/10.1007/s00228-017-2334-z")
  )
}
