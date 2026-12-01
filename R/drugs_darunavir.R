# -----------------------------------------------------------------------------
# Darunavir, boosted, oral (Prezista with ritonavir; Prezcobix, Symtuza with
# cobicistat): Stillemans 2021
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of darunavir (the label's basis: Prezista's tablets are darunavir
# ethanolate labelled as darunavir), concentrations in mcg/mL (= mg/L) of
# total darunavir in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-12-01, at the request of Steven L. Shafer ("go on to darunavir";
# docs/library-expansion/plan.csv, Antivirals).  Every number below was read
# on the PDF of Stillemans 2021 (the archive's PMID_33175180.pdf, Table 2 on
# its page image) and in the full text of Stillemans 2020 (PubMed Central,
# PMC7862523), which defines the model and its covariate equations.
#
# SOURCES
# =======
# Stillemans G, Belkhir L, Vandercam B, Vincent A, Haufroid V, Elens L.
# Optimal sampling strategies for darunavir and external validation of the
# underlying population pharmacokinetic model.  Eur J Clin Pharmacol
# 2021;77:607-616 (PMID 33175180, doi 10.1007/s00228-020-03036-2).  The model
# of Stillemans 2020 (below) was validated externally in 164 ritonavir-boosted
# patients and refitted to the merged learning and validation sets, 240
# patients (127 and 164, 51 of them in both), with alpha-1 acid glycoprotein removed because it was
# not measured in the validation set.  Table 2, merged set (used here):
#
#     one compartment, first-order absorption and elimination
#     CL/F   12.4 L/h      (learning set 12.6)
#     V/F    147 L         (137)
#     ka     0.724 /h      (0.545; bootstrap 95% CI 0.371-1.419)
#     female sex on CL      -0.151   (-0.198)
#     CYP3A5*3 on CL        -0.126   (-0.192)
#     SLCO3A1 rs8027174 on V 0.697   (0.991)
#
# Stillemans G, Belkhir L, Vandercam B, Vincent A, Haufroid V, Elens L.
# Exploration of reduced doses and short-cycle therapy for darunavir/
# cobicistat in patients with HIV using population pharmacokinetic modeling
# and simulations.  Clin Pharmacokinet 2021;60:177-189 (PMID 32696441, doi
# 10.1007/s40262-020-00920-z): 127 adults in Brussels, 85.8% boosted with
# cobicistat, 91.3% on 800 mg once daily; NONMEM.  Its Methods give the
# categorical covariate as P = theta x (1 + theta_cov), 0 for the reference
# group; its Results that clearance is "21% lower in female individuals" and
# "19% higher in expressors compared with non-expressors" (1/(1 - 0.16) =
# 1.19), so the CYP3A5*3 term applies to non-expressors (*3/*3) and the
# typical CL/F is a male CYP3A5 expressor's.
#
# COVARIATES APPLIED.  Sex: CL/F x (1 - 0.151) in women.
#
# NOT APPLIED, HELD AT THE COMMONEST GENOTYPE.  The Patient Profile has no
# CYP3A5 or SLCO3A1 field.  CYP3A5 is held at *3/*3, the non-expressor, the
# commonest genotype in the source (45.7% of the learning set, 47.0% of the
# validation set) and in people of European ancestry, and the genotype the
# authors imputed where it was missing: CL/F x (1 - 0.126).  An expressor
# (*1/*1 or *1/*3, more common in people of African ancestry) clears it 14%
# faster.  SLCO3A1 is held at GG (82.7% and 77.4%), the reference: V/F 147 L.
# [decision] Whether to add a CYP3A5 field to the Patient Profile, which would
# also serve tacrolimus.  So a man's CL/F is 12.4 x 0.874 = 10.84 L/h, a
# woman's 12.4 x 0.874 x 0.849 = 9.20 L/h.
#
# BOOSTING.  Darunavir is never given alone: ritonavir or cobicistat inhibits
# its CYP3A metabolism (the label: absolute bioavailability 37% alone, 82%
# with ritonavir; intravenous clearance 32.8 L/h alone, 5.9 L/h with
# ritonavir).  The model is of BOOSTED darunavir, a dose being mg of
# darunavir taken with its booster, and it is the same for both boosters: the
# learning set was 85.8% cobicistat, the validation set all ritonavir, and the
# merged refit moved CL/F by 2%.  The booster's own concentration is not
# modelled.  Darunavir taken without a booster is not modelled.
#
# NONLINEARITY.  Total darunavir exposure rises less than in proportion to
# dose, through its binding to alpha-1 acid glycoprotein (Stillemans 2020's
# Discussion, citing its refs 23 and 47); the model is linear, fitted mostly
# at 800 mg once daily (91.3% and 67.1% of the two sets), so at 600 mg twice
# daily it predicts too little exposure.
#
# BODY SIZE.  No parameter carries a size term (weight was tested and not
# kept, which by AGENTS.md, *Every parameter is scaled*, is no reason to leave
# it fixed), so CL/F and V/F take the fat-free-mass factors anchored at the
# merged cohort, each set at its own counts (the 51 patients in both are
# counted twice, the sexes of the 240 distinct patients not being printed):
# the learning set 85 men and 42 women, median 55 years and 73
# kg (Stillemans 2020, Table 1); the validation set 105 men and 59 women,
# median 48 years, weight not printed (taken as 73 kg).  No height is printed:
# NCD-RisC's mean height at 18 for Belgium, birth year 1964 (eLife
# 2016;5:e13410, the country-by-birth-year file as read for
# R/drugs_atorvastatin.R: men 177.45, women 164.31 cm; these cohorts were born
# 1962-1971), less 0.2 cm (men) and 0.3 cm (women) per decade after 18: 176.7
# and 163.2 cm at 55, 176.9 and 163.4 cm at 48.  CL/F, which carries the
# source's sex term, is anchored at the cohort's patient of the patient's own
# sex (cohortSexSizeFactors()), V/F at the pooled patient.  With the switch
# off the published values are used at every weight.  Children (the label
# doses from 3 years and 10 kg) are an extrapolation by fat-free mass:
# Tsirizani 2024 (J Antimicrob Chemother 79:2990-2998, 59 African children
# 3.8-14.7 years, in the archive) is a children's model with an AAG term, a
# [decision] for Shafer whether to make the two a model group
# (R/modelSelection.R).
#
# CHECKS
#   * The source's own: Stillemans 2020's Table 4 simulated a median
#     AUC(0-24 h) of 76.2 mg.h/L at 800 mg once daily (with AAG, 0.88 g/L
#     median); this model gives 800 / 10.84 = 73.8 for a man and 87.0 for a
#     woman.
#   * The Prezista label (section 12.3, Table 11), ritonavir-boosted, 800 mg
#     once daily: median AUC(0-24 h) 87.9 and 87.8 mg.h/L in two trials
#     (mean C0h 2.28 and 2.16 mg/L).  Terminal half-life about 15 h with
#     ritonavir; this model's 147 ln 2 / 10.84 = 9.4 h in a man (one
#     compartment fitted to sparse samples).
#   * Absolute values: the label's intravenous clearance with ritonavir, 5.9
#     L/h, and bioavailability 82% give CL/F 7.2 L/h after a single dose,
#     below this model's steady-state 10.8; clearance at steady state is
#     higher than after one dose (the label's nonlinearity and the booster's
#     induction), so the two are not the same quantity.
#   All pinned in tests/testthat/test-drugs-darunavir.R.
#
# NOT MODELLED.  Unbound darunavir (about 95% bound, mainly to AAG; the curve
# is total), the booster, food (the label: AUC about 40% higher with food,
# and darunavir is labelled to be taken with food; the source's patients took
# it as prescribed), interactions (CYP3A inducers lower it), and hepatic
# impairment.
#
# PREGNANCY.  Not applied (unquantified; see the pregnancy registry): total
# exposure is lower in the third trimester, by a ratio that depends on the
# regimen and the booster, which a single clearance factor cannot carry.
#
# References
# ----------
# Stillemans G et al., Eur J Clin Pharmacol 2021;77:607-616.
#   https://doi.org/10.1007/s00228-020-03036-2
# Stillemans G et al., Clin Pharmacokinet 2021;60:177-189.
#   https://doi.org/10.1007/s40262-020-00920-z
# Prezista (darunavir) tablets and oral suspension, US prescribing
#   information, Janssen.
# -----------------------------------------------------------------------------
DARUNAVIR_CL      <- 12.4     # L/h, male CYP3A5 expressor (merged set)
DARUNAVIR_V       <- 147      # L, SLCO3A1 GG
DARUNAVIR_KA      <- 0.724    # /h
DARUNAVIR_FEMALE  <- -0.151   # on CL, P = theta (1 + theta_cov)
DARUNAVIR_CYP3A5_NONEXPRESSOR <- -0.126   # on CL, held: *3/*3
DARUNAVIR_COHORT <- list(groups = list(
  list(weight = 73, age = 55, men = 85,  women = 0,  height = 176.7),
  list(weight = 73, age = 55, men = 0,   women = 42, height = 163.2),
  list(weight = 73, age = 48, men = 105, women = 0,  height = 176.9),
  list(weight = 73, age = 48, men = 0,   women = 59, height = 163.4)))

#' Darunavir, boosted, oral (Stillemans 2021)
#'
#' One compartment with first-order absorption, boosted by ritonavir or
#' cobicistat; see the header of \code{R/drugs_darunavir.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
darunavir <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  pooled <- do.call(cohortSizeFactors, DARUNAVIR_COHORT)
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1, cohort = pooled)
  ownSex <- 1
  if (isTRUE(adjustToFFM))
    ownSex <- pooled$clearance / cohortSexSizeFactors(DARUNAVIR_COHORT, sex)$clearance

  female <- identical(tolower(as.character(sex)), "female")
  clF <- DARUNAVIR_CL * (1 + DARUNAVIR_CYP3A5_NONEXPRESSOR) *
    (1 + if (female) DARUNAVIR_FEMALE else 0)

  default <- list(
    v1  = DARUNAVIR_V * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = clF * size$clearance * ownSex / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = DARUNAVIR_KA / 60,
    bioavailability_PO = 1,     # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Stillemans G et al., Eur J Clin Pharmacol 2021;77:607-616 (240 adults, ",
    "boosted by cobicistat or ritonavir; the model of Stillemans 2021, Clin ",
    "Pharmacokinet 60:177-189): one compartment, CL/F 12.4 L/h, 15.1% lower in ",
    "women, CYP3A5 held at *3/*3 (x 0.874); V/F 147 L; ka 0.724 /h. ",
    "https://doi.org/10.1007/s00228-020-03036-2")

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
