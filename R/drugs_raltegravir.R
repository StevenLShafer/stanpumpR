# -----------------------------------------------------------------------------
# Raltegravir, oral (Isentress 400 mg film-coated tablet): Gurjar 2023
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of raltegravir free phenol (the label: "434.4 mg of raltegravir (as potassium
# salt), equivalent to 400 mg of raltegravir free phenol"; the dose is entered
# as labelled, with no conversion), concentrations in mcg/mL of total
# raltegravir in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-30, at the request of Steven L. Shafer ("go on to the next
# antimicrobial"; docs/library-expansion/plan.csv, Antivirals).  Every number
# below was read on the PDF.
#
# SOURCE
# ======
# Gurjar R, Dickinson L, Carr D, Stohr W, Bonora S, Owen A, D'Avolio A, et al.
# Influence of UGT1A1 and SLC22A6 polymorphisms on the population
# pharmacokinetics and pharmacodynamics of raltegravir in HIV-infected adults:
# a NEAT001/ANRS143 sub-study.  Pharmacogenomics J 2023;23:14-20 (PMID
# 36266537; card papers/digests/PMID_36266537.md).  Treatment-naive adults in
# 15 European countries on 400 mg twice daily with darunavir/ritonavir
# 800/100 mg once daily; one sample at week 4 and one at week 24 (0.17-16 h
# after the dose); 602 samples from 349 patients (Table 1: 87.7% men, median
# age 37 y (20-71), weight 72 kg (41-135), 82.5% Caucasian, 12.6% Black).
# LC-MS/MS, total plasma, LLQ 0.0117 mg/L.  NONMEM FOCE-I with $PRIOR from
# Arab-Alameddine 2012 on every fixed effect but CL/F.
#
# Table 2 (apparent oral parameters, RSE %):
#
#     CL/F = 55.8 L/h (4.1)
#     Vc/F = 194 L    (6.5)
#     Q/F  = 13.0 L/h (4.0)
#     Vp/F = 117 L    (0.6, the prior's)
#     ka   = 1.12 /h  (13.0)
#
# Two compartments, first-order absorption, no lag.  Weight, age, sex,
# ethnicity, UGT1A1*28 and SLC22A6 were tested on CL/F and none retained.
#
# THE OTHER DRUGS.  Every patient took ritonavir-boosted darunavir, which the
# Isentress label (section 7.2) lists among the drugs that "did not have a
# clinically meaningful effect on the pharmacokinetics of 400 mg twice daily
# raltegravir", so the model is used without a correction.
#
# BODY SIZE.  No parameter carries a size term (weight was tested on CL/F and
# not retained, which by AGENTS.md, *Every parameter is scaled*, is no reason
# to leave it fixed), so every volume and clearance takes the fat-free-mass
# factors anchored at Gurjar's cohort: 349 patients, 306 men and 43 women
# (87.7%), median 72 kg and 37 y.  No height is printed: NCD-RisC's mean
# height at 18 for those born in 1974 (eLife 2016;5:e13410, the country-by-
# birth-year file read 2026-11-30), averaged over Belgium, France, Germany,
# Italy, Spain and the United Kingdom (men 177.4, women 164.0 cm), less 0.3
# cm per decade after 18: men 176.8, women 163.5 cm.  The countries' shares
# of NEAT001's enrolment are not printed, so the average is unweighted.
#
# FORMULATION.  The model is the 400 mg film-coated tablet's.  The label says
# the chewable tablet, the oral suspension and the 600 mg tablet of Isentress
# HD (1200 mg once daily) all have higher bioavailability than the 400 mg
# tablet and gives no ratio, so only mg PO and mg PO bid are offered.
# [decision] Whether to offer the HD once-daily regimen and the children's
# weight-based doses with a relative bioavailability from a source still to
# be read (papers/pending-work.csv), or leave them out as now.
#
# CHECKS (400 mg twice daily, steady state, at the cohort's typical patient)
#   * This model: AUC0-12 7.17 mg.h/L, Cmax 1.34 mg/L at 1.5 h, C12 0.148
#     mg/L, half-lives 1.8 and 8.3 h.
#   * Gurjar's post hoc means: AUC0-12 8.70, Cmax 1.44, C12 0.29 (CV 205%,
#     so the mean sits far above the median), half-life 9.13 h, Tmax 1.5 h.
#   * Isentress label Table 13 (6 patients, geometric means): AUC0-12 14.3
#     uM.h = 6.36 mg.h/L (MW 444.42), Cmax 4.5 uM = 2.0 mg/L, C12 142 nM =
#     0.063 mg/L; terminal half-life "approximately 9 hours, with a shorter
#     alpha-phase half-life (~1 hour) accounting for much of the AUC".
#
# PREGNANCY.  Blonk MI et al., Clin Infect Dis 2015;61:809-816 (PMID
# 25944344, PANNA, abstract): 22 women paired between the third trimester
# and postpartum on 400 mg twice daily, AUC0-12 geometric mean ratio 0.71
# (90% CI 0.53-0.96).  Applied with Pregnant ticked as CL/F x 1/0.71 = 1.41.
# Zheng Y et al., Antimicrob Agents Chemother 2020;64:e00759-20 (PMID
# 32661003, RalFe, abstract; PubMed Central serves no full text): a
# population model in 43 women, elimination and glucuronidation clearance
# 37% higher in the third trimester and absorption decreased and delayed,
# total AUC0-12 36% lower.  Watts DH et al., J Acquir Immune Defic Syndr
# 2014;67:375-381 (PMID 25162818, IMPAACT P1026s, full text from PubMed
# Central): median AUC0-12 5.4 against 11.6 mcg.h/mL postpartum (paired, n
# = 37, p = 0.001), but median CL/F 74.8 against 34.8 L/h not significantly
# different (p = 0.21).  Moreira 2023 (PMID 37260039, abstract) reports
# similar exposure in the third trimester and postpartum.
#
# References
# ----------
# Gurjar R et al., Pharmacogenomics J 2023;23:14-20.
#   https://doi.org/10.1038/s41397-022-00293-5
# Blonk MI et al., Clin Infect Dis 2015;61:809-816.
#   https://doi.org/10.1093/cid/civ366
# Isentress (raltegravir) film-coated tablets, chewable tablets and oral
#   suspension, US prescribing information, Merck Sharp & Dohme, NDA 022145.
# -----------------------------------------------------------------------------
RALTEGRAVIR_KA <- 1.12    # /h
RALTEGRAVIR_CL <- 55.8    # L/h
RALTEGRAVIR_VC <- 194     # L
RALTEGRAVIR_Q  <- 13.0    # L/h
RALTEGRAVIR_VP <- 117     # L
# Blonk 2015, third trimester against postpartum (paired AUC0-12 GMR 0.71)
RALTEGRAVIR_PREGNANCY_CL <- 1.41    # 1/0.71, to the registry's precision
RALTEGRAVIR_PREGNANCY_SOURCE <- paste0(
  "Blonk MI, Colbers APH, Hidalgo-Tenorio C, et al. Clin Infect Dis ",
  "2015;61:809-816. https://doi.org/10.1093/cid/civ366")
# Gurjar's cohort (Table 1), at NCD-RisC heights (header)
RALTEGRAVIR_COHORT <- list(groups = list(
  list(weight = 72, height = 176.8, age = 37, men = 306, women = 0),
  list(weight = 72, height = 163.5, age = 37, men = 0, women = 43)))

#' Raltegravir, oral, Isentress 400 mg tablet (Gurjar 2023)
#'
#' Two compartments, apparent oral parameters; see the header of
#' \code{R/drugs_raltegravir.R}.
#'
#' @inheritParams cefazolin
#' @param pregnant is the patient pregnant?  \code{TRUE} multiplies the
#'   clearance by 1.41, the inverse of Blonk 2015's paired third-trimester
#'   AUC ratio of 0.71.
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
raltegravir <- function(weight, height, age, sex, adjustToFFM = TRUE,
                        pregnant = FALSE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, RALTEGRAVIR_COHORT))
  cl <- RALTEGRAVIR_CL * size$clearance
  if (isTRUE(pregnant)) cl <- cl * RALTEGRAVIR_PREGNANCY_CL

  default <- list(
    v1  = RALTEGRAVIR_VC * size$volume,
    v2  = RALTEGRAVIR_VP * size$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = RALTEGRAVIR_Q * size$clearance / 60,
    cl3 = 0,
    ka_PO = RALTEGRAVIR_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Gurjar R et al., Pharmacogenomics J 2023;23:14-20 (349 adults with HIV, ",
    "NEAT001/ANRS143, with darunavir/ritonavir): two compartments, ka 1.12 /h, ",
    "CL/F 55.8 L/h, Vc/F 194 L, Q/F 13.0 L/h, Vp/F 117 L; the 400 mg tablet. ",
    "Total plasma raltegravir. https://doi.org/10.1038/s41397-022-00293-5")
  if (isTRUE(pregnant))
    reference <- paste0(reference, "; ", pregnancyReference(
      "CL x 1.41, the inverse of the paired third-trimester AUC ratio 0.71",
      RALTEGRAVIR_PREGNANCY_SOURCE))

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
