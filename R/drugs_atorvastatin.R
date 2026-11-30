# -----------------------------------------------------------------------------
# Atorvastatin: two compartments, first-order oral absorption (Lipitor),
# apparent oral parameters
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in ng/mL.  Concentration only: no LDL-cholesterol is plotted.
# Drafted by Claude Code, 2026-11-30, at the request of Steven L. Shafer
# (outpatient top-200, rank 1; docs/library-expansion/plan.csv).
#
# SOURCE
# ======
# Stillemans G, Paquot A, Muccioli GG, Hoste E, Panin N, Asberg A, Balligand
# JL, Haufroid V, Elens L.  Atorvastatin population pharmacokinetics in a
# real-life setting: influence of genetic polymorphisms and association with
# clinical response.  Clin Transl Sci 2022;15:667-679.  PMID 34761521,
# PMC8932751, https://doi.org/10.1111/cts.13185 (open access).  Read on the
# PDF (stanpumpRPapers PMID_34761521.pdf) on 2026-11-30: Methods, Table 1,
# Table 3 and the Discussion; digest card papers/digests/PMID_34761521.md.
#
# Three datasets were fitted together in NONMEM 7.4.3: the investigation
# cohort, 70 ambulatory adults with hypercholesterolaemia at the Cliniques
# Universitaires Saint-Luc, Brussels (August 2017 to August 2019), taking
# atorvastatin 5 to 80 mg once daily, 132 sparse samples 2.2 to 40 h after a
# self-reported dose; and two richly sampled support datasets (Lemahieu 2005,
# its control phase only; Hermann 2006, 13 patients with statin myopathy and
# 15 controls) used to build the structural model.  Atorvastatin acid in
# plasma by LC-MS/MS.  Two compartments (dOFV -167 against one), first-order
# absorption, exponential residual error.  Table 3, the final model:
#
#     ka       = 2.5 /h   (fixed to a literature value; 0.5 to 4.5 changed
#                          the other estimates little)
#     CL/F     = 535 L/h  investigation cohort (RSE 6.2%)
#     CL/F     = 400 L/h  support cohorts (RSE 7.4%)
#     Q/F      = 1690 L/h (RSE 20.3%)
#     Vc/F     = 1960 L   (RSE 21.7%)
#     Vp/F     = 3900 L   (RSE 15.7%)
#
# Clearance was given a fixed and a random effect for each kind of cohort,
# because only the investigation cohort had covariates.  The only covariate
# retained was SLCO1B1 c.521T>C on CL/F in the investigation cohort, CL/F =
# thetaCL x (1 + thetaSLCO1B1), 0 for 521TT: TC -0.402, CC -0.041 (RSE 470%).
# Race (Hispanic against White or other), sex, dose, age, BMI, the other
# genotypes and the interacting drugs were tested and not kept (an OATP2B1
# inhibitor, dOFV -4.3, and female sex, dOFV -4, entered and were removed in
# the backward step).
#
# WHY THIS SOURCE, AND WHICH CLEARANCE
# ====================================
# The investigation cohort's CL/F, 535 L/h, is used.  Its patients are
# outpatients taking the drug at home, as most patients given atorvastatin
# do, and the library prefers the outpatient model for a drug taken at home
# (AGENTS.md, *Adherence*); the support cohorts (volunteers, transplant
# recipients and myopathy patients in studies with supervised dosing) cleared
# it at 400 L/h.  It agrees with the other population models the paper
# cites, the only parameter that can be compared across studies (AGENTS.md,
# *Comparing sources: only clearance is real*): 652 L/h in Knebel's 39
# children given low doses, 504 L/h in Narwal's 10 volunteers and 13 patients
# sampled for 24 h after 10 mg, and 596 L/h at 70 kg in Schwartz's 143 older
# patients in nursing homes and the community (as the paper reports them; the
# three papers were not read).  The two other atorvastatin models in the
# library-expansion candidates are not adult population pharmacokinetic
# models the library can use: Kakara 2014 (PMID 24734885) is a
# pharmacodynamic analysis of LDL lowering, and Knebel 2013 (J Clin Pharmacol
# 53:505-516; children 6 to 17 years with heterozygous familial
# hypercholesterolaemia, with the active metabolites) is not in the archive.
#
# The 535 L/h is the 521TT value (the table note's equation), the commonest
# genotype (44 of the 65 patients genotyped, 68%).  The Patient Profile has no
# SLCO1B1 field, so the curve is a 521TT patient's: a TC heterozygote clears
# the drug 40% more slowly by this model.
#
# CHECKS AGAINST THE LABEL
# ========================
# Lipitor (atorvastatin calcium), Viatris, NDA 020702, DailyMed setid
# a60cc18b-0631-4cf0-b021-9f52224ece65 (revised 4/2024, posted 2026-07-15),
# read 2026-11-30, section 12.3: peak plasma concentration within 1 to 2 h;
# absorption proportional to dose; absolute bioavailability about 14%; volume
# of distribution about 381 L; elimination half-life about 14 h (20 to 30 h
# for the inhibitory activity, which includes the active metabolites); less
# than 2% in urine; renal disease has no effect on the concentrations; Cmax
# 40% and AUC 30% higher in healthy subjects of 65 and over; in women Cmax
# 20% higher and AUC 10% lower.  At the published values (the cohort's
# typical patient) this model gives:
#
# * a terminal half-life of 8.7 h, shorter than the label's 14 h.  A
#   half-life is a construct of the sampling and the assay (AGENTS.md,
#   *Comparing sources*); the investigation cohort was sampled to 40 h, and a
#   shorter or less sensitive sampling of the terminal phase shortens a
#   half-life.
# * a single 20 mg dose peaking at 5.45 ng/mL at 0.62 h, earlier than the
#   label's 1 to 2 h, because ka is fixed at 2.5 /h.  The paper found the
#   other estimates insensitive to ka; the time of the peak is not.
# * AUC 20000/535 = 37.4 ng.h/mL after 20 mg, proportional to the dose, as
#   the label says.
# * at 20 mg a day, a steady-state peak of 5.9 and trough of 0.46 ng/mL.
#
# THE MODEL UNDER-PREDICTS HIGH CONCENTRATIONS.  The paper reports its
# population predictions "biased for concentration values above 10 ng/mL",
# mostly in Lemahieu's richly sampled data (p. 673), and Figure 2a (page
# image, p. 674) shows the direction: the population predictions level off
# near 12 ng/mL while the observations reach 20 to 60 ng/mL.  The
# investigation cohort's own samples were mostly below 10 ng/mL.  This
# model's typical peaks reach that range at the higher labelled doses (11
# ng/mL after a single 40 mg dose, 22 ng/mL after 80 mg), where the curve is
# likely low; the central volume's between-subject variability is large
# (omega 1.18, SD scale).  Found by Devin's review of the pull request.
#
# No age term: the label's 30% higher AUC above 65 is not represented
# beyond what the fat-free-mass scaling gives.  No sex term: Stillemans found
# a lower CL/F in women (not kept); the fat-free-mass scaling gives a woman
# 13.5% less clearance than a man of the same weight, height and age, in the
# direction of the paper's finding and against the label's 10% lower AUC in
# women.  No renal term, as the label says.
#
# DOSE BASIS
# ==========
# Lipitor tablets are labelled as atorvastatin (10, 20, 40, 80 mg,
# "equivalent to" 10.36, 20.72, 41.44, 82.88 mg of atorvastatin calcium
# anhydrous), and Stillemans' doses are the prescribed 5-80 mg: the dose is
# entered as labelled, atorvastatin, with no conversion, and the curve is
# atorvastatin acid.
#
# APPARENT PARAMETERS
# ===================
# Fitted to oral data alone, so CL, V and Q are divided by the unmeasured
# bioavailability: oral units only, bioavailability_PO = 1.
#
# WHAT IS NOT REPRESENTED
# =======================
# * The active ortho- and para-hydroxy metabolites, which the label says
#   carry about 70% of the circulating HMG-CoA reductase inhibitory activity,
#   and the lactone.  Stillemans measured them but could not model them.
# * SLCO1B1 c.521T>C (no field; see above).
# * Hepatic impairment: the label reports four times the AUC in Child-Pugh A
#   and eleven times in B.
# * Interacting drugs: the label's Table 5 (cyclosporine 8.7 times the AUC,
#   the boosted protease inhibitors, clarithromycin, itraconazole, rifampin).
# * Food (Cmax 25% and AUC 9% lower) and evening dosing (both about 30%
#   lower), which the label says do not change the LDL-C reduction.
#
# BODY SIZE ANCHOR
# ================
# No size covariate (BMI was tested and not kept): the parameters are fixed
# values, anchored at the investigation cohort (docs/weight-adjustment.md,
# *Anchoring at the source's cohort*), whose clearance is used: 35 men and 35
# women, median 53.8 years and BMI 26.0 (Table 1), Belgium, 2017-2019, so
# born about 1964.  No weight or height is printed: each sex's height is
# NCD-RisC's mean height at 18 for Belgium, birth year 1964 (NCD Risk Factor
# Collaboration, eLife 2016;5:e13410, the country-by-birth-year file read
# 2026-11-30: men 177.45 cm, women 164.31 cm), less the 0.2 cm (men) and 0.3
# cm (women) per decade after 18 that the same paper reports, as
# R/drugs_droperidol.R does: 176.7 and 163.2 cm; each sex's weight is the
# cohort's BMI at that height, 81.2 and 69.2 kg.  Q/F, Vc/F and Vp/F were
# fitted with the support cohorts too, whose demographics (Table S1) were not
# read; they are anchored at the same patient.  With the switch off the
# published values are used as printed.
#
# PREGNANCY
# =========
# Not applied (unknown; inst/extdata/pregnancyRegistry.csv): no
# pharmacokinetic study of atorvastatin in pregnancy was found.  The label
# (8.1) advises stopping atorvastatin when pregnancy is recognised.
# -----------------------------------------------------------------------------

ATORVASTATIN_KA <- 2.5    # /h, Stillemans 2022 Table 3 (fixed)
ATORVASTATIN_CL <- 535    # L/h, CL/F, investigation cohort, 521TT (Table 3)
ATORVASTATIN_VC <- 1960   # L, Vc/F, Table 3
ATORVASTATIN_VP <- 3900   # L, Vp/F, Table 3
ATORVASTATIN_Q  <- 1690   # L/h, Q/F, Table 3

# Stillemans' investigation cohort, each sex at its NCD-RisC height and the
# cohort's BMI (see BODY SIZE ANCHOR).
ATORVASTATIN_COHORT <- list(groups = list(
  list(weight = 81.2, height = 176.7, age = 53.8, men = 35, women = 0),
  list(weight = 69.2, height = 163.2, age = 53.8, men = 0, women = 35)))

#' Atorvastatin pharmacokinetics (oral)
#'
#' Stillemans et al. (2022): two compartments with first-order absorption,
#' apparent oral parameters, fitted in ambulatory adults taking atorvastatin
#' 5-80 mg daily; the clearance is the 521TT genotype's.  Concentration only.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
atorvastatin <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # Fixed values with no size covariate, anchored at Stillemans' cohort (see
  # BODY SIZE ANCHOR above); the switch off reproduces the published values.
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, ATORVASTATIN_COHORT))

  default <- list(
    v1  = ATORVASTATIN_VC * size$volume,
    v2  = ATORVASTATIN_VP * size$volume,
    v3  = 1,
    cl1 = ATORVASTATIN_CL / 60 * size$clearance,
    cl2 = ATORVASTATIN_Q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = ATORVASTATIN_KA / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = paste0(
      "Stillemans 2022 (70 ambulatory adults taking atorvastatin 5-80 mg daily, ",
      "Brussels, with two rich support datasets): two compartments, apparent oral ",
      "parameters, CL/F 535 L/h (SLCO1B1 521TT), Vc/F 1960 L, Vp/F 3900 L, Q/F ",
      "1690 L/h, ka 2.5/h (fixed); no other covariates; dose as labelled ",
      "(atorvastatin); SLCO1B1, the active hydroxy metabolites, hepatic impairment ",
      "and interacting drugs not represented; concentration only. ",
      "https://doi.org/10.1111/cts.13185"
    )
  )
}
