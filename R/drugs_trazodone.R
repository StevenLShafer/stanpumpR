# -----------------------------------------------------------------------------
# Trazodone, oral: Oggianu 2023 (human model, Supplementary Table S2)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of trazodone hydrochloride (the labels' basis, "trazodone hydrochloride
# tablets, 50 mg"; the source's 50 mg tablets and 6% drops are the same salt,
# so doses are entered as labelled with no conversion), concentrations in
# ng/mL of trazodone in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-30, at the request of Steven L. Shafer ("Keep going": the outpatient
# top-200 list of docs/library-expansion/plan.csv, rank 20).
#
# SOURCE
# ======
# Oggianu L, Garrone B, Fiorentini F, Del Bene F, Rosignoli MT, Di Giorgio FP,
# Kaminski RM.  PK/PD analysis of trazodone and gabapentin in neuropathic pain
# rodent models: translational PK-PD modeling from nonclinical to clinical
# development.  Clin Transl Sci 2023;16:606-617 (PMID 36785922, doi
# 10.1111/cts.13472; card papers/digests/PMID_36785922.md).  The paper is
# about mice; its human trazodone model is in its Supporting Information,
# Table S2, which Europe PMC serves with the article (PMC10087074,
# CTS-16-606-s001.docx; read 2026-11-30 on the table's embedded image,
# pointed to by Devin's review of #1107).  The main text (Methods, PDF p3)
# describes the data: a phase I study of 23 healthy volunteers aged 22 to 54,
# fasting, given 50 mg immediate-release tablets and 30, 60 and 90 mg of the
# 6% oral drops in a randomized four-way crossover, 7-day washouts; NONMEM;
# formulation tested as a covariate (Table S2 keeps one absorption, so it was
# not retained).  Results (PDF p4): two compartments, first-order absorption
# with a lag.  Table S2, typical values (%SE):
#
#     CL/F   9.86 L/h    (6.98)
#     V2/F   50.8 L      (4.84)   central
#     Q/F    31.6 L/h    (8.45)
#     V3/F   76.9 L      (6.87)   peripheral
#     ka     3.30 /h     (14.7)
#     ALAG1  0.0787 h    (1.10)   4.7 min
#
# Apparent oral parameters; no covariate.  The active metabolite
# m-chlorophenylpiperazine (mCPP, formed by CYP3A4) is not carried.
#
# CHECKS
#   * The same phase I study's observed means, which Oggianu 2020 (CPT
#     Pharmacometrics Syst Pharmacol 9:77-86, PMID 31808613, Table 3, read on
#     Europe PMC) reports as its PBPK verification set; this model at the
#     reference man (switch off):
#         dose        Cmax ng/mL (obs)   AUC0-48 ng.h/mL (obs)
#         50 mg tab   635 (692)          4902 (4970)
#         30 mg drop  381 (446)          2941 (2892)
#         60 mg drop  762 (807)          5882 (5610)
#         90 mg drop  1143 (1091)        8823 (8811)
#     These are the data the model was fitted to, so they check the
#     transcription, not the model.
#   * 100 mg three times daily for 7 days in healthy adults (Oggianu 2020's
#     Table 3, an unpublished study, not fitted here): AUC0-24 30,400 against
#     the observed 32,136 ng.h/mL (-5%), Cmax 2,090 against 3,026 ng/mL.
#   * Label (Teva, ANDA 071523): peak about one hour after a fasting dose;
#     this model 0.68 h.  Half-lives 0.60 and 10.1 h.
#
# BODY SIZE ANCHOR.  The parameters have no size covariate.  The source
# prints only the volunteers' number and ages (23, 22 to 54); the study is
# unpublished, and Oggianu 2020 gives no demographics either.  With no weight,
# height or sex to anchor at, the parameters are taken as the 70 kg reference
# man's: with the switch on, volumes scale by the fat-free-mass ratio and
# clearances by its 0.75 power; with it off, the published values.
#
# THE BAND.  Hart 2026 (AGNP consensus update, Pharmacopsychiatry 59:166-295,
# Table 5, read on the page image of PDF page 49): therapeutic reference range
# 650-1500 ng/mL of trazodone, 12 h after a dose, for depression (revised from
# the 2018 guideline); laboratory alert level 3000 ng/mL.  Typical is the
# midpoint, 1075 ng/mL, as the library's other antidepressants take it.  The
# range is for depression; trazodone at low doses for sleep is outside it.
#
# PREGNANCY.  No pharmacokinetics of trazodone in pregnancy were found
# (registry row); nothing is applied with Pregnant ticked.
#
# References
# ----------
# Oggianu L et al., Clin Transl Sci 2023;16:606-617, Supplementary Table S2.
#   https://doi.org/10.1111/cts.13472
# Oggianu L et al., CPT Pharmacometrics Syst Pharmacol 2020;9:77-86.
#   https://doi.org/10.1002/psp4.12480
# Hart XM et al., Pharmacopsychiatry 2026;59:166-295.
#   https://doi.org/10.1055/a-2860-7861
# Trazodone hydrochloride tablets, US prescribing information, Teva, ANDA
#   071523.
# -----------------------------------------------------------------------------
TRAZODONE_CL  <- 9.86     # L/h, CL/F
TRAZODONE_V1  <- 50.8     # L, V2/F (central)
TRAZODONE_Q   <- 31.6     # L/h, Q/F
TRAZODONE_V2  <- 76.9     # L, V3/F (peripheral)
TRAZODONE_KA  <- 3.30     # /h
TRAZODONE_LAG <- 0.0787   # h

#' Trazodone, oral (Oggianu 2023)
#'
#' Two compartments, apparent oral parameters, first-order absorption after a
#' lag, from the human model in Oggianu 2023's Supplementary Table S2; see the
#' header of \code{R/drugs_trazodone.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
trazodone <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  # no demographics printed: anchored at the reference man (BODY SIZE ANCHOR)
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  default <- list(
    v1  = TRAZODONE_V1 * size$volume,
    v2  = TRAZODONE_V2 * size$volume,
    v3  = 1,
    cl1 = TRAZODONE_CL / 60 * size$clearance,
    cl2 = TRAZODONE_Q / 60 * size$clearance,
    cl3 = 0,
    ka_PO = TRAZODONE_KA / 60,
    bioavailability_PO = 1,      # apparent parameters
    tlag_PO = TRAZODONE_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Oggianu L et al., Clin Transl Sci 2023;16:606-617, Supplementary Table S2 ",
    "(23 healthy volunteers, 50 mg tablets and 30-90 mg drops): two compartments, ",
    "apparent oral, CL/F 9.86 L/h, V2/F 50.8 L, Q/F 31.6 L/h, V3/F 76.9 L, ka 3.30/h, ",
    "lag 0.0787 h; dose as labelled (trazodone hydrochloride); mCPP not carried. ",
    "Band: Hart 2026 (AGNP), 650-1500 ng/mL 12 h after a dose. ",
    "https://doi.org/10.1111/cts.13472")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 1075,     # ng/mL, the midpoint of Hart 2026's range
    upperTypical = 1500,
    lowerTypical = 650,
    reference = reference
  )
}
