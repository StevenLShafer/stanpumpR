# -----------------------------------------------------------------------------
# Clonidine, oral (immediate-release tablets): Davies 1977, with Keranen 1978's
# absorption
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mcg
# of clonidine hydrochloride (as the US tablets are labelled), concentrations
# in ng/mL of clonidine base in plasma.  Drafted by Claude Code, 2026-12-01,
# at the request of Steven L. Shafer; the outpatient top-200 list of
# docs/library-expansion/plan.csv, rank 83.
#
# SOURCE
# ======
# Davies DS, Wing AM, Reid JL, Neill DM, Tippett P, Dollery CT.
# Pharmacokinetics and concentration-effect relationships of intravenous and
# oral clonidine.  Clin Pharmacol Ther 1977;21:593-601 (PMID 870272, doi
# 10.1002/cpt1977215593).  Read on the archive's PDF (card
# papers/digests/PMID_870272.md; Tables I-IV on the text layer, checked
# against the card's reading of the page images).
#
# Five normotensive men (62-83 kg, 29-35 years; Table I) given 300 mcg of
# clonidine hydrochloride intravenously over 10 minutes and, on another
# occasion, by mouth as three 100 mcg tablets.  Each subject's intravenous
# curve was fitted to two compartments (Table II).  The model is the mean,
# over the five, of each subject's per-kilogram V1, V2 (Vdss - V1), CL and Q
# (k12 x V1), as R/drugs_verapamil.R does for Kates 1981: averaging the
# volumes and clearances rather than the rate constants reproduces the
# paper's own mean CL (3.05 mL/min/kg) and Vdss (2.09 L/kg) exactly.
#
#     V1 0.508 L/kg, V2 1.586 L/kg, CL 3.048 mL/min/kg, Q 35.7 mL/min/kg
#     half-lives 7.1 min and 8.3 h (Table II: 10.8 min and 8.5 h, the means
#       of each subject's)
#     oral F 0.752 (Table III, 70.6-81.5%)
#
# THE DOSE BASIS.  Table I gives each dose per kilogram of clonidine BASE
# (3.78 mcg/kg x 68.5 kg = 259 mcg = 300 mcg x 0.863), so the volumes and
# clearance are in base and the concentrations are of base.  The US tablets
# are labelled as the hydrochloride, so a dose is entered as labelled and
# bioavailability_PO carries both F and the base fraction, 230.09/266.55 =
# 0.8632 (CLONIDINE_BASE_FRACTION).
#
# THE ABSORPTION.  Davies prints no absorption rate: the oral mean rose to
# 1.35 ng/mL at 1 h (the text), which no first-order rate reaches on this
# disposition (the concentration at 1 h is at most 1.26).  The rate is
# Keranen 1978's (Eur J Clin Pharmacol 13:97-101, PMID 658114, abstract):
# absorption half-life 0.6 h, ka 1.155 /h, no lag, after the same 300 mcg
# dose in 8 volunteers, whose peak was 1.17 ng/mL at about 2 h and whose
# elimination half-life (7.7 h) is Davies's.  The model peaks at about 1.1
# ng/mL at 1.2 h; the labels give a peak in 1 to 3 hours.
#
# THE BAND.  The labels (clonidine hydrochloride tablets, sec. Clinical
# Pharmacology): "The antihypertensive effect is reached at plasma
# concentrations between about 0.2 and 2.0 ng/mL in patients with normal
# excretory function.  A further rise in the plasma levels will not enhance
# the antihypertensive effect."  Davies saw the fall in pressure attenuate
# above 1.5-2 ng/mL.  The AGNP update 2026 (Hart 2026, Table 5) has no
# clonidine row.  Typical 1.1 ng/mL, the middle of the range.
#
# BODY SIZE.  Each parameter is per kilogram, the source's own size term,
# linear in weight, at the pharmacokinetic weight with the switch on and at
# total weight with it off (as R/drugs_verapamil.R).
#
# THE RENAL TERM (Steven L. Shafer, 2026-12-12: "Yes to ... clonidine's renal
# term"; it was a [decision] for him because it is an assumption).  The kidney
# clears 60% of the drug in Davies's men: renal clearance 1.82 of 3.05
# mL/min/kg (Table IV), and 40-60% of an absorbed dose is recovered unchanged
# in 24 hours (the labels).  No source found relates clonidine's clearance to
# renal function (the archive, and PubMed on 2026-12-12: Hulter 1979, PMID
# 458242, and Lowenthal 1983, PMID 6822133, have no abstract numbers to use),
# so the renal share is taken to be in proportion to Cockcroft-Gault
# creatinine clearance, the non-renal share unchanged:
#     CL = 1.228 mL/min/kg x weight                      (non-renal, 3.048 - 1.82)
#        + 1.82 mL/min/kg x 71.62 kg x CrCl / 119.4 mL/min   (renal)
# 71.62 kg is the mean weight of Davies's five men (Table I: 68.5, 72.9,
# 62.1, 82.6, 72.0 kg; ages 29, 34, 31, 31, 35, mean 32 years), and 119.4
# mL/min is Cockcroft-Gault for that man at the assumed adult male creatinine
# of 0.9 mg/dL (assumedCreatinine(); Davies printed no creatinine).  So at
# Davies's mean subject the model is his mean, 3.048 mL/min/kg.  The renal
# term carries no weight factor of its own (Cockcroft-Gault has weight
# inside it), which is the library's rule for a creatinine-clearance term; it
# sees the pharmacokinetic weight with the size switch on and total weight
# with it off, and the creatinine is the Patient Profile's through
# adultEquivalentCreatinine(), an assumed normal value for age and sex when
# blank.  The check: at a creatinine clearance of 10 mL/min clearance is 47%
# of normal and the terminal half-life about 17 hours, against the labels'
# "up to 41 hours in patients with severe impairment of renal function" (the
# labels' normal being 12 to 16 hours, the ratio is about 2.9 there and 2.1
# here); the labels' number is an upper limit of an unnamed study, so the
# model's is the proportional assumption, not a fit to it.  The transdermal
# system is not modelled.
#
# PREGNANCY.  Buchanan 2009 (Drug Metab Dispos 37:702-705, PMID 19116263,
# abstract): apparent oral clearance 440 mL/min in 17 women in mid to late
# pregnancy against 245 mL/min in nonpregnant subjects (Cunningham 1994),
# x 1.80 (CLONIDINE_PREGNANCY_CL), applied to the whole clearance (a measured
# total, so pregnancy's rise in filtration is not applied again through the
# renal term).
#
# References
# ----------
# Davies DS et al., Clin Pharmacol Ther 1977;21:593-601.
#   https://doi.org/10.1002/cpt1977215593
# Keranen A, Nykanen S, Taskinen J, Eur J Clin Pharmacol 1978;13:97-101.
#   https://doi.org/10.1007/BF00609752
# Buchanan ML et al., Drug Metab Dispos 2009;37:702-705.
#   https://doi.org/10.1124/dmd.108.024984
# Clonidine hydrochloride tablets USP, US prescribing information.
# -----------------------------------------------------------------------------

# Davies 1977, Table II: each subject's k12 (/min), V1 and Vdss (L/kg) and CL
# (mL/min/kg)
CLONIDINE_DAVIES <- data.frame(
  k12 = c(0.151, 0.049, 0.045, 0.267, 0.012),
  V1  = c(0.36, 0.67, 0.44, 0.23, 0.84),
  Vss = c(2.79, 1.86, 1.70, 2.23, 1.89),
  CL  = c(4.74, 1.87, 2.76, 3.78, 2.09)
)
CLONIDINE_F             <- 0.752     # Table III
CLONIDINE_BASE_FRACTION <- 230.09 / 266.55   # base per hydrochloride
CLONIDINE_KA            <- log(2) / 0.6      # /h, Keranen 1978
CLONIDINE_PREGNANCY_CL  <- 440 / 245         # Buchanan 2009
# The renal term (header): Table IV's renal clearance, and Table I's mean man
CLONIDINE_CL_RENAL      <- 1.82      # mL/min/kg, Table IV
CLONIDINE_DAVIES_WEIGHT <- mean(c(68.5, 72.9, 62.1, 82.6, 72.0))   # kg, Table I
CLONIDINE_DAVIES_AGE    <- mean(c(29, 34, 31, 31, 35))             # years, Table I

#' The typical per-kilogram clonidine model from Davies 1977
#'
#' The mean, over the five subjects of Table II, of each subject's V1, V2,
#' CL and Q per kilogram.  See the header of \code{R/drugs_clonidine.R}.
#'
#' @returns a named numeric vector, L/kg and L/min/kg
#' @keywords internal
clonidineTypicalPerKg <- function(d = CLONIDINE_DAVIES)
{
  colMeans(cbind(
    v1  = d$V1,
    v2  = d$Vss - d$V1,
    cl1 = d$CL / 1000,
    cl2 = d$k12 * d$V1))
}

#' Clonidine clearance at a creatinine clearance
#'
#' The non-renal share per kilogram, plus the renal share of Davies's mean man
#' in proportion to Cockcroft-Gault creatinine clearance; see the header of
#' \code{R/drugs_clonidine.R}.
#'
#' @param weight the weight the model scales on, kg
#' @param crcl Cockcroft-Gault creatinine clearance, mL/min
#' @param clPerKg the typical total clearance, L/min/kg
#' @returns clearance in L/min
#' @keywords internal
clonidineClearance <- function(weight, crcl, clPerKg = clonidineTypicalPerKg()[["cl1"]])
{
  renalPerKg <- CLONIDINE_CL_RENAL / 1000
  crclRef <- creatinineClearanceCG(CLONIDINE_DAVIES_WEIGHT, CLONIDINE_DAVIES_AGE, SEX_MALE,
                                   adultCreatinine(SEX_MALE))
  (clPerKg - renalPerKg) * weight +
    renalPerKg * CLONIDINE_DAVIES_WEIGHT * crcl / crclRef
}

#' Clonidine, oral (Davies 1977)
#'
#' Two compartments per kilogram, first-order absorption; see the header of
#' \code{R/drugs_clonidine.R}.
#'
#' @inheritParams cefazolin
#' @param pregnant third trimester: clearance x 1.80 (Buchanan 2009)
#' @param creatinine serum creatinine, mg/dL; NULL for an assumed normal
#'   value for the age and sex
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
clonidine <- function(weight, height, age, sex, adjustToFFM = TRUE, pregnant = FALSE,
                      creatinine = NULL)
{
  pkW <- if (isTRUE(adjustToFFM))
    pkSizeFactors(weight, height, age, sex, adjustToFFM)$pkWeight else weight
  perKg <- clonidineTypicalPerKg()
  p <- perKg * pkW
  preg <- if (isTRUE(pregnant)) CLONIDINE_PREGNANCY_CL else 1
  crcl <- creatinineClearanceCG(pkW, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex))
  cl <- clonidineClearance(pkW, crcl, perKg[["cl1"]])

  default <- list(
    v1  = p[["v1"]],
    v2  = p[["v2"]],
    v3  = 1,
    cl1 = cl * preg,
    cl2 = p[["cl2"]],
    cl3 = 0,
    ka_PO = CLONIDINE_KA / 60,
    bioavailability_PO = CLONIDINE_F * CLONIDINE_BASE_FRACTION,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Davies DS et al., Clin Pharmacol Ther 1977;21:593-601, Tables II-III (five men, ",
    "300 mcg IV and oral): two compartments, the mean of each subject's per-kg ",
    "values, CL 3.05 mL/min/kg, Vdss 2.09 L/kg, F 0.752, doses as the hydrochloride ",
    "(base 0.863); ka 1.155 /h from Keranen 1978; the renal 60% in proportion to ",
    "Cockcroft-Gault creatinine clearance (", round(crcl), " mL/min",
    if (is.null(creatinine) || is.na(creatinine)) ", serum creatinine assumed normal" else "",
    "; an assumption). Plasma clonidine base. ",
    "https://doi.org/10.1002/cpt1977215593")
  if (isTRUE(pregnant))
    reference <- paste(reference, pregnancyReference(
      "clearance x 1.80", "Buchanan 2009, Drug Metab Dispos 37:702-705"))

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 1.1,      # ng/mL; the labels' 0.2-2.0 (header)
    upperTypical = 2.0,
    lowerTypical = 0.2,
    reference = reference
  )
}
