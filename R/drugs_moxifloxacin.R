# -----------------------------------------------------------------------------
# Moxifloxacin, intravenous and oral: Willmann 2019, children 3 months to
# under 18 years, offered at every age
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Total plasma moxifloxacin.  Drafted by
# Claude Code, 2026-11-30, at the request of Steven L. Shafer; read on the
# article and its two supplementary files (Supplementary Material S1 and the
# NONMEM control stream) he supplied that day (papers/pending-work.csv).
#
# SOURCE
# ======
# Willmann S, Frei M, Sutter G, Coboeken K, Wendl T, Eissing T, Lippert J,
# Stass H.  Application of physiologically-based and population
# pharmacokinetic modeling for dose finding and confirmation during the
# pediatric development of moxifloxacin.  CPT Pharmacometrics Syst Pharmacol
# 2019;8:654-663 (doi 10.1002/psp4.12446, PMID 31310051).  186 children aged
# 3 months to under 18 years, 1,562 plasma concentrations: a phase I study
# (31 children, single IV doses of 5-10 mg/kg over 1 h) and a phase III study
# in complicated intra-abdominal infection (155 with samples, IV then oral:
# 400 mg once daily at 45 kg or more, 4-6 mg/kg twice daily below it).
# NONMEM 7.2, ADVAN12, FOCE-I.  Every clearance was scaled by weight^0.75
# and every volume by weight^1 BEFORE the fit ("a-priori"), and no further
# covariate (age, serum creatinine, eGFR, study, sex) was retained.
# Supplementary Table S2, the final model (run021), read against the
# control stream's $PK block:
#
#     CL = 0.45   L/h x WT^0.75      V2 (central) = 0.906 L x WT
#     Q3 = 1.74   L/h x WT^0.75      V3           = 0.732 L x WT
#     Q4 = 0.0889 L/h x WT^0.75      V4           = 0.615 L x WT
#     ka = 0.537 /h, F = 0.866 (absolute), ALAG1 fixed at 0
#
# The control stream fixes the variability of ka and F at 0, so both are
# typical values only.
#
# THE ADULT CHECK.  At 70 kg the model gives CL 10.9 L/h, Vss 158 L (2.25
# L/kg) and F 0.87.  The US label (moxifloxacin injection, Mylan
# Institutional, ANDA 205833, revised 3/2026, sec. 12.3) gives a volume of
# distribution of 1.7 to 2.7 L/kg, an absolute oral bioavailability of about
# 90%, and after 400 mg intravenously over 1 h in healthy adults (Table 8) a
# Cmax of 3.9 +/- 0.9 mg/L and an AUC of 39.3 +/- 8.6 mg h/L, a clearance of
# 10.2 L/h (its "apparent total body clearance" of 12 L/h is the oral
# CL/F).  The model gives 4.5 mg/L and 36.7 mg h/L.  After 400 mg orally
# (Table 7: Cmax 3.1 +/- 1 mg/L, AUC 36.1 +/- 9.1 mg h/L) it gives 2.0 mg/L
# at 2.7 h and 31.8 mg h/L: the extent agrees and the oral peak is a third
# low, because ka 0.537 /h (RSE 27%) was fitted to the 28 children of the
# phase III study who were switched to oral doses.  The tests pin all four.
#
# WHY NO ADULT MODEL.  The one adult population model with intravenous and
# oral data that has been read, Colin P et al. (with Eleveld DJ and Struys
# MMRF), Br J Clin Pharmacol 2014;78:84-93 (PMID 24313873, read on the PDF
# Shafer supplied 2026-11-30): three compartments, every parameter scaled by
# James lean body mass about 60 kg, CL 8.60 L/h x (LBM/60)^0.75, V1 47.7 L,
# Q2 105.3 L/h, V2 61.5 L, Q3 1.35 L/h, V3 48.4 L, ka 0.95 /h, and no
# bioavailability printed (the same 12 volunteers gave 0.883 in De Smet J et
# al., J Antimicrob Chemother 2012;67:226-229, PMID 21987240, abstract).
# Its 12 volunteers had all had a Roux-en-Y gastric bypass, and De Smet
# reports their exposure "more than 50% higher than those described for
# subjects without gastric bypass": Colin's clearance at the James lean
# mass of a 70 kg, 170 cm man is a fifth below the label's 10.2 L/h.  So
# Colin is a cross-check here (the tests compare the two), not the curve.
# [decision] for Shafer: draw Willmann for every age (this file), or make
# moxifloxacin a model group with an adult candidate.  Grosjean & Urien 2012
# (J Clin Pharmacol 52:329-338, PMID 21415283: 99 healthy adults from four
# thorough-QT studies, CL 10.0 L/h per 60 kg of lean body mass by the
# abstract, oral doses, so apparent) and Simon 2003 (Clin Pharmacol Ther
# 74:353-363, 16 ICU patients, IV) have not been read.
#
# BODY SIZE: the source's own weight terms on every parameter, at the
# pharmacokinetic weight with the switch on and total weight with it off
# (as dobutamineNeonatal and bleomycin carry theirs); no cohort anchoring,
# every parameter already having a size term.
# PREGNANCY: not applied.  No pregnancy pharmacokinetics of moxifloxacin has
# been read (inst/extdata/pregnancyRegistry.csv).
# THRESHOLD: R/antibioticThresholds.R (S. pneumoniae, EUCAST 0.5 mg/L free);
# no band (R/antibioticMbc.R).
#
# Reference: https://doi.org/10.1002/psp4.12446
# -----------------------------------------------------------------------------

MOXIFLOXACIN_WILLMANN <- list(cl = 0.45, v1 = 0.906, q2 = 1.74, v2 = 0.732,
                              q3 = 0.0889, v3 = 0.615, ka = 0.537, f = 0.866)

#' Moxifloxacin (Willmann 2019)
#'
#' Three compartments, every clearance scaled by weight^0.75 and every volume
#' by weight, intravenous and oral; fitted in children 3 months to under 18
#' years and offered at every age.  See the header of
#' \code{R/drugs_moxifloxacin.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
moxifloxacin <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- MOXIFLOXACIN_WILLMANN
  w <- if (isTRUE(adjustToFFM))
    pkSizeFactors(weight, height, age, sex, adjustToFFM)$pkWeight else weight
  cw <- w^0.75 / 60
  default <- list(
    v1 = p$v1 * w, v2 = p$v2 * w, v3 = p$v3 * w,
    cl1 = p$cl * cw, cl2 = p$q2 * cw, cl3 = p$q3 * cw,
    ka_PO = p$ka / 60, bioavailability_PO = p$f, tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))
  reference <- paste0(
    "Willmann 2019 (186 children 3 months to under 18 years, IV and oral): three compartments, ",
    "CL 0.45, Q2 1.74 and Q3 0.0889 L/h x weight^0.75, V1 0.906, V2 0.732 and V3 0.615 L x weight ",
    "(", if (isTRUE(adjustToFFM)) "pharmacokinetic" else "total", " weight ", signif(w, 3),
    " kg), ka 0.537 /h, F 0.866; offered at every age, the adult label agreeing (IV CL 10.2 L/h, ",
    "Vd 1.7-2.7 L/kg, F about 90%). Total moxifloxacin. https://doi.org/10.1002/psp4.12446")
  list(PK = PK, tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
       reference = reference)
}
