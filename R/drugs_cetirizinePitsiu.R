# -----------------------------------------------------------------------------
# Cetirizine, children: Pitsiu 2004
# -----------------------------------------------------------------------------
# A CANDIDATE OF THE CETIRIZINE GROUP (R/modelSelection.R), chosen for
# children; adults get the model derived from the FDA review of intravenous
# cetirizine (R/drugs_cetirizineFDA.R).
#
# Units: time in minutes, volumes in litres, clearances in L/min; amounts in
# mg, plotted in ng/mL, total plasma cetirizine.
#
# Drafted by Claude Code, 2026-12-03, at the request of Steven L. Shafer.
#
# SOURCE
# Pitsiu M, Hussein Z, Majid O, Aarons L, de Longueville M, Stockis A.
#   Retrospective population pharmacokinetic analysis of cetirizine in
#   children aged 6 months to 12 years.  Br J Clin Pharmacol 2004;57:402-411.
#   PMID 15025737, doi 10.1046/j.1365-2125.2003.02017.x.  Card
#   papers/digests/PMID_15025737.md; Table 4 (p. 408) read on the page image.
#
# 112 children (79 boys, 33 girls), 0.5-12 years (mean 7.0), 7.3-53 kg, from
# six UCB trials of oral cetirizine (capsule, tablet, drops, solution); 652
# plasma concentrations; NONMEM, FO.  One compartment, first-order absorption,
# apparent (oral) parameters:
#   CL/F (L/h) = 0.120 x age + 0.771 (boys) or 0.592 (girls)
#   V/F  (L)   = 4.00 + 1.42 x age
#   ka   (/h)  = 2.14 + CL/V   (so parameterised to prevent flip-flop)
# Age in years.  Table 5's typical values are reproduced (the test).
#
# INTRAVENOUS DOSES (Quzyttir is labelled down to 6 months).  The children
# had no intravenous dose, so F is not identified.  In adults the tablet's
# AUC is 97% of the intravenous one (R/drugs_cetirizineFDA.R), and the label
# reports little first-pass metabolism, so the apparent parameters are taken
# as absolute (F = 1).  A one-compartment model has no distribution phase, so
# the first half hour after an intravenous dose is drawn too low in peak and
# too slow in its fall; the help page says so.
#
# BODY SIZE (docs/weight-adjustment.md).  [decision] Pitsiu tested weight,
# BSA and creatinine clearance; each was significant alone and dropped out
# once age was in (Table 3; weight and BSA correlated 0.981).  Age is the
# source's size covariate here, a growth curve fitted in its place, so the
# parameters take nothing more: anchoring them at the cohort's mean child
# (25.5 kg, 7 years) and scaling by fat-free mass as well would count growth
# twice.  ka has no size term and keeps the source's value.  A child heavier
# or lighter than others of its age gets the same curve.
#
# THE SEX TERM: the source's own intercepts, boys 0.771 and girls 0.592 L/h.
#
# LIMITS.  The age terms are linear, so the model is held to the ages it
# studied by the selector, which chooses the adult model from about 15 years
# (R/modelSelection.R).  Called directly it is finite at any legal age.
#
# DOSE BASIS: mg of cetirizine hydrochloride, as labelled.  PREGNANCY: not
# applicable (children).  No therapeutic range.  Concentration only.
# -----------------------------------------------------------------------------

CETIRIZINE_PITSIU <- list(
  clAge = 0.120,    # L/h per year
  clBoy = 0.771,    # L/h
  clGirl = 0.592,   # L/h
  v = 4.00,         # L
  vAge = 1.42,      # L per year
  ka = 2.14         # /h, plus CL/V
)

#' Cetirizine, children (Pitsiu 2004; a candidate of the cetirizine group)
#'
#' One compartment, oral (and intravenous with F taken as 1), clearance and
#' volume linear in age, clearance lower in girls; see the header of
#' \code{R/drugs_cetirizinePitsiu.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
cetirizinePitsiu <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  p <- CETIRIZINE_PITSIU
  a <- max(age, 0)
  cl <- p$clAge * a + (if (sex == SEX_FEMALE) p$clGirl else p$clBoy)   # L/h
  v <- p$v + p$vAge * a                                                 # L
  default <- list(
    v1  = v,
    v2  = 1,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = (p$ka + cl / v) / 60,
    bioavailability_PO = 1,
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
    reference = sprintf(paste0(
      "Pitsiu 2004 (112 children 0.5-12 years, oral cetirizine): one compartment, ",
      "CL/F %.2f L/h (0.120 x age + %s), V/F %.1f L (4.00 + 1.42 x age), ka %.2f /h ",
      "(2.14 + CL/V); age stands in for body size. ",
      "https://doi.org/10.1046/j.1365-2125.2003.02017.x"),
      cl, if (sex == SEX_FEMALE) "0.592, girls" else "0.771, boys", v, p$ka + cl / v)
  )
}
