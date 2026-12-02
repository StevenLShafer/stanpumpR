# -----------------------------------------------------------------------------
# Dexmethylphenidate (Focalin immediate release): d-methylphenidate in adults
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min,
# concentrations in ng/mL of plasma d-methylphenidate (d-MPH).  Drafted by
# Claude Code, 2026-12-01, at the request of Steven L. Shafer; the outpatient
# top-200 list of docs/library-expansion/plan.csv, rank 144.
#
# Dexmethylphenidate IS d-MPH, the active enantiomer the library's
# methylphenidate model already plots (Lyauk 2016, R/drugs_methylphenidate.R,
# whose header gives the source, the reduction of its transit absorption to a
# lag and first-order absorption, and the checks).  That model's parameters are
# apparent d-MPH parameters and its racemic tablet enters at half its mass
# (METHYLPHENIDATE_D_FRACTION).  A Focalin tablet is all d-MPH, so here the
# whole dose enters, with the same disposition and absorption.
#
# THE BRIDGE is the Focalin label (12.3): "Comparable plasma
# dexmethylphenidate levels were achieved following single
# dl-threo-methylphenidate HCl doses given as capsules in twice the total mg
# amount (equimolar with respect to Focalin)", both doses as the hydrochloride,
# so the mg of each is on one basis.  The label also says that "there is
# little or no in vivo interconversion to the l-threo-enantiomer", and gives a
# terminal half-life of about 2.2 hours and a peak at 1 to 1.5 hours fasting.
# Derived, not fitted: no population model of dexmethylphenidate itself was
# found, and none is needed while the label's equivalence holds.
#
# Focalin XR (bimodal beads) is not offered: its release is a product of its
# own, and the methylphenidate model's Concerta pulses do not describe it.
#
# COVARIATES, BODY SIZE AND PREGNANCY are methylphenidate's: female sex slows
# absorption (Lyauk), the size factors are Lyauk's allometry with the switch
# off.  The label's adult women had 25-35% higher weight-adjusted AUC (n = 6
# against 9), which the model does not carry on clearance.  No band, no
# effect site: as for methylphenidate.
#
# References
# ----------
# Lyauk YK et al., Clin Transl Sci 2016;9:337-345.
#   https://doi.org/10.1111/cts.12423
# FOCALIN (dexmethylphenidate hydrochloride) tablets, prescribing information,
#   NDA 021278, revised 5/2024 (DailyMed setid
#   2016f5c2-95d2-4655-af65-c588c2bf5e6d).
# -----------------------------------------------------------------------------

#' Dexmethylphenidate (d-methylphenidate) pharmacokinetics
#'
#' Plasma d-methylphenidate after oral immediate-release dexmethylphenidate
#' (Focalin): the methylphenidate model (Lyauk 2016) with the whole dose
#' entering, by the label's equivalence; see the header of the file.
#'
#' @inheritParams methylphenidate
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
dexmethylphenidate <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  X <- methylphenidate(weight, height, age, sex, adjustToFFM)
  X$PK <- lapply(X$PK, function(s) { s$bioavailability_PO <- 1; s })
  X$oralPulses <- NULL   # Concerta's release; Focalin XR is not offered
  X$reference <- paste0(
    "Lyauk YK et al., Clin Transl Sci 2016;9:337-345, ",
    "https://doi.org/10.1111/cts.12423 (d-methylphenidate in healthy adults; ",
    "transit absorption reduced to a lag time), with the whole Focalin dose ",
    "entering as d-methylphenidate: the Focalin label (NDA 021278, 12.3) gives ",
    "comparable d-methylphenidate levels after racemic methylphenidate at twice ",
    "the mg. Concentration only.")
  X
}
