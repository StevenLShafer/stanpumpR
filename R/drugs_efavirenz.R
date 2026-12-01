# -----------------------------------------------------------------------------
# Efavirenz, oral (Sustiva and generics): Csajka 2003, with the CYP2B6
# 516G>T effect of Vucicevic 2025
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of efavirenz, concentrations in mcg/mL (= mg/L) of total efavirenz in
# plasma.  Concentration only.  Drafted by Claude Code, 2026-12-01, at the
# request of Steven L. Shafer (docs/library-expansion/plan.csv, Antivirals),
# who chose Csajka's model with Vucicevic's CYP2B6 effect (2026-12-01).
#
# SOURCE
# ======
# Csajka C, Marzolini C, Fattinger K, Decosterd LA, Fellay J, Telenti A,
# Biollaz J, Buclin T.  Population pharmacokinetics and effects of efavirenz in
# patients with human immunodeficiency virus infection.  Clin Pharmacol Ther
# 2003;73:20-30 (PMID 12545140, doi 10.1067/mcp.2003.22; read on the PDF,
# Tables I-III).  235 outpatients with HIV in Lausanne (170 men, 65 women;
# median 38 years, 18-75; 66 kg, 41-114; 172 cm, 144-198; 193 white, 30
# black), 719 concentrations at steady state on 600 mg once daily at bedtime,
# NONMEM, F fixed to 1.  Table III, the final model, which has no covariates:
#
#     one compartment, first-order absorption, no lag
#     CL/F 9.4 L/h    V/F 252 L    ka 0.30 /h
#
# Weight, height, age, sex, ethnicity and co-medication were tested (Table
# II) and none was kept.
#
# CYP2B6 ([decision])
# ===================
# Csajka did not test CYP2B6.  Vucicevic K et al., Cureus 2025;17:e88533 (PMID
# 40851704, doi 10.7759/cureus.88533; read on the PDF, Table 2): 89 Serbian
# adults, one sample each, CL/F 13.9 L/h in 516GG with V/F and ka fixed (ka
# 0.3 /h from Csajka), and CL/F x (1 - 0.364) = x 0.636 in 516GT carriers
# (n = 30; there were no 516TT patients).  So, through the Patient Profile's
# CYP 2B6 phenotype (the CPIC categories, R/constants.R):
#
#   * normal, rapid and ultrarapid: Csajka's 9.4 L/h unchanged.  Csajka's
#     cohort was unselected for genotype, so its value is a population mix of
#     516G>T genotypes rather than the GG value; it is used as published, so
#     that a patient whose genotype is not entered gets the published model.
#   * intermediate (516GT, *1/*6): x 0.636, Vucicevic's ratio.
#   * poor (516TT, *6/*6): x 0.636^2 = 0.404, extrapolated by gene dose,
#     since Vucicevic had no homozygotes.  The label's QT study (section
#     12.2) found the steady-state peak 2.25-fold higher in *6/*6 than in
#     *1/*1 after 600 mg daily; this model gives 2.21-fold (pinned in the
#     test).
#
# Vucicevic's second term, c.485-18C>T TT (x 0.732), has no field: the
# phenotype field cannot say it.
#
# BODY SIZE.  No parameter has a size term, so every volume and clearance takes
# the fat-free-mass factors anchored at Csajka's cohort (docs/weight-
# adjustment.md, *Anchoring at the source's cohort*): 170 men and 65 women at
# the printed medians, 66 kg, 38 years and 172 cm (one height, the cohort's,
# as printed).  With the switch off the published values are used as printed.
#
# NOT APPLIED.  Black ethnicity (CL 7.96 against 9.60 L/h, or F x 1.24; tested
# and not kept, the clinical effect judged small), CYP3A4 inhibitors and
# inducers, and food (the label: a high-fat meal raises the AUC of a tablet
# 28% and its peak 79%; efavirenz is taken fasting, at bedtime).
#
# HALF-LIFE.  Csajka's derived half-life is 19 h; the label gives 40 to 55 h
# after multiple doses.  Csajka's sparse samples (mostly 8 to 20 h after a
# dose) identify clearance and not the terminal phase (AGENTS.md, Comparing
# sources: only clearance is real), so the model is used as published and the
# help page says so.
#
# CHECKS (pinned in tests/testthat/test-drugs-efavirenz.R; switch off).  The
# label (section 12.3), 35 patients on 600 mg once daily at steady state: AUC
# 184 +/- 73 uM.h, Cmax 12.9 +/- 3.7 uM, Cmin 5.6 +/- 3.2 uM, which at
# 315.68 g/mol are 58.1, 4.07 and 1.77 mg/L.  This model: AUC 600/9.4 = 63.8
# mg.h/L (10% above), Cmax 3.23 mg/L (21% below) and Cmin 1.88 mg/L (6%
# above), the trough being Csajka's own population trough at 600 mg daily,
# 1876 ug/L.  Csajka's ka (0.30 /h, SE 31%) was poorly identified by samples
# taken mostly late in the interval, which may explain the lower peak.
#
# PREGNANCY.  Unquantified (data-raw/pregnancyRegistry.R, the efavirenz row).
#
# References
# ----------
# Csajka C et al., Clin Pharmacol Ther 2003;73:20-30.
#   https://doi.org/10.1067/mcp.2003.22
# Vucicevic K et al., Cureus 2025;17:e88533.
#   https://doi.org/10.7759/cureus.88533
# Efavirenz tablets, US prescribing information (Aurobindo, ANDA 077673,
#   revised 12/2023; the reference listed drug is Sustiva, NDA 021360).
# -----------------------------------------------------------------------------
EFAVIRENZ_CSAJKA <- list(
  cl = 9.4, v = 252, ka = 0.30           # L/h, L, /h
)
# CL/F multiplier by CYP2B6 phenotype (Vucicevic 2025's 516GT ratio)
EFAVIRENZ_CYP2B6_GT <- 1 - 0.364
EFAVIRENZ_CYP2B6 <- c(poor = EFAVIRENZ_CYP2B6_GT^2, intermediate = EFAVIRENZ_CYP2B6_GT,
                      normal = 1, rapid = 1, ultrarapid = 1)
# Csajka's cohort (Table I): the printed medians, one height for both sexes
EFAVIRENZ_COHORT <- list(weight = 66, height = 172, age = 38, men = 170, women = 65)

#' Efavirenz, oral (Csajka 2003, CYP2B6 from Vucicevic 2025)
#'
#' One compartment, apparent oral parameters; see the header of
#' \code{R/drugs_efavirenz.R}.
#'
#' @inheritParams cefazolin
#' @param cyp2b6 CYP2B6 phenotype, one of \code{CYP2B6_VALUES}
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
efavirenz <- function(weight, height, age, sex, adjustToFFM = TRUE,
                      cyp2b6 = CYP2B6_DEFAULT)
{
  g <- EFAVIRENZ_CYP2B6[as.character(cyp2b6)]
  if (length(cyp2b6) != 1L || is.na(g))
    stop("Invalid cyp2b6 for efavirenz: ", paste(cyp2b6, collapse = ", "))
  p <- EFAVIRENZ_CSAJKA
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, EFAVIRENZ_COHORT))

  default <- list(
    v1  = p$v * size$volume,
    v2  = 1,                                 # placeholder: one compartment
    v3  = 1,
    cl1 = p$cl * g[[1]] * size$clearance / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = p$ka / 60,
    bioavailability_PO = 1,                  # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Csajka C et al., Clin Pharmacol Ther 2003;73:20-30 (235 adults with HIV at ",
    "steady state): one compartment, CL/F 9.4 L/h, V/F 252 L, ka 0.30 /h",
    if (g[[1]] != 1) sprintf(", CL/F x %.3f for a CYP2B6 %s metaboliser (Vucicevic K et al., Cureus 2025;17:e88533: x 0.636 per 516T allele%s)",
                             g[[1]], cyp2b6,
                             if (cyp2b6 == CYP2B6_POOR) ", squared for two by extrapolation" else "")
    else "",
    ". https://doi.org/10.1067/mcp.2003.22")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 2.5,      # Csajka's 1 to 4 mg/L target (therapeuticRanges.csv)
    upperTypical = 4,
    lowerTypical = 1,
    reference = reference
  )
}
