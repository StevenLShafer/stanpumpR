# -----------------------------------------------------------------------------
# Allopurinol (Zyloprim), oral, plotted as its active metabolite oxypurinol:
# Hishe 2023
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of allopurinol, concentrations in mcg/mL (mg/L) of OXYPURINOL in plasma.
# Concentration only.  Drafted by Claude Code, 2026-12-01, at the request of
# Steven L. Shafer; the outpatient top-200 list of
# docs/library-expansion/plan.csv, rank 44.
#
# SOURCE
# ======
# Hishe HZ, Stocker SL, Stamp LK, Dalbeth N, Merriman TR, Phipps-Green A,
# Wright DFB.  The impact of genetic variability in urate transporters on
# oxypurinol pharmacokinetics.  Clin Transl Sci 2023;16:422-428 (PMID
# 36398357, doi 10.1111/cts.13460).  The PDF is in the archive and carded
# (papers/digests/PMID_36398357.md); the Supporting Information (Appendix S1,
# the analysis; Appendix S2, the NONMEM code; Table S1, the demographics) was
# read from the copy Europe PMC serves (PMC10014700) on 2026-12-01.
#
# 300 adults with gout in New Zealand taking allopurinol 50-900 mg daily, 2841
# plasma oxypurinol concentrations from five studies; median age 61 (23-86)
# years, weight 102 (51-186) kg, Cockcroft-Gault creatinine clearance 63
# (4.1-167) mL/min, 286 of 325 men (Table S1).  One compartment of
# oxypurinol with first-order input from the allopurinol dose (ADVAN2;
# allopurinol itself was not measured in every study, so no parent-metabolite
# model was fitted, Appendix S1).  Table 2 and the code:
#
#     CL/F = 0.97 L/h x (CLcr / 6 L/h)^0.58 x 0.79 (diuretic) x 1.25 (Pacific
#            Island ethnicity) x (WT / 70)^0.34
#     V/F  = 49 L x WT / 70
#     ka   = 0.993 /h (fixed)
#
# with CLcr Cockcroft-Gault in L/h and WT total weight in kg.
#
# THE DOSE BASIS (Shafer's decision, 2026-12-01)
# ==============================================
# The model's concentrations are in umol/L, so its doses were in umol, and
# Appendix S1 says only that "a conversion factor of 0.9 was used to present
# the relationship between allopurinol and oxypurinol"; the code has no
# factor, so it was applied in the dataset.  How mg of allopurinol became
# umol is not printed.  Shafer chose the molar reading, the one that
# conserves the drug: 90% of the allopurinol molecules become oxypurinol,
#
#     umol oxypurinol = 0.9 x mg allopurinol / 136.11 x 1000,
#
# so a dose of D mg reaches the model as 0.9 x D x 152.11/136.11 = 1.00580 D
# mg of oxypurinol, and the concentration is in mg/L.  That factor is carried
# as the "bioavailability" below (ALLOPURINOL_TO_OXYPURINOL); the apparent CL
# and V are the paper's.  The other reading (0.9 x mg / 152.11) gives curves
# 12% lower.  The ZYLOPRIM label is the unfitted check and favours this one:
# after 300 mg it gives a peak of about 6.5 mcg/mL of oxypurinol at 4.5 h,
# where this model gives 5.7 mcg/mL at 4.0 h for the reference man (the mass
# reading 5.1).
#
# COVARIATES
# ==========
# Renal function is Cockcroft-Gault from the Patient Profile's serum
# creatinine (adultEquivalentCreatinine(); a blank field is an assumed normal
# value, so renal impairment is then not represented), held within the
# studied 4.1-167 mL/min.  Weight enters both parameters as the source fitted
# it, evaluated at the pharmacokinetic weight with the fat-free-mass switch on
# and at total weight with it off; no further size factor.  The diuretic term
# (0.79) is held at no diuretic: the Patient Profile has no concomitant
# medication field.  The Pacific Island term (1.25) is held at the
# reference: the Race field (R/race.R) has no Pacific Islander category.
# Genotypes, sex, fat-free mass and age were tested and not retained.
#
# The parent drug is not plotted: no adult source here fits allopurinol and
# oxypurinol jointly (Wright 2013, PMID 23475133, does; its full text has not
# been read).
#
# PREGNANCY.  No pharmacokinetic study of oral allopurinol in pregnant women
# was found; nothing is applied (pregnancyRegistry).
#
# References
# ----------
# Hishe HZ et al., Clin Transl Sci 2023;16:422-428.
#   https://doi.org/10.1111/cts.13460
# ZYLOPRIM (allopurinol) tablets, US prescribing information, Prometheus
#   Laboratories, NDA 016084, revised 11/2009.
# -----------------------------------------------------------------------------
ALLOPURINOL_CL           <- 0.97    # L/h, oxypurinol CL/F at CLcr 6 L/h, 70 kg
ALLOPURINOL_CLCR_REF     <- 6       # L/h (100 mL/min), Cockcroft-Gault
ALLOPURINOL_CLCR_EXP     <- 0.58
ALLOPURINOL_WT_EXP       <- 0.34
ALLOPURINOL_V            <- 49      # L at 70 kg, linear in weight
ALLOPURINOL_KA           <- 0.993   # /h, fixed
ALLOPURINOL_CLCR_MIN     <- 4.1     # mL/min, the studied range (Table S1)
ALLOPURINOL_CLCR_MAX     <- 167
ALLOPURINOL_MW           <- 136.11  # g/mol
OXYPURINOL_MW            <- 152.11  # g/mol
ALLOPURINOL_CONVERSION   <- 0.9     # Appendix S1
# mg of oxypurinol per mg of allopurinol, the molar reading (Shafer)
ALLOPURINOL_TO_OXYPURINOL <- ALLOPURINOL_CONVERSION * OXYPURINOL_MW / ALLOPURINOL_MW

#' Allopurinol, oral, plotted as oxypurinol (Hishe 2023)
#'
#' One compartment of oxypurinol with first-order input from the allopurinol
#' dose; clearance from Cockcroft-Gault creatinine clearance and weight.  See
#' the header of \code{R/drugs_allopurinol.R}.
#'
#' @inheritParams cefazolin
#' @param adjustToFFM when \code{TRUE}, evaluate the weight and
#'   creatinine-clearance terms at the pharmacokinetic weight
#' @param creatinine serum creatinine in mg/dL, or NULL for the assumed normal
#'   value for age and sex, which represents no renal impairment
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
allopurinol <- function(weight, height, age, sex, adjustToFFM = TRUE,
                        creatinine = NULL)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW  <- if (isTRUE(adjustToFFM)) size$pkWeight else weight

  crcl <- creatinineClearanceCG(pkW, age, sex,                      # mL/min
                                adultEquivalentCreatinine(creatinine, age, sex))
  crcl <- min(max(crcl, ALLOPURINOL_CLCR_MIN), ALLOPURINOL_CLCR_MAX)
  cl <- ALLOPURINOL_CL * (crcl * 60 / 1000 / ALLOPURINOL_CLCR_REF)^ALLOPURINOL_CLCR_EXP *
    (pkW / 70)^ALLOPURINOL_WT_EXP                                   # L/h
  v  <- ALLOPURINOL_V * pkW / 70                                    # L

  default <- list(
    v1  = v,
    v2  = 1,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = ALLOPURINOL_KA / 60,
    bioavailability_PO = ALLOPURINOL_TO_OXYPURINOL,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic range; see the help page
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Hishe HZ et al., Clin Transl Sci 2023;16:422-428 (300 adults with gout, ",
      "allopurinol 50-900 mg/day): one compartment of oxypurinol, CL/F 0.97 L/h x ",
      "(Cockcroft-Gault CLcr/6 L/h)^0.58 x (WT/70)^0.34, V/F 49 L x WT/70, ka 0.993 /h; ",
      "no diuretic, not Pacific Islander; the dose converted to oxypurinol as 0.9 ",
      "of the molar dose (Shafer, 2026-12-01). Oxypurinol in plasma; allopurinol ",
      "itself is not plotted. https://doi.org/10.1111/cts.13460")
  )
}
