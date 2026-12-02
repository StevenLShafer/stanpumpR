# -----------------------------------------------------------------------------
# Drospirenone, a component of Yaz and Yasmin: Reif 2013
# -----------------------------------------------------------------------------
# The model, its source, its population and its constants are in the header
# of R/drugs_ethinylEstradiol.R, which both components share.  Drafted by
# Claude Code, 2026-12-02.
# -----------------------------------------------------------------------------

#' Drospirenone (Reif 2013), a component of Yaz and Yasmin
#'
#' Two compartments with first-order absorption after a lag, apparent oral
#' parameters, fitted in about 1100 healthy young women taking drospirenone
#' 3 mg with ethinyl estradiol 20 mcg.  Weight on clearance.  Concentration
#' only.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
drospirenone <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, REIF_COHORT))
  cl <- DROSPIRENONE_CL * (1 + DROSPIRENONE_CL_BW * (weight - REIF_REFERENCE_WEIGHT))

  default <- list(
    v1  = DROSPIRENONE_V1 * size$volume,
    v2  = DROSPIRENONE_V2 * size$volume,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = DROSPIRENONE_Q2 / 60 * size$clearance,
    cl3 = 0,
    ka_PO = DROSPIRENONE_KA / 60,
    bioavailability_PO = 1,   # apparent parameters
    tlag_PO = DROSPIRENONE_TLAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reifReference(sprintf(
      "drospirenone two compartments, CL/F %.2f L/h (3.52 L/h at 62 kg), V1 51.6, V2 204 L, Q 17.5 L/h, ka 2.18 /h, lag 0.372 h",
      cl))
  )
}
