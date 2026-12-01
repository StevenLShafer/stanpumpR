# -----------------------------------------------------------------------------
# Factor X from Kcentra (four-factor prothrombin complex concentrate)
# -----------------------------------------------------------------------------
# A component of the combination product Kcentra (R/combination-products.R),
# with no dose units of its own: Kcentra is dosed in units of factor IX and
# drawn as its four factors.  The model, its source (Ostermann 2007,
# PMID 17938803) and every decision are in the header of
# R/prothrombinComplex.R, which builds all four.
# -----------------------------------------------------------------------------

#' Factor X from Kcentra (Ostermann 2007)
#'
#' The factor X of Kcentra, a component drawn when Kcentra is dosed,
#' plotted as the patient's own factor X activity plus the infused activity,
#' in IU/dL; see the header of \code{R/prothrombinComplex.R}.
#'
#' @inheritParams cefazolin
#' @param factorXBaseline the patient's own factor X activity in IU/dL, or
#'   NULL for 100 IU/dL, normal activity, the healthy volunteers of the source
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
factorX <- function(weight, height, age, sex, adjustToFFM = TRUE,
                    factorXBaseline = NULL)
{
  pccFactorModel("factorX", weight, height, age, sex, adjustToFFM,
                 factorXBaseline, "factor X")
}
