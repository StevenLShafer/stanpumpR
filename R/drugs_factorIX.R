# -----------------------------------------------------------------------------
# Factor IX from Kcentra (four-factor prothrombin complex concentrate)
# -----------------------------------------------------------------------------
# A component of the combination product Kcentra (R/combination-products.R),
# with no dose units of its own: Kcentra is dosed in units of factor IX and
# drawn as its four factors.  The model, its source (Ostermann 2007,
# PMID 17938803) and every decision are in the header of
# R/prothrombinComplex.R, which builds all four.
# -----------------------------------------------------------------------------

#' Factor IX from Kcentra (Ostermann 2007)
#'
#' The factor IX of Kcentra, a component drawn when Kcentra is dosed,
#' plotted as the patient's own factor IX activity plus the infused activity,
#' in IU/dL; see the header of \code{R/prothrombinComplex.R}.
#'
#' @inheritParams cefazolin
#' @param factorIXBaseline the patient's own factor IX activity in IU/dL, or
#'   NULL for 100 IU/dL, normal activity, the healthy volunteers of the source
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
factorIX <- function(weight, height, age, sex, adjustToFFM = TRUE,
                     factorIXBaseline = NULL)
{
  pccFactorModel("factorIX", weight, height, age, sex, adjustToFFM,
                 factorIXBaseline, "factor IX")
}
