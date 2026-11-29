# -----------------------------------------------------------------------------
# Factor VII from Kcentra (four-factor prothrombin complex concentrate)
# -----------------------------------------------------------------------------
# A component of the combination product Kcentra (R/combination-products.R),
# with no dose units of its own: Kcentra is dosed in units of factor IX and
# drawn as its four factors.  The model, its source (Ostermann 2007,
# PMID 17938803) and every decision are in the header of
# R/prothrombinComplex.R, which builds all four.
# -----------------------------------------------------------------------------

#' Factor VII from Kcentra (Ostermann 2007)
#'
#' The factor VII of Kcentra, a component drawn when Kcentra is dosed,
#' plotted as the patient's own factor VII activity plus the infused activity,
#' in IU/dL; see the header of \code{R/prothrombinComplex.R}.
#'
#' @inheritParams cefazolin
#' @param factorVIIBaseline the patient's own factor VII activity in IU/dL, or
#'   NULL for 100 IU/dL, normal activity, the healthy volunteers of the source
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
factorVII <- function(weight, height, age, sex, adjustToFFM = TRUE,
                      factorVIIBaseline = NULL)
{
  pccFactorModel("factorVII", weight, height, age, sex, adjustToFFM,
                 factorVIIBaseline, "factor VII")
}
