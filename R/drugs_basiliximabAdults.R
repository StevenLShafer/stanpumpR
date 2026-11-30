# Basiliximab, adults: the adults's candidate of the basiliximab group
# (R/modelSelection.R), from the Simulect label's means; see R/basiliximab.R.
# Drafted by Claude Code, 2026-11-30.

#' Basiliximab pharmacokinetics, adults (Simulect label)
#'
#' Two compartments derived from the label's means for adults after kidney
#' transplantation; one candidate of the \code{basiliximab} group.  See
#' \code{R/basiliximab.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
basiliximabAdults <- function(weight, height, age, sex, adjustToFFM = TRUE)
  basiliximabFromLabel(weight, height, age, sex, adjustToFFM, "adults")
