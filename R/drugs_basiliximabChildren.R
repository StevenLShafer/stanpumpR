# Basiliximab, children: the children's candidate of the basiliximab group
# (R/modelSelection.R), from the Simulect label's means; see R/basiliximab.R.
# Drafted by Claude Code, 2026-11-30.

#' Basiliximab pharmacokinetics, children (Simulect label)
#'
#' Two compartments derived from the label's means for children after kidney
#' transplantation; one candidate of the \code{basiliximab} group.  See
#' \code{R/basiliximab.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
basiliximabChildren <- function(weight, height, age, sex, adjustToFFM = TRUE)
  basiliximabFromLabel(weight, height, age, sex, adjustToFFM, "children")
