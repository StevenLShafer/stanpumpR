# -----------------------------------------------------------------------------
# Sulfamethoxazole, a component of Bactrim: Leegwater 2024
# -----------------------------------------------------------------------------
# The model, its source, its population and its constants are in the header
# of R/drugs_trimethoprim.R, which both components share
# (cotrimoxazoleComponent()).  Drafted by Claude Code, 2026-12-01.
# -----------------------------------------------------------------------------

#' Sulfamethoxazole (Leegwater 2024), a component of Bactrim
#'
#' @inheritParams baclofen
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
sulfamethoxazole <- function(weight, height, age, sex, adjustToFFM = TRUE,
                             creatinine = NULL, pregnant = FALSE)
{
  cotrimoxazoleComponent(weight, height, age, sex, adjustToFFM, creatinine, pregnant,
                         SULFAMETHOXAZOLE_CL, SULFAMETHOXAZOLE_EGFR_EXP,
                         SULFAMETHOXAZOLE_V, SULFAMETHOXAZOLE_KA, "sulfamethoxazole",
                         COTRIMOXAZOLE_COHORT)
}
