# -----------------------------------------------------------------------------
# The Patient Profile's Heart failure
# -----------------------------------------------------------------------------
# Drafted by Claude Code, 2026-12-31, at the request of Steven L. Shafer, who
# answered "Add the heart failure field as part of this" when the covariate
# was found in the ampicillin-sulbactam source and judged too large to hold
# silently at its reference value.
#
# Reeder and colleagues (Antimicrob Agents Chemother 2023;67:e0124822), the
# prospective study of ampicillin-sulbactam redosing in 40 surgical patients,
# fitted heart failure as a proportional effect on clearance for both
# moieties: CL x (1 + theta x HF), with theta -0.525 for ampicillin and
# -0.518 for sulbactam.  A patient with heart failure therefore clears about
# half as fast, which over a long operation is the difference between a
# redosing interval that holds above the MIC and one that does not.  Five of
# their 40 patients (12.5%) had it.
#
# A model reads the flag by naming `heartFailure = FALSE` in its signature.
# getDrugPK() passes it only to the models that name it, so the Patient
# Profile's field is read, shown (relevantFields(), R/patient-fields.R) and
# listed on its hover tip only while such a drug is in the dose table -- the
# same arrangement as Pulmonary hypertension (R/pulmonaryHypertension.R) and
# Infection (R/infection.R).
#
# It is deliberately one yes/no flag and not a severity scale.  Reeder fitted
# a binary indicator, which is what the chart records; NYHA class or ejection
# fraction would be a different covariate, and inventing one would be as
# unsound as guessing a parameter.  A model that one day has a graded term
# can name its own field.
# -----------------------------------------------------------------------------

#' Check the heart failure flag
#'
#' The Patient Profile's Heart failure, as a model reads it: TRUE when the
#' patient has heart failure, FALSE when they do not, and FALSE when nothing
#' was entered.  The check is the one \code{checkPulmonaryHypertension()}
#' makes, so a forged link or an API request carrying anything else is
#' refused rather than quietly read as FALSE.
#'
#' @param x TRUE, FALSE or NULL (FALSE)
#' @returns TRUE or FALSE
#' @keywords internal
checkHeartFailure <- function(x)
{
  if (is.null(x)) return(FALSE)
  if (!is.logical(x) || length(x) != 1 || is.na(x))
    stop("Invalid heartFailure: ", paste(x, collapse = ", "),
         ". Must be TRUE or FALSE")
  x
}
