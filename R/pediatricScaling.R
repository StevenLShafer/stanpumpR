# Adult clearance scaled to a young child (Steven L. Shafer, 2026-12-08:
# "Warn allometric scaling in children").
#
# pkSizeFactors() scales an adult-anchored model's clearance by the patient's
# fat-free mass over the reference man's, to the 0.75 power, with no term for
# the maturation of the enzymes or the kidneys.  Calvier EAM, Krekels EHJ,
# Valitalo PAJ, et al. (Clin Pharmacokinet 2017;56:273-285, PMID 27510367;
# papers/digests/PMID_27510367.md) simulated 12,620 hypothetical drugs and
# found fixed 0.75 scaling within 30% of the true clearance only from about 5
# years with mature enzymes; it overpredicted a filtered drug's clearance by
# up to 278% at 1 day.  The papers that cite it and the clinical datasets
# agree that the error changes sign.  Peeters 2010 (PMID 20214410, abstract):
# fixed 0.75 scaling of propofol clearance from adults was a median 216% high
# in neonates and 55% low in infants of 4-18 months, and adequate from 2
# years; Wang 2012 (PMID 22287046) found the same pattern.  So the warning
# says only that the curve may be wrong in either direction.  Every study compared scaled on total weight; none tested
# fat-free mass, which is what stanpumpR scales on.  The papers, read only in
# their abstracts so far, are in the download queue (2026-12-08).
#
# How it works: pkSizeFactors() records that it scaled a patient under
# PEDIATRIC_SCALING_AGE from an adult anchor (a model with no cohort, or
# anchored at a cohort of adults), and getDrugPK() reads that record around
# its call of the model function and says so in its output as
# `adultScalingInChild`.  A model with its own maturation of clearance, or
# fitted in children, is listed in PEDIATRIC_SCALING_OWN_MATURATION and is not
# flagged, whether it is called directly or chosen within a model group.  A
# model that scales on weight in its own code, without pkSizeFactors(), is not
# seen; see the help page (inst/app-help/cautions.md).

# Below this age (years) adult clearance scaled by size alone is flagged:
# Calvier 2017's age from which fixed 0.75 scaling was within 30% for every
# filtered drug and for hepatic drugs with mature enzymes.
PEDIATRIC_SCALING_AGE <- 5

# A source cohort this young or younger (typical age, years) is a cohort of
# children: scaling from it is not an extrapolation from adults.
PEDIATRIC_SCALING_ADULT_COHORT_AGE <- 18

# Models that call pkSizeFactors() but carry a maturation of clearance of
# their own, or were fitted in children (checked 2026-12-08 by reading each
# file that calls pkSizeFactors() and names a maturation or a pediatric
# population).  An adult model whose header says it has no maturation term
# (acetaminophen, caffeine, diamorphine, ibuprofen, emicizumab) is not here.
PEDIATRIC_SCALING_OWN_MATURATION <- c(
  # a maturation of clearance in postmenstrual or postnatal age
  "abacavir", "ceftazidime", "desmetramadol", "dexmedetomidine",
  "lamivudine", "ondansetron", "pantoprazole", "piperacillin", "tramadol",
  "milrinonePediatric", "dobutamineNeonatal",
  # fitted in neonates or children
  "caffeineNeonatal", "carboplatinPediatric", "digoxinIVPediatric",
  "doxorubicinPediatric", "etoposidePediatric", "fenoldopamPediatric",
  "methotrexatePediatric", "methylphenidatePediatric", "vincristinePediatric"
)

# Where pkSizeFactors() records what it scaled; read and reset by getDrugPK()
.pediatricScalingTrace <- new.env(parent = emptyenv())
.pediatricScalingTrace$child <- FALSE

pediatricScalingTraceReset <- function()
{
  old <- isTRUE(.pediatricScalingTrace$child)
  .pediatricScalingTrace$child <- FALSE
  invisible(old)
}

pediatricScalingTraceRecord <- function(age, cohort)
{
  if (!is.numeric(age) || length(age) != 1 || !is.finite(age)) return(invisible())
  if (age >= PEDIATRIC_SCALING_AGE) return(invisible())
  cohortAge <- if (is.null(cohort)) NULL else cohort$age
  if (!is.null(cohortAge) && is.finite(cohortAge) &&
      cohortAge < PEDIATRIC_SCALING_ADULT_COHORT_AGE)
    return(invisible())
  .pediatricScalingTrace$child <- TRUE
  invisible()
}

pediatricScalingTraceRecorded <- function() isTRUE(.pediatricScalingTrace$child)

#' Whether a model's clearance was scaled from adults to a child under 5
#'
#' @param drug the drug's name as getDrugPK() was given it
#' @param chosen the candidate a model group chose (`X$modelChosen`), or NULL
#' @param recorded whether pkSizeFactors() scaled a child under
#'   `PEDIATRIC_SCALING_AGE` from an adult anchor during the model's call
#' @return TRUE or FALSE
#' @keywords internal
pediatricScalingFlag <- function(drug, chosen, recorded)
{
  if (!isTRUE(recorded)) return(FALSE)
  if (drug %in% PEDIATRIC_SCALING_OWN_MATURATION) return(FALSE)
  if (length(chosen) == 1 && chosen %in% PEDIATRIC_SCALING_OWN_MATURATION) return(FALSE)
  TRUE
}

#' What the app says above the plot when adult clearance was scaled to a child
#'
#' @param drugs the drugs' names, as drawn
#' @return a string, or NULL for none
#' @keywords internal
pediatricScalingMessage <- function(drugs)
{
  drugs <- unique(drugs[nzchar(drugs)])
  if (length(drugs) == 0) return(NULL)
  paste0(
    "Scaled from adults to a child under ", PEDIATRIC_SCALING_AGE, ": ",
    paste(drugs, collapse = ", "), ". ",
    if (length(drugs) == 1) "This model's" else "These models'",
    " clearance is scaled by fat-free mass to the 0.75 power, with no ",
    "maturation of the liver or kidneys. In young children that can be wrong ",
    "in either direction: clearance overpredicted in newborns, underpredicted ",
    "in infants (Calvier 2017). Read these curves with extra caution."
  )
}

# The drugs of the PK sets (bayesUpdate()$drugs) to name, companions left out
pediatricScalingDrugs <- function(entries)
{
  if (!length(entries)) return(character(0))
  flagged <- Filter(function(e) is.list(e) && isTRUE(e$adultScalingInChild) &&
                      is.null(e$companionOf), entries)
  names(flagged)
}
