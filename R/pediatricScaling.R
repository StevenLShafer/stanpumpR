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
# `adultScalingInChild`.  Calling pkSizeFactors() says only that the model
# was carried to the child by size, not how (some models read only its
# pkWeight and apply exponents of their own), so the notice says that, and
# not that clearance went as the 0.75 power (Devin's review of PR 1239).  A
# model is not flagged when its source population included children under
# 5: it is listed in PEDIATRIC_SCALING_OWN_MATURATION (with the models that
# carry a maturation of clearance of their own), or it is a model group's
# candidate whose source (MODEL_GROUPS' ageMin) was that young, or the call
# says `pediatricSource = TRUE` (anakinra's subcutaneous model).  A call may
# name the `routes` its adult anchor serves (anakinra's intravenous system),
# and the app then names the drug only when one of them is dosed.  A model
# that scales on weight in its own code, without pkSizeFactors(), is not
# seen; see the help page (inst/app-help/cautions.md).

# Below this age (years) adult clearance scaled by size alone is flagged:
# Calvier 2017's age from which fixed 0.75 scaling was within 30% for every
# filtered drug and for hepatic drugs with mature enzymes.
PEDIATRIC_SCALING_AGE <- 5

# A source cohort this young or younger (typical age, years) is a cohort of
# children: scaling from it is not an extrapolation from adults.
PEDIATRIC_SCALING_ADULT_COHORT_AGE <- 18

# Models that call pkSizeFactors() but carry a maturation of clearance of
# their own, or whose source population included children under 5 (checked
# 2026-12-08 by reading each file that calls pkSizeFactors() and names a
# maturation or a pediatric population; the second group after Devin's
# review of PR 1239).  An adult model whose header says it has no maturation
# term (acetaminophen, diamorphine, ibuprofen, emicizumab) is not
# here, nor one fitted only in older children (mixedAmphetamineSalts, 6-12
# years).  caffeine WAS in that second list until 2026-12-27, when its
# clearance gained a maturation in postmenstrual age (#1470): a drug that
# gains one has to move to the list below, or the app goes on telling the
# user its clearance carries 'no maturation of the liver or kidneys' while
# the Gestational age at birth field visibly moves its curve (Devin's
# live-preview QA of that pull request, which is how this was found).
PEDIATRIC_SCALING_OWN_MATURATION <- c(
  # a maturation of clearance in postmenstrual or postnatal age
  "abacavir", "caffeine", "ceftazidime", "desmetramadol", "dexmedetomidine",
  "lamivudine", "ondansetron", "pantoprazole", "piperacillin", "tramadol",
  "milrinonePediatric", "dobutamineNeonatal",
  # an age-specific clearance from its source's own table (the label's)
  "theophylline",
  # fitted in neonates or children
  "caffeineNeonatal", "carboplatinPediatric", "digoxinIVPediatric",
  "doxorubicinPediatric", "etoposidePediatric", "fenoldopamPediatric",
  "methotrexatePediatric", "methylphenidatePediatric", "vincristinePediatric",
  # a source population that included children under 5
  "moxifloxacin",          # Willmann 2019, 3 months to 18 years
  "naproxen",              # Valitalo 2012, 3 months to 12 years
  "cytarabine",            # Periclou 1996 below 19 years, from 0.17 years
  "levofloxacinTao",       # Tao 2026, 0.16-16 years
  "quinineLeJouan",        # 0.55-6.7 years
  "teicoplaninZhang",      # 0.2-14 years
  "antithrombinMoffett",   # Moffett 2017, neonates to 19 years
  "tamsulosin",            # Tsuda, 2-16 years
  "bosentan",              # children 2.2-9.2 years with the adults
  "diclofenac",            # Standing 2011, children 1-14 years
  "ethosuximide",          # the CAE trial's children
  "bleomycin",             # Yee 1983, children 1-17 years
  "pregabalin",            # Chan 2021, children 4-16 years with the adults
  "factorVIII",            # Allard 2020, 3-77 years
  "eftrenonacogAlfa"       # Koopman 2024, 2-71 years
)

# The candidates of the model groups whose source population was this young
pediatricScalingGroupCandidates <- function()
{
  unlist(lapply(MODEL_GROUPS, function(g)
    g$model[!is.na(g$ageMin) & g$ageMin < PEDIATRIC_SCALING_AGE]), use.names = FALSE)
}

# Where pkSizeFactors() records what it scaled; read and reset by getDrugPK().
# `routes` is the routes the recorded scalings serve, "*" for every route.
.pediatricScalingTrace <- new.env(parent = emptyenv())
.pediatricScalingTrace$child <- FALSE
.pediatricScalingTrace$routes <- character(0)

pediatricScalingTraceReset <- function()
{
  old <- isTRUE(.pediatricScalingTrace$child)
  .pediatricScalingTrace$child <- FALSE
  .pediatricScalingTrace$routes <- character(0)
  invisible(old)
}

pediatricScalingTraceRecord <- function(age, cohort, routes = NULL)
{
  if (!is.numeric(age) || length(age) != 1 || !is.finite(age)) return(invisible())
  if (age >= PEDIATRIC_SCALING_AGE) return(invisible())
  cohortAge <- if (is.null(cohort)) NULL else cohort$age
  if (!is.null(cohortAge) && is.finite(cohortAge) &&
      cohortAge < PEDIATRIC_SCALING_ADULT_COHORT_AGE)
    return(invisible())
  .pediatricScalingTrace$child <- TRUE
  .pediatricScalingTrace$routes <- union(.pediatricScalingTrace$routes,
                                         if (is.null(routes)) "*" else routes)
  invisible()
}

pediatricScalingTraceRecorded <- function() isTRUE(.pediatricScalingTrace$child)

# The routes the recorded scalings serve: NULL for every route
pediatricScalingTraceRoutes <- function()
{
  r <- .pediatricScalingTrace$routes
  if (!length(r) || "*" %in% r) NULL else r
}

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
  exempt <- c(PEDIATRIC_SCALING_OWN_MATURATION, pediatricScalingGroupCandidates())
  if (drug %in% exempt) return(FALSE)
  if (length(chosen) == 1 && chosen %in% exempt) return(FALSE)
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
    if (length(drugs) == 1) "This model was" else "These models were",
    " fitted in older patients and carried to this child by body size, with ",
    "no maturation of the liver or kidneys. In young children that can be ",
    "wrong in either direction: clearance overpredicted in newborns, ",
    "underpredicted in infants (Calvier 2017). Read these curves with extra caution."
  )
}

# The drugs of the PK sets (bayesUpdate()$drugs) to name, companions left out.
# A drug whose adult anchor serves only some routes (`adultScalingRoutes`) is
# named only when the dose table gives it by one of them.
pediatricScalingDrugs <- function(entries, doseTable = NULL)
{
  if (!length(entries)) return(character(0))
  flagged <- Filter(function(e) is.list(e) && isTRUE(e$adultScalingInChild) &&
                      is.null(e$companionOf), entries)
  keep <- vapply(names(flagged), function(name) {
    routes <- flagged[[name]][["adultScalingRoutes"]]
    if (is.null(routes) || is.null(doseTable)) return(TRUE)
    rows <- doseTable[as.character(doseTable$Drug) == name, , drop = FALSE]
    any(doseRoute(rows$Units) %in% routes)
  }, TRUE)
  names(flagged)[keep]
}
