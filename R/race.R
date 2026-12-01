# -----------------------------------------------------------------------------
# The Patient Profile's Race and Hispanic or Latino ethnicity
# -----------------------------------------------------------------------------
# Drafted by Claude Code, 2026-11-29, at the request of Steven L. Shafer
# (2026-11-29: "Add a race field that only appears if a drug with race as a
# covariate of the pharmacokinetics or pharmacodynamics appears. Hide the race
# field if it is not required for a drug PK or PD model that is currently
# running.").
#
# About thirty library models come from a source with a race or ethnicity
# covariate, and until now every one was held at its source's reference group
# because the Patient Profile had no way to enter it (isavuconazole, Desai
# 2016: Asian patients cleared it 36% more slowly).  A model that has such a
# term names `race = RACE_DEFAULT`, `ethnicity = ETHNICITY_DEFAULT`, or both,
# in its signature; getDrugPK() passes each field only to the models that name
# it, so each field is read, shown (relevantFields(), R/patient-fields.R) and
# listed on its hover tip only while such a drug is in the dose table, as the
# Infection field is (R/infection.R).
#
# TWO FIELDS, NOT ONE (Steven L. Shafer's decision of 2026-11-29)
# ============================================================
# The sources use different schemes.  Race: "Asian"; "Japanese"; "Chinese",
# "Japanese" and other Asian (ceftazidime, Franzese 2022); "South Asian"
# (dabigatran); "East or South-East Asian" (ertugliflozin); "Black" or
# "African American".  Hispanic or Latino is ethnicity, a separate axis, as
# the US Office of Management and Budget's standard has it, and cenobamate's
# source fits African American and Hispanic separately (CL/F -14.7% and
# -13.3%).  One combined list could not enter a Black Hispanic patient, so
# the Patient Profile asks for race and for Hispanic or Latino ethnicity
# separately, as the US standard does.  Put to him with a single combined field
# and a five-group list as the alternatives.
#
# THE CATEGORIES
# ==============
# Race, the union of the sources' schemes:
#     notEntered     the default (below)
#     white          White
#     black          Black or African American
#     asianChinese   Asian: Chinese
#     asianJapanese  Asian: Japanese
#     asianSouth     Asian: South Asian (India, Pakistan, Bangladesh, Sri Lanka)
#     asianOther     Asian: other East or Southeast Asian (Korean, Thai, ...)
#     other          another race, or more than one
# Ethnicity:
#     notEntered, hispanic (Hispanic or Latino), notHispanic
# How a model reads each category is its own decision, stated in its header,
# made from what its source fitted.  A source's single "Asian" category takes
# all four Asian categories (raceIsAsian()); a source that fitted Japanese
# patients alone against everyone else takes asianJapanese only; and a
# category the source did not fit (an Asian patient for a source whose only
# race term is Black) is the source's reference.  A category's VALUE never
# changes, since a bookmark carries it; a source needing a category not here
# adds one.
#
# THE DEFAULT (Steven L. Shafer's decision of 2026-11-29)
# ===========
# RACE_DEFAULT and ETHNICITY_DEFAULT are "notEntered", which every model reads
# as THE CURVE IT DREW BEFORE THIS FIELD EXISTED, so no model's default curve
# moves when the field is added, and a blank means the model's own default, as
# it does for creatinine, albumin and AST.  For most models that curve is the
# source's reference group (isavuconazole's predominantly Caucasian clearance).
# For a model that already drew a NON-reference group by default, "Not entered"
# keeps THAT group, not the source's reference: safinamide drew White (its
# source's reference is Asian) and lisdexamfetamine drew non-Japanese (its
# source's reference is Japanese), so "Not entered" is White and non-Japanese
# for them.  Each model's header and help page say which group "Not entered"
# draws.  The other choice put to him for the default was White, which is most
# sources' reference but not that of a source fitted in an Asian or mixed
# cohort.
# -----------------------------------------------------------------------------

RACE_NOT_ENTERED    <- "notEntered"
RACE_WHITE          <- "white"
RACE_BLACK          <- "black"
RACE_ASIAN_CHINESE  <- "asianChinese"
RACE_ASIAN_JAPANESE <- "asianJapanese"
RACE_ASIAN_SOUTH    <- "asianSouth"
RACE_ASIAN_OTHER    <- "asianOther"
RACE_OTHER          <- "other"

# The choices, in the order the Patient Profile lists them, each with its label
RACE_LABELS <- c(
  "Not entered"                            = RACE_NOT_ENTERED,
  "White"                                  = RACE_WHITE,
  "Black or African American"              = RACE_BLACK,
  "Asian: Chinese"                         = RACE_ASIAN_CHINESE,
  "Asian: Japanese"                        = RACE_ASIAN_JAPANESE,
  "Asian: South Asian"                     = RACE_ASIAN_SOUTH,
  "Asian: other East or Southeast Asian"   = RACE_ASIAN_OTHER,
  "Other, or more than one"                = RACE_OTHER
)
RACE_VALUES <- unname(RACE_LABELS)
RACE_ASIAN <- c(RACE_ASIAN_CHINESE, RACE_ASIAN_JAPANESE, RACE_ASIAN_SOUTH, RACE_ASIAN_OTHER)

ETHNICITY_NOT_ENTERED  <- "notEntered"
ETHNICITY_HISPANIC     <- "hispanic"
ETHNICITY_NOT_HISPANIC <- "notHispanic"

ETHNICITY_LABELS <- c(
  "Not entered"            = ETHNICITY_NOT_ENTERED,
  "Hispanic or Latino"     = ETHNICITY_HISPANIC,
  "Not Hispanic or Latino" = ETHNICITY_NOT_HISPANIC
)
ETHNICITY_VALUES <- unname(ETHNICITY_LABELS)

# Steven L. Shafer's decision of 2026-11-29: see THE DEFAULT above.
RACE_DEFAULT      <- RACE_NOT_ENTERED
ETHNICITY_DEFAULT <- ETHNICITY_NOT_ENTERED

#' Check the race category
#'
#' @param x one of `RACE_VALUES`, or NULL (`RACE_DEFAULT`)
#' @returns the category
#' @keywords internal
checkRace <- function(x)
{
  if (is.null(x)) return(RACE_DEFAULT)
  if (!is.character(x) || length(x) != 1 || is.na(x) || !x %in% RACE_VALUES)
    stop("Invalid race: ", paste(x, collapse = ", "),
         ". Must be one of: ", paste(RACE_VALUES, collapse = ", "))
  # Return an unnamed value: the models compare it with identical(), which is
  # name-sensitive, so a named input must not slip through (Devin, PR #1059).
  unname(x)
}

#' Check the ethnicity category
#'
#' @param x one of `ETHNICITY_VALUES`, or NULL (`ETHNICITY_DEFAULT`)
#' @returns the category
#' @keywords internal
checkEthnicity <- function(x)
{
  if (is.null(x)) return(ETHNICITY_DEFAULT)
  if (!is.character(x) || length(x) != 1 || is.na(x) || !x %in% ETHNICITY_VALUES)
    stop("Invalid ethnicity: ", paste(x, collapse = ", "),
         ". Must be one of: ", paste(ETHNICITY_VALUES, collapse = ", "))
  unname(x)   # name-insensitive, as checkRace (Devin, PR #1059)
}

#' Is the race one of the Asian categories?
#'
#' For a source whose race covariate is a single "Asian" category.  "Not
#' entered" is not Asian: it is the source's reference.
#' @param race one of `RACE_VALUES`
#' @returns TRUE or FALSE
#' @keywords internal
raceIsAsian <- function(race)
{
  isTRUE(race %in% RACE_ASIAN)
}

#' Is the race the South Asian category?
#'
#' For a source whose race covariate is South Asian (India, Pakistan,
#' Bangladesh, Sri Lanka) against everyone else (dabigatran, Liesenfeld 2011).
#' The other Asian categories, and "Not entered", are the source's reference.
#' @param race one of `RACE_VALUES`
#' @returns TRUE or FALSE
#' @keywords internal
raceIsSouthAsian <- function(race)
{
  identical(race, RACE_ASIAN_SOUTH)
}

#' Is the race an East or South-East Asian category?
#'
#' For a source whose race covariate is East or South-East Asian (Chinese,
#' Japanese, Korean, Thai and the like) against everyone else, South Asians
#' included (ertugliflozin, Fediuk 2021: Japanese and patients enrolled in Hong
#' Kong, Korea, Malaysia, the Philippines, Taiwan and Thailand).  The South
#' Asian category, and "Not entered", are the source's reference.
#' @param race one of `RACE_VALUES`
#' @returns TRUE or FALSE
#' @keywords internal
raceIsEastSoutheastAsian <- function(race)
{
  isTRUE(race %in% c(RACE_ASIAN_CHINESE, RACE_ASIAN_JAPANESE, RACE_ASIAN_OTHER))
}

#' Is the patient Hispanic or Latino?
#'
#' "Not entered" is not: it is the source's reference.
#' @param ethnicity one of `ETHNICITY_VALUES`
#' @returns TRUE or FALSE
#' @keywords internal
ethnicityIsHispanic <- function(ethnicity)
{
  identical(ethnicity, ETHNICITY_HISPANIC)
}

#' The label the Patient Profile shows for a race category
#'
#' @param x one of `RACE_VALUES`
#' @returns its label, e.g. "Asian: Japanese"
#' @keywords internal
raceLabel <- function(x)
{
  names(RACE_LABELS)[match(x, RACE_LABELS)]
}

#' The label the Patient Profile shows for an ethnicity category
#'
#' @param x one of `ETHNICITY_VALUES`
#' @returns its label, e.g. "Hispanic or Latino"
#' @keywords internal
ethnicityLabel <- function(x)
{
  names(ETHNICITY_LABELS)[match(x, ETHNICITY_LABELS)]
}
