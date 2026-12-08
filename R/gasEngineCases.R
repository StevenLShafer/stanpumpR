# GasEngineR's teaching cases (step 9; Steven L. Shafer, 2026-12-07: "Yes to
# all recommendations in the order given", the first being a menu of starting
# cases).  The cases are stanpumpR's own teaching scenarios
# (R/help-scenarios.R), every one that runs on the gas engine alone: a
# ventilator and nothing but the machine's gases.  So a scenario added there
# joins the menu by itself, and a case and its stanpumpR page say the same
# thing.  Each opens with its own patient, its whole dose table (the
# changes it makes later, at 10 or 45 minutes, play as the case reaches them)
# and its physiology events; a change on the machine at a time replaces
# whatever the scenario does from that time on, as any change does
# (gasLiveRewind()).

#' The scenarios GasEngineR offers as teaching cases
#'
#' @returns a list of stanpumpR's teaching scenarios (helpScenarios()) with a
#'   ventilation row and no drug but the machine's gases
#' @keywords internal
gasLiveScenarios <- function()
  Filter(function(x) "ventilation" %in% x$doses$Drug && all(x$doses$Drug %in% gasLiveDrugs()) &&
           # a volatile agent to draw: GasEngineR draws a vaporizer's agent, so
           # a scenario of nitrous oxide alone would draw an unused sevoflurane
           # (Devin's review of PR 1217); stanpumpR's own Visualizer shows it
           any(x$doses$Drug %in% GAS_LIVE_AGENTS & x$doses$Dose > 0),
         helpScenarios())

#' The teaching cases' menu
#'
#' @returns choices for a select input: "" first, then the cases' ids named
#'   by their titles, grouped by the scenario's group
#' @keywords internal
gasLiveCaseChoices <- function()
{
  cases <- gasLiveScenarios()
  groups <- unique(vapply(cases, `[[`, "", "group"))
  c(list("Choose a teaching case" = ""), stats::setNames(lapply(groups, function(g) {
    inGroup <- Filter(function(x) identical(x$group, g), cases)
    stats::setNames(vapply(inGroup, `[[`, "", "id"), vapply(inGroup, `[[`, "", "title"))
  }), groups))
}

#' A teaching case as a GasEngineR session
#'
#' @param id a scenario's id, as gasLiveCaseChoices() offers it (untrusted:
#'   anything else is NULL)
#' @returns list(session, scenario), or NULL
#' @keywords internal
gasLiveFromScenario <- function(id)
{
  if (!is.character(id) || length(id) != 1 || !nzchar(id)) return(NULL)
  x <- Find(function(x) identical(x$id, id), gasLiveScenarios())
  if (is.null(x)) return(NULL)
  p <- x$patient
  s <- gasLiveNew(weight = p$weight, age = p$age, height = p$height,
                  sex = if (identical(p$sex, SEX_FEMALE)) SEX_FEMALE else SEX_MALE,
                  adjustToFFM = !isFALSE(p$adjustToFFM))
  gasLiveTakeTable(s, x$doses)
  if (!is.null(x$events) && !is.null(x$events$Settings)) {
    physiology <- x$events$Event == PHYSIOLOGY_EVENT_NAME
    s$events <- gasLiveEventRows(x$events$Time[physiology], x$events$Settings[physiology])
  }
  list(session = s, scenario = x)
}
