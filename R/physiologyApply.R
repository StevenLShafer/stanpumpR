# -----------------------------------------------------------------------------
# Apply: the Physiology panel's settings are always an event
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2026-12-04: "I think we should perhaps have an 'apply'
# button, as we did for the dose table, that becomes active when a change is
# made. The user needs to click 'apply' for the physiological alteration to
# occur. If we add a time field, then physiological changes are ALWAYS
# events. I think that is easier to understand. The default time would be 0,
# but the user can change that when altering physiology."  Until then, with
# no event the sliders acted on the whole run as they moved, and once any
# event existed they only set the next event to be created: in his testing
# an event at 5 minutes followed by a move of the temperature slider recorded
# "normal" and changed nothing.
#
# So the panel's controls only stage a change, and Apply records them as a
# physiology event (R/physiologyEvents.R) at the time typed beside it, 0 by
# default; the simulation reads the events alone, and with none the
# physiology is normal.  The I:E ratio, one setting for the whole run and not
# a field of an event, is applied by the same button.  Apply is enabled while
# the staged settings differ from those in force at the time typed (the last
# event at or before it, else normal) or the staged I:E ratio from the one
# applied.  Drafted by Claude Code, 2026-12-04.
#
# AN EVENT AT TIME 0 AND NO OTHER is the physiology from the start, which is
# what the sliders gave without events: app_server() hands that state to the
# engines as it handed them the sliders (physiologyEventsAfterStart() is then
# empty), so that drawing it is the same simulation, on the same engines, as
# before (the event engine's effect site differs from the closed form's by
# up to 0.8% for propofol, and a drug the event engine cannot switch would be
# held at normal).  With a later event the whole list goes to the event
# machinery, which starts from the event at 0 where there is one.
#
# LINKS.  The controls stage what Apply has not yet made, so a link no longer
# carries them (PHYSIOLOGY_CONTROL_INPUTS are excluded from bookmarks); it
# carries the event table and the applied I:E ratio.  A link made before
# 2026-12-04 carries the controls, and without a physiology event they were
# the physiology it drew, so onRestored() reads them as an event at time 0
# (physiologyLinkEvent()).
# -----------------------------------------------------------------------------

#' The settings of a physiology event in force at a time
#'
#' @param events physiologyEventsFrom()'s data frame
#' @param time minutes
#' @returns the settings of the last event at or before \code{time}, or
#'   normal physiology (physiologyEventNormal()) when there is none
#' @keywords internal
physiologyEventInForce <- function(events, time = 0)
{
  if (!is.data.frame(events) || nrow(events) == 0 || length(time) != 1 || !is.finite(time))
    return(physiologyEventNormal())
  i <- which(events$Time <= time)
  if (length(i) == 0) return(physiologyEventNormal())
  physiologyEventStates(events[max(i), , drop = FALSE])[[2]]
}

#' The physiology events the engines step through
#'
#' @param events physiologyEventsFrom()'s data frame
#' @returns \code{events} when any is after time 0, otherwise none (zero
#'   rows): an event at 0 alone is the physiology from the start, given to the
#'   engines as the settings it records (physiologyEventInForce(events, 0))
#' @keywords internal
physiologyEventsAfterStart <- function(events)
{
  if (!is.data.frame(events) || nrow(events) == 0 || !any(events$Time > 0))
    return(physiologyEventsFrom(NULL))
  events
}

#' The Physiology panel's controls as a physiology event's settings
#'
#' @param input the inputs, as a list or the session's input (a link's
#'   restored ones are untrusted: each is read by its own FromInput reader)
#' @param oldShunt TRUE for a link from before the shunt under anesthesia
#'   (it records no SHUNT_BOOKMARK_RULE): without the tube its slider, hidden
#'   then at 50% and never applied, is not a shunt the user chose
#' @param international TRUE when the haemoglobin slider was labelled in g/L,
#'   the unit used outside the United States (R/internationalUnits.R), so that
#'   what it holds is read back in g/dL; read from the inputs themselves
#' @returns settings, as checkPhysiologyEvent() returns them
#' @keywords internal
physiologyPanelSettingsFrom <- function(input, oldShunt = FALSE,
                                        international = internationalFromInput(input))
{
  get <- function(id) tryCatch(input[[id]], error = function(e) NULL)
  p <- physiologyFromInputs(stats::setNames(
    lapply(PHYSIOLOGY_FACTORS, function(f) get(physiologyInputId(f))), PHYSIOLOGY_FACTORS))
  tube <- endobronchialFromInput(get("endobronchialIntubation"))
  shunt <- if (isTRUE(oldShunt) && !tube) GAS_SHUNT_ANESTHESIA else
    shuntFromInput(get("physiology_shunt"), tube)
  checkPhysiologyEvent(c(
    p[PHYSIOLOGY_FACTORS],
    temperature = bodyTemperatureFromInput(get("physiology_temperature")),
    altitude = altitudeFromInput(get("physiology_altitude")),
    endobronchial = as.numeric(tube),
    # The haemoglobin slider is in g/L where the units used outside the United
    # States are on (R/internationalUnits.R); everything else reads g/dL
    haemoglobin = haemoglobinFromInput(
      labEntered(asScalarNumeric(get("physiology_haemoglobin")), "haemoglobin", international)),
    metabolism = metabolismFromInput(get("physiology_metabolism")),
    respiratoryQuotient = respiratoryQuotientFromInput(get("physiology_rq")),
    bicarbonate = bicarbonateFromInput(get("physiology_bicarbonate")),
    deadSpace = deadSpaceFromInput(get("physiology_deadspace")),
    shunt = shunt))
}

#' Whether two physiology events' settings are the same
#'
#' Compared as the event table records them (physiologyEventEncode()), so a
#' shunt at its state's default is the same whether given or not.
#' @param a,b settings
#' @keywords internal
physiologyEventSame <- function(a, b)
  identical(physiologyEventEncode(a), physiologyEventEncode(b))

#' An event table with a physiology event recorded at a time
#'
#' A physiology event already at that time is replaced: the simulation reads
#' only the last of two at one time (physiologyEventsFrom()), and appended,
#' both were drawn, the hover on the upper label giving the one dropped
#' (Gemini's round-5 audit, E-03).
#'
#' @param ET the event table (Time in minutes, Event, Settings)
#' @param time minutes, at least 0
#' @param settings the settings to record
#' @returns list(table, problem): the new table in time order and NULL, or
#'   NULL and a sentence saying why it could not be made
#' @keywords internal
physiologyEventRecord <- function(ET, time, settings)
{
  encoded <- tryCatch(physiologyEventEncode(settings), error = function(e) NULL)
  if (is.null(encoded))
    return(list(table = NULL, problem = "The physiology panel's settings could not be read."))
  if (!is.data.frame(ET) || is.null(ET$Time) || is.null(ET$Event))
    ET <- eventTableRows(numeric(0), character(0))
  same <- as.character(ET$Event) == PHYSIOLOGY_EVENT_NAME &
    suppressWarnings(as.numeric(as.character(ET$Time))) == time
  same[is.na(same)] <- FALSE
  settings <- eventTableSettings(ET)[!same]
  ET <- ET[!same, , drop = FALSE]
  if (nrow(ET) >= MAX_EVENT_ROWS)
    return(list(table = NULL,
                problem = sprintf("The event table holds at most %d events.", MAX_EVENT_ROWS)))
  ET <- eventTableRows(c(ET$Time, time), c(as.character(ET$Event), PHYSIOLOGY_EVENT_NAME),
                       c(settings, encoded))
  problem <- physiologyEventsProblem(ET)
  if (!is.null(problem)) return(list(table = NULL, problem = problem))
  ET <- ET[order(ET$Time, ET$Event), , drop = FALSE]
  rownames(ET) <- NULL
  list(table = ET, problem = NULL)
}

#' Put settings on the Physiology panel's controls
#'
#' What the panel stages until Apply: normal for Reset to normal, the
#' settings in force at time 0 after a link or a scenario is loaded.
#'
#' @param session the Shiny session
#' @param settings settings, as checkPhysiologyEvent() takes them
#' @param ieRatio the I:E ratio to show, or NULL to leave it
#' @param international TRUE where the haemoglobin slider is in g/L
#'   (R/internationalUnits.R)
#' @keywords internal
physiologyControlsShow <- function(session, settings, ieRatio = NULL,
                                   international = internationalFromSession(session))
{
  x <- checkPhysiologyEvent(settings)
  for (f in PHYSIOLOGY_FACTORS)
    updateSliderInput(session, physiologyInputId(f), value = log10(x[[f]]))
  updateSliderInput(session, "physiology_temperature", value = x[["temperature"]])
  updateSliderInput(session, "physiology_altitude", value = x[["altitude"]])
  updateCheckboxInput(session, "endobronchialIntubation", value = x[["endobronchial"]] == 1)
  updateSliderInput(session, "physiology_shunt", value = 100 * x[["shunt"]])
  # In the unit the slider is in, with the range that unit takes, sent
  # together so a value in g/L is never clamped to the g/dL range; and the
  # tracker told, so the number is read in that unit when it comes back
  # (internationalFieldTracker())
  hb <- labUnit("haemoglobin", international)
  hbValue <- labShown(x[["haemoglobin"]], "haemoglobin", international)
  updateSliderInput(session, "physiology_haemoglobin",
                    label = labLabel("Haemoglobin", "haemoglobin", international),
                    min = HAEMOGLOBIN_MIN * hb$factor, max = HAEMOGLOBIN_MAX * hb$factor,
                    step = if (isTRUE(international)) 5 else HAEMOGLOBIN_STEP,
                    value = hbValue)
  internationalFieldWritten(session, "physiology_haemoglobin", hbValue, international)
  updateSliderInput(session, "physiology_metabolism", value = x[["metabolism"]])
  updateSliderInput(session, "physiology_rq", value = x[["respiratoryQuotient"]])
  updateSliderInput(session, "physiology_bicarbonate", value = x[["bicarbonate"]])
  updateSliderInput(session, "physiology_deadspace", value = round(100 * x[["deadSpace"]]))
  if (!is.null(ieRatio))
    updateSelectInput(session, "physiology_ie", selected = checkIERatio(ieRatio))
  invisible(x)
}

#' The physiology a link from before 2026-12-04 drew, as an event at time 0
#'
#' Before Apply the controls acted on the whole run when the link had no
#' physiology event (with one they only set the next event, and drew
#' nothing).  So a link with no physiology event whose controls are away from
#' normal is read as an event at time 0 carrying them, and draws what it drew.
#'
#' @param input the link's restored inputs (state$input; untrusted)
#' @param values the link's values (state$values), for its shuntRule
#' @param ET the link's event table as restored (minutes)
#' @returns the settings of that event, or NULL when there is none to add
#' @keywords internal
physiologyLinkEvent <- function(input, values, ET)
{
  if (nrow(physiologyEventsFrom(ET)) > 0) return(NULL)
  oldShunt <- !identical(tryCatch(values$shuntRule, error = function(e) NULL), SHUNT_BOOKMARK_RULE)
  settings <- tryCatch(physiologyPanelSettingsFrom(input, oldShunt = oldShunt),
                       error = function(e) NULL)
  if (is.null(settings) || physiologyEventSame(settings, physiologyEventNormal())) return(NULL)
  settings
}

#' The Physiology panel's controls and Apply, which a link does not carry
#'
#' They stage a change only Apply makes, so a link carries the event table and
#' the applied I:E ratio (state$values$ieRatio), not what was staged.
#' @keywords internal
PHYSIOLOGY_CONTROL_INPUTS <- c(paste0("physiology_", c("liver", "renal", "cardiac", "gi")),
                               "physiology_temperature", "physiology_altitude",
                               "endobronchialIntubation", "physiology_shunt",
                               "physiology_haemoglobin", "physiology_metabolism",
                               "physiology_rq", "physiology_bicarbonate", "physiology_deadspace", "physiology_ie",
                               "physiologyTime", "physiologyApply")
