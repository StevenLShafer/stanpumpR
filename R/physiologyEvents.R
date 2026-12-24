# -----------------------------------------------------------------------------
# Physiology events: the physiology panel recorded at a time
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2026-11-19: "show [and] record changes in physiology at
# certain times, and then add that to the event table.  This would allow
# physiology to change during anesthesia.  Changes would always be step
# functions at the time ... There would be a button in the physiology slider
# box that said 'create event'.  The user would enter a time, in whatever units
# matched the plot time units, and the status of all sliders would be recorded
# at that time."  And: "At time 0 the sliders are all set to 1, sea level,
# and no endobronchial intubation ... If no event is set, then the assumption
# is that they go back to time 0.  However, if an event is set, then all of
# the sliders, and presence/absence of endobronchial intubation (if a gas) is
# recorded as of the time of the event.  The PK evolve from there with the new
# physiology ... the amounts in the compartments, whatever they represent,
# stay the same.  Flows and volumes change with the new physiology."  The
# event's label is "Physiology"; a hover tip gives the settings.  Drafted by
# Claude Code, 2026-11-19.
#
# SO THE TIME LINE IS: physiology is NORMAL from time 0
# (PHYSIOLOGY_STATE_NORMAL) until the first event, and each event's recorded
# settings from its time until the next.  Since 2026-12-04 physiology is
# always events (R/physiologyApply.R): the panel's controls only stage a
# change, which its Apply button records as an event at the time typed
# beside it (0 by default), and with no event the physiology is normal.
# Until then, without an event the sliders applied from time 0 as they
# moved, and with one they only set the next event to be created.
#
# WHERE THE SETTINGS LIVE.  In the event table, as the `Settings` column of a
# row whose Event is "Physiology": one string, physiologyEventEncode(), so the
# row carries its own settings through the Edit events dialog, a bookmark and
# the workbook, and a row is never separated from what it records.  Every
# reader parses it with physiologyEventDecode(), which refuses anything out of
# range (a link is untrusted input).
#
# THE INTRAVENOUS DRUGS.  A drug the sliders change is built once per
# physiology state (physiologyEventPK()): normal, then each event's settings.
# Its PK sets are merged, keyed by the clinical event and the state
# (physiologyEventKey(): the normal state keeps the clinical names, so
# "default" is still the set in force at time 0), and simCpCe() switches
# between them on one time line that interleaves the clinical events and the
# physiology events (physiologyEventTimeline()), on the event engine
# (advanceClosedForm1()).  At each switch convertState() carries the AMOUNT in
# each compartment into the new set's states -- Shafer's conversion, in
# STANPUMP since before the repository's first commit (2019-09-21), checked
# against a matrix exponential to 2e-15 on 2026-11-19 -- so drug does not move
# between compartments at a step; ke0 is per set, and the effect site, a
# concentration, carries across unchanged.
#
# NOT CHANGED BY AN EVENT.  A drug the sliders do not change
# (physiologyUnsupported(), or no applied row) is not changed by an event
# either.  A drug with several oral formulations takes the events (each
# formulation's sets are merged the same way).  A drug whose PK sets the
# antiseizure interactions replace with their own segments keeps the
# interactions' and is held at normal physiology, said in the panel
# (physiologyStepsSkipped()).  The TCI pump plans on the set in force at time
# 0 (an event at time 0 included, physiologyEventPump()) and does not re-plan
# at a later event, so the concentration drifts from the target after it, as
# it would in a patient.  The Bayesian update fits at normal physiology
# throughout and applies the events to the patient it finds.  Both DECIDED by
# Shafer on 2026-11-19 ("Keep both"): do not make the pump re-plan at events
# or the fit read them without reopening that decision.
#
# OPEN QUESTIONS, put to Shafer on 2026-11-19 and not yet answered (recorded
# here so a later session meets the question rather than its consequences):
#
#   DECIDED (Shafer, 2026-12-04): the sliders once an event exists.  As
#   built, the first event made physiology normal from time 0, and the
#   sliders only set the NEXT event to be recorded, so moving a slider no
#   longer changed the plot, which in his testing read as "the sliders do
#   nothing".  His answer: an Apply button and a time field, so that
#   physiological changes are ALWAYS events (R/physiologyApply.R).
#
#   DECIDED (Shafer, 2026-11-25; the question put as above, Gemini's
#   gas-engine audit C-01): the MAC band at a temperature event, and every
#   drug's band under changed physiology.  The band stays constant on a
#   panel whose drug the physiology does not change.  On a panel whose drug
#   it changes, at any time in the plot (the sliders or an event), the band
#   is REMOVED, and a grey, semi-transparent RIBBON is drawn from the drug's
#   curve under nominal (normal) physiology to its curve under the
#   physiology given, on the effect-site line (plasma where the drug has
#   none; for an inhaled agent the alveolar line, and on the MAC panel the
#   MAC line).  There is no extra line: the drug keeps its own colours, and
#   the nominal curve is only the ribbon's edge.  Shafer: a band that stays
#   the same "will appear to be a bug because it isn't what the physiology
#   teaches", and a Y axis that rescales can hide a change that the ribbon
#   shows within one panel.  The threshold line stays and, on the gas panels,
#   steps with the temperature in force.  Built 2026-11-25: R/physiologyRibbon.R
#   (physiologyRibbons(), thresholdSteps()), app_server()'s nominalDrugs(),
#   simulationPlot(nominal =), and a gas entry's endCeSteps.  The ribbon
#   follows the line the panel draws, effect site where shown, rather than
#   the alveolar line the working assumption named for an inhaled agent.
#
#   Not a decision, a lead: Single Paper Review "crashed" (Shiny's Reload
#   overlay, 2026-11-19) when Shafer opened it after using the sliders, the
#   physiology events and the Visualizer in the same session on
#   shinyapps.io.  It did not reproduce: the review module's server code runs
#   cleanly after those actions under testServer(), and nothing they leave in
#   the session is read by it.  A disconnect with no R error in testServer()
#   points at the worker itself, most likely memory: the tab's first render
#   starts a background R process (mirai) to count the month's reviews over
#   IMAP, on a worker already holding the Visualizer's run and several PK
#   sets per drug.  Next step: the shinyapps.io log for that time (rsconnect::
#   showLogs(), or the dashboard), looking for an R error or an out-of-memory
#   kill; then the instance's memory size.
# -----------------------------------------------------------------------------

#' The event name of a recorded physiology
#' @keywords internal
PHYSIOLOGY_EVENT_NAME <- "Physiology"

#' The physiology state index of normal physiology, before the first event
#' @keywords internal
PHYSIOLOGY_STATE_NORMAL <- 0L

#' The most physiology events one table may hold
#' @keywords internal
PHYSIOLOGY_EVENT_MAX <- 50L

#' The settings one physiology event records, in order
#' @keywords internal
PHYSIOLOGY_EVENT_FIELDS <- c(names(PHYSIOLOGY_DEFAULT), "altitude", "endobronchial",
                             "haemoglobin", "shunt", "metabolism", "respiratoryQuotient",
                             "bicarbonate", "deadSpace")

#' Normal physiology as a physiology event's settings
#' @keywords internal
physiologyEventNormal <- function()
  c(PHYSIOLOGY_DEFAULT, altitude = ALTITUDE_DEFAULT, endobronchial = 0,
    haemoglobin = ARTERIAL_OXYGEN_HAEMOGLOBIN, shunt = GAS_SHUNT_ANESTHESIA,
    metabolism = GAS_METABOLISM_DEFAULT, respiratoryQuotient = GAS_RESPIRATORY_QUOTIENT,
    bicarbonate = GAS_BICARBONATE_DEFAULT, deadSpace = GAS_DEAD_SPACE_FRACTION)

#' Check one physiology event's settings
#'
#' @param x a named numeric vector or list of PHYSIOLOGY_EVENT_FIELDS (a
#'   missing field is normal)
#' @returns the settings as a named numeric vector, endobronchial 0 or 1; an
#'   error if any is out of range
#' @keywords internal
checkPhysiologyEvent <- function(x)
{
  if (is.list(x)) x <- unlist(x)
  if (!is.numeric(x) && !is.logical(x)) stop("Invalid physiology event settings.")
  out <- physiologyEventNormal()
  if (is.null(names(x)) || !all(names(x) %in% PHYSIOLOGY_EVENT_FIELDS) ||
      anyDuplicated(names(x)))
    stop("Invalid physiology event settings: named by ",
         paste(PHYSIOLOGY_EVENT_FIELDS, collapse = ", "))
  out[names(x)] <- as.numeric(x)
  p <- checkPhysiology(out[names(PHYSIOLOGY_DEFAULT)])
  out[names(p)] <- p
  out[["altitude"]] <- checkAltitude(out[["altitude"]])
  if (!out[["endobronchial"]] %in% c(0, 1))
    stop("Invalid physiology event settings: endobronchial must be 0 or 1")
  out[["haemoglobin"]] <- checkHaemoglobin(out[["haemoglobin"]])
  # Metabolism and the respiratory quotient (R/gasProperties.R); one not
  # given, as in a link made before they existed, is normal
  out[["metabolism"]] <- checkMetabolism(out[["metabolism"]])
  out[["respiratoryQuotient"]] <- checkRespiratoryQuotient(out[["respiratoryQuotient"]])
  # The plasma bicarbonate the pH is computed from (R/gasCarbonDioxide.R)
  out[["bicarbonate"]] <- checkBicarbonate(out[["bicarbonate"]])
  # The dead space, a fraction of each breath (gasDeadSpace(); one not given,
  # as in a link made before it existed, is the normal 30%)
  out[["deadSpace"]] <- checkDeadSpace(out[["deadSpace"]])
  # The shunt fraction (a fraction, 0 to 0.5).  One not given is the state's
  # default, 10% under anesthesia and 50% with the tube (gasShuntDefault()),
  # so a link made when the shunt existed only with the tube reads as it did
  out[["shunt"]] <- if ("shunt" %in% names(x)) checkShunt(out[["shunt"]]) else
    gasShuntDefault(out[["endobronchial"]] == 1)
  out
}

#' A physiology event's settings as the event table's Settings string
#'
#' Only the settings away from normal, so that the string, which the Edit
#' events dialog shows, stays readable; "normal" when there are none.
#'
#' @param x settings, as checkPhysiologyEvent() takes them
#' @returns one string, "cardiac=0.5;temperature=34", or "normal"
#' @keywords internal
physiologyEventEncode <- function(x)
{
  x <- checkPhysiologyEvent(x)
  off <- x != physiologyEventNormal()
  # The shunt is recorded only away from its state's default
  off[["shunt"]] <- x[["shunt"]] != gasShuntDefault(x[["endobronchial"]] == 1)
  if (!any(off)) return(PHYSIOLOGY_EVENT_NORMAL_TEXT)
  paste0(names(x)[off], "=", vapply(unname(x[off]), function(v) format(v, digits = 15), ""),
         collapse = ";")
}

#' The Settings string of a physiology event at normal physiology
#' @keywords internal
PHYSIOLOGY_EVENT_NORMAL_TEXT <- "normal"

#' An event table's Settings column, "" where it has none
#' @param ET an event table
#' @returns a character vector, one per row
#' @keywords internal
eventTableSettings <- function(ET)
{
  n <- if (is.data.frame(ET)) nrow(ET) else 0L
  s <- if (is.data.frame(ET) && "Settings" %in% names(ET)) ET[["Settings"]] else NULL
  if (is.null(s) || length(s) != n) return(rep("", n))
  s <- vapply(s, function(v) if (length(v) == 1 && !is.na(v)) as.character(v) else "", "",
              USE.NAMES = FALSE)
  s
}

#' An event table from its columns, Settings "" where not given
#' @param Time,Event,Settings the columns
#' @keywords internal
eventTableRows <- function(Time, Event, Settings = rep("", length(Time)))
{
  data.frame(Time = Time, Event = as.character(Event), Settings = as.character(Settings),
             stringsAsFactors = FALSE)
}

#' The problem with a Physiology row's settings, or NULL
#'
#' Every Physiology row must carry settings physiologyEventDecode() reads; the
#' other rows carry none.
#'
#' @param ET an event table
#' @returns a sentence, or NULL
#' @keywords internal
physiologyEventsProblem <- function(ET)
{
  if (!is.data.frame(ET) || nrow(ET) == 0) return(NULL)
  settings <- eventTableSettings(ET)
  physiology <- as.character(ET$Event) == PHYSIOLOGY_EVENT_NAME
  physiology[is.na(physiology)] <- FALSE
  if (any(nchar(settings) > PHYSIOLOGY_EVENT_MAX_CHARS))
    return("An event's settings are too long.")
  if (sum(physiology) > PHYSIOLOGY_EVENT_MAX)
    return(sprintf("The event table holds at most %d physiology events.", PHYSIOLOGY_EVENT_MAX))
  unreadable <- physiology & vapply(settings, function(x) is.null(physiologyEventDecode(x)), TRUE)
  if (any(unreadable))
    return(paste("A Physiology event records the physiology panel's settings: record it with",
                 "Apply in the Physiology panel."))
  NULL
}

#' The longest Settings string read
#' @keywords internal
PHYSIOLOGY_EVENT_MAX_CHARS <- 400L

#' A Settings string read back
#'
#' Untrusted (a link carries it): anything but the fields, each once, each a
#' number in range, gives NULL.
#'
#' @param s the string
#' @returns the settings, as checkPhysiologyEvent() returns them, or NULL
#' @keywords internal
physiologyEventDecode <- function(s)
{
  if (!is.character(s) || length(s) != 1 || is.na(s) || nchar(s) > PHYSIOLOGY_EVENT_MAX_CHARS)
    return(NULL)
  if (identical(trimws(s), PHYSIOLOGY_EVENT_NORMAL_TEXT)) return(physiologyEventNormal())
  # strsplit() drops an empty last field, so "cardiac=0.5;" read as valid
  # (ChatGPT's review of PR #796, finding 10)
  if (!nzchar(s) || grepl("^;|;;|;$", s)) return(NULL)
  parts <- strsplit(s, ";", fixed = TRUE)[[1]]
  kv <- strsplit(parts, "=", fixed = TRUE)
  if (length(kv) == 0 || any(lengths(kv) != 2)) return(NULL)
  keys <- vapply(kv, `[[`, character(1), 1)
  values <- suppressWarnings(as.numeric(vapply(kv, `[[`, character(1), 2)))
  if (anyNA(values) || any(!is.finite(values))) return(NULL)
  tryCatch(checkPhysiologyEvent(stats::setNames(values, keys)), error = function(e) NULL)
}

#' A physiology event's settings in words, for the hover tip
#' @param x settings
#' @param gas whether to include the altitude and the intubation, which act
#'   on the inhaled agents only
#' @returns one string
#' @keywords internal
physiologyEventSummary <- function(x, gas = TRUE)
{
  x <- checkPhysiologyEvent(x)
  mult <- function(v) if (v == 1) "x1" else paste0("x", signif(v, 3))
  parts <- c(sprintf("Liver %s", mult(x[["liver"]])),
             sprintf("Kidney %s", mult(x[["renal"]])),
             sprintf("Cardiac output %s", mult(x[["cardiac"]])),
             sprintf("GI %s", mult(x[["gi"]])),
             sprintf("Temperature %s C", format(x[["temperature"]])))
  if (gas)
    parts <- c(parts,
               if (x[["altitude"]] > 0)
                 sprintf("Altitude %s m (%.0f Torr)", format(x[["altitude"]]),
                         barometricPressure(x[["altitude"]]))
               else "Sea level",
               sprintf("%s intubation, shunt %s%%, haemoglobin %s g/dL",
                       if (x[["endobronchial"]] == 1) "Endobronchial" else "Tracheal",
                       format(round(100 * x[["shunt"]], 1)), format(x[["haemoglobin"]])),
               sprintf("Metabolism %s, respiratory quotient %s", mult(x[["metabolism"]]),
                       format(x[["respiratoryQuotient"]])),
               sprintf("Bicarbonate %s mEq/L", format(x[["bicarbonate"]])),
               sprintf("Dead space %s%%", format(round(100 * x[["deadSpace"]]))))
  paste(parts, collapse = ", ")
}

#' The physiology events of an event table
#'
#' @param ET an event table (Time in minutes, Event, and Settings)
#' @returns a data frame of Time and the PHYSIOLOGY_EVENT_FIELDS, one row per
#'   readable Physiology row in time order (the last of a tie in force, as the
#'   engine takes clinical events), at most PHYSIOLOGY_EVENT_MAX; zero rows when
#'   there are none
#' @keywords internal
physiologyEventsFrom <- function(ET)
{
  empty <- data.frame(Time = numeric(0))
  for (f in PHYSIOLOGY_EVENT_FIELDS) empty[[f]] <- numeric(0)
  if (is.null(ET) || !is.data.frame(ET) || nrow(ET) == 0 ||
      is.null(ET$Settings) || is.null(ET$Event)) return(empty)
  rows <- which(as.character(ET$Event) == PHYSIOLOGY_EVENT_NAME)
  if (length(rows) == 0) return(empty)
  time <- suppressWarnings(as.numeric(as.character(ET$Time[rows])))
  settings <- lapply(as.character(ET$Settings[rows]), physiologyEventDecode)
  ok <- !is.na(time) & is.finite(time) & time >= 0 & !vapply(settings, is.null, logical(1))
  if (!any(ok)) return(empty)
  out <- data.frame(Time = time[ok])
  m <- do.call(rbind, settings[ok])
  for (f in PHYSIOLOGY_EVENT_FIELDS) out[[f]] <- unname(m[, f])
  out <- out[order(out$Time), , drop = FALSE]
  # A tie: the later row is in force from that time (and the earlier one for
  # no time at all), so keep only it
  out <- out[!duplicated(out$Time, fromLast = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  utils::head(out, PHYSIOLOGY_EVENT_MAX)
}

#' One physiology event table with every setting normal
#'
#' The physiology ribbon compares the drawn curve with a nominal run that is
#' meant to differ from it ONLY in physiology (physiologyRibbons()).  Until
#' 2026-12-24 nominalDrugs() built that run without the events at all
#' (drugPK(normalPhysiology = TRUE) passed physiologyEvents = NULL), so with
#' any event after time 0 the drawn curve came from the event engine and the
#' nominal one from the closed form, and the two differed a little whatever
#' the settings were: a drug the settings never touch still got a hairline
#' ribbon (vancomycin 0.00045 of the scale at liver x0.5, its clearance factor
#' exactly 1, against fentanyl's 0.020).  Keeping the event TIMES and
#' normalizing their SETTINGS gives the nominal run the same engine, the same
#' segments and the same convertState() steps, so that difference cancels and
#' the ribbon is the physiology alone.
#'
#' Every state is then identical, which physiologyEventPK() builds once
#' (identical settings share one build), so the nominal run costs no more than
#' the closed-form one it replaces.
#'
#' @param events physiologyEventsFrom()'s data frame, as
#'   physiologyEventsAfterStart() leaves it
#' @returns the same rows and times with every PHYSIOLOGY_EVENT_FIELDS column
#'   at physiologyEventNormal()'s value; `events` unchanged when it has no rows
#' @keywords internal
physiologyEventsAtNormal <- function(events)
{
  if (!is.data.frame(events) || nrow(events) == 0) return(events)
  normal <- physiologyEventNormal()
  out <- events
  for (f in intersect(PHYSIOLOGY_EVENT_FIELDS, names(out)))
    out[[f]] <- rep(unname(normal[[f]]), nrow(out))
  out
}

#' The physiology states of a set of events: normal, then each event's
#' @param events physiologyEventsFrom()'s data frame
#' @returns a list of settings vectors, the first normal
#' @keywords internal
physiologyEventStates <- function(events)
{
  # A field the data frame lacks is normal: one saved before a field was
  # added (the metabolism and the respiratory quotient, 2026-11-28) and
  # handed to simulateGases() stopped with "undefined columns selected"
  # (Devin's review of PR 1039)
  fields <- intersect(PHYSIOLOGY_EVENT_FIELDS, names(events))
  c(list(physiologyEventNormal()),
    lapply(seq_len(nrow(events)), function(i)
      # by name, field by field: one field alone lost its name as a row of a
      # one-column data frame (ChatGPT's round-3 audit, D-02)
      checkPhysiologyEvent(stats::setNames(
        vapply(fields, function(f) {
          v <- events[[f]][i]
          # a factor by its label, never its level number (Devin on PR 1160)
          if (is.factor(v)) v <- as.character(v)
          suppressWarnings(as.numeric(v))
        }, numeric(1)), fields))))
}

#' The key of a clinical event's PK set in a physiology state
#'
#' The normal state keeps the clinical name, so "default" is still the set
#' in force at time 0.
#'
#' @param event clinical PK set names
#' @param state the state index, 0 for normal
#' @keywords internal
physiologyEventKey <- function(event, state)
{
  if (state == PHYSIOLOGY_STATE_NORMAL) event else paste0(event, "@physiology", state)
}

#' Why a drug's PK cannot take physiology events, or NULL if it can
#' @param PK a drug's resolved PK (getDrugPK())
#' @keywords internal
physiologyEventsBlocked <- function(PK)
{
  if (is.null(physiologyRow(pkModelDrug(PK))))
    return("the physiology sliders do not change it")
  # The event engine switches linear PK sets only (simCpCe()): a drug on
  # another engine, or one that forms a metabolite the event engine does not
  # carry, cannot switch during a run.  (A model group whose chosen candidate
  # the sliders cannot scale builds the same sets at every state, so it
  # switches to identical sets, which changes nothing.)
  if (!is.null(PK$michaelisMenten) || !is.null(PK$parallelSystems) ||
      isTRUE(PK$doseDependent) || !is.null(PK$dosePhase) || !is.null(PK$courseSteps) ||
      !is.null(PK$transitChain) || !is.null(PK$biliaryStore) || !is.null(PK$inr) ||
      !is.null(PK$act) || !is.null(PK$metaboliteName))
    return("its model cannot switch physiology during a run")
  NULL
}

#' A drug built once per physiology state, its sets merged
#'
#' @param build function(physiology) returning the drug's resolved PK at the
#'   physiology factors given (getDrugPK()'s `physiology`)
#' @param events physiologyEventsFrom()'s data frame, at least one row
#' @returns the PK at normal physiology with every state's sets merged in
#'   (physiologyEventKey()), `physiologyEvents` (Time and state, from 1), or,
#'   for a drug that cannot take them, the PK at normal physiology with
#'   `physiologyStepsSkipped` saying why
#' @keywords internal
physiologyEventPK <- function(build, events)
{
  states <- physiologyEventStates(events)
  # One build per DISTINCT set of settings.  `build` is deterministic in them,
  # and a run often repeats a state: an event that returns a slider to where
  # it was, and above all the physiology ribbon's nominal run, whose states
  # are every one of them normal (physiologyEventsAtNormal()) -- without this
  # that run would build each drug once per event for identical answers.
  seen <- list()
  cached <- function(p) {
    key <- paste(format(unname(p), digits = 15), collapse = "|")
    if (is.null(seen[[key]])) seen[[key]] <<- build(p)
    seen[[key]]
  }
  base <- cached(states[[1]][names(PHYSIOLOGY_DEFAULT)])
  blocked <- physiologyEventsBlocked(base)
  if (!is.null(blocked)) {
    base$physiologyStepsSkipped <- blocked
    return(base)
  }
  merged <- base$PK
  formulations <- base$oralFormulations
  clinical <- names(base$PK)
  # What the settings multiplied by, over the event states, for the Physiology
  # panel's note (physiologyMovedDrugs()).  `base` is state 1, which is always
  # NORMAL, so applyPhysiology() never ran for it and it records no factors:
  # without this the panel reads a drug the events DO move as one the settings
  # leave alone, and says so (Devin's live-preview QA of PR 1392, 2026-12-24:
  # liver x0.5 at 0 minutes and normal at 60 named fentanyl under "Not changed
  # by these settings" while its curve left the comparison ribbon).
  applied <- NULL
  for (k in seq_along(states)[-1]) {
    state <- k - 1L
    pk <- cached(states[[k]][names(PHYSIOLOGY_DEFAULT)])
    if (!identical(names(pk$PK), clinical))
      stop("Internal error: ", base$drug, " built different PK sets at another physiology.")
    for (e in clinical) merged[[physiologyEventKey(e, state)]] <- pk$PK[[e]]
    for (f in names(formulations))
      for (e in clinical)
        formulations[[f]][[physiologyEventKey(e, state)]] <- pk$oralFormulations[[f]][[e]]
    applied <- physiologyFactorsUnion(applied, pk[["physiology"]])
  }
  # Appended only where some state applied something, so a run of normal-only
  # events leaves the entry exactly the shape it had
  if (!is.null(applied)) base$physiologyEventFactors <- applied
  base$PK <- merged
  if (!is.null(formulations)) base$oralFormulations <- formulations
  base$physiologyEvents <- data.frame(Time = events$Time,
                                      State = seq_len(nrow(events)))
  base
}

#' The clinical and physiology events on one time line
#'
#' @param clinical the drug's clinical events (Time, Event; PK set names),
#'   in time order, possibly none
#' @param physiology the drug's `physiologyEvents` (Time, State)
#' @returns a data frame of Time and Event, the merged set in force from each
#'   time, in time order; a time at which both change gives one row
#' @keywords internal
physiologyEventTimeline <- function(clinical, physiology)
{
  times <- sort(unique(c(0, clinical$Time, physiology$Time)))
  clinicalAt <- function(t) {
    i <- which(clinical$Time <= t)
    if (length(i) == 0) PK_EVENT_DEFAULT else as.character(clinical$Event[max(i)])
  }
  stateAt <- function(t) {
    i <- which(physiology$Time <= t)
    if (length(i) == 0) PHYSIOLOGY_STATE_NORMAL else physiology$State[max(i)]
  }
  data.frame(Time = times,
             Event = vapply(times, function(t) physiologyEventKey(clinicalAt(t), stateAt(t)),
                            character(1)),
             stringsAsFactors = FALSE)
}

#' The Physiology event under the pointer on the Events panel
#'
#' An event's label is drawn from its time to the right (simulationPlot()),
#' so the pointer is on the event from a little before its time to the end
#' of its label, on the label's own row.  Until 2026-12-03 it was on the
#' event only within PHYSIOLOGY_EVENT_HOVER_SHARE of its time, the label's
#' first few pixels: over the rest of the word "Physiology" the record did
#' not appear.
#'
#' @param ET the event table (minutes), in the order the Events panel draws
#'   it (eventLabelY())
#' @param x the pointer's time, minutes
#' @param span the plot's width, minutes; an event within
#'   PHYSIOLOGY_EVENT_HOVER_SHARE of it before the pointer is under it
#' @param gas whether to describe the altitude and the intubation
#' @param y the pointer's height on the panel (0 to 1), or NULL when it is
#'   not known: then the labels of every row count
#' @param label the share of the plot's width the label covers
#'   (eventLabelShare()); by default no more than the share before it
#' @param minimum the start of the window drawn (Min time), minutes: an
#'   event before it has no label to be on
#' @returns list(time, text, events) for the event whose label is under the
#'   pointer (of several, the one starting last; `events` lists every one,
#'   each a list(time, text), in time order), or NULL
#' @keywords internal
physiologyEventHover <- function(ET, x, span, gas = TRUE, y = NULL,
                                 label = PHYSIOLOGY_EVENT_HOVER_SHARE,
                                 minimum = -Inf)
{
  if (!is.data.frame(ET) || nrow(ET) == 0 || is.null(ET$Event) || is.null(ET$Time) ||
      length(x) != 1 || !is.finite(x) || !isTRUE(span > 0)) return(NULL)
  time <- suppressWarnings(as.numeric(as.character(ET$Time)))
  settings <- lapply(eventTableSettings(ET), physiologyEventDecode)
  event <- as.character(ET$Event)
  on <- !is.na(event) & event == PHYSIOLOGY_EVENT_NAME & is.finite(time) &
    !vapply(settings, is.null, logical(1))
  label <- asScalarNumeric(label)
  if (!is.finite(label) || label < PHYSIOLOGY_EVENT_HOVER_SHARE) label <- PHYSIOLOGY_EVENT_HOVER_SHARE
  # A label near the right-hand edge is drawn to the LEFT of its time
  # (eventLabelFlipped()), so its room is before the time
  minimum <- asScalarNumeric(minimum)
  flipped <- if (is.finite(minimum)) eventLabelFlipped(time, minimum, minimum + span) else rep(FALSE, length(time))
  flipped[is.na(flipped)] <- FALSE
  before <- ifelse(flipped, label, PHYSIOLOGY_EVENT_HOVER_SHARE)
  after <- ifelse(flipped, PHYSIOLOGY_EVENT_HOVER_SHARE, label)
  on <- on & x >= time - before * span & x <= time + after * span
  # An event before the window drawn has no label (CodeRabbit on PR 1188)
  if (is.finite(minimum)) on <- on & time >= minimum & time <= minimum + span
  y <- asScalarNumeric(y)
  if (is.finite(y)) on <- on & abs(eventLabelY(nrow(ET)) - y) <= EVENT_LABEL_ROW_SPACING / 2
  if (!any(on, na.rm = TRUE)) return(NULL)
  rows <- which(on)
  # Of two at one time the later row, the one in force (physiologyEventsFrom())
  i <- max(rows[time[rows] == max(time[rows])])
  # Every event whose label is under the pointer, in time order (of a tie the
  # later row): labels close in time lie on one another, and the record of
  # each must still be readable (ChatGPT's round-5 audit, E-01: of five
  # events within half a minute only the last answered)
  rows <- rows[order(time[rows], rows)]
  rows <- rows[!duplicated(time[rows], fromLast = TRUE)]
  list(time = time[i], text = physiologyEventSummary(settings[[i]], gas = gas),
       events = lapply(rows, function(k)
         list(time = time[k], text = physiologyEventSummary(settings[[k]], gas = gas))))
}

#' Whether an event's label is drawn to the left of its time
#'
#' A label runs to the right of its event's time, and one in the last
#' EVENT_LABEL_FLIP_SHARE of the plot's width would run off the panel and over
#' the legend (on a phone, where the panel is narrow; ChatGPT's round-5 audit,
#' E-02), so it is drawn ending at its time instead.
#'
#' @param time the events' times
#' @param minimum,maximum the window drawn
#' @returns a logical vector
#' @keywords internal
eventLabelFlipped <- function(time, minimum, maximum)
  time > maximum - EVENT_LABEL_FLIP_SHARE * (maximum - minimum)

#' The share of the plot's width, at its right, whose labels are drawn leftwards
#' @keywords internal
EVENT_LABEL_FLIP_SHARE <- 0.25

#' Share of the plot's width within which the pointer is on an event
#' @keywords internal
PHYSIOLOGY_EVENT_HOVER_SHARE <- 0.02

#' The height (0 to 1) of each event's label on the Events panel
#'
#' Four rows, taken in turn, so that events close in time do not cover each
#' other.
#'
#' @param n the number of events
#' @returns the heights of events 1 to n, in the event table's order
#' @keywords internal
eventLabelY <- function(n) 0.875 - ((seq_len(n) - 1) %% 4) * EVENT_LABEL_ROW_SPACING

#' The distance between the Events panel's rows of labels
#' @keywords internal
EVENT_LABEL_ROW_SPACING <- 0.25

#' The width of the label "Physiology" on the Events panel, in pixels of a
#' plot drawn at 72 dpi (measured: 62), with a little to spare
#' @keywords internal
PHYSIOLOGY_EVENT_LABEL_PIXELS <- 66

#' The share of the Events panel's width the label "Physiology" covers
#'
#' @param e the plot's hover event as the browser sent it (untrusted): its
#'   `range` is the panel's left and right edges in the image's pixels
#' @param pixelRatio the screen's pixel ratio the plot was drawn at
#' @returns a share, at least PHYSIOLOGY_EVENT_HOVER_SHARE (which it is when
#'   the panel's width cannot be read)
#' @keywords internal
eventLabelShare <- function(e, pixelRatio = 1)
{
  range <- if (is.list(e)) e[["range"]] else NULL
  width <- if (is.list(range))
    asScalarNumeric(range[["right"]]) - asScalarNumeric(range[["left"]]) else NA_real_
  pixelRatio <- asScalarNumeric(pixelRatio)
  if (!is.finite(pixelRatio) || pixelRatio <= 0) pixelRatio <- 1
  if (!is.finite(width) || width <= 0) return(PHYSIOLOGY_EVENT_HOVER_SHARE)
  min(1, max(PHYSIOLOGY_EVENT_HOVER_SHARE, PHYSIOLOGY_EVENT_LABEL_PIXELS * pixelRatio / width))
}

#' The PK a TCI pump plans on, with physiology events
#'
#' The controller plans on the first PK set (tciSchedule()).  With a
#' physiology event at time 0 the patient is in that event's physiology from
#' the start, so the pump plans on it, as it plans on the sliders' physiology
#' without events; a later event is one the pump does not know of.
#'
#' @param PK the pump's PK (the drug's, or its tciModel)
#' @returns the PK with the set in force at time 0 first
#' @keywords internal
physiologyEventPump <- function(PK)
{
  events <- PK[["physiologyEvents"]]
  if (!is.data.frame(events) || nrow(events) == 0) return(PK)
  atZero <- events$State[events$Time <= 0]
  if (length(atZero) == 0) return(PK)
  key <- physiologyEventKey(names(PK$PK)[1], max(atZero))
  if (is.null(PK$PK[[key]])) return(PK)
  PK$PK <- c(PK$PK[key], PK$PK[setdiff(names(PK$PK), key)])
  PK
}

#' A series read at a time, a repeated time read after its step
#'
#' A physiology event, a dose or a clinical event repeats its time in a
#' series, before and after the step.  Linear interpolation between the
#' last point at or before x and the next, so a point at a step's time reads
#' its value after the step, and a point just before it reads towards the
#' value before it (ChatGPT's review of PR #796, findings 5 and 6: R's approx()
#' averaged the two values, and dropping the earlier made the time before a
#' step read towards the value after it).
#'
#' @param t,y the series, in time order (ties in the order they occur)
#' @param x times to read
#' @returns the values at x, held at the ends; NA where either neighbour is NA
#' @keywords internal
seriesStepAt <- function(t, y, x)
{
  # A missing value stays missing next to it (approx(na.rm = FALSE), which
  # this replaced in seriesAt(): a time until threshold still pending)
  ok <- !is.na(t)
  t <- t[ok]
  y <- y[ok]
  n <- length(t)
  if (n == 0) return(rep(NA_real_, length(x)))
  if (n == 1) return(rep(y, length(x)))
  o <- order(t, seq_along(t))
  t <- t[o]
  y <- y[o]
  i <- findInterval(x, t)
  out <- numeric(length(x))
  lo <- i < 1
  hi <- i >= n
  out[lo] <- y[1]
  out[hi] <- y[n]
  mid <- !lo & !hi
  j <- i[mid]
  w <- (x[mid] - t[j]) / (t[j + 1] - t[j])
  # On a point, its own value, whatever the next one is
  out[mid] <- ifelse(w == 0, y[j], y[j] + w * (y[j + 1] - y[j]))
  out
}
