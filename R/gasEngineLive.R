# The real-time gas simulator's session: GasEngineR (Steven L. Shafer,
# 2026-12-07: "a real-time gas simulation engine, similar to how Gas Man
# works. The controlling screen would be the anesthesia machine ... This would
# NOT be in stanpumpR, but would draw on the same gas engine ... the code
# would live in stanpumpR").
#
# A session is what stanpumpR's own gas run is: a dose table of gas rows and
# a table of physiology events, on one patient.  What is live is when the
# engine is asked to run.  A setting the user changes on the machine screen
# (`stanpumpR-viewer-control`, tools/viewer/src/machine.js) is a row of the
# dose table at the time shown; a physiology change is an event at that time.
# The engine then runs from the latest saved state at or before that time
# (advanceClosedFormGas(start =), R/advanceClosedFormGas.R) to a horizon
# ahead of it, and the Visualizer's run is replaced from there
# (`stanpumpR-viewer-extend`, Player.extend()).  Before the run reaches its
# end the Visualizer asks for more (`stanpumpR-viewer-more`), and the engine
# runs on from the state saved at the end.  The states are saved at the ends
# of the runs, so a change at an earlier time (the user moved the time bar
# back) is a change from there, and what was set after it is dropped: time is
# one way, but it can be rewound.
#
# Every function here is plain R, so the session can be driven and tested
# without Shiny; R/gasEngineApp.R is the app around it.
#
# Decided by Shafer, 2026-12-07: the hypoxia stop stays ("when cellular
# respiration stops our model of biology fails"); no time until threshold
# (stanpumpR's alone); time runs until Pause is pressed.

GAS_LIVE_HORIZON <- 10          # minutes the engine runs ahead of a change (a 30-minute run took 2 s here)
GAS_LIVE_STEP <- 0.1            # minutes, the engine's plot step (advanceClosedFormGas(step =))
GAS_LIVE_AGENTS <- c("sevoflurane", "desflurane", "isoflurane")
GAS_LIVE_FLOWS <- c("oxygen", "air", "nitrousOxide")
# The highest partial pressure a live run's Visualizer is scaled for, %:
# the vaporizer's dial (MACHINE_DIAL_MAX in tools/viewer/src/machine.js)
GAS_LIVE_TOP <- c(sevoflurane = 8, desflurane = 18, isoflurane = 5)

#' A new live gas session
#'
#' @param weight,age,height,sex the patient
#' @param agent the agent the Visualizer draws first
#' @param horizon minutes run ahead of each change
#' @param step the engine's plot step, minutes
#' @returns an environment: the dose table (`DT`), the physiology events
#'   (`events`, NULL for none), the saved states (`saved`, a list of
#'   `endState`s with their times in `savedTimes`), the agent drawn, the
#'   patient and the hypoxia stop once reached
#' @keywords internal
gasLiveNew <- function(weight = 70, age = 40, height = 170, sex = "male",
                       agent = "sevoflurane", horizon = GAS_LIVE_HORIZON,
                       step = GAS_LIVE_STEP)
{
  s <- new.env(parent = emptyenv())
  s$patient <- list(weight = weight, age = age, height = height, sex = sex)
  s$agent <- match.arg(agent, GAS_LIVE_AGENTS)
  s$horizon <- horizon
  s$step <- step
  # The machine at the start: the ventilator at the default for the weight,
  # with fresh gas compensation; air at the ventilator's rate, as stanpumpR's
  # rules start a ventilated patient on room air (ensureGasAir()); every
  # other flowmeter and vaporizer at 0, so the machine screen has them all
  vent <- defaultGasVentilation(weight, compensated = TRUE)
  s$DT <- data.frame(
    Drug = c("ventilation", "air", "oxygen", "nitrousOxide", GAS_LIVE_AGENTS),
    Time = 0,
    Dose = c(vent, vent, 0, 0, 0, 0, 0),
    Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", "L/min", "L/min", "%", "%", "%"),
    stringsAsFactors = FALSE)
  s$events <- NULL
  s$saved <- list()
  s$savedTimes <- numeric(0)
  s$stopped <- NULL
  s
}

# The engine on the session's tables, from `from` (a saved state, or the
# start) to `to`
gasLiveSimulate <- function(s, from, to)
{
  start <- NULL
  if (from > 0) {
    i <- which(abs(s$savedTimes - from) < 1e-9)
    if (!length(i)) stop("No state is saved at ", from, " minutes.")
    start <- s$saved[[i[[1]]]]
  }
  p <- s$patient
  sim <- simulateGases(s$DT, weight = p$weight, age = p$age, maximum = to,
                       height = p$height, sex = p$sex,
                       physiologyEvents = s$events, start = start, step = s$step)
  gasLiveSave(s, sim$endState)
  sim
}

gasLiveSave <- function(s, state)
{
  keep <- abs(s$savedTimes - state$time) >= 1e-9
  s$saved <- c(s$saved[keep], list(state))
  s$savedTimes <- c(s$savedTimes[keep], state$time)
  o <- order(s$savedTimes)
  s$saved <- s$saved[o]
  s$savedTimes <- s$savedTimes[o]
}

# What is set after time T is dropped, and every state saved after it
gasLiveRewind <- function(s, T)
{
  s$DT <- s$DT[s$DT$Time <= T + 1e-9, , drop = FALSE]
  if (!is.null(s$events)) {
    s$events <- s$events[s$events$Time <= T + 1e-9, , drop = FALSE]
    if (nrow(s$events) == 0) s$events <- NULL
  }
  keep <- s$savedTimes <= T + 1e-9
  s$saved <- s$saved[keep]
  s$savedTimes <- s$savedTimes[keep]
  if (!is.null(s$stopped) && s$stopped > T) s$stopped <- NULL
}

# The latest saved state at or before T (0, the start, where there is none)
gasLiveFrom <- function(s, T)
{
  t <- s$savedTimes[s$savedTimes <= T + 1e-9]
  if (length(t)) max(t) else 0
}

# The Visualizer's run of the session from `from` to `to`: the engine's, for
# the agent drawn, live, and cut at the hypoxia stop
gasLiveRun <- function(s, from, to)
{
  restarted <- FALSE
  sim <- tryCatch(gasLiveSimulate(s, from, to), error = function(e) {
    # A saved state another body no longer fits (a change of cardiac output
    # splits the vessel-rich group, R/physiology.R): run from the start
    if (from == 0) stop(e)
    s$saved <- list(); s$savedTimes <- numeric(0)
    from <<- 0
    restarted <<- TRUE
    gasLiveSimulate(s, 0, to)
  })
  stop <- gasHypoxiaStop(sim)
  if (!is.null(stop) && stop > from && stop < to) {
    s$stopped <- stop
    to <- stop
  }
  p <- s$patient
  entries <- gasDrugEntries(sim, s$DT, maximum = to, age = p$age)
  run <- viewerGasRun(entries[[s$agent]], from, to)
  mac <- if (is.null(run$mac)) 1 else run$mac
  run$live <- list(top = unname(GAS_LIVE_TOP[[s$agent]]),
                   # the arrows: 4 L/min of fresh gas at one MAC, mL/min of vapour
                   flow = 10 * 4 * mac)
  run$patient <- c(run$patient, list(height = p$height, sex = p$sex))
  list(run = run, from = from, to = to, stopped = s$stopped, restarted = restarted)
}

#' Start a live session's run
#' @returns a list: `run`, the Visualizer's run from 0 to the horizon
#' @keywords internal
gasLiveStart <- function(s)
{
  s$saved <- list(); s$savedTimes <- numeric(0); s$stopped <- NULL
  c(gasLiveRun(s, 0, s$horizon), list(kind = "load"))
}

#' A setting changed on the machine screen
#'
#' @param s the session
#' @param setting a flowmeter ("oxygen", "air", "nitrousOxide"), a vaporizer
#'   (an agent) or "ventilation"
#' @param value its new setting (L/min, or % for a vaporizer)
#' @param T minutes, the time shown when it was changed
#' @returns the Visualizer's run from the latest saved state at or before T
#'   (`kind` "extend"), or the whole run again from 0 where the agent drawn
#'   changes (`kind` "load", `seek` T)
#' @keywords internal
gasLiveSet <- function(s, setting, value, T)
{
  setting <- as.character(setting)
  if (!(setting %in% c(GAS_LIVE_FLOWS, GAS_LIVE_AGENTS, "ventilation")))
    stop("Unknown setting: ", setting)
  value <- as.numeric(value)
  T <- as.numeric(T)
  if (!(length(value) == 1 && is.finite(value) && value >= 0)) stop("Invalid setting.")
  if (!(length(T) == 1 && is.finite(T) && T >= 0)) stop("Invalid time.")
  if (!is.null(s$stopped) && T >= s$stopped) stop("The simulation stopped for unsustainable hypoxia.")
  gasLiveRewind(s, T)
  units <- if (setting %in% GAS_LIVE_AGENTS) "%" else if (setting == "ventilation")
    s$DT$Units[s$DT$Drug == "ventilation"][[1]] else "L/min"
  s$DT <- s$DT[!(s$DT$Drug == setting & abs(s$DT$Time - T) < 1e-9), , drop = FALSE]
  s$DT <- rbind(s$DT, data.frame(Drug = setting, Time = T, Dose = value, Units = units,
                                 stringsAsFactors = FALSE))
  s$DT <- s$DT[order(s$DT$Time), , drop = FALSE]
  # A vaporizer opened for an agent not drawn: the Visualizer draws it now
  if (setting %in% GAS_LIVE_AGENTS && value > 0 && setting != s$agent) {
    s$agent <- setting
    return(c(gasLiveRun(s, 0, T + s$horizon), list(kind = "load", seek = T)))
  }
  gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
}

# The state at time T saved, the engine run to it from the latest state
# saved before it (no Visualizer run is made of that stretch, which the
# Visualizer already has): so the next change resumes from T, not from the
# start.  Returns T, or 0 where the engine had to start again.
gasLiveAt <- function(s, T)
{
  from <- gasLiveFrom(s, T)
  if (T <= 0 || abs(from - T) < 1e-9) return(from)
  ok <- tryCatch({ gasLiveSimulate(s, from, T); TRUE }, error = function(e) FALSE)
  if (ok) T else 0
}

# A run from a saved state extends the Visualizer's; one the engine had to
# start again from 0 replaces it, at the time shown
gasLiveExtend <- function(x, T)
  c(x, if (isTRUE(x$restarted)) list(kind = "load", seek = T) else list(kind = "extend"))

#' A physiology change at the time shown
#'
#' @param settings a named vector of PHYSIOLOGY_EVENT_FIELDS (others normal)
#' @inheritParams gasLiveSet
#' @keywords internal
gasLivePhysiology <- function(s, settings, T)
{
  T <- as.numeric(T)
  if (!(length(T) == 1 && is.finite(T) && T >= 0)) stop("Invalid time.")
  if (!is.null(s$stopped) && T >= s$stopped) stop("The simulation stopped for unsustainable hypoxia.")
  x <- checkPhysiologyEvent(settings)
  gasLiveRewind(s, T)
  ev <- data.frame(Time = T)
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- x[[f]]
  old <- s$events
  if (!is.null(old)) old <- old[abs(old$Time - T) >= 1e-9, , drop = FALSE]
  first <- is.null(s$events)
  s$events <- rbind(old, ev)
  s$events <- s$events[order(s$events$Time), , drop = FALSE]
  # The bodies are numbered from the events, the earlier ones kept as they
  # were (the rewind above dropped every later event), so a saved state
  # still resumes the run; where it no longer fits (the first event, or a
  # change of cardiac output, which splits the vessel-rich group) the engine
  # refuses it and the run starts again from 0 (gasLiveRun())
  if (first) { s$saved <- list(); s$savedTimes <- numeric(0) }
  gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
}

#' More of the run, from its end
#'
#' @param end minutes, the end of the run the Visualizer has
#' @keywords internal
gasLiveMore <- function(s, end)
{
  end <- as.numeric(end)
  if (!is.null(s$stopped)) return(NULL)
  if (!any(abs(s$savedTimes - end) < 1e-9)) return(NULL)
  gasLiveExtend(gasLiveRun(s, end, end + s$horizon), end)
}
