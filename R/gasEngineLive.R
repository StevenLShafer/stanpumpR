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
GAS_LIVE_MAX_AHEAD <- 60       # minutes, the most a request for more runs ahead (at the fastest live speed)
GAS_LIVE_ASK_SECONDS <- 60     # seconds of play before its end at which the Visualizer asks for more (LIVE_ASK_SECONDS)
GAS_LIVE_STEP <- 0.1            # minutes, the engine's plot step (advanceClosedFormGas(step =))
# The longest case, minutes: every run is from a time the server issued, and
# no further (Devin's review of PR 1208: a time the page sends is untrusted)
GAS_LIVE_MAX_MINUTES <- 720
# The most rows a case's dose table may hold: every setting at every time it
# was changed, which a long case may take past the dose grid's 499, and what
# a reload restores (gasLiveFromLink(local = TRUE); Devin's review of PR 1212)
GAS_LIVE_MAX_ROWS <- 5000L
GAS_LIVE_AGENTS <- c("sevoflurane", "desflurane", "isoflurane")
# The oxygen ratio controller (Steven L. Shafer, 2026-12-09, on Richard
# Epstein's review of GasEngineR: "I agree with not allowing 100% nitrous
# oxide. Machines that permitted that disappeared decades ago"): oxygen is at
# least this share of the oxygen and nitrous oxide together, as the Link-25
# and Draeger's S-ORC hold it.  Raising nitrous oxide raises oxygen with it,
# lowering oxygen lowers nitrous oxide; air is not counted, and nitrous oxide
# with air is allowed ("I actually used that all the time").  The machine
# screen holds the same (MACHINE_N2O_OXYGEN_SHARE, tools/viewer/src/machine.js).
GAS_LIVE_N2O_OXYGEN_SHARE <- 0.25
GAS_LIVE_FLOWS <- c("oxygen", "air", "nitrousOxide")
# The highest partial pressure a live run's Visualizer is scaled for, %:
# the vaporizer's dial (MACHINE_DIAL_MAX in tools/viewer/src/machine.js)
GAS_LIVE_TOP <- c(sevoflurane = 8, desflurane = 18, isoflurane = 5, nitrousOxide = 80)

# The agents GasEngineR draws: the volatile agents only.  Nitrous oxide is
# modeled in every case that gives it, and drawn in none (Shafer,
# 2026-12-10: "the nitrous-oxide-only teaching case show sevoflurane at 0.
# Nobody is used to seeing nitrous oxide in these compartmental models";
# until then a case of nitrous oxide alone was drawn on it, his request of
# 2026-12-08, "N2O alone can't be modeled? Can that be fixed?").
#
# One volatile agent for the whole case, and the views never switch
# (Steven L. Shafer, 2026-12-10: "the windows should not switch between
# nitrous oxide and sevoflurane. Ted Eger's models of uptake and distribution
# are all about the volatile anesthetics. Nitrous goes in and out so fast
# that nobody really cares about seeing nitrous oxide in tissues. The role of
# nitrous oxide in these simulations is primarily in support of the second
# gas effect. Also, once a gas is selected, I think that it should be fixed
# for the entire simulation. Nobody switches during a case"): the first
# vaporizer opened is the case's volatile (gasLiveVolatile()), the views draw
# it from then to the end, another vaporizer is refused, and nitrous oxide
# turned on or off changes nothing drawn.  Until a vaporizer is opened the
# views draw sevoflurane at 0, the machine's first; opening isoflurane or
# desflurane first draws it from the start.  A case of nitrous oxide alone
# draws sevoflurane at 0.
GAS_LIVE_DRAWN <- GAS_LIVE_AGENTS

#' The case's volatile agent
#'
#' The first vaporizer opened (in time) among the dose table's rows, or
#' NULL while none has been.  A rewind to before it opened frees the choice.
#' @param s the session
#' @keywords internal
gasLiveVolatile <- function(s)
{
  v <- s$DT[s$DT$Drug %in% GAS_LIVE_AGENTS & s$DT$Dose > 0, , drop = FALSE]
  if (nrow(v) == 0) return(NULL)
  v$Drug[[which.min(v$Time)]]
}

# The machine screen's limits (tools/viewer/src/machine.js: MACHINE_FLOW_MAX,
# MACHINE_VENTILATION_MAX and each vaporizer's dial), held on the server too,
# for a setting, a link and a reload (Codex's GasEngineR audit, G7-01)
GAS_LIVE_SETTING_MAX <- c(oxygen = 15, air = 15, nitrousOxide = 15, ventilation = 30,
                          sevoflurane = 8, isoflurane = 5, desflurane = 18)
gasLiveSettingMax <- function(setting) unname(GAS_LIVE_SETTING_MAX[[setting]])
gasLiveSettingName <- function(setting)
  c(oxygen = "oxygen", air = "air", nitrousOxide = "nitrous oxide", ventilation = "the ventilation",
    sevoflurane = "sevoflurane", isoflurane = "isoflurane", desflurane = "desflurane")[[setting]]

#' A new live gas session
#'
#' @param weight,age,height,sex the patient
#' @param agent the agent the Visualizer draws first
#' @param horizon minutes run ahead of each change
#' @param step the engine's plot step, minutes
#' @param adjustToFFM the gas compartments by body composition (TRUE) or
#'   GasMan's linear scaling (FALSE), as simulateGases()'s
#' @returns an environment: the dose table (`DT`), the physiology events
#'   (`events`, NULL for none), the saved states (`saved`, a list of
#'   `endState`s with their times in `savedTimes`), the agent drawn, the
#'   patient and the hypoxia stop once reached
#' @keywords internal
gasLiveNew <- function(weight = 70, age = 40, height = 170, sex = "male",
                       agent = "sevoflurane", horizon = GAS_LIVE_HORIZON,
                       step = GAS_LIVE_STEP, adjustToFFM = TRUE)
{
  s <- new.env(parent = emptyenv())
  # adjustToFFM: the compartments by body composition (getGasBody()), the
  # Patient Profile's switch in stanpumpR, carried both ways by a link
  # (Devin's review of PR 1209)
  s$patient <- list(weight = weight, age = age, height = height, sex = sex,
                    adjustToFFM = isTRUE(adjustToFFM))
  # The I:E ratio, one setting for the whole run as in stanpumpR
  # (gasInspiratoryFraction()): a change runs the case again from 0
  s$ieRatio <- GAS_IE_DEFAULT
  # The altitude, one setting for the whole case (Shafer, 2026-12-09: "Yes
  # to a change in altitude going back to time 0"): a machine does not
  # change altitude during a case, and a new altitude runs the case again
  # from 0, so the same settings can be compared at another altitude.  It is
  # written into every physiology event (gasLiveEventsAltitude()), where the
  # engine, a link and a reload read it.
  s$altitude <- ALTITUDE_DEFAULT
  s$agent <- match.arg(agent, GAS_LIVE_DRAWN)
  s$horizon <- horizon
  s$step <- step
  # The machine at the start: the ventilator at the default for the weight,
  # with fresh gas compensation; air at the ventilator's rate, as stanpumpR's
  # rules start a ventilated patient on room air (ensureGasAir()); every
  # other flowmeter and vaporizer at 0, so the machine screen has them all
  # (in proportion to the patient's oxygen consumption, getGasBody())
  vent <- defaultGasVentilation(weight, compensated = TRUE,
                                body = tryCatch(getGasBody(weight, height = height, age = age, sex = sex,
                                                           adjustToFFM = isTRUE(adjustToFFM)),
                                                error = function(e) NULL))
  s$DT <- data.frame(
    Drug = c("ventilation", "air", "oxygen", "nitrousOxide", GAS_LIVE_AGENTS),
    Time = 0,
    # (the air held to its flowmeter's limit, which the largest patients'
    # ventilation passes: a saved case's air was otherwise left out on reload;
    # CodeRabbit on PR 1249)
    Dose = c(vent, min(vent, GAS_LIVE_SETTING_MAX[["air"]]), 0, 0, 0, 0, 0),
    Units = c(GAS_VENTILATION_FGC_UNITS, "L/min", "L/min", "L/min", "%", "%", "%"),
    stringsAsFactors = FALSE)
  s$events <- NULL
  s$saved <- list()
  s$savedTimes <- numeric(0)
  s$stopped <- NULL
  s$end <- 0
  s$whole <- FALSE
  # The agent drawn from each time: a rewind restores the one in force
  # (CodeRabbit on PR 1208)
  s$agents <- data.frame(Time = 0, agent = s$agent, stringsAsFactors = FALSE)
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
                       adjustToFFM = !isFALSE(p$adjustToFFM), ieRatio = checkIERatio(s$ieRatio),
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
    n <- nrow(s$events)
    s$events <- s$events[s$events$Time <= T + 1e-9, , drop = FALSE]
    if (nrow(s$events) < n) s$whole <- TRUE
    if (nrow(s$events) == 0) s$events <- NULL
  }
  if (!is.null(s$agents)) {
    s$agents <- s$agents[s$agents$Time <= T + 1e-9, , drop = FALSE]
    was <- utils::tail(s$agents$agent, 1)
    if (!identical(was, s$agent)) { s$agent <- was; s$whole <- TRUE }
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

# The time a live run stops for hypoxia, or NULL.  A run resumed from a
# saved state is not a new case: gasHypoxiaStop() gives a run that starts
# below the threshold its starting grace, so a resumed run that starts there
# stops where it starts (Devin's review of PR 1208)
gasLiveStop <- function(sim, from)
{
  if (from > 0) {
    a <- gasArterialOxygen(sim)
    if (!is.null(a) && nrow(a) > 0) {
      s1 <- a$SaO2[[1]]
      if (!is.finite(s1) || s1 <= GAS_HYPOXIA_STOP_SATURATION) return(from)
    }
  }
  gasHypoxiaStop(sim)
}

# The Visualizer's run of the session from `from` to `to`: the engine's, for
# the agent drawn, live, and cut at the hypoxia stop.  With physiology events
# (or after a rewind dropped some) the run is the whole case from 0, which
# the Visualizer takes as an extension from 0, the whole run replaced with
# its time, speed, pause and companion windows kept: a run's scales,
# capacities, physiology steps and optional series are those of its window's
# start and its events, which a run from a later time would replace for the
# whole history (Devin's review of PR 1208).  A case of
# GAS_LIVE_MAX_MINUTES took 2 to 5 s from 0 here, against 2.4 s for ten
# minutes from a saved state, most of it outside the engine.
gasLiveRun <- function(s, from, to)
{
  to <- min(to, GAS_LIVE_MAX_MINUTES)
  if (!is.null(s$events) || isTRUE(s$whole)) from <- 0
  s$whole <- FALSE
  from <- min(from, to)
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
  stop <- gasLiveStop(sim, from)
  simulated <- to
  if (!is.null(stop) && stop <= to + 1e-9) {
    s$stopped <- stop
    to <- stop
    # no state after the stop is kept (Gemini's GasEngineR audit, G8-02)
    keep <- s$savedTimes <= stop + 1e-9
    s$saved <- s$saved[keep]; s$savedTimes <- s$savedTimes[keep]
  }
  s$end <- to
  out <- list(from = from, to = to, stopped = s$stopped, restarted = restarted)
  # Stopped where it starts: the Visualizer is sent one engine step from
  # there, replacing what it had, and paused at the stop (`pause`), so the
  # run it had is not played past the stop (CodeRabbit on PR 1208)
  drawTo <- to
  if (to - from < 1e-9) {
    drawTo <- min(from + s$step, simulated)
    out$pause <- TRUE
    if (drawTo - from < 1e-9) return(c(list(run = NULL), out))
  }
  p <- s$patient
  entries <- gasDrugEntries(sim, s$DT, maximum = drawTo, age = p$age)
  run <- viewerGasRun(entries[[s$agent]], from, drawTo,
                      international = isTRUE(s$international))
  mac <- if (is.null(run$mac)) 1 else run$mac
  run$live <- list(top = unname(GAS_LIVE_TOP[[s$agent]]),
                   # the case's volatile, once chosen: the machine screen
                   # offers no other (machine.js)
                   volatile = gasLiveVolatile(s),
                   # the arrows: 4 L/min of fresh gas at one MAC, mL/min of vapour
                   flow = 10 * 4 * mac)
  # the hypoxia stop, seconds: the Visualizer neither plays nor seeks past
  # it (CodeRabbit on PR 1208)
  if (!is.null(s$stopped)) run$live$stop <- 60 * s$stopped
  run$patient <- c(run$patient, list(height = p$height, sex = p$sex))
  c(list(run = run), out)
}

# A change the engine refuses leaves the session as it was, its run usable
# (CodeRabbit on PR 1208): `expr` is evaluated lazily, after the session's
# fields are copied
GAS_LIVE_FIELDS <- c("DT", "events", "saved", "savedTimes", "stopped", "agent",
                     "agents", "end", "whole", "ieRatio", "altitude",
                     # the units the page draws in (gasLiveUnits()); it changes
                     # nothing the engine computes, so no state is dropped for it
                     "international")
gasLiveKept <- function(s, expr)
{
  was <- mget(GAS_LIVE_FIELDS, envir = s, ifnotfound = list(NULL))
  tryCatch(expr, error = function(e) {
    for (f in GAS_LIVE_FIELDS) assign(f, was[[f]], envir = s)
    stop(e)
  })
}

# A time the page sends: within the run the server issued
gasLiveTime <- function(s, T)
{
  T <- as.numeric(T)
  if (!(length(T) == 1 && is.finite(T) && T >= 0)) stop("Invalid time.")
  if (!is.null(s$stopped) && T >= s$stopped) stop("The simulation stopped for unsustainable hypoxia.")
  if (T > s$end + 1e-6) stop("That time is past the run shown.")
  # At the case's end nothing can run after a change (Gemini's GasEngineR
  # audit, G2-03: a change there threw the saved states away and ran the
  # 12 hours again, 40 s)
  if (T >= GAS_LIVE_MAX_MINUTES - 1e-9)
    stop("The case has reached its 12-hour end: move the time bar back to make a change.")
  T
}

# A time a link or a reload opens a case at: the time shown, taken up to the
# grid the dose table's times are written on (TIME_SNAP_DIGITS), so a setting
# made at the time shown, written rounded up, is in force there and is kept
# by a change made there (Gemini's GasEngineR audit, G5-01: a setting at
# 1.0006 min was written at 1.001 and a link opened at 1.0006, where it was
# not yet in force and a change of another setting dropped it)
gasLiveLinkTime <- function(T)
{
  k <- 10^TIME_SNAP_DIGITS
  ceiling(round(T * k, 6)) / k
}

#' Start a live session's run
#' @param s the session
#' @param at minutes, the time to show: a case restored after a reload is run
#'   to it and shown there (0, the start)
#' @returns a list: `run`, the Visualizer's run from 0 to the horizon past
#'   `at`, and `seek`, `at`, where it is above 0
#' @keywords internal
gasLiveStart <- function(s, at = 0)
{
  s$saved <- list(); s$savedTimes <- numeric(0); s$stopped <- NULL; s$whole <- FALSE
  # A case restored after a reload runs to the time it was at, and is shown
  # there (gasLiveCaseQuery())
  at <- suppressWarnings(as.numeric(at))
  at <- if (length(at) == 1 && is.finite(at) && at > 0) min(gasLiveLinkTime(at), GAS_LIVE_MAX_MINUTES) else 0
  out <- c(gasLiveRun(s, 0, at + s$horizon), list(kind = "load"))
  if (at > 0) out$seek <- min(at, s$end)
  out
}

#' A setting changed on the machine screen
#'
#' @param s the session
#' @param setting a flowmeter ("oxygen", "air", "nitrousOxide"), a vaporizer
#'   (an agent) or "ventilation"
#' @param value its new setting (L/min, or % for a vaporizer)
#' @param T minutes, the time shown when it was changed
#' @returns the Visualizer's run from the latest saved state at or before T,
#'   or the whole run from 0 where the agent drawn changes or physiology
#'   events are set (`kind` "extend" either way)
#' @keywords internal
gasLiveSet <- function(s, setting, value, T)
  gasLiveKept(s, gasLiveSetUnkept(s, setting, value, T))

gasLiveSetUnkept <- function(s, setting, value, T)
{
  setting <- as.character(setting)
  if (length(setting) != 1 || !(setting %in% c(GAS_LIVE_FLOWS, GAS_LIVE_AGENTS, "ventilation")))
    stop("Unknown setting: ", setting)
  value <- as.numeric(value)
  if (!(length(value) == 1 && is.finite(value) && value >= 0)) stop("Invalid setting.")
  # the machine's own limits, which a forged message could pass (Codex's
  # GasEngineR audit, G7-01)
  if (value > gasLiveSettingMax(setting) + 1e-9)
    stop(sprintf("The machine sets %s at most to %g %s.", gasLiveSettingName(setting),
                 gasLiveSettingMax(setting), if (setting %in% GAS_LIVE_AGENTS) "%" else "L/min"))
  T <- gasLiveTime(s, T)
  # the rows the table will hold: those kept by the rewind, less this
  # setting's row at T, which it replaces, and the new one (CodeRabbit on
  # PR 1212)
  kept <- s$DT$Time <= T + 1e-9 & !(s$DT$Drug == setting & abs(s$DT$Time - T) < 1e-9)
  if (sum(kept) + 1L > GAS_LIVE_MAX_ROWS)
    stop(sprintf("A case holds at most %d settings. Start again, or rewind and change it there.",
                 GAS_LIVE_MAX_ROWS))
  gasLiveRewind(s, T)
  # One volatile agent for the case (gasLiveVolatile()): another vaporizer
  # is refused, on the server too, which also keeps a forged message from
  # opening two (Gemini's GasEngineR audit, G5-05)
  volatile <- gasLiveVolatile(s)
  if (setting %in% GAS_LIVE_AGENTS && value > 0 && !is.null(volatile) && setting != volatile)
    stop(sprintf("This case runs on %s: a case keeps one volatile agent. Start a new case to give %s.",
                 volatile, setting))
  units <- if (setting %in% GAS_LIVE_AGENTS) "%" else if (setting == "ventilation")
    gasLiveVentilationUnits(s$DT, T) else "L/min"
  s$DT <- s$DT[!(s$DT$Drug == setting & abs(s$DT$Time - T) < 1e-9), , drop = FALSE]
  s$DT <- rbind(s$DT, data.frame(Drug = setting, Time = T, Dose = value, Units = units,
                                 stringsAsFactors = FALSE))
  gasLiveOxygenRatio(s, setting, value, T)
  s$DT <- s$DT[order(s$DT$Time), , drop = FALSE]
  if (nrow(s$DT) > GAS_LIVE_MAX_ROWS)
    stop(sprintf("A case holds at most %d settings. Start again, or rewind and change it there.",
                 GAS_LIVE_MAX_ROWS))
  # The case's volatile, opened for the first time: the views draw it for
  # the whole case, the run from 0 as an extension, so its time, pause and
  # companion windows are kept (Devin's review of PR 1208).  Nothing else
  # changes what is drawn: closing the vaporizer leaves the views on its
  # washout, and nitrous oxide is never drawn in its place (Shafer,
  # 2026-12-10; until then the views moved to nitrous oxide when a vaporizer
  # was closed while it flowed, Codex's GasEngineR audit, G1-01)
  drawn <- gasLiveVolatile(s)
  if (!is.null(drawn) && drawn != s$agent) {
    s$agent <- drawn
    s$agents <- data.frame(Time = 0, agent = drawn, stringsAsFactors = FALSE)
    s$whole <- TRUE
  }
  gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
}

# The oxygen ratio controller (GAS_LIVE_N2O_OXYGEN_SHARE): nitrous oxide set
# at T raises the oxygen in force to its share, and oxygen set at T lowers the
# nitrous oxide in force to what it allows, on the flowmeters' 0.1 L/min marks
gasLiveOxygenRatio <- function(s, setting, value, T)
{
  if (!(setting %in% c("oxygen", "nitrousOxide"))) return(invisible())
  share <- GAS_LIVE_N2O_OXYGEN_SHARE
  inForce <- function(drug) {
    d <- s$DT[s$DT$Drug == drug & s$DT$Time <= T + 1e-9, , drop = FALSE]
    if (nrow(d) == 0) 0 else d$Dose[nrow(d)]
  }
  put <- function(drug, dose) {
    s$DT <- s$DT[!(s$DT$Drug == drug & abs(s$DT$Time - T) < 1e-9), , drop = FALSE]
    s$DT <- rbind(s$DT, data.frame(Drug = drug, Time = T, Dose = dose, Units = "L/min",
                                   stringsAsFactors = FALSE))
    # in time order, so that the flow in force at a later time is read as
    # that time's (CodeRabbit on PR 1253: an imported 6 L/min of oxygen
    # was lowered to 2.7)
    s$DT <- s$DT[order(s$DT$Time), , drop = FALSE]
  }
  if (setting == "nitrousOxide" && value > 0) {
    floor <- ceiling(round(10 * value * share / (1 - share), 6)) / 10
    if (inForce("oxygen") < floor - 1e-9) put("oxygen", floor)
  }
  if (setting == "oxygen") {
    most <- min(gasLiveSettingMax("nitrousOxide"),
                floor(round(10 * value * (1 - share) / share, 6)) / 10)
    if (inForce("nitrousOxide") > most + 1e-9) put("nitrousOxide", most)
  }
  invisible()
}

# The ventilation row's unit in force at T (L/min, or L/min (FGC) with fresh
# gas compensation): the last row at or before T, of two at one time the
# later in the table, as the engine reads them; a link may switch units
# within a case (Devin's review of PR 1209)
gasLiveVentilationUnits <- function(DT, T)
{
  v <- DT[DT$Drug == "ventilation", , drop = FALSE]
  if (nrow(v) == 0) return(GAS_VENTILATION_FGC_UNITS)
  at <- which(v$Time <= T + 1e-9)
  if (length(at) == 0) return(v$Units[[which.min(v$Time)]])
  latest <- at[v$Time[at] >= max(v$Time[at]) - 1e-9]
  v$Units[[latest[[length(latest)]]]]
}

# The state at time T saved, the engine run to it from the latest state
# saved before it (no Visualizer run is made of that stretch, which the
# Visualizer already has): so the next change resumes from T, not from the
# start.  Returns T, or 0 where the engine had to start again.
gasLiveAt <- function(s, T)
{
  # (with physiology events every run is from 0: gasLiveRun())
  if (!is.null(s$events) || isTRUE(s$whole)) return(0)
  from <- gasLiveFrom(s, T)
  if (T <= 0 || abs(from - T) < 1e-9) return(from)
  ok <- tryCatch({ gasLiveSimulate(s, from, T); TRUE }, error = function(e) FALSE)
  if (ok) T else 0
}

# A run extends the Visualizer's from its first time; one from 0 replaces
# the whole run, the Visualizer keeping its time, pause and companions
gasLiveExtend <- function(x, T)
  c(x, list(kind = "extend"))

#' A physiology change at the time shown
#'
#' @param settings a named vector of PHYSIOLOGY_EVENT_FIELDS (others normal)
#' @param ieRatio the I:E ratio applied with them (NULL: unchanged); a new
#'   one runs the case again from 0
#' @inheritParams gasLiveSet
#' @keywords internal
gasLivePhysiology <- function(s, settings, T, ieRatio = NULL)
  gasLiveKept(s, gasLivePhysiologyUnkept(s, settings, T, ieRatio))

gasLivePhysiologyUnkept <- function(s, settings, T, ieRatio = NULL)
{
  T <- gasLiveTime(s, T)
  x <- checkPhysiologyEvent(settings)
  # the altitude is the case's, not the event's (gasLiveAltitudeSet())
  altitude <- x[["altitude"]]
  # stanpumpR's limit on physiology events, counted after the rewind drops
  # the later ones and before one at T is replaced (Codex's GasEngineR
  # audit, G7-02)
  # The event at 0 that carries an altitude counts too (Devin on PR 1253)
  kept <- if (is.null(s$events)) data.frame(Time = numeric(0)) else
    s$events[s$events$Time < T - 1e-9, "Time", drop = FALSE]
  gasLiveEventRoom(rbind(kept, data.frame(Time = T)),
                   if (is.null(altitude)) s$altitude else altitude)
  gasLiveRewind(s, T)
  gasLiveIERatioSet(s, ieRatio)
  first <- is.null(s$events)
  gasLiveAltitudeSet(s, altitude)
  x[["altitude"]] <- s$altitude
  # A state saved at T was saved after the event it replaces took its step
  # (Devin's review of PR 1208): only the states before T are kept
  keep <- s$savedTimes < T - 1e-9
  s$saved <- s$saved[keep]; s$savedTimes <- s$savedTimes[keep]
  ev <- data.frame(Time = T)
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- x[[f]]
  old <- s$events
  if (!is.null(old)) old <- old[abs(old$Time - T) >= 1e-9, , drop = FALSE]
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

# The I:E ratio set: one setting for the whole run, so a new one runs the
# case again from 0 and no state saved under the old one is resumed
gasLiveIERatioSet <- function(s, ieRatio)
{
  if (is.null(ieRatio)) return(invisible())
  ieRatio <- checkIERatio(ieRatio)
  if (isTRUE(ieRatio == s$ieRatio)) return(invisible())
  s$ieRatio <- ieRatio
  s$whole <- TRUE
  s$saved <- list()
  s$savedTimes <- numeric(0)
  invisible()
}

# The case's altitude: written into every physiology event, with an event at
# 0 where it is not sea level, so that the engine, a link and a reload read
# it; a new one runs the case again from 0, as a new I:E ratio does
gasLiveAltitudeSet <- function(s, altitude)
{
  if (is.null(altitude)) return(invisible())
  altitude <- checkAltitude(as.numeric(altitude))
  if (isTRUE(abs(altitude - s$altitude) < 1e-9)) return(invisible())
  s$altitude <- altitude
  s$events <- gasLiveEventsAltitude(s$events, altitude)
  s$whole <- TRUE
  s$saved <- list()
  s$savedTimes <- numeric(0)
  invisible()
}

#' Physiology events at one altitude
#'
#' @param events physiology events (Time and PHYSIOLOGY_EVENT_FIELDS), or NULL
#' @param altitude metres
#' @returns the events with every altitude set to it, and a normal event at 0
#'   where none is there and the altitude is not sea level; NULL where all
#'   that is left is a normal event at 0 at sea level
#' @keywords internal
gasLiveEventsAltitude <- function(events, altitude)
{
  normal <- physiologyEventNormal()
  if (is.null(events) || nrow(events) == 0) {
    if (altitude == ALTITUDE_DEFAULT) return(NULL)
    events <- data.frame(Time = 0)
    for (f in PHYSIOLOGY_EVENT_FIELDS) events[[f]] <- normal[[f]]
  } else if (!any(abs(events$Time) < 1e-9) && altitude != ALTITUDE_DEFAULT) {
    zero <- data.frame(Time = 0)
    for (f in PHYSIOLOGY_EVENT_FIELDS) zero[[f]] <- normal[[f]]
    events <- rbind(zero, events[, c("Time", PHYSIOLOGY_EVENT_FIELDS), drop = FALSE])
  }
  events$altitude <- altitude
  events <- events[order(events$Time), , drop = FALSE]
  if (nrow(events) == 1 && abs(events$Time) < 1e-9 &&
      isTRUE(all(abs(unlist(events[1, PHYSIOLOGY_EVENT_FIELDS]) - unlist(normal[PHYSIOLOGY_EVENT_FIELDS])) < 1e-9)))
    return(NULL)
  rownames(events) <- NULL
  events
}

# stanpumpR's limit on physiology events (PHYSIOLOGY_EVENT_MAX), counted on
# the events a change would leave, with the event at 0 that carries an
# altitude away from sea level (gasLiveEventsAltitude()), so that a case
# saved and reloaded keeps every one
gasLiveEventRoom <- function(times, altitude)
{
  n <- nrow(times) + (altitude != ALTITUDE_DEFAULT && !any(abs(times$Time) < 1e-9))
  if (n > PHYSIOLOGY_EVENT_MAX)
    stop(sprintf("A case holds at most %d physiology events%s.", PHYSIOLOGY_EVENT_MAX,
                 if (altitude != ALTITUDE_DEFAULT) ", the altitude's event at 0 among them" else ""))
  invisible()
}

#' A case taken from a link or a teaching case at one altitude
#'
#' The altitude in force at 0 is the case's; a later step in altitude, which
#' stanpumpR allows as a teaching device, is not kept.
#' @param s the session, its events read
#' @returns a note where a step in altitude was dropped, or NULL
#' @keywords internal
gasLiveAdoptAltitude <- function(s)
{
  ev <- s$events
  if (is.null(ev) || nrow(ev) == 0) return(NULL)
  altitude <- physiologyEventInForce(ev, 0)[["altitude"]]
  stepped <- any(abs(ev$altitude - altitude) > 1e-9)
  s$altitude <- altitude
  s$events <- gasLiveEventsAltitude(ev, altitude)
  if (stepped) sprintf(paste("GasEngineR runs a case at one altitude: this one runs at %g m,",
                             "the altitude at its start, and its later change of altitude was left out."),
                       altitude)
  else NULL
}

#' A change of the case's settings: the I:E ratio and the altitude
#'
#' Each is one setting for the whole case, so the case is run again from 0
#' with them, what was set after the time shown being dropped as for any
#' change.
#'
#' @param ieRatio,altitude the new settings (NULL: unchanged)
#' @inheritParams gasLiveSet
#' @returns the Visualizer's run from 0 (`kind` "extend")
#' @keywords internal
gasLiveCaseSettings <- function(s, T, ieRatio = NULL, altitude = NULL)
  gasLiveKept(s, {
    T <- gasLiveTime(s, T)
    if (!is.null(altitude) && !is.null(s$events))
      gasLiveEventRoom(s$events[s$events$Time <= T + 1e-9, "Time", drop = FALSE], altitude)
    gasLiveRewind(s, T)
    gasLiveIERatioSet(s, ieRatio)
    gasLiveAltitudeSet(s, altitude)
    gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
  })

#' The same case drawn in other units
#'
#' "Units used outside the United States" (R/internationalUnits.R) changes
#' nothing the engine computes: the run carries every pressure in mmHg either
#' way, and the page converts as it draws (tools/viewer/src/units.js).  So the
#' case is NOT rewound: the run from the time shown is sent again, which is
#' what carries the new `display` block to the Visualizer's windows, and the
#' saved engine states are kept.
#'
#' @param international TRUE for the units used outside the United States
#' @inheritParams gasLiveSet
#' @returns the Visualizer's run from the time shown (`kind` "extend")
#' @keywords internal
gasLiveUnits <- function(s, international, T)
  gasLiveKept(s, {
    T <- gasLiveTime(s, T)
    s$international <- isTRUE(international)
    gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
  })

#' A change of the I:E ratio at the time shown
#'
#' The ratio is one setting for the whole run, as in stanpumpR, so the case
#' is run again from 0 with it, what was set after the time shown being
#' dropped as for any change.
#'
#' @param ieRatio the expiratory part to one of inspiration, one of
#'   GAS_IE_RATIOS
#' @inheritParams gasLiveSet
#' @returns the Visualizer's run from 0 (`kind` "extend")
#' @keywords internal
gasLiveIERatio <- function(s, ieRatio, T)
  gasLiveKept(s, {
    T <- gasLiveTime(s, T)
    gasLiveRewind(s, T)
    gasLiveIERatioSet(s, ieRatio)
    gasLiveExtend(gasLiveRun(s, gasLiveAt(s, T), T + s$horizon), T)
  })

#' More of the run, from its end
#'
#' @param end minutes, the end of the run the Visualizer has
#' @param speed the Visualizer's play speed, seconds of the run per second:
#'   a faster speed runs further ahead (to \code{GAS_LIVE_MAX_AHEAD})
#' @keywords internal
gasLiveMore <- function(s, end, speed = 1)
{
  end <- suppressWarnings(as.numeric(end))
  # At a faster speed the run is asked for more sooner, so it is run further
  # ahead: twice what plays in the time the Visualizer asks before its end,
  # from the usual horizon to GAS_LIVE_MAX_AHEAD (GasEngineR step 10; the
  # speed is the page's, untrusted)
  speed <- suppressWarnings(as.numeric(speed))
  if (!(length(speed) == 1 && is.finite(speed) && speed > 0)) speed <- 1
  ahead <- min(max(s$horizon, 2 * speed * GAS_LIVE_ASK_SECONDS / 60), GAS_LIVE_MAX_AHEAD)
  if (!(length(end) == 1 && is.finite(end))) return(NULL)
  if (!is.null(s$stopped)) return(NULL)
  # Only from the end the server issued, and not past the longest case
  if (abs(end - s$end) > 1e-6 || end >= GAS_LIVE_MAX_MINUTES - 1e-9) return(NULL)
  # the end the server issued, which the run's last sample may stop short of
  # by up to 1e-6 min (viewerTimes(); Gemini's GasEngineR audit, G2-04)
  end <- s$end
  if (!any(abs(s$savedTimes - end) < 1e-9)) return(NULL)
  gasLiveExtend(gasLiveRun(s, end, end + ahead), end)
}
