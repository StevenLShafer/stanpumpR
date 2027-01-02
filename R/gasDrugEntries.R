# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Opus 5), 2026-09-02, at the request of
# Steven L. Shafer, who pointed out that the inhaled gases should appear as
# entries in the `drugs` list rather than being partitioned out of it.
#
# Rationale: the constraint on the gases is only that they must not go through
# getDrugPK() and simCpCe(), which assume a three-compartment mammillary model
# and a mass dose.  Nothing stops the gas engine from populating `drugs`
# entries directly, and doing so means the whole of simulationPlot() -- facets,
# colours, linetypes, normalisation, the hover readout -- works on them
# unchanged, and a dose table containing only inhaled agents plots correctly
# instead of hitting the nrow(allResults) == 0 early return.
#
# STATUS: run and verified on R 4.6.1 by tests/testthat/test-gas-entries.R.
# -----------------------------------------------------------------------------
#
# The mapping onto the existing plotting vocabulary:
#
#   engine output          drugs entry          meaning
#   -------------          -----------          -------
#   Site "Alveolar"    ->  Site "Plasma"        end-tidal, the measured value
#   Site "Brain"       ->  Site "Effect Site"   vessel-rich group tension
#
# That is not a fudge.  End-tidal gas is the directly monitored quantity, as
# plasma concentration is for an intravenous drug, and the vessel-rich group is
# the effect site.  Reusing the two names means Site stays inside the factor
# levels set at simulationPlot.R:365 and the solid/dashed linetype mapping at
# :388 applies with no change.
# -----------------------------------------------------------------------------


#' Which gases should be reported as their own series
#'
#' Air, nitrogen and the ventilatory rate are inputs or internal state, not
#' results: air is a carrier whose oxygen and nitrogen contributions are already
#' reported, nitrogen is tracked only so the fractions close and denitrogenation
#' is right, and ventilation is a setting.  Oxygen is always reported when any
#' gas is running, because the inspired oxygen fraction matters whatever else is
#' being given.
#'
#' An inhaled agent in the table is reported at 0 too, as every drug in the
#' dose table is drawn (Steven L. Shafer, 2026-11-19): choosing sevoflurane at
#' the startup menu opened on "Add a drug to the dose table" (Shafer,
#' 2026-11-29: "I thought we would show plots ... without requiring doses").
#' The oxygen panel still needs a fresh gas flow, which the dose table's gas
#' rules now give every table with a gas in it (\code{ensureGasAir()}).
#'
#' @param gasDose the gas rows of the dose table
#' @returns character vector of gas names to report
#' @keywords internal
reportableGases <- function(gasDose)
{
  given <- !is.na(gasDose$Dose)
  dosed <- unique(gasDose$Drug[given & gasDose$Dose > 0])
  agents <- intersect(potentAgents(), unique(gasDose$Drug[given]))

  anyFlow <- any(GAS_FLOW_GASES %in% dosed)
  c(if (anyFlow) "oxygen", agents)
}

#' Whether the gas rows hold a ventilation above 0
#'
#' A ventilated patient has something to draw, the ventilation and the carbon
#' dioxide, with no agent and no fresh gas in the table.
#' @param gasDose the gas rows of the dose table
#' @keywords internal
gasVentilated <- function(gasDose)
{
  any(gasDose$Drug == "ventilation" & !is.na(gasDose$Dose) & gasDose$Dose > 0)
}

#' The gases that are a fresh gas flow
#' @keywords internal
GAS_FLOW_GASES <- c("air", "oxygen", "nitrousOxide")


#' Turn inhaled-gas engine output into `drugs`-shaped entries
#'
#' Produces, for each reported gas, the same structure that \code{simCpCe()}
#' returns for an intravenous drug -- \code{results}, \code{equiSpace} and
#' \code{max} -- plus the metadata fields \code{simulationPlot()} reads in its
#' Step D1.  A synthetic "MAC" entry is added when any potent agent is running.
#'
#' @param sim output of \code{simulateGases()}, or NULL
#' @param gasDose the gas rows of the dose table, used to decide what to report
#' @param drugDefaults the drug defaults table, for colours and units
#' @param maximum simulation length in minutes
#' @param washout optional output of \code{gasWashout()}.  When supplied, each
#'   entry also carries the "time until threshold": for an agent, the time for
#'   its vessel-rich group tension to fall to the \code{endCe} threshold in
#'   \code{drugDefaults}, adjusted for age; for MAC, the time for the summed
#'   MAC of the vessel-rich group, the panel's brain line, to fall to
#'   \code{macThreshold}.  See R/gasRecovery.R.
#' @param age patient age in years, for the age-adjusted thresholds
#' @param macThreshold threshold for the MAC series, in multiples of MAC
#' @param bloodGases \code{"carbonDioxide"} to add the carbon dioxide panel
#'   alone; TRUE to add the carbon dioxide and pH series
#'   (\code{GAS_BLOOD_GAS_SERIES}), for a run that carries carbon dioxide as
#'   a state.  The arterial oxygen tension and saturation (SpO2) come with
#'   the oxygen panel whatever this is, and each fresh gas in the dose table
#'   has a flowmeter's panel (\code{gasFlowEntries()}).
#' @param phStat whether the arterial carbon dioxide, pH and oxygen tension are
#'   shown at the patient's temperature (the pH-stat display) rather than as a
#'   blood gas machine reads them at 37 C (alpha-stat, the default).  It
#'   changes only what is shown.
#' @param international whether the partial pressures are shown in kPa rather
#'   than mmHg (the units used outside the United States,
#'   R/internationalUnits.R).  Display only: the entries' values and bands are
#'   converted here so that the panel, its band and its hover agree.
#' @returns a named list of drug-shaped entries, empty if there is nothing to
#'   report
#' @export
gasDrugEntries <- function(sim, gasDose, drugDefaults = NULL, maximum = 60,
                           washout = NULL, age = 50,
                           macThreshold = GAS_MAC_THRESHOLD,
                           bloodGases = FALSE, phStat = FALSE,
                           international = FALSE)
{
  if (is.null(sim)) return(list())
  if (is.null(drugDefaults)) drugDefaults <- getDrugDefaultsGlobal()

  report <- reportableGases(gasDose)
  # A ventilated patient is drawn whatever else the table holds: the
  # ventilation and carbon dioxide panels need no gas (Shafer, 2026-11-30:
  # "As soon as ventilation is added it should appear on the plot")
  if (length(report) == 0 && !gasVentilated(gasDose)) return(list())

  # At the body's temperature (gasPropertiesAt()) and the patient's age
  # (gasTypicalBand()), so the band follows MAC.  A band is one range for the
  # whole plot, at the temperature in force at time 0; with physiology off
  # normal the plot replaces it with the physiology ribbon
  # (R/physiologyRibbon.R), and the threshold line steps (endCeSteps).
  props <- gasPropertiesOf(sim$body)
  # (sim$body is the body in force at time 0, an event at 0 included,
  # advanceClosedFormGas(); ChatGPT's review of PR #796, finding 9)
  xout  <- seq(from = 0, to = maximum, length.out = RESOLUTION)
  out   <- list()
  # The blood gases as shown (alpha-stat unless phStat), for the Visualizer's
  # graphs; NULL for a run without the carbon dioxide state
  shownBloodGases <- gasShownBloodGases(sim, phStat)
  # The whole machine, for the Visualizer's machine screen (R/gasMachine.R)
  # (the machine screen is optional: a failure there must not cost the plot;
  # CodeRabbit on PR 1188)
  machine <- tryCatch(gasMachineRun(sim, phStat, agents = unique(as.character(gasDose$Drug))), error = function(e) NULL)

  for (g in report)
  {
    alv <- sim$results[sim$results$Drug == g & sim$results$Site == "Alveolar", ]
    brn <- sim$results[sim$results$Drug == g & sim$results$Site == "Brain", ]
    if (nrow(alv) == 0) next
    # The end-tidal line is what a monitor samples at the end of expiration:
    # the alveolar gas diluted by the alveolar dead space's inspired gas
    # (gasEndTidalShown(); Devin's round-3 audit, D-08, decided by Steven L.
    # Shafer 2026-12-01 for all three end-tidal values).  Display only.
    shownEndTidal <- gasEndTidalShown(sim, g)
    if (!is.null(shownEndTidal)) alv <- data.frame(Drug = g, Time = sim$timeLine, Site = "Alveolar",
                                                   Y = shownEndTidal, stringsAsFactors = FALSE)

    # Oxygen has no tissue compartment.  Its second line is the ARTERIAL
    # oxygen tension (R/arterialOxygen.R; Shafer, 2026-11-19): the end-tidal
    # value itself without a shunt, below it with an endobronchial tube.
    arterialO2 <- NULL
    if (g == "oxygen") {
      arterialO2 <- gasArterialOxygen(sim)
      if (!is.null(arterialO2)) {
        # Alpha-stat: the tension as a blood gas machine reads it at 37 C;
        # pH-stat: at the patient's temperature.  The same at 37 C.
        arterialO2$shown <- if (isTRUE(phStat)) arterialO2$PaO2 else arterialO2$PaO2at37
      }
      # The oxygen panel is in per cent of the dry gas, as a monitor reads
      # FiO2 and EtO2, the same at any altitude (gasDryFraction(); the round-3
      # audits, Devin D-02, ChatGPT G-01, Gemini A-01: the engine's partial
      # pressure in per cent of a standard atmosphere read 14.8 for air at
      # 3,000 m; decided by Shafer 2026-12-01).  The arterial tension, which
      # shared the panel as a per cent, has a panel of its own in mmHg
      # (gasArterialOxygenEntry()).
      # (the alveolar and the inspired part each as its own fraction)
      alv$Y <- gasEndTidalShown(sim, g, fraction = TRUE)
      brn <- alv
    }
    if (nrow(brn) == 0) brn <- alv

    # Time until threshold.  Only the soluble agents wash out by the model in
    # gasRecovery.R; oxygen has no threshold and no washout to speak of.
    endCe <- drugDefaults$endCe[match(g, drugDefaults$Drug)]
    if (length(endCe) != 1 || is.na(endCe)) endCe <- 0
    # A volatile agent's threshold is stored at age 40 and follows MAC with age.
    # Every potent gas's is defined at 37 C and follows MAC with temperature
    # too (gasThresholdForTemperature(); Shafer, 2026-11-24): the time until
    # threshold moves it to the temperature in force when the agent is turned
    # off.  The value here is at the temperature in force at time 0; the
    # panel's line steps with each later temperature (endCeSteps below,
    # thresholdSteps(); ChatGPT's round-2 gas audit, D-02).
    endCe <- gasThresholdForAge(g, endCe, age)
    recovery <- NULL
    if (!is.null(washout) && g %in% names(washout$rate) && endCe > 0)
      recovery <- gasRecoveryTime(washout, g, endCe)
    endCeAtAge <- endCe
    endCe <- gasThresholdForTemperature(g, endCe, sim$body$temperature)

    out[[g]] <- gasEntry(
      drug         = g,
      alveolar     = alv,
      brain        = brn,
      xout         = xout,
      drugDefaults = drugDefaults,
      unitLabel    = "%",
      typical      = gasTypicalBand(g, props, age),
      recovery     = recovery,
      endCe        = if (is.null(recovery)) 0 else endCe
    )
    # PaO2 and SaO2 for the oxygen panel's hover
    if (!is.null(arterialO2)) out[[g]]$arterialOxygen <- arterialO2
    # The inspired oxygen, the oxygen state's first entry, as the panel's
    # third line (OXYGEN_SITES); not under normalization, whose sites the plot
    # keeps instead
    if (g == "oxygen" && !is.null(sim$state[[g]]) && !is.null(sim$timeLine)) {
      inspired <- data.frame(Drug = g, Time = sim$timeLine, Site = OXYGEN_SITES[["inspired"]],
                             Y = gasInspiredShown(sim, g, basis = "dry"),
                             stringsAsFactors = FALSE)
      out[[g]]$results <- rbind(out[[g]]$results,
                                inspired[inspired$Time <= maximum, names(out[[g]]$results)])
      # for the hover
      out[[g]]$oxygenLines <- data.frame(Time = sim$timeLine, FiO2 = inspired$Y, EtO2 = alv$Y)
    }
    # The arterial oxygen tension, a panel of its own in mmHg, and the
    # arterial saturation, as the pulse oximeter shows it, a panel of its own
    # in per cent (Shafer, 2026-12-04: "SpO2 (it needs it's own graph - this
    # reverses my earlier call)"; from 2026-11-30 to 2026-12-04 it was a line
    # on the oxygen panel)
    if (g == "oxygen" && !is.null(arterialO2)) {
      out[[GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]]] <- gasArterialOxygenEntry(sim, arterialO2, xout,
                                                                                international)
      out[[GAS_BLOOD_GAS_SERIES[["saturation"]]]] <- gasSaturationEntry(arterialO2, xout)
    }
    # After a physiology event that changes the temperature, the threshold
    # line steps with it, as the time until threshold does (thresholdSteps();
    # Shafer, 2026-11-25, Gemini's gas-engine audit, C-01)
    if (!is.null(recovery) && !is.null(sim$bodySteps)) {
      temps <- vapply(sim$bodySteps$body, function(b)
        if (is.null(b$temperature)) PHYSIOLOGY_TEMPERATURE_DEFAULT else b$temperature, numeric(1))
      if (length(unique(temps)) > 1)
        out[[g]]$endCeSteps <- data.frame(
          Start = sim$bodySteps$time,
          endCe = vapply(temps, function(t) gasThresholdForTemperature(g, endCeAtAge, t), numeric(1)))
    }
    # What the panel's "effect site" line is called: the vessel-rich group,
    # or the brain when the cardiac output has split the group
    # (gasEffectSiteName())
    out[[g]]$effectSiteName <- gasEffectSiteName(sim$body)
    # The muscle group (state 4) and the fat group (state 5), the gas's
    # counterparts of V2 and V3, as tensions in % of an atmosphere, for the
    # compartment panels (R/compartments.R).  Oxygen has no tissue states.
    # Named Muscle and Fat (GAS_COMPARTMENTS); until 2027-01-02 MRG and FG.
    state <- sim$state[[g]]
    if (!is.null(state) && ncol(state) >= 5 && !is.null(sim$timeLine)) {
      out[[g]]$compartments <- data.frame(Time = sim$timeLine,
                                          Muscle = state[, 4], Fat = state[, 5])
      # Every state of the agent (circuit, lungs, VRG, muscle, fat), the body
      # and circuit they were solved with, the cardiac output and dead space
      # they ran on, and the gas rows, for the Visualizer's gas run
      # (viewerGasRun() in R/viewerRun.R).  Read by nothing else.
      if (!is.null(sim$body))
        out[[g]]$gasRun <- list(time = sim$timeLine, state = state, body = sim$body,
                                circuit = sim$circuit, weight = sim$weight, age = sim$age,
                                Qco = sim$Qco, deadSpace = sim$deadSpace,
                                ventilation = sim$ventilation,
                                gasDose = gasDose,
                                # The circle's reservoir of exhaled gas:
                                # its tension of this agent, for the agent
                                # the circuit holds (gasCircleRows())
                                reservoir = sim$reservoir[[g]],
                                # Physiology events: the bodies, the body of
                                # each row, and the events themselves
                                bodySteps = sim$bodySteps, bodyRow = sim$bodyRow,
                                cardiacOutput = sim$cardiacOutput,
                                physiologyEvents = sim$physiologyEvents,
                                # The arterial oxygen where a tube shunts
                                # blood (R/arterialOxygen.R), for the
                                # Visualizer's SaO2
                                arterialOxygen = gasRunArterialOxygen(sim, phStat),
                                bloodGases = shownBloodGases,
                                machine = machine)
    }
  }

  # MAC gets its own series when any potent agent is running: the summed
  # end-tidal MAC as its "plasma" line, and the summed brain (vessel-rich
  # group) MAC as its "effect site" line (gasBrainMac(); Shafer, 2026-11-25,
  # Gemini's gas-engine audit of 2026-11-23, C-04 and D-05: "I think Ted Eger
  # would have approved"), which the time until threshold reads
  # (macRecoveryTime(); Shafer, 2027-01-02: "Switch MAC to brain"; until
  # then it read the end-tidal line while the default line types drew the
  # brain's).  Until 2026-11-25 the effect-site line was the end-tidal MAC
  # again.
  potent <- intersect(potentAgents(), report)
  if (length(potent) > 0)
  {
    mac <- sim$results[sim$results$Drug == "MAC", ]
    if (nrow(mac) > 0)
    {
      # The end-tidal MAC of the end-tidal tensions as shown
      # (gasEndTidalShown()): MAC is linear in the tensions, so it is the
      # alveolar sum with the dead space's share of the inspired sum
      if (!isTRUE(sim$body$volumesAsStated) && !is.null(sim$timeLine) &&
          nrow(mac) == length(sim$timeLine))
        mac$Y <- gasEndTidalMac(sim)
      out[["MAC"]] <- gasEntry(
        drug         = "MAC",
        alveolar     = mac,
        brain        = gasBrainMac(sim),
        xout         = xout,
        drugDefaults = drugDefaults,
        # MAC moves with body temperature too, so a run away from 37 C says so
        # (Devin's audit for Charles Minto, 2026-12-09)
        unitLabel    = if (gasRunCooledOrWarmed(sim)) "age- and temperature-adjusted" else "age-adjusted",
        typical      = c(lower = 0.8, typical = 1.0, upper = 1.3),
        color        = "#000000",
        recovery     = if (is.null(washout)) NULL else
          macRecoveryTime(washout, age, macThreshold),
        endCe        = if (is.null(washout)) 0 else macThreshold
      )
      # Kept so that applyOpioidMacInteraction() can redo the time until
      # threshold against the opioid-reduced MAC without re-running anything.
      out[["MAC"]]$washout <- washout
      out[["MAC"]]$age     <- age
      out[["MAC"]]$effectSiteName <- gasEffectSiteName(sim$body)
    }
  }

  # The carbon dioxide panel alone ("carbonDioxide", what the app draws with
  # every gas run; Shafer, 2026-11-30: "When the gas engine is started, we
  # should add End tidal CO2 as well"), or with the pH
  if (isTRUE(bloodGases) || identical(bloodGases, "carbonDioxide"))
    out <- c(out, gasBloodGasEntries(sim, xout, phStat,
                                     carbonDioxideOnly = !isTRUE(bloodGases),
                                     gasDose = gasDose, international = international))
  # The flowmeters' settings, a panel per fresh gas in the dose table
  # (gasFlowEntries(); Shafer, 2026-12-04)
  c(out, gasFlowEntries(sim, gasDose, xout, drugDefaults))
}

#' The flowmeters' panels: air, oxygen and nitrous oxide, L/min
#'
#' Steven L. Shafer, 2026-12-04: "the order of the plots should be:
#' Ventilatory rate, air (if it appears in the dose table, in l/m), oxygen (if
#' it appears in the dose table, in l/min) ... for the gas engine to work, you
#' need both ventilation and a gas (air and/or oxygen). Those appear at the
#' top", and "I forgot about nitrous. It would be a panel also, after air and
#' oxygen if it appears in the dose table."  Each is the setting in force, as
#' entered at the flowmeter (a step at each row of the dose table, read as the
#' ventilation set is, \code{gasSettingAtRows()}), with no band and no
#' threshold.  Drawn as the blood gases are (\code{isBloodGasSeries()}), but
#' not a derived series: a click on it is a click on its gas
#' (\code{gasFlowSeriesGas()}).
#' @param sim simulateGases()'s value
#' @param gasDose the gas rows of the dose table
#' @param xout the equispaced output times
#' @param drugDefaults the drug defaults table, for the gases' colours
#' @returns a named list of entries, one per fresh gas in the dose table
#' @keywords internal
gasFlowEntries <- function(sim, gasDose, xout, drugDefaults = NULL)
{
  if (is.null(sim$timeLine) || is.null(gasDose) || nrow(gasDose) == 0) return(list())
  if (is.null(drugDefaults)) drugDefaults <- getDrugDefaultsGlobal()
  out <- list()
  for (g in names(GAS_FLOW_SERIES)) {
    rows <- gasDose[as.character(gasDose$Drug) == g, , drop = FALSE]
    if (nrow(rows) == 0) next
    set <- gasSettingAtRows(sim, rows)
    if (is.null(set)) next
    name <- GAS_FLOW_SERIES[[g]]
    y <- data.frame(Time = sim$timeLine, Y = set)
    color <- drugDefaults$Color[match(g, drugDefaults$Drug)]
    e <- gasEntry(drug = name, alveolar = y, brain = y, xout = xout, drugDefaults = NULL,
                  unitLabel = "L/min", typical = c(lower = 0, typical = 0, upper = 0),
                  color = if (length(color) == 1 && !is.na(color)) color else "#666666")
    e$bloodGas <- TRUE
    e$flow <- data.frame(Time = sim$timeLine, set = set)
    out[[name]] <- e
  }
  out
}

#' The setting of a dose-table row in force at each point of a gas run
#'
#' The engine's row at the time of a change is the end of the interval before
#' it (its value is the earlier setting's), so the setting beside it is the
#' earlier one too (Gemini's round-4 audit, E-01); the first row is the
#' start, and the second row of a time recorded twice (a physiology step) is
#' the start of the next interval (Devin's review of PR 1176).  Before the
#' first row the setting is 0.
#' @param sim simulateGases()'s value
#' @param rows the dose-table rows of one setting (Time in minutes, Dose)
#' @returns a value per point of \code{sim$timeLine}, or NULL without a row
#' @keywords internal
gasSettingAtRows <- function(sim, rows)
{
  rows <- data.frame(Time = suppressWarnings(as.numeric(rows$Time)),
                     Dose = suppressWarnings(as.numeric(rows$Dose)))
  rows <- rows[!is.na(rows$Time) & !is.na(rows$Dose), , drop = FALSE]
  # (of several rows at one time the engine reads the last)
  rows <- rows[order(rows$Time, seq_len(nrow(rows))), , drop = FALSE]
  if (nrow(rows) == 0) return(NULL)
  i <- findInterval(sim$timeLine, rows$Time, left.open = TRUE)
  i[1] <- findInterval(sim$timeLine[1], rows$Time)
  again <- duplicated(sim$timeLine)
  i[again] <- findInterval(sim$timeLine[again], rows$Time)
  c(0, rows$Dose)[i + 1]
}

#' The SpO2 panel's axis
#'
#' 80 to 100\% (\code{GAS_SPO2_AXIS_FLOOR}), lower only to show a
#' desaturation below 80: then from the run's lowest value, rounded down to
#' a multiple of 5, never below 50, where the simulation stops
#' (\code{GAS_HYPOXIA_STOP_SATURATION}).  A geom_blank floor: a value drawn
#' below it (a run that starts below 50 at altitude) still widens the axis.
#' @param y the saturations drawn, per cent
#' @returns the axis's bottom and top
#' @keywords internal
gasSaturationAxis <- function(y)
{
  y <- y[is.finite(y)]
  lowest <- if (length(y) == 0) 100 else min(y)
  bottom <- if (lowest >= GAS_SPO2_AXIS_FLOOR) GAS_SPO2_AXIS_FLOOR else
    max(GAS_HYPOXIA_STOP_SATURATION, 5 * floor(lowest / 5))
  c(bottom, 100)
}

#' The arterial oxygen saturation's entry: a panel of its own, per cent
#'
#' Named SpO2 as the pulse oximeter names it; it is the engine's SaO2, no
#' oximeter being modelled.  Its band is \code{GAS_SPO2_BAND}, its axis 80 to
#' 100\% unless the run desaturates below 80 (\code{simulationPlot()};
#' Shafer, 2026-12-04: "the sat panel should probably be drawn from 80 to
#' 100\%, only dropping lower to accommodate a desaturation down to 50\%").
#' @param arterialO2 gasArterialOxygen()'s value
#' @param xout the equispaced output times
#' @keywords internal
gasSaturationEntry <- function(arterialO2, xout)
{
  name <- GAS_BLOOD_GAS_SERIES[["saturation"]]
  y <- data.frame(Time = arterialO2$Time, Y = arterialO2$SaO2)
  e <- gasEntry(drug = name, alveolar = y, brain = y, xout = xout, drugDefaults = NULL,
                unitLabel = "%", typical = GAS_SPO2_BAND,
                color = GAS_BLOOD_GAS_COLORS[[name]])
  e$bloodGas <- TRUE
  e$arterialOxygen <- arterialO2
  e
}

#' The series of the blood gases: carbon dioxide, pH and oxygen saturation
#'
#' Derived series, as "MAC" is: no drug, no dose.  Their internal names; the
#' panels' titles are \code{GAS_BLOOD_GAS_TITLES}.
#' @keywords internal
GAS_BLOOD_GAS_SERIES <- c(ventilation = "minuteVentilation", carbonDioxide = "carbonDioxide",
                          pH = "pH", saturation = "SaO2", arterialOxygen = "PaO2")
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_BLOOD_GAS_TITLES <- c(minuteVentilation = "Ventilation", carbonDioxide = "Carbon dioxide",
                          pH = "Arterial pH", SaO2 = "SpO2", PaO2 = "Arterial oxygen",
                          `air flow` = "Air", `oxygen flow` = "Oxygen",
                          `nitrousOxide flow` = "Nitrous oxide")
#' The flowmeters' panels (\code{gasFlowEntries()}), by gas: the setting of
#' each fresh gas in the dose table, L/min
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_FLOW_SERIES <- c(air = "air flow", oxygen = "oxygen flow", nitrousOxide = "nitrousOxide flow")
#' The SpO2 panel's band, 95 to 100\% (Claude's choice of 2026-12-04, a
#' \code{[decision]} for Steven L. Shafer: the saturation the arterial
#' oxygen panel's band, 75 to 100 mmHg, gives), and the floor of its axis,
#' 80\%, which the axis passes only to show a desaturation below it
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_SPO2_BAND <- c(lower = 95, typical = 97.5, upper = 100)
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_SPO2_AXIS_FLOOR <- 80
#' The title of the oxygen panel, which draws the inspired oxygen alone
#' (Shafer, 2026-12-04: "inspired Oxygen \% (remove end-tidal, just
#' inspired)")
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_OXYGEN_PANEL_TITLE <- "Inspired oxygen"
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_BLOOD_GAS_COLORS <- c(minuteVentilation = "#3F51B5", carbonDioxide = "#8C564B",
                          pH = "#17818C", SaO2 = "#C62828", PaO2 = "#AD1457")
#' The arterial oxygen panel's band: 75 to 100 mmHg (Steven L. Shafer,
#' 2026-12-01: "Set the band at 75-100. That sets the saturation at 95% or
#' higher, which is great."; 75 mmHg is 94.8% on the curve at pH 7.40, a
#' carbon dioxide of 40 mmHg and 37 C, and 76 mmHg is 95.0%)
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_PAO2_BAND <- c(lower = 75, typical = 95, upper = 100)
#' The unit of the pH panel, which has none: what the title's bracket says
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
GAS_PH_UNITS <- c(plain = "arterial", alpha = "as read at 37 \u00b0C",
                  phStat = "in vivo")

#' The lines of the blood gas panels, as the plot's legend names them: the
#' carbon dioxide panel's two, and the one line of the pH and the saturation
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
BLOOD_GAS_SITES <- c(endTidal = "End-tidal CO2", arterial = "Arterial CO2", single = "Blood gas")

#' The carbon dioxide panel's band: 35 to 50 mmHg
#'
#' Wider above 40 than below (Steven L. Shafer, 2026-11-30:
#' "Set band at - 15%, +25%. 'Co2 is good for you'. Quote me."; and 2026-12-02: "let's
#' mark the band for end CO2 as 35-50. High CO2 is OK during anesthesia. It
#' speeds recovery through increased cerebral blood flow. It also speeds the
#' onset of spontaneous ventilation. Low CO2 is a problem"), where it was the
#' laboratory's normal range, 35 to 45, and then 34 to 50.  Its lower edge is
#' the end-tidal tension the time until threshold does not ventilate below
#' (\code{GAS_WASHOUT_END_TIDAL_CO2}).  The Visualizer's carbon dioxide
#' graph draws the same band (tools/viewer/src/trends.js).
#' @keywords internal
GAS_CO2_BAND <- c(lower = 0.875, typical = 40, upper = 1.25)

#' The lines of the ventilation panel, as the plot's legend names them
#'
#' The ventilatory rate, L/min (Steven L. Shafer, 2026-11-30: "the
#' ventilatory rate should show up in the plot as well, since virtually
#' everything else is a function of the ventilatory rate"): the ventilation
#' set, the dose table's row, dashed, and the ventilation delivered, which
#' the fresh gas adds to and the engine runs on, solid.  A third, dotted
#' line is the part of the delivered ventilation that is gas the patient has
#' already exhaled, L/min (Shafer, 2026-12-02: "Add the rebreathed fraction
#' line"): the engine's rebreathed share of the inspired gas
#' (\code{sim$rebreathed}) times the ventilation delivered, so its height
#' against the solid line is the rebreathed fraction, which the hover gives
#' in per cent.
#' @rdname GAS_BLOOD_GAS_SERIES
#' @keywords internal
VENTILATION_SITES <- c(set = "Ventilation set", delivered = "Ventilation delivered",
                       rebreathed = "Rebreathed")

#' The lines of the oxygen panel, as the plot's legend names them
#'
#' The end-tidal oxygen and the arterial oxygen tension (both in % of an
#' atmosphere) are lines of their own, drawn whatever the plasma and
#' effect-site line types.  Until 2026-11-29 they were the panel's plasma and
#' effect-site lines, and since the app's default plasma line is blank and
#' every run carries a shunt (10% under anesthesia), the only line drawn was
#' the arterial tension: 2 L/min of oxygen read about 62% and looked as if a
#' third of the lungs' gas were something else (Steven L. Shafer, 2026-11-29:
#' "This is wrong. The only gas going into the system is oxygen").
#'
#' Named as an anesthesia monitor names them (Shafer, 2026-11-29: "'Oxygen'
#' isn't clear. I think it should say 'FiO2', which is how it is labeled on
#' the monitor"), with the inspired oxygen, the circuit's entry of the
#' engine's oxygen state, as a third, dotted line: FiO2, EtO2 and PaO2, all
#' in per cent of the dry gas.  A fourth, dot-dashed line is the arterial
#' oxygen saturation, per cent of haemoglobin, named SpO2 as the pulse
#' oximeter names it (Shafer, 2026-11-30: "On the oxygen graph please add
#' SpO2 as well (saturation)"); it is the engine's SaO2, no oximeter being
#' modelled, and shares the panel's 0 to 100 axis.
#'
#' Since 2026-12-04 the panel draws the inspired oxygen alone, solid, and is
#' titled "Inspired oxygen" (Shafer, that day: "inspired Oxygen \% (remove
#' end-tidal, just inspired), Arterial oxygen, SpO2 (it needs it's own graph
#' - this reverses my earlier call)"): the end-tidal oxygen is no longer
#' drawn, and the saturation is a panel of its own
#' (\code{gasSaturationEntry()}).
#' @keywords internal
OXYGEN_SITES <- c(inspired = "FiO2")

#' The body in force at each row of a gas run
#' @param sim simulateGases()'s value
#' @returns a list of bodies, one per row of the time line
#' @keywords internal
gasRowBodies <- function(sim)
{
  bodies <- if (is.null(sim$bodySteps)) list(sim$body) else sim$bodySteps$body
  row <- if (is.null(sim$bodyRow)) rep(1L, length(sim$timeLine)) else sim$bodyRow
  bodies[row]
}

#' Per cent of the dry gas per unit of the engine's tension
#'
#' The engine's tensions are partial pressures in per cent of a sea-level
#' atmosphere's dry share (1% is 7.13 mmHg).  A monitor reads a FRACTION of
#' the dry gas at the pressure it is at, which is the tension over the lungs'
#' dry gas pressure (\code{gasLungPressureRatio()}): the same number at sea
#' level and 37 C, and air's 20.9% at any altitude.
#'
#' The inspired gas, the circuit's entry of a state, is counted dry at the
#' ambient pressure (\code{gasPressureRatio()}), the humidity being applied
#' as it reaches the alveoli; the alveolar gas is counted in the lungs.
#' @param sim simulateGases()'s value
#' @param inspired TRUE for the circuit's entry, FALSE for the alveolar
#' @returns a factor per row of the time line
#' @keywords internal
gasDryFraction <- function(sim, inspired = FALSE)
{
  1 / vapply(gasRowBodies(sim), if (inspired) gasPressureRatio else gasLungPressureRatio,
             numeric(1))
}

#' The inspired gas of one gas on one basis
#'
#' The ideal circuit's entry is a blend of two gases counted differently: the
#' fresh gas, dry at the ambient pressure, and the rebreathed alveolar gas, as
#' it left the lungs (the engine humidifies only the fresh part as it reaches
#' the alveoli, \code{gasSystemSoluble()}).  The two differ by the humidity
#' ratio, 1 at sea level and 37 C, so each part is converted on its own basis
#' (Devin's review of PR 1154: at 3,000 m a rebreathed 40 per cent read 39).
#' The engine records the fresh part per row as \code{sim$freshEntry}; without
#' it (the first row, an open circuit, an earlier caller) the entry is all
#' fresh gas.
#' @param sim simulateGases()'s value
#' @param gas the gas
#' @param basis "engine" for the entry as stored, "dry" for per cent of the dry
#'   gas, "alveolar" for the tension it has once humidified in the lungs
#' @returns a value per row
#' @keywords internal
gasInspiredOn <- function(sim, gas, basis = c("engine", "dry", "alveolar"))
{
  basis <- match.arg(basis)
  entry <- sim$state[[gas]][, 1]
  if (basis == "engine") return(entry)
  fresh <- sim$freshEntry[[gas]]
  if (is.null(fresh) || length(fresh) != length(entry)) fresh <- entry
  fresh[is.na(fresh)] <- entry[is.na(fresh)]
  fresh <- pmin(pmax(fresh, 0), entry)
  rebreathed <- entry - fresh
  ambient <- gasDryFraction(sim, inspired = TRUE)
  lungs <- gasDryFraction(sim)
  if (basis == "dry") fresh * ambient + rebreathed * lungs
  else fresh * ambient / lungs + rebreathed
}

#' The inspired tension of one gas as shown
#'
#' The circuit's entry of the gas's state.  The run's first point is the air
#' the circuit starts on, not the setting, which the fresh gas brings from the
#' first step: it is shown as the second (ChatGPT's round-3 audit, G-01: 8.14
#' then 42.68 for oxygen at 7,000 m).
#' @param sim simulateGases()'s value
#' @param gas the gas
#' @param basis as \code{gasInspiredOn()}
#' @returns a value per row
#' @keywords internal
gasInspiredShown <- function(sim, gas, basis = c("engine", "dry", "alveolar"))
{
  y <- gasInspiredOn(sim, gas, match.arg(basis))
  if (length(y) > 1 && isTRUE(sim$timeLine[1] == 0) && isTRUE(sim$ventilation[1] > 0)) y[1] <- y[2]
  y
}

#' The end-tidal tension of one gas as a monitor samples it
#'
#' The gas at the end of expiration is the alveolar gas with the share of the
#' alveolar dead space, \code{GAS_CO2_ALVEOLAR_DEAD_SPACE} (10%), which
#' returns the inspired gas unchanged: the dilution the carbon dioxide's
#' end-tidal value already had, now oxygen's and every agent's too (Devin's
#' round-3 audit, D-08; Steven L. Shafer, 2026-12-01).  Display only: the
#' engine, MAC's time until threshold and the Visualizer keep the alveolar
#' tension.  The alveolar tension itself while nothing is breathed, and for a
#' run in GasMan's mode.
#' @param sim simulateGases()'s value
#' @param gas the gas
#' @param fraction as per cent of the dry gas (\code{gasDryFraction()})
#' @returns the tension per row, the engine's unit; NULL without the states
#' @keywords internal
gasEndTidalShown <- function(sim, gas, fraction = FALSE)
{
  state <- sim$state[[gas]]
  if (is.null(state) || is.null(sim$timeLine) || ncol(state) < 2) return(NULL)
  alveolar <- state[, 2]
  # the circuit's entry as the engine has it (the first point of the FiO2
  # line is shown as the second, gasInspiredShown(), but nothing has been
  # breathed at time 0, so an agent's end-tidal line starts at 0)
  inspired <- gasInspiredOn(sim, gas, if (fraction) "dry" else "alveolar")
  if (fraction) alveolar <- alveolar * gasDryFraction(sim)
  if (isTRUE(sim$body$volumesAsStated)) return(alveolar)
  d <- gasAlveolarDeadSpace(gasDeadSpaceRows(sim))
  if (!is.null(sim$ventilation)) d[!(sim$ventilation > 0)] <- 0
  (1 - d) * alveolar + d * inspired
}

#' The arterial oxygen tension's entry: a panel of its own, in mmHg or kPa
#' @param sim simulateGases()'s value
#' @param arterialO2 gasArterialOxygen()'s value with `shown`
#' @param xout the equispaced output times
#' @param international TRUE for kPa (R/internationalUnits.R)
#' @keywords internal
gasArterialOxygenEntry <- function(sim, arterialO2, xout, international = FALSE)
{
  name <- GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]
  y <- data.frame(Time = arterialO2$Time, Y = pressureShown(arterialO2$shown, international))
  e <- gasEntry(drug = name, alveolar = y, brain = y, xout = xout, drugDefaults = NULL,
                unitLabel = pressureUnitLabel(international),
                typical = pressureShown(GAS_PAO2_BAND, international),
                color = GAS_BLOOD_GAS_COLORS[[name]])
  e$bloodGas <- TRUE
  e$arterialOxygen <- arterialO2
  e
}

#' Whether a run's temperature is 37 C throughout
#' @param sim simulateGases()'s value
#' @keywords internal
gasNormothermic <- function(sim)
{
  bodies <- if (!is.null(sim$bodySteps)) sim$bodySteps$body else list(sim$body)
  all(vapply(bodies, function(b) is.null(b$temperature) || b$temperature == 37, TRUE))
}

#' The carbon dioxide and pH of a gas run as the app shows them
#'
#' @param sim simulateGases()'s value
#' @param phStat the pH-stat display: the arterial values at the patient's
#'   temperature; otherwise as read at 37 C (alpha-stat)
#' @returns a data frame of Time, PETCO2 (0 while nothing is breathed, as a
#'   capnograph reads), PaCO2 and pH, or NULL without the carbon dioxide state
#' @keywords internal
gasShownBloodGases <- function(sim, phStat = FALSE)
{
  co2 <- gasCarbonDioxide(sim)
  if (is.null(co2)) return(NULL)
  endTidal <- co2$PETCO2
  endTidal[is.na(endTidal)] <- 0
  data.frame(Time = co2$Time, PETCO2 = endTidal,
             PaCO2 = if (isTRUE(phStat)) co2$PaCO2inVivo else co2$PaCO2,
             pH = if (isTRUE(phStat)) co2$pHinVivo else co2$pH)
}

#' The blood gas entries of a gas run
#'
#' Carbon dioxide (its "plasma" line the end-tidal tension, 0 while nothing is
#' breathed, as a capnograph reads; its "effect site" line the arterial), the
#' arterial pH and the arterial oxygen saturation (Shafer, 2026-11-28: "on the
#' main plot first").  The arterial values are as a blood gas machine reads
#' them at 37 C (alpha-stat) unless \code{phStat}; the saturation is the
#' blood's own either way.
#'
#' @param sim simulateGases()'s value
#' @param xout the equispaced output times
#' @param phStat the pH-stat display
#' @param carbonDioxideOnly leave out the pH and the saturation
#' @param gasDose the gas rows of the dose table, for the ventilation panel
#'   (none without them)
#' @param international TRUE for the units used outside the United States:
#'   the carbon dioxide panel and its band in kPa (R/internationalUnits.R)
#' @returns a named list of entries, empty for a run without the carbon
#'   dioxide state (GasMan's mode)
#' @keywords internal
gasBloodGasEntries <- function(sim, xout, phStat = FALSE, carbonDioxideOnly = FALSE,
                               gasDose = NULL, international = FALSE)
{
  co2 <- gasCarbonDioxide(sim)
  if (is.null(co2)) return(list())
  series <- function(y) data.frame(Time = co2$Time, Y = y)
  entry <- function(name, first, second, units, typical) {
    e <- gasEntry(drug = name, alveolar = series(first), brain = series(second), xout = xout,
                  drugDefaults = NULL, unitLabel = units, typical = typical,
                  color = GAS_BLOOD_GAS_COLORS[[name]])
    e$bloodGas <- TRUE
    e
  }
  phStat <- isTRUE(phStat)
  endTidal <- co2$PETCO2
  endTidal[is.na(endTidal)] <- 0
  arterial <- if (phStat) co2$PaCO2inVivo else co2$PaCO2
  pH <- if (phStat) co2$pHinVivo else co2$pH
  out <- list()
  s <- GAS_BLOOD_GAS_SERIES
  # The ventilatory rate: as set (the dose table's row, a step) and as
  # delivered, the fresh gas added (sim$ventilation); its band is 10% about
  # the default for the patient's weight
  if (!is.null(gasDose) && !is.null(sim$ventilation) && !is.null(sim$timeLine)) {
    rows <- gasDose[gasDose$Drug == "ventilation", , drop = FALSE]
    rows <- data.frame(Time = suppressWarnings(as.numeric(rows$Time)),
                       Dose = suppressWarnings(as.numeric(rows$Dose)),
                       # the row's unit says which default its band is about
                       # (rows without a Units column are not compensated)
                       Compensated = if (is.null(rows$Units)) rep(FALSE, nrow(rows)) else
                         as.character(rows$Units) %in% GAS_VENTILATION_FGC_UNITS)
    rows <- rows[!is.na(rows$Time) & !is.na(rows$Dose), , drop = FALSE]
    rows <- rows[order(rows$Time), , drop = FALSE]
    if (nrow(rows) > 0) {
      # The engine's row at the time of a change is the end of the interval
      # before it (its ventilation delivered is the earlier setting's), so
      # the setting beside it is the earlier one too: the line was drawn at
      # the new setting one point early, 8 L/min set beside 6.2 delivered
      # (Gemini's round-4 audit, E-01).  The first row is the start.
      i <- findInterval(sim$timeLine, rows$Time, left.open = TRUE)
      i[1] <- findInterval(sim$timeLine[1], rows$Time)
      # ... and the second row of a time recorded twice (a physiology step)
      # is the start of the next interval, at its own setting (Devin's review
      # of PR 1176)
      again <- duplicated(sim$timeLine)
      i[again] <- findInterval(sim$timeLine[again], rows$Time)
      set <- c(0, rows$Dose)[i + 1]
      # The band is 10% about the default for the unit the ventilation
      # starts in: 6.2 L/min at 70 kg with fresh gas compensation, the
      # ventilation row's default unit since 2026-12-03, and 4.5 L/min
      # without it, where the fresh gas adds the rest
      # (of several rows at the starting time the engine reads the last,
      # CodeRabbit on PR 1186)
      first <- max(which(rows$Time == rows$Time[1]))
      usual <- defaultGasVentilation(sim$weight, compensated = rows$Compensated[first],
                                     body = sim$body)
      vent <- function(y) data.frame(Time = sim$timeLine, Y = y)
      e <- gasEntry(drug = s[["ventilation"]], alveolar = vent(set), brain = vent(sim$ventilation),
                    xout = xout, drugDefaults = NULL, unitLabel = "L/min",
                    typical = c(lower = 0.9 * usual, typical = usual, upper = 1.1 * usual),
                    color = GAS_BLOOD_GAS_COLORS[[s[["ventilation"]]]])
      e$bloodGas <- TRUE
      e$ventilation <- data.frame(Time = sim$timeLine, set = set, delivered = sim$ventilation)
      # The rebreathed part of it (VENTILATION_SITES); nothing is rebreathed
      # while nothing is breathed
      share <- sim$rebreathed
      if (!is.null(share) && length(share) == length(sim$timeLine) && !all(is.na(share))) {
        share[is.na(share) | !(sim$ventilation > 0)] <- 0
        rebreathed <- data.frame(Drug = s[["ventilation"]], Time = sim$timeLine,
                                 Site = VENTILATION_SITES[["rebreathed"]],
                                 Y = share * sim$ventilation, stringsAsFactors = FALSE)
        last <- max(e$results$Time, na.rm = TRUE)
        e$results <- rbind(e$results, rebreathed[rebreathed$Time <= last, names(e$results)])
        e$ventilation$rebreathed <- share
      }
      out[[s[["ventilation"]]]] <- e
    }
  }
  # In kPa where the units used outside the United States are asked for
  # (R/internationalUnits.R): the series, the band and the panel's title
  # together, so the hover (which converts the mmHg kept below) agrees
  out[[s[["carbonDioxide"]]]] <- entry(s[["carbonDioxide"]],
                                       pressureShown(endTidal, international),
                                       pressureShown(arterial, international),
                                       pressureUnitLabel(international),
                                       pressureShown(
                                         c(lower = GAS_CO2_BAND[["lower"]] * GAS_CO2_BAND[["typical"]],
                                           typical = GAS_CO2_BAND[["typical"]],
                                           upper = GAS_CO2_BAND[["upper"]] * GAS_CO2_BAND[["typical"]]),
                                         international))
  # how the arterial values are read, for the hover
  how <- if (gasNormothermic(sim)) GAS_PH_UNITS[["plain"]] else
    if (phStat) GAS_PH_UNITS[["phStat"]] else GAS_PH_UNITS[["alpha"]]
  out[[s[["carbonDioxide"]]]]$bloodGases <- data.frame(
    Time = co2$Time, PETCO2 = endTidal, PaCO2 = arterial, pH = pH)
  out[[s[["carbonDioxide"]]]]$bloodGasReading <- how
  if (isTRUE(carbonDioxideOnly)) return(out)
  out[[s[["pH"]]]] <- entry(s[["pH"]], pH, pH,
                            if (gasNormothermic(sim)) GAS_PH_UNITS[["plain"]] else
                              if (phStat) GAS_PH_UNITS[["phStat"]] else GAS_PH_UNITS[["alpha"]],
                            c(lower = 7.35, typical = 7.40, upper = 7.45))
  # (the saturation is a panel of every oxygen run since 2026-12-04,
  # gasSaturationEntry())
  out
}

#' The question the pH-stat box asks before it turns on (Shafer, 2026-11-27)
#' @keywords internal
PH_STAT_QUESTION <- "Are you sure? Alpha-stat is recommended."

#' What the hover says on a blood gas panel
#'
#' @param series one of GAS_BLOOD_GAS_SERIES
#' @param drugs the drawn entries
#' @param x the time, minutes
#' @param phStat the pH-stat display
#' @param international TRUE for kPa rather than mmHg
#'   (R/internationalUnits.R); the entries keep the engine's own mmHg, so the
#'   hover converts here, as the panels' own values were converted where they
#'   were built
#' @returns one string, without the time
#' @keywords internal
bloodGasHover <- function(series, drugs, x, phStat = FALSE, international = FALSE)
{
  unit <- pressureUnitLabel(international)
  mmHg <- function(y) pressureText(y, international)
  s <- GAS_BLOOD_GAS_SERIES
  bg <- drugs[[s[["carbonDioxide"]]]]$bloodGases
  at <- function(y) seriesStepAt(bg$Time, y, x)
  # Said only where the two displays differ
  how <- drugs[[s[["carbonDioxide"]]]]$bloodGasReading
  if (is.null(how)) how <- GAS_PH_UNITS[["plain"]]
  how <- if (identical(how, GAS_PH_UNITS[["plain"]])) "" else paste0(" (", how, ")")
  if (series == s[["ventilation"]]) {
    v <- drugs[[s[["ventilation"]]]]$ventilation
    delivered <- seriesStepAt(v$Time, v$delivered, x)
    share <- if (is.null(v$rebreathed)) NA_real_ else seriesStepAt(v$Time, v$rebreathed, x)
    return(paste0("ventilation set ", signif(seriesStepAt(v$Time, v$set, x), 3),
                  " L/min, delivered ", signif(delivered, 3), " L/min",
                  if (isTRUE(is.finite(share)) && isTRUE(delivered > 0))
                    paste0(", rebreathed ", signif(share * delivered, 2), " L/min (",
                           round(100 * share), "% of the inspired gas)") else ""))
  }
  if (series == s[["arterialOxygen"]]) {
    ao <- drugs[[s[["arterialOxygen"]]]]$arterialOxygen
    return(paste0("arterial oxygen ", mmHg(seriesStepAt(ao$Time, ao$shown, x)), " ", unit, how,
                  ", saturation ", round(seriesStepAt(ao$Time, ao$SaO2, x)), "%"))
  }
  if (series == s[["saturation"]]) {
    ao <- drugs[[s[["saturation"]]]]$results
    ao <- ao[ao$Site == "Plasma", ]
    return(paste0("SpO2 ", signif(seriesStepAt(ao$Time, ao$Y, x), 3),
                  "% (the arterial oxygen saturation)"))
  }
  # A flowmeter's panel (gasFlowEntries()): the setting in force
  if (series %in% GAS_FLOW_SERIES) {
    f <- drugs[[series]]$flow
    if (is.null(f)) return("")
    return(paste0(tolower(GAS_BLOOD_GAS_TITLES[[series]]), " ",
                  signif(seriesStepAt(f$Time, f$set, x), 3), " L/min at the flowmeter"))
  }
  if (is.null(bg)) return("")
  if (series == s[["pH"]])
    return(paste0("arterial pH ", formatC(at(bg$pH), digits = 2, format = "f"), how))
  # nothing is exhaled while nothing is breathed (ChatGPT's round-3 audit,
  # G-03: "end-tidal 0 mmHg" during apnoea)
  endTidal <- at(bg$PETCO2)
  paste0(if (isTRUE(endTidal > 0))
           paste0("end-tidal carbon dioxide ", mmHg(endTidal), " ", unit, ", ")
         else "no end-tidal carbon dioxide (nothing is exhaled), ",
         "arterial ", mmHg(at(bg$PaCO2)), " ", unit, how)
}

#' What the hover says on the oxygen panel: the inspired oxygen
#'
#' The panel draws the inspired oxygen alone since 2026-12-04
#' (\code{OXYGEN_SITES}); the end-tidal oxygen, which it no longer draws, and
#' the saturation, which has a panel of its own, are not said.
#' @param entry the oxygen entry
#' @param x the time, minutes
#' @returns one string, without the time; NULL without the lines
#' @keywords internal
oxygenPanelHover <- function(entry, x)
{
  ol <- entry$oxygenLines
  if (is.null(ol)) return(NULL)
  paste0("FiO2 ", signif(seriesStepAt(ol$Time, ol$FiO2, x), 3), "%")
}

#' Is this series one of the blood gases, or a flowmeter's panel?
#'
#' What the plot draws as a blood gas: lines of its own, its band its normal
#' range, its title from \code{GAS_BLOOD_GAS_TITLES}, not in the colour
#' legend and not under normalization.  The flowmeters' panels
#' (\code{GAS_FLOW_SERIES}) are drawn so too.
#' @param drug one or more series names
#' @returns logical vector
#' @keywords internal
isBloodGasSeries <- function(drug) drug %in% c(GAS_BLOOD_GAS_SERIES, GAS_FLOW_SERIES)

#' Is this series derived, with no dose of its own (MAC, the blood gases)?
#'
#' A flowmeter's panel is not: a click on it is a click on its gas
#' (\code{gasFlowSeriesGas()}).
#' @param drug one or more series names
#' @returns logical vector
#' @keywords internal
isDerivedGasSeries <- function(drug) drug %in% c("MAC", GAS_BLOOD_GAS_SERIES)

#' The gas a flowmeter's panel is the setting of
#' @param drug one or more series names
#' @returns the gas for a flowmeter's panel, the name unchanged otherwise
#' @keywords internal
gasFlowSeriesGas <- function(drug)
{
  i <- match(drug, GAS_FLOW_SERIES)
  ifelse(is.na(i), drug, names(GAS_FLOW_SERIES)[i])
}


#' Typical-range band for a gas facet
#'
#' The shaded band on each facet marks the usual clinical range.  For the potent
#' agents that is roughly 0.7 to 1.3 MAC, the patient's: MAC at the patient's
#' age, as the MAC series and the time until threshold use it.  Until
#' 2026-11-23 the band was drawn at the MAC of a 40-year-old whatever the age,
#' 2.1% sevoflurane where an 80-year-old's MAC is 1.64% (ChatGPT's gas-engine
#' audit of 2026-11-23, C-02).  For oxygen it is a sensible inspired range
#' rather than a therapeutic window.
#'
#' @param drug gas name
#' @param props output of \code{getGasProperties()}
#' @param age patient age in years; 40, the reference age, gives MAC40
#' @returns named numeric vector: lower, typical, upper
#' @keywords internal
gasTypicalBand <- function(drug, props, age = 40)
{
  # Oxygen's band is an acceptable inspired range, not a therapeutic window.
  if (drug == "oxygen") return(c(lower = 25, typical = 40, upper = 90))

  # Nitrous oxide is the exception to the MAC rule.  Its MAC is 104%, so a
  # 0.7-1.3 MAC band would be drawn at 73-135% -- a range that cannot be
  # delivered at one atmosphere without a hypoxic mixture.  Use the range it is
  # actually given in instead.
  if (drug == "nitrousOxide") return(c(lower = 50, typical = 60, upper = 70))

  MAC40 <- props$MAC40[props$gas == drug]
  if (length(MAC40) == 0 || is.na(MAC40)) return(c(lower = 0, typical = 0, upper = 0))
  MAC <- macForAge(MAC40, age)
  c(lower = 0.7 * MAC, typical = 1.0 * MAC, upper = 1.3 * MAC)
}


#' Build one `drugs`-shaped entry from a pair of gas series
#'
#' Mirrors the structure \code{simCpCe()} returns, including the four
#' normalisation series, so that the "Peak plasma" and "Peak effect site"
#' normalisation modes work on gases as they do on intravenous drugs.
#'
#' @param drug series name
#' @param alveolar,brain data frames of Time and Y
#' @param xout equispaced output times
#' @param drugDefaults drug defaults table
#' @param unitLabel axis-label units for the facet, e.g. "%" for a gas or
#'   "age-adjusted" for the MAC-equivalents series
#' @param typical named vector of lower, typical, upper for the shaded band
#' @param color optional colour override
#' @param recovery optional "time until threshold" in minutes, one value per
#'   row of \code{alveolar}; NULL for none
#' @param endCe the threshold \code{recovery} refers to, in the units plotted
#' @returns a list shaped like an entry of the `drugs` list
#' @keywords internal
gasEntry <- function(drug, alveolar, brain, xout, drugDefaults,
                     unitLabel, typical, color = NULL,
                     recovery = NULL, endCe = 0)
{
  if (is.null(color))
  {
    idx   <- which(drugDefaults$Drug == drug)
    color <- if (length(idx) == 1) drugDefaults$Color[idx] else "#666666"
  }

  cp <- alveolar$Y
  ce <- brain$Y
  maxCp <- max(cp)
  maxCe <- max(ce)

  results <- data.frame(
    Drug = drug,
    Time = c(alveolar$Time, brain$Time),
    Site = rep(c("Plasma", "Effect Site"), c(nrow(alveolar), nrow(brain))),
    Y    = c(cp, ce),
    stringsAsFactors = FALSE
  )

  # The normalisation series, computed exactly as simCpCe() does.
  addNorm <- function(site, y, denom)
  {
    data.frame(Drug = drug, Time = alveolar$Time, Site = site,
               Y = if (denom == 0) rep(0, length(y)) else y / denom * 100,
               stringsAsFactors = FALSE)
  }
  results <- rbind(
    results,
    addNorm("CpNormCp", cp, maxCp), addNorm("CeNormCp", ce, maxCp),
    addNorm("CpNormCe", cp, maxCe), addNorm("CeNormCe", ce, maxCe)
  )

  # A physiology event (R/physiologyEvents.R) repeats its time, before and
  # after the step: a point at the step reads after it, one before it reads
  # towards the value before it (seriesStepAt())
  equiSpace <- data.frame(
    Drug     = drug,
    Time     = xout,
    Ce       = seriesStepAt(brain$Time, ce, xout),
    Recovery = if (is.null(recovery)) 0 else
      seriesStepAt(alveolar$Time, recovery, xout),
    MEAC     = 0,
    stringsAsFactors = FALSE
  )

  list(
    drug                = drug,
    Drug                = drug,
    Color               = color,
    Concentration.Units = unitLabel,
    unitLabel           = unitLabel,
    typical             = unname(typical[["typical"]]),
    lowerTypical        = unname(typical[["lower"]]),
    upperTypical        = unname(typical[["upper"]]),
    MEAC                = 0,
    endCe               = endCe,
    isGas               = TRUE,
    results             = results,
    equiSpace           = equiSpace,
    max                 = data.frame(Drug = drug,
                                     Recovery = if (is.null(recovery)) 0 else max(recovery),
                                     Cp = maxCp, Ce = maxCe,
                                     stringsAsFactors = FALSE)
  )
}


# -----------------------------------------------------------------------------
# What an inhaled agent's panels are called
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2027-01-02, after Michael M. Todd asked how to see the
# brain's sevoflurane on a plot that was already drawing it: "'Sevoflurane %'
# isn't clear.  I looked at it and thought it was end-tidal.  I think it
# should say 'Sevoflurane %<cr>(VRG)'.  When I ask to show peripheral
# compartments, it says 'FG<cr>%' and 'MRG<cr>%'.  I think those should say
# 'Sevoflurane %<cr>(Fat)' and 'Sevoflurane %<cr>(Muscle)'.  I'm not sure how
# the Muscle Group became 'MRG'."  (MRG and FG were the words of his own
# request of 2026-10-19, quoted at the head of R/compartments.R; the
# Visualizer has said VRG, Muscle and Fat since it first drew a gas.)
#
# So an agent's strip is its name and unit on the first line and, on the
# second, the compartment the panel draws: the vessel-rich group with the
# default line types, which blank the "plasma" (end-tidal) line; the
# end-tidal gas with that line alone; both when both are drawn.  The legend
# and the hover use the same words, so one line has one name on the plot
# (until then "Brain", from 2026-12-09).
#
# Only the strip changes.  The facet value stays "<drug>\n(<unit>)" and
# "<drug> <compartment>\n(<unit>)", which the hover and the click find a
# panel's series through (compartmentPanelLabel() in R/compartments.R).
#
# "VRG and Brain" (Shafer, later the same day, having seen the panels on the
# pull request's preview: "change the label 'VRG' to 'VRG and Brain'"): the
# anesthesiologist asking the question asks about the brain, and the brain is
# in the vessel-rich group, so the line's name says both.  It is one name,
# GAS_SITE_NAMES, for the strip, the legend and the hover.
#
# [decision] for Dr Shafer, Claude's choices in carrying out the above:
#   * both lines drawn reads "(End-tidal," over "VRG and Brain)", each line of
#     the panel on a line of the strip: on one line it is 26 characters, which
#     at the default panel height is broken after "and" and takes every
#     strip's text down to the smallest size (stripTextSize() sizes all the
#     strips by the longest line);
#   * the legend says "VRG and Brain" where it said "Brain" until that day;
#     within a sentence, which is the hover and the legend's "Effect site
#     (gas: ...)" beside intravenous drugs, it is written "VRG and brain"
#     (gasSiteInSentence());
#   * with the cardiac output off normal the engine's state 3 is the brain and
#     heart alone, the rest of the vessel-rich group being a state of its own
#     (gasTissueShares()), and the line is then called "Brain", which is what
#     it is, in the strip, the legend and the hover;
#   * the MAC panel's strip ("MAC equivalents") is as it was;
#   * a normalized panel's strip is as it was.
# -----------------------------------------------------------------------------

#' The names of an inhaled agent's muscle and fat compartments
#'
#' The columns of a gas entry's \code{compartments}, the compartment panels'
#' names (\code{COMPARTMENT_PANELS}) and what their strips say.
#' @keywords internal
GAS_COMPARTMENTS <- c("Muscle", "Fat")

#' What an inhaled agent's two lines are called
#'
#' Its "Plasma" line is the end-tidal gas and its "Effect Site" line the
#' vessel-rich group (\code{gasDrugEntries()}), which holds the brain and is
#' named for both.
#' @keywords internal
GAS_SITE_NAMES <- c(Plasma = "End-tidal", `Effect Site` = "VRG and Brain")

#' What the vessel-rich group's line is called when the cardiac output has
#' split the group, and state 3 is the brain and heart alone
#' @keywords internal
GAS_SPLIT_EFFECT_SITE_NAME <- "Brain"

#' The name of a gas run's "effect site" line
#'
#' @param body the gas body the run was solved with
#' @returns "VRG and Brain", or "Brain" where the cardiac output has split
#'   the vessel-rich group (\code{gasTissueShares()})
#' @keywords internal
gasEffectSiteName <- function(body)
{
  if (!is.null(body) && !is.null(body$f_vrgRest)) GAS_SPLIT_EFFECT_SITE_NAME
  else GAS_SITE_NAMES[["Effect Site"]]
}

#' The name of the "effect site" line of the gas entries being drawn
#'
#' One run makes every gas entry, so they agree; the first that says is
#' taken.
#' @param drugs the entries handed to \code{simulationPlot()}
#' @returns "VRG and Brain" unless an entry says otherwise
#' @keywords internal
gasEffectSiteShown <- function(drugs)
{
  for (entry in drugs) {
    name <- if (is.list(entry)) entry[["effectSiteName", exact = TRUE]] else NULL
    if (is.character(name) && length(name) == 1 && !is.na(name) && nzchar(name)) return(name)
  }
  GAS_SITE_NAMES[["Effect Site"]]
}

#' The name of a gas run's "effect site" line as a sentence writes it
#'
#' The strip and the legend give the line its name, "VRG and Brain" or
#' "Brain"; the hover, and the legend's "Effect site (gas: ...)" beside
#' intravenous drugs, use it inside a phrase, where the brain is not
#' capitalized.
#' @param effectSite the line's name (\code{gasEffectSiteName()})
#' @returns "VRG and brain", "brain"
#' @keywords internal
gasSiteInSentence <- function(effectSite)
{
  sub("Brain", "brain", effectSite, fixed = TRUE)
}

#' An inhaled agent's name as a panel's strip gives it
#'
#' @param drug library names ("sevoflurane", "nitrousOxide")
#' @returns "Sevoflurane", "Nitrous oxide"
#' @keywords internal
gasPanelTitle <- function(drug)
{
  words <- tolower(gsub("([a-z])([A-Z])", "\\1 \\2", as.character(drug)))
  paste0(toupper(substr(words, 1, 1)), substring(words, 2))
}

#' The strip of an inhaled agent's own panel
#'
#' @param drug the agent
#' @param unit the panel's unit, per cent
#' @param sites the sites the panel draws, of "Plasma" and "Effect Site"
#' @param effectSite the name of the effect-site line
#'   (\code{gasEffectSiteName()})
#' @returns e.g. "Sevoflurane %\\n(VRG and Brain)"; with both lines drawn each
#'   has a line of the strip, "Sevoflurane %\\n(End-tidal,\\nVRG and Brain)";
#'   the agent and unit alone where neither line is drawn
#' @keywords internal
gasPanelStrip <- function(drug, unit, sites, effectSite = GAS_SITE_NAMES[["Effect Site"]])
{
  lines <- c(if ("Plasma" %in% sites) GAS_SITE_NAMES[["Plasma"]],
             if ("Effect Site" %in% sites) effectSite)
  paste0(gasPanelTitle(drug), " ", unit,
         if (length(lines)) paste0("\n(", paste(lines, collapse = ",\n"), ")"))
}

#' The strips of the inhaled agents' own panels, by facet value
#'
#' @param drug,wrap,unit the plot table's drugs, their facet values and units
#' @param results the series being drawn, after the line types have removed
#'   what they blank
#' @param effectSite the name of the effect-site line
#' @returns a character vector named by facet value, empty where no panel is
#'   an inhaled agent's
#' @keywords internal
gasPanelStrips <- function(drug, wrap, unit, results, effectSite = GAS_SITE_NAMES[["Effect Site"]])
{
  out <- character(0)
  drug <- as.character(drug)
  for (i in which(drug %in% potentAgents())) {
    sites <- unique(as.character(results$Site[results$Drug == drug[i]]))
    out[[as.character(wrap[i])]] <- gasPanelStrip(drug[i], unit[i], sites, effectSite)
  }
  out
}

#' The strip of an inhaled agent's muscle or fat panel
#'
#' @param drug the agent
#' @param unit the panel's unit, per cent
#' @param compartment "Muscle" or "Fat"
#' @returns e.g. "Sevoflurane %\\n(Muscle)"
#' @keywords internal
gasCompartmentStrip <- function(drug, unit, compartment)
{
  paste0(gasPanelTitle(drug), " ", unit, "\n(", compartment, ")")
}


#' Is this plotted series produced by the inhaled-gas engine?
#'
#' Covers the gases themselves plus the synthetic MAC series.  Used by
#' \code{simulationPlot()} to label their facets in % or MAC rather than
#' appending the "/ml" that an intravenous concentration carries.
#'
#' @param drug one or more series names
#' @returns logical vector
#' @export
isGasSeries <- function(drug)
{
  drug %in% c(gasDrugNames(), "MAC", GAS_BLOOD_GAS_SERIES, GAS_FLOW_SERIES)
}

# Is any part of a gas run away from 37 C (the run's body or an event's)?
gasRunCooledOrWarmed <- function(sim)
{
  bodies <- c(list(sim$body), if (!is.null(sim$bodySteps)) sim$bodySteps$body)
  any(vapply(bodies, function(b) !is.null(b$temperature) && abs(b$temperature - 37) > 1e-9, TRUE))
}
