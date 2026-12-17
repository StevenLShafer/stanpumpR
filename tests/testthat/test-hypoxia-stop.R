# Unsustainable hypoxia (Steven L. Shafer, 2026-12-01): "Let's stop the
# simulation at SpO2 = 50 ... it simply stops", "everything stops at that
# time.  It makes the point that stanpumpR is not intended to simulate death."

hypoxiaInputs <- list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
  plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "solid",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
  sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
  bayesPKVariability = 25, bayesResidualVariability = 5
)
hypoxiaStart <- function(session, dt) {
  do.call(session$setInputs, hypoxiaInputs)
  session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
  session$flushReact()
}
# Air set to 0.01 L/min: the dose table's rules set the air when the fresh gas
# brings less oxygen than is consumed, unless the user set an air flow above
# 0 (ensureGasAir())
hypoxiaTable <- function(oxygen)
  data.frame(Drug = c("propofol", "oxygen", "air", "ventilation"), Time = "0",
             Dose = c("200", oxygen, "0.01", "4.5"), Units = c("mg", "L/min", "L/min", "L/min"),
             stringsAsFactors = FALSE)

test_that("the stop is the first time the saturation reaches 50%", {
  patient <- list(weight = 70, age = 40, height = 170, sex = "male")
  run <- function(oxygen, ...) do.call(simulateGases, c(
    list(data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(oxygen, 4.5))),
    patient, list(maximum = 60, ...)))
  expect_null(gasHypoxiaStop(NULL))
  # Enough oxygen: never
  expect_null(gasHypoxiaStop(run(2)))
  # 0.1 L/min of oxygen is less than the patient consumes
  low <- run(0.1)
  stop <- gasHypoxiaStop(low)
  expect_gt(stop, 1)
  expect_lt(stop, 30)
  arterial <- gasArterialOxygen(low)
  expect_equal(stats::approx(arterial$Time, arterial$SaO2, stop, ties = "ordered")$y,
               GAS_HYPOXIA_STOP_SATURATION, tolerance = 1e-6)
  expect_true(all(arterial$SaO2[arterial$Time < stop] > GAS_HYPOXIA_STOP_SATURATION))
  # A run that starts there stops at 0: air at 7000 m
  high <- do.call(simulateGases, c(
    list(data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = c(4.5, 4.5))),
    patient, list(maximum = 60, altitude = 7000)))
  expect_equal(gasHypoxiaStop(high), 0)
  # ... but one that rises above it at once is not stopped: the lungs start
  # on room air whatever is set, so oxygen from time 0 at 7000 m starts at
  # 26% and is above 50% within seconds (Devin's review of PR 1126)
  oxygenHigh <- do.call(simulateGases, c(
    list(data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(4.5, 4.5))),
    patient, list(maximum = 60, altitude = 7000)))
  expect_lt(gasArterialOxygen(oxygenHigh)$SaO2[1], GAS_HYPOXIA_STOP_SATURATION)
  expect_null(gasHypoxiaStop(oxygenHigh))
  # GasMan's mode has no arterial oxygen to stop on ... or never reaches it
  expect_null(gasHypoxiaStop(run(2, volumeConversion = FALSE)))
  expect_match(hypoxiaStopMessage("12 minutes"), "unsustainable hypoxia", fixed = TRUE)
  expect_match(hypoxiaStopMessage(), "from the start", fixed = TRUE)
  # ... and why the run ends there (Shafer, 2026-12-07, on Richard Epstein's
  # review: "I don't know the physiology when respiration stops")
  expect_match(hypoxiaStopMessage(), "respiration fails", fixed = TRUE)
})

test_that("everything stops at that time: the gases and the intravenous drugs", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    hypoxiaStart(session, hypoxiaTable("2"))
    expect_null(hypoxiaStop())
    expect_null(hypoxiaNotice())
    expect_equal(simulationMaximum(), plotMaximum())
    expect_equal(max(drugs()$propofol$results$Time), plotMaximum())

    hypoxiaStart(session, hypoxiaTable("0.1"))
    stop <- hypoxiaStop()
    expect_gt(stop, 1)
    expect_lt(stop, 30)
    expect_equal(simulationMaximum(), stop)
    expect_match(hypoxiaNotice(), "unsustainable hypoxia", fixed = TRUE)
    # The axis keeps the plot's length; nothing is simulated past the stop
    expect_gt(plotMaximum(), stop)
    expect_equal(max(drugs()$propofol$results$Time), stop)
    g <- gases()
    expect_equal(max(g$oxygen$results$Time), stop)
    shown <- simulationPlotRetval()$plotResults
    expect_lte(max(shown$Time), stop + 1e-9)
    # and the saturation never goes below 50 in what is shown
    expect_gte(min(g$oxygen$arterialOxygen$SaO2), GAS_HYPOXIA_STOP_SATURATION - 1e-6)

    # The derived panels end there too: the MEAC panel repeated the opioid's
    # last value to the end of the axis (Devin's review of PR 1126)
    withOpioid <- rbind(hypoxiaTable("0.1"),
                        data.frame(Drug = "fentanyl", Time = "0", Dose = "100", Units = "mcg",
                                   stringsAsFactors = FALSE))
    hypoxiaStart(session, withOpioid)
    session$setInputs(addedPlots = PLOT_ID_MEAC)
    stop <- hypoxiaStop()
    shown <- simulationPlotRetval()$plotResults
    expect_true(any(grepl("MEAC", shown$Wrap)))
    expect_lte(max(shown$Time), stop + 1e-9)
    session$setInputs(addedPlots = character(0))

    # Turning the oxygen up lets it proceed
    hypoxiaStart(session, hypoxiaTable("2"))
    expect_null(hypoxiaStop())
    expect_equal(max(drugs()$propofol$results$Time), plotMaximum())
  })
})

test_that("a run stopped at the start says so in the plot area, in the plot's time", {
  # Until 2026-12-04 a large shunt with little haemoglobin stopped the run at
  # 0: its venous pool was empty from the start, and an emptied pool read an
  # arterial saturation of 0.  Since then (Shafer, 2026-12-04) the arterial
  # reading is the end-capillary blood with the shunted half at the empty
  # pool's 0, about 50% on air, so that run stops within the first minute
  # and the empty pool is said as a warning of its own.  A stop at 0, which
  # the rules and a shunt of at most 50% no longer reach at sea level, is
  # taken from a mocked gasHypoxiaStop().
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    dt <- data.frame(Drug = c("propofol", "air", "ventilation"), Time = "0",
                     Dose = c("200", "4.5", "4.5"), Units = c("mg", "L/min", "L/min"),
                     stringsAsFactors = FALSE)
    hypoxiaStart(session, dt)
    applyPhysiologyInputs(session, endobronchialIntubation = TRUE, physiology_shunt = 50,
                          physiology_haemoglobin = 6)
    expect_gt(hypoxiaStop(), 0)
    expect_lt(hypoxiaStop(), 2)
    expect_match(oxygenDeliveryNotice(), "below consumption from the start", fixed = TRUE)
    # At sea level with too little oxygen, in clock time: a clock time
    applyPhysiologyInputs(session, endobronchialIntubation = FALSE, physiology_shunt = 10,
                          physiology_haemoglobin = 15)
    hypoxiaStart(session, hypoxiaTable("0.1"))
    expect_null(hypoxiaNothingShown())
    expect_null(exportProblem())
    expect_match(hypoxiaNotice(), "minutes", fixed = TRUE)
  })
  local_mocked_bindings(gasHypoxiaStop = function(sim, ...) if (is.null(sim)) NULL else 0)
  shiny::testServer(app_server, {
    dt <- data.frame(Drug = c("propofol", "air", "ventilation"), Time = "0",
                     Dose = c("200", "4.5", "4.5"), Units = c("mg", "L/min", "L/min"),
                     stringsAsFactors = FALSE)
    hypoxiaStart(session, dt)
    expect_equal(hypoxiaStop(), 0)
    expect_match(plotMessage(), "unsustainable hypoxia", fixed = TRUE)
    expect_match(plotMessage(), "from the start", fixed = TRUE)
    # ... and there is no plot to export (Devin on PR 1142)
    expect_match(exportProblem(), "unsustainable hypoxia", fixed = TRUE)
  })
})

# Steven L. Shafer, 2026-12-01: "Yes to adding oxygen when at altitude"; and
# the rules follow a change of weight (Devin and CodeRabbit on PR 1142)
test_that("the starting rules are applied again when the altitude or the weight changes", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    dt <- data.frame(Drug = c("propofol", "ventilation"), Time = "0", Dose = c("200", "4.5"),
                     Units = c("mg", "L/min"), stringsAsFactors = FALSE)
    hypoxiaStart(session, dt)
    expect_false("oxygen" %in% doseTable()$Drug)
    expect_equal(doseTable()$Dose[doseTable()$Drug == "air"], "4.5")
    applyPhysiologyInputs(session, physiology_altitude = 5000)
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "oxygen"], "1.4")
    expect_null(hypoxiaStop())
    # a heavier patient: the earliest ventilation is raised to the new floor
    session$setInputs(weight = 120)
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "ventilation"],
                 as.character(minimumGasVentilation(120, body = getGasBody(
                   120, height = 170, age = 40, sex = "male", adjustToFFM = TRUE))))
  })
})

# Devin's review of PR 1214: a blank field must not commit a floor reckoned
# on the weight alone, which the rules, only raising a rate, would leave after
# the field is filled again
test_that("a blank height does not raise the ventilation the patient's body sets", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    do.call(session$setInputs, utils::modifyList(hypoxiaInputs, list(weight = 150, age = 35)))
    body <- getGasBody(150, height = 170, age = 35, sex = "male", adjustToFFM = TRUE)
    floorBody <- minimumGasVentilation(150, compensated = TRUE, body = body)
    floorWeight <- minimumGasVentilation(150, compensated = TRUE)
    expect_lt(floorBody, floorWeight)
    rate <- as.character(round((floorBody + floorWeight) / 2, 1))
    dt <- data.frame(Drug = c("propofol", "oxygen", "ventilation"), Time = "0",
                     Dose = c("200", "6", rate), Units = c("mg", "L/min", "L/min (FGC)"),
                     stringsAsFactors = FALSE)
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "ventilation"], rate)
    # ... nor a grid edit (CodeRabbit's follow-up on PR 1214): the draft keeps
    # the rate, and keeps it once Height is filled again
    edited <- dt
    edited$Dose[edited$Drug == "propofol"] <- "150"
    session$setInputs(doseGrid = doseGridInputValue(
      lapply(seq_len(nrow(edited)), function(i) as.list(unname(unlist(edited[i, ])))),
      "minutes/relative", seq = 2))
    session$flushReact()
    expect_equal(doseTableDraft()$Dose[doseTableDraft()$Drug == "propofol"], "150")
    expect_equal(doseTableDraft()$Dose[doseTableDraft()$Drug == "ventilation"], rate)
    session$setInputs(height = NA)
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "ventilation"], rate)
    # ... nor a table written while it is blank (CodeRabbit on PR 1214: every
    # path that writes the table)
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "ventilation"], rate)
    session$setInputs(height = 170)
    session$flushReact()
    expect_equal(doseTable()$Dose[doseTable()$Drug == "ventilation"], rate)
    expect_equal(doseTableDraft()$Dose[doseTableDraft()$Drug == "ventilation"], rate)
  })
})

# Devin's review of PR 1167: in clock time the Procedure start decides which
# rows come before the ventilation's, so the rules are applied again when it
# moves (once it has stopped changing)
test_that("moving the Procedure start cannot make the starting rules add air", {
  # This test was built when moving the start RE-POINTED a clock dose: at a
  # start of 00:00, "23:59" read as 1439 minutes and "00:01" as 1, so the two
  # rows swapped and the oxygen began after the ventilation, which is what
  # makes ensureGasAir() add air.  Everything in stanpumpR is elapsed time
  # from 0 (Shafer, 2026-12-14), so a change of start rewrites each clock
  # string to keep its elapsed time and the rows cannot swap -- the oxygen is
  # still 2 minutes before the ventilation, and no air is added.  That is
  # round-2 R2-02 ("mixing a clock dose and an offset dose makes moving the
  # start swap their order") retired by construction, in the place where its
  # consequence would have been felt.
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    do.call(session$setInputs, utils::modifyList(hypoxiaInputs,
                                                 list(timeMode = "clock", referenceTime = "23:58")))
    dt <- data.frame(Drug = c("oxygen", "ventilation"), Time = c("23:59", "00:01"), Dose = c("2", "4.5"),
                     Units = "L/min", stringsAsFactors = FALSE)
    session$env$setDoseTable(dt, timeFormat("minutes", "clock"))
    session$flushReact()
    session$elapse(1100)
    expect_false("air" %in% doseTable()$Drug)
    before <- displayTimeToMinutes(doseTable()$Time, "23:58", "minutes")
    # the start typed on its way to 00:00, unreadable values among them
    for (typed in c("", "0", "00", "00:", "00:0", "00:00")) session$setInputs(referenceTime = typed)
    session$flushReact()
    session$elapse(1100)
    expect_false("air" %in% doseTable()$Drug)
    # every row's elapsed time is what it was, so the oxygen still starts first
    expect_equal(displayTimeToMinutes(doseTable()$Time, "00:00", "minutes"), before)
    expect_equal(as.character(doseTable()$Time), c("00:01", "00:03"))
  })
})

# Steven L. Shafer, 2026-12-04: "say 'oxygen delivery below consumption' as a
# warning of its own rather than as arterial desaturation"
test_that("oxygen delivery below consumption is a warning of its own above the plot, and stops nothing", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    dt <- data.frame(Drug = c("propofol", "oxygen", "ventilation"), Time = "0",
                     Dose = c("200", "6", "6.2"), Units = c("mg", "L/min", "L/min (FGC)"),
                     stringsAsFactors = FALSE)
    hypoxiaStart(session, dt)
    expect_null(oxygenDeliveryNotice())
    # A tenth of the cardiac output: the blood pumped carries less oxygen
    # than the tissues consume from 10 minutes, and the venous pool empties
    # within minutes
    applyPhysiologyInputs(session, physiology_cardiac = log10(0.1), time = "10")
    notice <- oxygenDeliveryNotice()
    expect_match(notice, "^Oxygen delivery is below consumption from [0-9.]+ minutes: ")
    expect_match(notice, "the venous blood's oxygen is exhausted.", fixed = TRUE)
    # It stops nothing: on oxygen the arterial blood stays saturated
    expect_null(hypoxiaStop())
    expect_equal(max(drugs()$propofol$results$Time), plotMaximum())
    html <- as.character(output$hypoxiaNotice$html)
    expect_match(html, "alert-warning", fixed = TRUE)
    expect_match(html, "below consumption", fixed = TRUE)
    expect_false(grepl("alert-danger", html, fixed = TRUE))
  })
})
