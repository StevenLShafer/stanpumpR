# The dead space control (Steven L. Shafer, 2026-12-07, taking Claude's
# recommendation on Richard Epstein's review): a physiology event's field, 20
# to 70% of each breath, 30% by default, the excess alveolar dead space

deadSpaceTable <- function()
  data.frame(Drug = c("ventilation", "air", "oxygen", "sevoflurane"), Time = 0,
             Dose = c(6.2, 4, 2, 2), Units = c("L/min (FGC)", "L/min", "L/min", "%"))

deadSpaceRun <- function(d = NULL, at = 20, maximum = 60) {
  ev <- if (is.null(d)) NULL else
    physiologyEventsFrom(eventTableRows(at, "Physiology", physiologyEventEncode(c(deadSpace = d))))
  simulateGases(deadSpaceTable(), weight = 70, age = 40, height = 170, sex = "male",
                maximum = maximum, physiologyEvents = ev)
}

test_that("the dead space is a physiology event's field, checked and encoded", {
  expect_equal(physiologyEventNormal()[["deadSpace"]], GAS_DEAD_SPACE_FRACTION)
  expect_equal(physiologyEventEncode(c(deadSpace = 0.5)), "deadSpace=0.5")
  expect_equal(physiologyEventEncode(c(deadSpace = 0.3)), PHYSIOLOGY_EVENT_NORMAL_TEXT)
  expect_equal(physiologyEventDecode("deadSpace=0.5")[["deadSpace"]], 0.5)
  # an event made before the field existed reads as normal
  expect_equal(physiologyEventDecode("bicarbonate=26")[["deadSpace"]], GAS_DEAD_SPACE_FRACTION)
  expect_error(checkPhysiologyEvent(c(deadSpace = 0.1)), "Invalid dead space")
  expect_error(checkPhysiologyEvent(c(deadSpace = 0.8)), "Invalid dead space")
  expect_match(physiologyEventSummary(c(deadSpace = 0.45)), "Dead space 45%", fixed = TRUE)
  # the slider, in per cent, read as untrusted
  expect_equal(deadSpaceFromInput(50), 0.5)
  expect_equal(deadSpaceFromInput(95), GAS_DEAD_SPACE_MAX)
  expect_equal(deadSpaceFromInput("x"), GAS_DEAD_SPACE_FRACTION)
  expect_equal(deadSpaceFromInput(NULL), GAS_DEAD_SPACE_FRACTION)
})

test_that("the alveolar dead space's share of the end-tidal sample", {
  expect_equal(gasAlveolarDeadSpace(0.3), GAS_CO2_ALVEOLAR_DEAD_SPACE)
  # below 30% the anatomical dead space is less, and the dilution stays
  expect_equal(gasAlveolarDeadSpace(0.2), GAS_CO2_ALVEOLAR_DEAD_SPACE)
  # above, the perfused alveoli's share falls with the alveolar ventilation
  expect_equal(gasAlveolarDeadSpace(0.5), 1 - 0.9 * 0.5 / 0.7)
  expect_equal(gasAlveolarDeadSpace(0.7), 1 - 0.9 * 0.3 / 0.7)
})

test_that("more dead space raises the arterial carbon dioxide and widens the end-tidal gap", {
  normal <- deadSpaceRun()
  more <- deadSpaceRun(0.5)
  at <- function(sim, t) which.min(abs(sim$timeLine - t))
  cn <- gasCarbonDioxide(normal); cm <- gasCarbonDioxide(more)
  # nothing changes before the event
  expect_equal(cm$PaCO2[at(more, 19)], cn$PaCO2[at(normal, 19)], tolerance = 1e-6)
  # after it: the alveolar ventilation is 0.5/0.7 of normal, so the arterial
  # carbon dioxide settles near 40 x 0.7/0.5 = 56 mmHg, its rise under way at 60 min
  expect_gt(cm$PaCO2[at(more, 59)], 47)
  gapNormal <- cn$PaCO2[at(normal, 59)] - cn$PETCO2[at(normal, 59)]
  gapMore <- cm$PaCO2[at(more, 59)] - cm$PETCO2[at(more, 59)]
  expect_gt(gapMore, 3 * gapNormal)
  # the agent washes in more slowly
  sevo <- function(sim, t) { r <- sim$results; r <- r[r$Drug == "sevoflurane" & r$Site == "Alveolar", ]
    stats::approx(r$Time, r$Y, t, ties = "ordered")$y }
  expect_lt(sevo(more, 30), sevo(normal, 30))
  # and every row knows its dead space
  expect_equal(gasDeadSpaceRows(more)[at(more, 10)], 0.3)
  expect_equal(gasDeadSpaceRows(more)[at(more, 40)], 0.5)
})

test_that("an event back to 30% returns to the normal dead space", {
  ev <- physiologyEventsFrom(eventTableRows(c(10, 30), c("Physiology", "Physiology"),
                                            c(physiologyEventEncode(c(deadSpace = 0.6)),
                                              physiologyEventEncode(c(deadSpace = 0.3)))))
  sim <- simulateGases(deadSpaceTable(), weight = 70, age = 40, height = 170, sex = "male",
                       maximum = 90, physiologyEvents = ev)
  rows <- gasDeadSpaceRows(sim)
  expect_equal(rows[which.min(abs(sim$timeLine - 20))], 0.6)
  expect_equal(rows[which.min(abs(sim$timeLine - 60))], 0.3)
  co2 <- gasCarbonDioxide(sim)
  expect_lt(abs(co2$PaCO2[length(sim$timeLine)] - 40), 1.5)
})

test_that("the Visualizer and the workbook carry the dead space", {
  sim <- deadSpaceRun(0.45, at = 0)
  expect_equal(viewerPhysiology(body = sim$bodySteps$body[[1]])$deadSpace, 45)
  rows <- physiologyCovariateRows(NULL, deadSpace = 0.45)
  expect_equal(rows$Value[grepl("Dead space", rows$Covariate)], "45")
})

test_that("a dead space given for the run holds without events, and an event back to 30% is 30% (Devin on PR 1224)", {
  run <- simulateGases(deadSpaceTable(), weight = 70, age = 40, height = 170, sex = "male",
                       maximum = 30, deadSpace = 0.5)
  expect_true(all(abs(gasDeadSpaceRows(run) - 0.5) < 1e-12))
  ev <- physiologyEventsFrom(eventTableRows(c(0, 10), c("Physiology", "Physiology"),
                                            c(physiologyEventEncode(c(deadSpace = 0.5)),
                                              physiologyEventEncode(c(deadSpace = 0.3)))))
  back <- simulateGases(deadSpaceTable(), weight = 70, age = 40, height = 170, sex = "male",
                        maximum = 30, deadSpace = 0.5, physiologyEvents = ev)
  rows <- gasDeadSpaceRows(back)
  expect_equal(rows[which.min(abs(back$timeLine - 5))], 0.5)
  expect_equal(rows[which.min(abs(back$timeLine - 20))], 0.3)
})

test_that("the app applies a dead space applied at time 0 with no later event (Devin on PR 1224)", {
  inputs <- list(
    timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
    plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
    sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
    bayesPKVariability = 25, bayesResidualVariability = 5)
  dt <- data.frame(Drug = c("ventilation", "air", "oxygen", "sevoflurane"), Time = "0",
                   Dose = c("6.2", "4", "2", "2"), Units = c("L/min (FGC)", "L/min", "L/min", "%"),
                   stringsAsFactors = FALSE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    applyPhysiologyInputs(session, physiology_deadspace = 50)
    expect_equal(deadSpace(), 0.5)
    expect_equal(nrow(physiologyEvents()), 0)
    expect_true(all(abs(gasDeadSpaceRows(gasRunFull()) - 0.5) < 1e-12))
    # and a later return to 30% is 30% from then
    applyPhysiologyInputs(session, physiology_deadspace = 30, time = "20")
    rows <- gasDeadSpaceRows(gasRunFull())
    tl <- gasRunFull()$timeLine
    expect_equal(rows[which.min(abs(tl - 10))], 0.5)
    expect_equal(rows[which.min(abs(tl - 40))], 0.3)
  })
})

test_that("the run's dead space reaches what reads its body, in every ideal-circuit mode (CodeRabbit on PR 1224)", {
  run <- simulateGases(deadSpaceTable(), weight = 70, age = 40, height = 170, sex = "male",
                       maximum = 30, deadSpace = 0.5)
  expect_equal(gasDeadSpace(run$body), 0.5)
  expect_equal(viewerPhysiology(body = run$body)$deadSpace, 50)
  # the time until threshold washes out at the dead space the run had
  rows <- deadSpaceTable()
  w50 <- gasWashout(run, rows, weight = 70)
  lost <- run; lost$body$deadSpace <- NULL
  w30 <- gasWashout(lost, rows, weight = 70)
  # less of the ventilation reaches the alveoli, so the washout is slower
  expect_gt(gasRecoveryTime(w50, "sevoflurane", 0.5)[50], gasRecoveryTime(w30, "sevoflurane", 0.5)[50])
  # without volume conversion an event back to 30% is 30%
  ev <- physiologyEventsFrom(eventTableRows(c(0, 10), c("Physiology", "Physiology"),
                                            c(physiologyEventEncode(c(deadSpace = 0.5)),
                                              physiologyEventEncode(c(deadSpace = 0.3)))))
  asStated <- simulateGases(deadSpaceTable(), weight = 70, maximum = 30, deadSpace = 0.5,
                            volumeConversion = FALSE, physiologyEvents = ev)
  rows <- gasDeadSpaceRows(asStated)
  expect_equal(rows[which.min(abs(asStated$timeLine - 20))], 0.3)
})
