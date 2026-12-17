# Resuming the gas engine from a saved state (Steven L. Shafer, 2026-12-07,
# the first step of the real-time gas simulator).  A run stopped at one of its
# change points (a dose row or a physiology step) and resumed from its
# endState must be the uninterrupted run, row for row, in every state the
# engine carries: each gas, the circle's reservoir, the carbon dioxide
# stores and the venous oxygen pool.

resumeEvents <- function(...) {
  rows <- list(...)
  do.call(rbind, lapply(rows, function(r) {
    over <- r$set
    s <- if (length(over) == 0) physiologyEventNormal() else checkPhysiologyEvent(unlist(over))
    ev <- data.frame(Time = r$time)
    for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- s[[f]]
    ev
  }))
}

resumeDT <- data.frame(
  Drug = c("sevoflurane", "oxygen", "air", "ventilation", "sevoflurane", "oxygen", "air", "sevoflurane"),
  Time = c(0, 0, 0, 0, 20, 20, 20, 40),
  Dose = c(2.5, 2, 4, 6.2, 1.5, 0.5, 0.5, 0),
  Units = c("%", "L/min", "L/min", "L/min (FGC)", "%", "L/min", "L/min", "%"))

# The rows of the uninterrupted run from time `from` on, the first of them
# the state after any physiology step there (the last row at that time)
fromRow <- function(sim, from) {
  i <- which(abs(sim$timeLine - from) < 1e-9)
  expect_true(length(i) >= 1)
  max(i):length(sim$timeLine)
}

expectSameRun <- function(whole, resumed, from) {
  rows <- fromRow(whole, from)
  expect_equal(resumed$timeLine, whole$timeLine[rows], tolerance = 1e-12)
  for (g in names(whole$state))
    expect_equal(resumed$state[[g]], whole$state[[g]][rows, , drop = FALSE],
                 tolerance = 1e-12, info = g)
  expect_equal(unname(resumed$carbonDioxide), unname(whole$carbonDioxide[rows, , drop = FALSE]),
               tolerance = 1e-12)
  expect_equal(resumed$venousOxygen, whole$venousOxygen[rows], tolerance = 1e-12)
  for (g in names(whole$reservoir))
    expect_equal(resumed$reservoir[[g]], whole$reservoir[[g]][rows], tolerance = 1e-12, info = g)
  # the first row too: the saved sample's own readings, not the next
  # interval's (Devin's and CodeRabbit's reviews of PR 1206)
  expect_equal(resumed$ventilation, whole$ventilation[rows], tolerance = 1e-12)
  expect_equal(resumed$rebreathed, whole$rebreathed[rows], tolerance = 1e-12)
  for (g in names(whole$freshEntry))
    expect_equal(resumed$freshEntry[[g]], whole$freshEntry[[g]][rows], tolerance = 1e-12, info = g)
  expect_equal(resumed$results$Y[resumed$results$Drug == "MAC"],
               whole$results$Y[whole$results$Drug == "MAC"][rows], tolerance = 1e-12)
}

test_that("a run stopped at a change of setting and resumed is the uninterrupted run", {
  whole <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 60, step = 0.1)
  first <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 20, step = 0.1)
  expect_s3_class(first$endState, "gasEngineState")
  expect_equal(first$endState$time, 20)
  resumed <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 60, step = 0.1,
                           start = first$endState)
  expectSameRun(whole, resumed, 20)
  # and again from the resumed run's own change point, twice resumed
  second <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 40, step = 0.1,
                          start = first$endState)
  third <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 60, step = 0.1,
                         start = second$endState)
  expectSameRun(whole, third, 40)
})

test_that("a run stopped at a physiology step and resumed is the uninterrupted run", {
  ev <- resumeEvents(list(time = 10, set = list(temperature = 33)),
                     list(time = 30, set = list(cardiac = 0.5, haemoglobin = 9)),
                     list(time = 50, set = list(endobronchial = 1)))
  run <- function(maximum, start = NULL)
    simulateGases(resumeDT, weight = 70, age = 40, maximum = maximum, step = 0.1,
                  physiologyEvents = ev, start = start)
  whole <- run(60)
  # at a cooling, where the step's time appears twice in the record
  a <- run(10)
  expect_equal(a$endState$bodyIndex, 2L)
  expectSameRun(whole, run(60, a$endState), 10)
  # at a change of output and hemoglobin, between two changes of setting
  b <- run(30, a$endState)
  expectSameRun(whole, run(60, b$endState), 30)
  # at a dose row inside the cooled stretch
  c <- run(20)
  expectSameRun(whole, run(60, c$endState), 20)
})

test_that("a run stopped inside an interval resumes from its state, close to the uninterrupted run", {
  # Resuming at a time that is not a change point splits an interval, so the
  # sub-steps differ: the coupling's step error, not an exact match
  whole <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 60, step = 0.1)
  first <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 27, step = 0.1)
  resumed <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 60, step = 0.1,
                           start = first$endState)
  at <- function(sim, t) stats::approx(sim$timeLine, sim$state$sevoflurane[, 3], t, ties = "ordered")$y
  expect_equal(at(resumed, c(30, 45, 60)), at(whole, c(30, 45, 60)), tolerance = 1e-3)
})

test_that("a run of no length is its starting sample, as before resuming existed", {
  # The hypoxia stop at time 0 runs the gases to 0 (simulationMaximum())
  sim <- simulateGases(resumeDT, maximum = 0)
  expect_equal(sim$timeLine, 0)
  expect_s3_class(sim$endState, "gasEngineState")
})

test_that("a resumed run at altitude reads the first inspired oxygen as the uninterrupted run", {
  low <- data.frame(Drug = c("oxygen", "air", "ventilation", "oxygen"), Time = c(0, 0, 0, 20),
                    Dose = c(0.5, 0.5, 6.2, 0.6), Units = c("L/min", "L/min", "L/min (FGC)", "L/min"))
  run <- function(maximum, start = NULL)
    simulateGases(low, maximum = maximum, altitude = 3000, step = 0.5, start = start)
  whole <- run(40)
  resumed <- run(40, run(20)$endState)
  rows <- fromRow(whole, 20)
  expect_equal(gasInspiredOn(resumed, "oxygen", "dry")[1], gasInspiredOn(whole, "oxygen", "dry")[rows][1],
               tolerance = 1e-12)
})

test_that("a start that does not belong to the run is refused", {
  first <- simulateGases(resumeDT, weight = 70, age = 40, maximum = 20, step = 0.1)
  expect_error(simulateGases(resumeDT, maximum = 60, start = list(time = 20)), "endState")
  expect_error(simulateGases(resumeDT, maximum = 20, start = first$endState), "before maximum")
  expect_error(simulateGases(resumeDT, maximum = 60, start = first$endState,
                             physiologyEvents = resumeEvents(list(time = 10, set = list(cardiac = 0.5)))),
               "physiology events")
  # A state saved before a change of cardiac output split the vessel-rich
  # group has fewer states than the run it would resume
  split <- resumeEvents(list(time = 10, set = list(cardiac = 0.5)))
  normalEvents <- resumeEvents(list(time = 10, set = list(temperature = 36)))
  saved <- simulateGases(resumeDT, maximum = 20, step = 0.1, physiologyEvents = normalEvents)$endState
  expect_error(simulateGases(resumeDT, maximum = 60, step = 0.1, physiologyEvents = split,
                             start = saved), "different run")
  # GasMan's mode carries no carbon dioxide state
  expect_error(simulateGases(resumeDT, maximum = 60, start = first$endState,
                             volumeConversion = FALSE), "different run")
  expect_error(simulateGases(resumeDT, maximum = 60, step = 0), "step")
})
