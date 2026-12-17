# Suggest a schedule (R/tdm-schedule.R, R/tdm-schedule-server.R): the
# findings of Devin's and CodeRabbit's reviews of PR 1267 (2026-12-12), each
# reproduced before it was fixed.  Every block fails on e3fb11f, the commit
# reviewed.

local_mocked_bindings(outputComments = function(...) {})

day <- MINS_PER_DAY
hour <- MINS_PER_HOUR
noEvents <- data.frame(Time = numeric(0), Event = character(0))

scheduleDrugs <- function(DT) {
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 60, weight = 70, height = 170,
                sex = "male")
}
rows <- function(drug, time, dose, units)
  data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
band <- function(metric, value, lower, upper, after = NA_real_)
  list(metric = metric, value = value, lower = lower, upper = upper, after = after)
refused <- function(expr, pattern) expect_error(expr, pattern, class = "tdmScheduleRefused")

# vancomycin, a schedule from 12 hours, its level read then
vancomycin <- function(given, ...) {
  args <- utils::modifyList(list(drug = "vancomycin", drugs = scheduleDrugs(given), DT = given,
                                 ET = noEvents, start = 12 * hour, units = "mg bid",
                                 change = "day", maintenance = 36 * hour,
                                 target = band("trough", 15, 10, 20), reachBy = 2 * day,
                                 holdTo = 4 * day, notBefore = 12 * hour), list(...))
  do.call(tdmSchedule, args)
}

test_that("a schedule from the last level changes no dose given then", {
  # The level at 12 hours was read after the bolus given then, which the
  # update fitted: the schedule's own first dose, a repeat of the schedule
  # running from 0, or a bolus row, would each change it
  running <- rows("vancomycin", 0, 1000, "mg bid")
  refused(vancomycin(running), "would change\\s+the dose given then")
  refused(vancomycin(running, units = "mg/hr"), "would change\\s+the dose given then")
  bolus <- rows("vancomycin", c(0, 12 * hour), 1000, "mg")
  refused(vancomycin(bolus, units = "mg/hr"), "would change\\s+the dose given then")
  # A rate may change at the level's time when no dose was given then, and a
  # schedule of doses may start after the level
  single <- rows("vancomycin", 0, 1000, "mg")
  expect_equal(vancomycin(single, units = "mg/hr")$rows$Time[1], 12 * hour)
  expect_equal(vancomycin(running, start = day, maintenance = 2 * day)$rows$Time[1], day)

  # The dialog's default start is a dose after the level: the running
  # schedule's next, or, with a dose at the level and none running, the
  # next whole hour
  defaults <- function(given, level)
    tdmScheduleDefaults("vancomycin", scheduleDrugs(given)$vancomycin, given, level,
                        getDrugDefaultsGlobal(), 4 * day)
  expect_equal(defaults(running, 12 * hour)$start, day)
  expect_equal(defaults(bolus, 12 * hour)$start, 13 * hour)
  expect_equal(defaults(single, 12 * hour)$start, 12 * hour)

  # A start just after the level still replaces a repeat within the repeat
  # cut's tolerance before it (SCHEDULE_TIME_TOLERANCE), here the one at 12
  # hours, which the level was read after (CodeRabbit)
  refused(vancomycin(running, units = "mg/hr", notBefore = 12 * hour + 0.0002,
                     start = 12 * hour + 0.0004),
          "would change\\s+the dose given then")
})

test_that("the dialog's default window fits before the year's end", {
  # A weekly schedule from day 350 was to be reached by day 371 and held to
  # day 365 (CodeRabbit)
  given <- rows("amiodarone", 0, 400, "mg/day PO")
  d <- tdmScheduleDefaults("amiodarone", scheduleDrugs(given)$amiodarone, given, 350 * day,
                           getDrugDefaultsGlobal(), BAYES_MAX_TIME)
  expect_equal(d$start, 350 * day)
  expect_lt(d$reachBy, d$holdTo)
  expect_lte(d$maintenance, d$holdTo)
})

test_that("a trough just before a dose past the hold-to time is read", {
  # Held to half a minute before the dose at 60 hours, its trough at 59 h 59
  # min is the window's only trough; with no steady state judged (the stop),
  # the doses ended at the hold-to time and it was never read (CodeRabbit)
  given <- rows("vancomycin", 0, 1000, "mg bid")
  holdTo <- 60 * hour - 0.5
  s <- vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA,
                  reachBy = 60 * hour - 1.5, holdTo = holdTo, stopTime = holdTo)
  expect_equal(s$metric$Time[nrow(s$metric)], 60 * hour - TDM_SCHEDULE_TROUGH_OFFSET)
})

test_that("the next level of an average target is what a draw then would read", {
  # The average's reading stands at the interval's middle and is the
  # interval's mean, which no draw reads (CodeRabbit)
  given <- rows("vancomycin", 0, 1000, "mg bid")
  s <- vancomycin(given, start = day, maintenance = 3 * day, notBefore = NA,
                  target = band("average", 15, 10, 20))
  n <- tdmScheduleNextLevel(s, "mg bid", day, "average", MINS_PER_DAY)
  drawn <- stats::approx(s$curve$Time, s$curve$Concentration, n$time, ties = "ordered")$y
  expect_equal(n$value, drawn)
  expect_gt(abs(n$value - s$metric$Value[match(n$time, s$metric$Time)]), 1e-3)
})

test_that("a level read after each dose is read within the dose's interval", {
  given <- rows("vancomycin", 0, 1000, "mg bid")
  refused(vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA,
                     target = band("after", 15, 10, 20, after = 13 * hour)),
          "longer than\\s+mg bid's interval of 12 hours")
  # One interval is the trough, read a minute before the next dose
  s <- vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA,
                  target = band("after", 15, 10, 20, after = 12 * hour))
  expect_equal(s$metric$Time[1], day + 12 * hour - TDM_SCHEDULE_TROUGH_OFFSET)
})

test_that("nothing is judged past the simulation's stop for unsustainable hypoxia", {
  given <- rows("vancomycin", 0, 1000, "mg bid")
  refused(vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA,
                     stopTime = 3 * day),
          "unsustainable hypoxia")
  free <- vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA)
  expect_gt(free$steadyTime, 5 * day)
  s <- vancomycin(given, start = day, maintenance = 2 * day, notBefore = NA, stopTime = 5 * day)
  expect_lte(s$steadyTime, 5 * day)
  expect_lte(max(s$curve$Time), 5 * day + 1)
})

test_that("a curve target of repeated doses is read at each dose's peak", {
  given <- rows("vancomycin", 0, 1000, "mg bid")
  # Held to an hour before a dose, so that no regular reading is at a dose
  holdTo <- 7 * day - hour
  s <- vancomycin(given, start = 0, maintenance = 2 * day, notBefore = NA, reachBy = day,
                  holdTo = holdTo, target = band("curve", 20, 10, 30))
  # The curve's readings, every 41.75 minutes, miss every bolus but the
  # first; the highest is the highest the engine draws
  window <- s$curve$Time >= 0 & s$curve$Time <= holdTo
  expect_equal(s$highest, max(s$curve$Concentration[window]), tolerance = 1e-9)
  # A bolus peaks at the dose, an oral dose after it
  drugs <- scheduleDrugs(rows(c("vancomycin", "amoxicillin"), 0, 1, c("mg bid", "mg PO bid")))
  expect_equal(tdmSchedulePeakDelay("vancomycin", "mg bid", drugs, noEvents, 12 * hour), 0)
  expect_gt(tdmSchedulePeakDelay("amoxicillin", "mg PO bid", drugs, noEvents, 12 * hour), 30)
})

test_that("the rounding's search never lists more doses than it may visit", {
  # A step tiny against the doses, with an objective a constant above its
  # quadratic bound, puts 2e12 values in reach of the first place searched
  # The fit stopped 3e8 steps short of the objective's optimum (1000, 800),
  # which the first pass's single steps walked toward one at a time
  local_mocked_bindings(TDM_SCHEDULE_ROUND_NODES = 2000L)
  M <- diag(2) / 1000
  objective <- function(D) colSums((M %*% as.matrix(D) - c(1, 0.8))^2) + 1
  step <- 1e-9
  took <- system.time(
    out <- tdmScheduleRoundClosest(c(1000.3, 799.7), step, NA_real_, objective,
                                   list(M = M, y = c(1, 0.8)))
  )[["elapsed"]]
  expect_lt(took, 10)
  expect_false(isTRUE(attr(out, "proven")))
  # Never worse than the doses rounded as they are
  expect_lte(objective(as.numeric(out)), objective(round(c(1000.3, 799.7) / step) * step))
})

# The dialog, driven in a session of the app
dialogInputs <- function(unit, mode = "relative", maximum = 10080)
  list(timeUnits = unit, timeMode = mode, referenceTime = "08:00", maximum = as.character(maximum),
       plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
       weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 60, ageUnit = "1",
       sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range",
       logY = FALSE)
dialogTable <- function(drug, time, dose, units) {
  dt <- doseTableInit
  dt[1, ] <- list(drug, time, dose, units)
  dt[2:6, ] <- list("", "", "", "")
  dt
}

test_that("the dialog refuses an entry it cannot read, rather than ignore it", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  expect_identical(tdmScheduleUnreadable(list(Target = "15", `Largest dose` = "")), NULL)
  expect_identical(tdmScheduleUnreadable(list(Target = "15", `Largest dose` = "1,600")),
                   "Largest dose")
  shiny::testServer(app_server, {
    do.call(session$setInputs, dialogInputs("days"))
    setDoseTable(dialogTable("vancomycin", "0", "1000", "mg bid"), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "vancomycin")
    session$setInputs(tdmScheduleStart = "0.5", tdmScheduleUnits = "mg bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "1",
                      tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "1.5", tdmScheduleHoldTo = "4",
                      tdmScheduleStep = "250", tdmScheduleMax = "1,600")
    session$setInputs(tdmScheduleSuggest = 1)
    expect_null(output$tdmScheduleResult)
    session$setInputs(tdmScheduleMax = "1600")
    session$setInputs(tdmScheduleSuggest = 2)
    expect_false(is.null(output$tdmScheduleResult))
  })
})

test_that("the dialog schedules no drug the dose table holds only in a combination product", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, dialogInputs("days"))
    setDoseTable(dialogTable("Augmentin", "0", "875", "mg PO bid"), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "amoxicillin")
    session$setInputs(tdmScheduleStart = "0.5", tdmScheduleUnits = "mg PO bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "1",
                      tdmScheduleMetric = "curve", tdmScheduleAfter = "",
                      tdmScheduleTarget = "5", tdmScheduleLower = "", tdmScheduleUpper = "",
                      tdmScheduleReachBy = "1.5", tdmScheduleHoldTo = "4",
                      tdmScheduleStep = "", tdmScheduleMax = "")
    session$setInputs(tdmScheduleSuggest = 1)
    # Augmentin's row would stay, and bring its amoxicillin back
    expect_null(output$tdmScheduleResult)
  })
})

test_that("in hours the dialog holds the schedule to the plot's day", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, dialogInputs("hours", maximum = 1440))
    setDoseTable(dialogTable("vancomycin", "0", "1000", "mg bid"), timeFormat("hours", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "vancomycin")
    expect_match(as.character(output$tdmScheduleForm$html), "the plot ends at 24 hours")
    session$setInputs(tdmScheduleStart = "12", tdmScheduleUnits = "mg bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "24",
                      tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "36", tdmScheduleHoldTo = "96",
                      tdmScheduleStep = "250", tdmScheduleMax = "")
    session$setInputs(tdmScheduleSuggest = 1)
    # A row at 24 hours or after would be written and never simulated
    expect_null(output$tdmScheduleResult)
  })
})

test_that("Apply writes nothing for a patient the update no longer fits as suggested", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, dialogInputs("days"))
    setDoseTable(dialogTable("vancomycin", "0", "1000", "mg bid"), timeFormat("days", "relative"))
    session$flushReact()
    level <- function(value, seq) {
      session$setInputs(bayesTable = list(rows = list(list("vancomycin", "0.4", value),
                                                      list("", "", "")),
                                          tag = "days/relative", seq = seq))
      session$elapse(2000)
    }
    level("12", 1)
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "vancomycin")
    session$setInputs(tdmScheduleStart = "0.5", tdmScheduleUnits = "mg bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "1",
                      tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "1.5", tdmScheduleHoldTo = "4",
                      tdmScheduleStep = "250", tdmScheduleMax = "")
    session$setInputs(tdmScheduleSuggest = 1)
    expect_false(is.null(output$tdmScheduleResult))
    # The level changes behind the dialog: the schedule was for another fit
    before <- doseTable()
    level("20", 2)
    session$setInputs(tdmScheduleApply = 1)
    expect_identical(doseTable(), before)
    expect_null(output$tdmScheduleResult)
  })
})

test_that("the dialog counts the rows Apply deletes, a row the simulation skips included", {
  # A row with a drug and a time but no dose is in the committed table, not
  # in the simulation's, and Apply deletes it (CodeRabbit)
  dt <- data.frame(Drug = c("vancomycin", "vancomycin", "vancomycin", ""),
                   Time = c("0", "1", "2", ""), Dose = c("1000", "", "750", ""),
                   Units = c("mg bid", "", "mg bid", ""), stringsAsFactors = FALSE)
  format <- timeFormat("days", "relative")
  expect_equal(sum(tdmScheduleReplaced(dt, "vancomycin", day, format, REFERENCE_TIME_NONE)), 2)
  out <- tdmScheduleWrite(dt, "vancomycin", day, rows("vancomycin", day, 500, "mg bid"), format,
                          REFERENCE_TIME_NONE)
  expect_equal(out$Time[nzchar(out$Drug)], c("0", "1"))
})

test_that("in clock time the schedule starts where the dose table will write it", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, dialogInputs("minutes", "clock", maximum = 1440))
    setDoseTable(dialogTable("vancomycin", "08:00", "100", "mg/hr"),
                 timeFormat("minutes", "clock"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "vancomycin")
    # A quarter of a minute after the start, which a clock time cannot hold
    session$setInputs(tdmScheduleStart = "0.25", tdmScheduleUnits = "mg/hr",
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "08:00",
                      tdmScheduleMetric = "curve", tdmScheduleAfter = "",
                      tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "14:00", tdmScheduleHoldTo = "20:00",
                      tdmScheduleStep = "", tdmScheduleMax = "")
    session$setInputs(tdmScheduleSuggest = 1)
    expect_false(is.null(output$tdmScheduleResult))
    session$setInputs(tdmScheduleApply = 1)
    written <- doseTable()
    written <- written[written$Drug == "vancomycin", ]
    # The rate entered at 08:00 is replaced, not run beside the new one
    expect_equal(sum(written$Time == "08:00"), 1)
    expect_false(written$Dose[written$Time == "08:00"] == "100")
  })
})
