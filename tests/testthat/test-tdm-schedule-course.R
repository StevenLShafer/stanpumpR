# Suggest a schedule: a course, which ends at the hold-to time (R/tdm-schedule.R,
# R/tdm-schedule-server.R).  Built 2026-12-12 by Claude Code for the
# methotrexate teaching scenario Steven L. Shafer asked for: a 24-hour
# infusion of high-dose methotrexate is stopped at 24 hours, where the phase 1
# schedule's maintenance ran on.

local_mocked_bindings(outputComments = function(...) {})

day <- MINS_PER_DAY
hour <- MINS_PER_HOUR
noEvents <- data.frame(Time = numeric(0), Event = character(0))
courseDrugs <- function(DT)
  recalculatePK(NULL, getDrugDefaultsGlobal(), DT, age = 60, weight = 70, height = 170,
                sex = "male")
rows <- function(drug, time, dose, units)
  data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
curveTarget <- function(value) list(metric = "curve", value = value, lower = NA_real_,
                                    upper = NA_real_, after = NA_real_)

test_that("a course stops the drug at the hold-to time and judges no steady state", {
  DT <- rows("vancomycin", 0, 0, "mg/hr")
  drugs <- courseDrugs(DT)
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg/hr", change = "day",
                   maintenance = 0, target = curveTarget(20), reachBy = 6 * hour,
                   holdTo = day, course = TRUE)
  # One rate from the start, and its stop at the hold-to time
  expect_equal(s$rows$Time, c(0, day))
  expect_equal(s$rows$Dose[2], 0)
  expect_equal(s$rows$Units, c("mg/hr", "mg/hr"))
  expect_equal(s$course, day)
  expect_true(is.na(s$steady))
  expect_true(is.na(s$steadyTime))
  # The metric is the closed form of the rows: one infusion stopped at the end
  set <- drugs$vancomycin$PK$default
  expect_equal(s$metric$Value,
               mammillaryReference(set, s$metric$Time, rate = s$rows$Dose[1] / hour, tStop = day),
               tolerance = 1e-6)
  # What the rows give past the end, simulated: the drug stopped there
  written <- rbind(DT[0, ], s$rows)
  after <- c(1.25, 1.5, 2) * day
  sim <- withOutputTimes(after, processdoseTable(written, noEvents, drugs, 2 * day,
                                                 FALSE))$vancomycin$wide
  expect_equal(sim$Plasma[match(after, sim$Time)],
               mammillaryReference(set, after, rate = s$rows$Dose[1] / hour, tStop = day),
               tolerance = 1e-6)
  # Without the course the same rate runs on, and is fitted to its steady
  # state too: a different, lower, rate
  open <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg/hr",
                      change = "day", maintenance = 0, target = curveTarget(20),
                      reachBy = 6 * hour, holdTo = day)
  expect_true(is.finite(open$steady))
  expect_true(is.na(open$course))
  expect_equal(nrow(open$rows), 1)
  expect_lt(open$rows$Dose, s$rows$Dose[1])
})

test_that("a course's last change comes before its end", {
  DT <- rows("vancomycin", 0, 0, "mg/hr")
  drugs <- courseDrugs(DT)
  expect_error(
    tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg/hr", change = "day",
                maintenance = day, target = curveTarget(20), reachBy = 6 * hour,
                holdTo = day, course = TRUE),
    "last dose change must come before", class = "tdmScheduleRefused")
})

test_that("a course of repeated doses gives none at or after its end", {
  DT <- rows("vancomycin", 0, 0, "mg bid")
  drugs <- courseDrugs(DT)
  set <- drugs$vancomycin$PK$default
  bolusSum <- function(times, doseTimes, dose)
    Reduce(`+`, lapply(doseTimes, function(t0)
      ifelse(times >= t0, mammillaryReference(set, pmax(times - t0, 0), bolus = dose), 0)))
  trough <- list(metric = "trough", value = 15, lower = 10, upper = 20, after = NA_real_)
  # Ending at the dose it leaves out: the trough before that dose is read
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg bid",
                   change = "day", maintenance = 0, target = trough, reachBy = day,
                   holdTo = 3 * day, course = TRUE)
  expect_equal(s$rows$Time, c(0, 3 * day))
  expect_equal(s$rows$Dose[2], 0)
  expect_equal(max(s$metric$Time), 3 * day - TDM_SCHEDULE_TROUGH_OFFSET)
  # The rows, simulated past the end: six doses, none at three days
  written <- rbind(DT[0, ], s$rows)
  at <- c(3 * day + 1, 3.25 * day, 3.75 * day)
  sim <- withOutputTimes(at, processdoseTable(written, noEvents, drugs, 4 * day,
                                              FALSE))$vancomycin$wide
  given <- seq(0, 2.5 * day, by = 12 * hour)
  expect_equal(sim$Plasma[match(at, sim$Time)], bolusSum(at, given, s$rows$Dose[1]),
               tolerance = 1e-6)
  # Ending between doses: the last trough is before the last dose given, and
  # nothing is read before a dose the course never gives
  off <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 0, units = "mg bid",
                     change = "day", maintenance = 0, target = trough, reachBy = day,
                     holdTo = 3 * day + 6 * hour, course = TRUE)
  expect_equal(max(off$metric$Time), 3 * day - TDM_SCHEDULE_TROUGH_OFFSET)
})

test_that("a plan that already ends in a stop is suggested as a course", {
  DT <- rbind(rows("vancomycin", 0, 100, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"))
  drugs <- courseDrugs(DT)
  d <- tdmScheduleDefaults("vancomycin", drugs$vancomycin, DT, 6 * hour,
                           getDrugDefaultsGlobal(), 2 * day)
  expect_true(d$course)
  expect_equal(d$start, 6 * hour)
  expect_equal(d$holdTo, day)
  expect_equal(d$maintenance, 6 * hour)
  expect_equal(d$units, "mg/hr")
  expect_gt(d$reachBy, d$start)
  expect_lt(d$reachBy, d$holdTo)
  # A plan with no stop runs on
  open <- DT[1, ]
  expect_false(tdmScheduleDefaults("vancomycin", drugs$vancomycin, open, 6 * hour,
                                   getDrugDefaultsGlobal(), 2 * day)$course)
  # Nor is a stop before the start the end of a course
  expect_false(tdmScheduleDefaults("vancomycin", drugs$vancomycin, DT, day + hour,
                                   getDrugDefaultsGlobal(), 2 * day)$course)
})

test_that("a stop beside an unrounded dose is written as 0", {
  dt <- data.frame(Drug = c("vancomycin", ""), Time = c("0", ""), Dose = c("100", ""),
                   Units = c("mg/hr", ""), stringsAsFactors = FALSE)
  r <- rbind(rows("vancomycin", 6 * hour, 120.4567, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"))
  out <- tdmScheduleWrite(dt, "vancomycin", 6 * hour, r, timeFormat("hours", "relative"),
                          REFERENCE_TIME_NONE)
  expect_equal(out$Dose[nzchar(out$Drug)], c("100", "120.4567", "0"))
})

test_that("a course's stop is said as the course's end", {
  r <- rbind(rows("vancomycin", 6 * hour, 120, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"))
  text <- tdmScheduleRowText(r, timeFormat("hours", "relative"), REFERENCE_TIME_NONE, 6 * hour,
                             course = day)
  expect_equal(text, c("From 6: 120 mg/hr", "At 24: stop (the course ends)"))
  # Without a course the same 0 is a hold
  expect_match(tdmScheduleRowText(r, timeFormat("hours", "relative"), REFERENCE_TIME_NONE,
                                  6 * hour)[2], "0 mg/hr \\(hold\\)")
})

test_that("the dialog offers a course where the plan ends in a stop, and Apply writes the stop", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  inputs <- list(timeUnits = "hours", timeMode = "relative", referenceTime = "08:00",
                 maximum = "1440", plotWidth = 800, yaxisHeight = 200,
                 plasmaLinetype = "blank", effectsiteLinetype = "solid", weight = 70,
                 weightUnit = "1", height = 170, heightUnit = "1", age = 60, ageUnit = "1",
                 sex = "male", showThreshold = FALSE, normalization = "none",
                 typical = "Range", logY = FALSE)
  table <- doseTableInit
  table[1, ] <- list("vancomycin", "0", "100", "mg/hr")
  table[2, ] <- list("vancomycin", "24", "0", "mg/hr")
  table[3:6, ] <- list("", "", "", "")
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    setDoseTable(table, timeFormat("hours", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = list(rows = list(list("vancomycin", "6", "12"),
                                                    list("", "", "")),
                                        tag = "hours/relative", seq = 1))
    session$elapse(2000)
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "vancomycin")
    form <- as.character(output$tdmScheduleForm$html)
    expect_match(form, "A course: stop the drug at the hold-to time")
    expect_match(form, "id=\"tdmScheduleCourse\"[^>]*checked")
    session$setInputs(tdmScheduleStart = "6", tdmScheduleUnits = "mg/hr",
                      tdmScheduleChange = "day", tdmScheduleMaintenance = "6",
                      tdmScheduleMetric = "curve", tdmScheduleAfter = "",
                      tdmScheduleTarget = "20", tdmScheduleLower = "", tdmScheduleUpper = "",
                      tdmScheduleReachBy = "10", tdmScheduleHoldTo = "24",
                      tdmScheduleStep = "", tdmScheduleMax = "", tdmScheduleCourse = TRUE)
    session$setInputs(tdmScheduleSuggest = 1)
    expect_match(as.character(output$tdmScheduleResult$html), "stop \\(the course ends\\)")
    session$setInputs(tdmScheduleApply = 1)
    written <- doseTable()
    written <- written[written$Drug == "vancomycin", ]
    expect_equal(written$Time, c("0", "6", "24"))
    expect_equal(written$Dose[3], "0")
    expect_equal(written$Units[3], "mg/hr")
  })
})
