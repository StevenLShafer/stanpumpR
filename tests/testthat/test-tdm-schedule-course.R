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
                      tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                      tdmScheduleMaintenance = "6",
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

# The area under the curve of a course (the "auc" metric): Evans 1998's
# target for high-dose methotrexate, 580 to 950 uM x hour
aucTarget <- function(value, lower = NA_real_, upper = NA_real_, from = 0)
  list(metric = "auc", value = value, lower = lower, upper = upper, after = NA_real_, from = from)

test_that("a course's area under the curve is its total dose over the clearance", {
  # A rate already running from 0 to the course's end, which the schedule
  # changes at 8 hours: the area counts the doses given before the change
  DT <- rbind(rows("vancomycin", 0, 100, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"))
  drugs <- courseDrugs(DT)
  set <- drugs$vancomycin$PK$default
  s <- tdmSchedule("vancomycin", drugs, DT, noEvents, start = 8 * hour, units = "mg/hr",
                   change = "day", maintenance = 8 * hour, target = aucTarget(600, 500, 700),
                   reachBy = 10 * hour, holdTo = day, course = TRUE)
  expect_equal(s$rows$Time, c(8 * hour, day))
  # A linear mammillary model eliminates every dose from the central
  # compartment: its area to infinity is the amount given over the clearance
  given <- 100 * 8 + s$rows$Dose[1] * 16
  exact <- given / (set$cl1 * hour)
  expect_equal(s$highest, exact, tolerance = 1e-3)
  # ... and the unrounded fit's area is the target, which this rate gives
  expect_equal(s$segments$Continuous, (600 * set$cl1 * hour - 800) / 16, tolerance = 1e-3)
  # One value, read at the course's end
  expect_equal(nrow(s$metric), 1)
  expect_equal(s$metric$Time, day)
  expect_equal(s$inBand, 1)
  # Nothing to suggest as a next level: an area is no single draw
  expect_null(tdmScheduleNextLevel(s, "mg/hr", 8 * hour, "auc"))
})

test_that("a course's area is refused without a course, or from after the schedule's start", {
  DT <- rbind(rows("vancomycin", 0, 100, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"))
  drugs <- courseDrugs(DT)
  expect_error(
    tdmSchedule("vancomycin", drugs, DT, noEvents, start = 8 * hour, units = "mg/hr",
                change = "day", maintenance = 8 * hour, target = aucTarget(600),
                reachBy = 10 * hour, holdTo = day),
    "read over a course", class = "tdmScheduleRefused")
  expect_error(
    tdmSchedule("vancomycin", drugs, DT, noEvents, start = 8 * hour, units = "mg/hr",
                change = "day", maintenance = 8 * hour, target = aucTarget(600, from = 9 * hour),
                reachBy = 10 * hour, holdTo = day, course = TRUE),
    "at or before the schedule's start", class = "tdmScheduleRefused")
  expect_error(
    tdmSchedule("vancomycin", drugs, DT, noEvents, start = 8 * hour, units = "mg/hr",
                change = "day", maintenance = 8 * hour, target = aucTarget(600, from = NA),
                reachBy = 10 * hour, holdTo = day, course = TRUE),
    "area under the curve starts", class = "tdmScheduleRefused")
})

test_that("a course's area starts where the administration running at the start began", {
  # Two courses a week apart: the second's area starts with the second
  DT <- rbind(rows("vancomycin", 0, 100, "mg/hr"), rows("vancomycin", day, 0, "mg/hr"),
              rows("vancomycin", 7 * day, 120, "mg/hr"), rows("vancomycin", 8 * day, 0, "mg/hr"))
  drugs <- courseDrugs(DT)
  d <- tdmScheduleDefaults("vancomycin", drugs$vancomycin, DT, 7 * day + 6 * hour,
                           getDrugDefaultsGlobal(), 10 * day)
  expect_true(d$course)
  expect_equal(d$aucFrom, 7 * day)
  expect_equal(d$holdTo, 8 * day)
  # With nothing running, it starts at the schedule's start
  d0 <- tdmScheduleDefaults("vancomycin", drugs$vancomycin, DT[1:2, ], 2 * day,
                            getDrugDefaultsGlobal(), 10 * day)
  expect_equal(d0$aucFrom, d0$start)
})

test_that("a course's area is said against its target and band", {
  expect_equal(tdmScheduleAucText(364.2, aucTarget(363.6, 263.6, 431.7), "mcg/ml"),
               "The course's area under the curve is 364 mcg/ml \u00D7 h (the target 364, in the band).")
  expect_match(tdmScheduleAucText(200, aucTarget(363.6, 263.6, 431.7), "mcg/ml"), "below the band")
  expect_match(tdmScheduleAucText(500, aucTarget(363.6, 263.6, 431.7), "mcg/ml"), "above the band")
})

test_that("the methotrexate teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/methotrexate-individualized-course.md quotes
  # these, so a change to the model, the update or the tool that moves them
  # fails here before the page is wrong
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("methotrexate-individualized-course")
  expect_length(helpScenarioCheck(s), 0)
  uM <- 0.45444
  p <- s$patient
  bsa <- sqrt(p$height * p$weight / 3600)
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / hour),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(conc, seq)
    list(rows = c(Map(function(t, c) list("methotrexate", as.character(t / hour), as.character(c)),
                      s$measurements$Time, conc), list(list("", "", ""))),
         tag = "hours/relative", seq = seq)
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "hours", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800, yaxisHeight = 200,
                      plasmaLinetype = "solid", effectsiteLinetype = "blank", weight = p$weight,
                      weightUnit = "1", height = p$height, heightUnit = "1", age = p$age,
                      ageUnit = "1", sex = p$sex, showThreshold = FALSE, normalization = "none",
                      typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("hours", "relative"))
    session$flushReact()
    suggest <- function(max = "") {
      session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "methotrexate")
      # The page does not name the slider: the dialog's default for an
      # intravenous unit, 12 hours (a day until 2026-12-14; with the
      # maintenance at the start there is one segment either way)
      session$setInputs(tdmScheduleStart = "8", tdmScheduleUnits = "mg/m2/hr",
                        tdmScheduleLevels = tdmScheduleLevelIndex(TDM_SCHEDULE_LEVELS_INTRAVENOUS),
                        tdmScheduleMaintenance = "8",
                        tdmScheduleMetric = "auc", tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                        tdmScheduleTarget = "363.6", tdmScheduleLower = "263.6",
                        tdmScheduleUpper = "431.7", tdmScheduleReachBy = "8",
                        tdmScheduleHoldTo = "24", tdmScheduleStep = "2.5", tdmScheduleMax = max,
                        tdmScheduleCourse = TRUE)
      session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
      gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(output$tdmScheduleResult$html)))
    }
    fitted <- function() {
      u <- bayesUpdate()
      set <- u$drugs$methotrexate$PK$default
      list(factor = u$fits$methotrexate$clearance,
           clearance = set$cl1 * 1000 / bsa,                       # mL/min/m2
           conventional = 1500 * bsa / (set$cl1 * 60) / uM)       # uM x hour
    }

    # His levels, 8.0 and 18 uM: clearance 1.21 times the model's
    session$setInputs(bayesTable = levels(s$measurements$Concentration, 1))
    session$elapse(3000)
    f <- fitted()
    expect_equal(f$factor, 1.21, tolerance = 0.005)
    expect_equal(f$clearance, 106, tolerance = 0.005)
    expect_equal(f$conventional, 521, tolerance = 0.005)
    result <- suggest()
    expect_match(result, "From 8: 112.5 mg/m2/hr", fixed = TRUE)
    expect_match(result, "area under the curve is 363 mcg/ml", fixed = TRUE)
    # Held to a course of 2250 mg/m2
    result <- suggest("109")
    expect_match(result, "From 8: 107.5 mg/m2/hr", fixed = TRUE)
    expect_match(result, "area under the curve is 351 mcg/ml", fixed = TRUE)

    # Within-patient variability of 5%: 1.37 times, and 132.5
    session$setInputs(bayesResidualVariability = 5)
    session$elapse(3000)
    expect_equal(fitted()$factor, 1.37, tolerance = 0.005)
    expect_match(suggest(), "From 8: 132.5 mg/m2/hr", fixed = TRUE)
    session$setInputs(bayesResidualVariability = 23)
    session$elapse(3000)

    # A slower child, 9.0 and 30 uM: in range on the conventional dose
    session$setInputs(bayesTable = levels(c(4.09, 13.6), 2))
    session$elapse(3000)
    f <- fitted()
    expect_equal(f$factor, 0.85, tolerance = 0.005)
    expect_equal(f$conventional, 746, tolerance = 0.005)
    expect_match(suggest(), "From 8: 70 mg/m2/hr", fixed = TRUE)

    # Apply, from his own levels, writes the new rate between the start and
    # the stop
    session$setInputs(bayesTable = levels(s$measurements$Concentration, 3))
    session$elapse(3000)
    suggest()
    session$setInputs(tdmScheduleApply = sample(1e6, 1))
    written <- doseTable()
    written <- written[written$Drug == "methotrexate", ]
    expect_equal(written$Time, c("0", "8", "24"))
    expect_equal(written$Dose, c("62.5", "112.5", "0"))
  })
})

