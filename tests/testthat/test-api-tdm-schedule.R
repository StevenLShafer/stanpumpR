# POST /tdm/v1/schedule, Suggest a schedule over HTTP (apiTdmSchedule() in
# R/api-engines.R).  In process, on hand-built Rook requests (rookRequest(),
# helpers.R): no network.  A file of its own, as test-api-tdm-attainment.R is.
#
# The case is the amiodarone teaching scenario, which TDMEngineR's own tests
# schedule (test-tdm-engine-app.R): the endpoint is held to the engine called
# as the page calls it, not to pinned doses, which test-tdm-schedule.R and
# test-tdm-schedule-scenarios.R hold.

scheduleScenario <- function() helpScenarioById("amiodarone-level-taper")
# The scenario as a client would send it, times in days.  Each argument takes
# the place of the request's field (NULL removes it).
scheduleRequest <- function(...)
{
  s <- scheduleScenario()
  rows <- function(x, columns) lapply(seq_len(nrow(x)), function(i) {
    row <- as.list(x[i, columns, drop = FALSE])
    row$Time <- row$Time / MINS_PER_DAY
    row
  })
  request <- list(
    patient = list(weight = s$patient$weight, height = s$patient$height, age = s$patient$age,
                   sex = s$patient$sex),
    duration = s$options$maximum / MINS_PER_DAY, timeUnit = "days",
    doses = rows(s$doses, c("Drug", "Time", "Dose", "Units")),
    levels = rows(s$measurements, c("Time", "Concentration")))
  given <- list(...)
  for (k in names(given)) request[k] <- list(given[[k]])
  request[!vapply(request, is.null, logical(1))]
}
scheduleParsed <- function(x)
  apiParseRequest(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null")))
scheduled <- function(...) suppressMessages(apiTdmSchedule(scheduleParsed(scheduleRequest(...))))
scheduleRefused <- function(request, pattern, status = 400L)
{
  e <- tryCatch(suppressMessages(apiTdmSchedule(scheduleParsed(request))), error = function(e) e)
  expect_s3_class(e, "stanpumpr_api_error")
  expect_match(conditionMessage(e), pattern)
  expect_equal(e$status, status)
  invisible(e)
}
# the request with nothing in `schedule`, run once
scheduleBaseline <- local({
  kept <- NULL
  function() {
    if (is.null(kept)) kept <<- scheduled()
    kept
  }
})
# The page's own path: the fit, the dialog's defaults, the engine
schedulePage <- local({
  kept <- NULL
  function() {
    if (is.null(kept)) {
      s <- scheduleScenario()
      fit <- suppressMessages(tdmEngineFit(
        "amiodarone", s$patient[c("age", "weight", "height", "sex", "adjustToFFM")], s$doses,
        ET = NULL, observations = s$measurements, maximum = s$options$maximum))
      kept <<- list(fit = fit, scenario = s,
                    seed = tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements,
                                                     s$options$maximum))
    }
    kept
  }
})
scheduleDirect <- function(...)
{
  page <- schedulePage()
  seed <- utils::modifyList(page$seed, list(...))
  suppressMessages(tdmSchedule(
    "amiodarone", page$fit$drugs, page$scenario$doses,
    data.frame(Time = numeric(0), Event = character(0)),
    start = seed$start, units = seed$units, change = seed$levels, maintenance = seed$maintenance,
    target = seed$target, reachBy = seed$reachBy, holdTo = seed$holdTo, step = seed$step,
    maxDose = NA_real_, notBefore = max(page$scenario$measurements$Time),
    antiseizureInteractions = TRUE, course = seed$course,
    changeCost = if (is.null(seed$changeCost)) TDM_SCHEDULE_CHANGE_COST else seed$changeCost))
}
# tdmSchedule() stopped as it is called, with what it was called with
scheduleCaptured <- function(request, env = parent.frame())
{
  captured <- NULL
  testthat::local_mocked_bindings(tdmSchedule = function(...) {
    captured <<- list(...)
    stop(structure(class = c("tdmScheduleRefused", "error", "condition"),
                   list(message = "stopped by the test", call = NULL)))
  }, .env = env)
  scheduleRefused(request, "The schedule was refused: stopped by the test", 422L)
  captured
}

test_that("the schedule API returns what the page's own fit and engine return", {
  out <- scheduleBaseline()
  page <- schedulePage()
  direct <- scheduleDirect()
  # the patient the level found
  b <- page$fit$drugs$amiodarone$bayesian
  expect_true(out$estimate$updated)
  expect_equal(out$estimate$clearance, b$clearance, tolerance = 1e-8)
  expect_equal(out$estimate$volume, b$volume, tolerance = 1e-8)
  expect_equal(out$estimate$levelsUsed, 1)
  # the schedule
  expect_equal(out$rows, direct$rows)
  expect_equal(out$segments$Time, direct$segments$Time)
  expect_equal(out$segments$Dose, direct$segments$Dose)
  expect_equal(out$segments$Unrounded, direct$segments$Continuous, tolerance = 1e-8)
  expect_equal(out$metric, direct$metric, tolerance = 1e-8)
  expect_equal(out$timeseries, direct$curve, tolerance = 1e-8)
  expect_equal(out$summary$inBand, direct$inBand)
  expect_equal(out$summary$highest, direct$highest, tolerance = 1e-8)
  expect_equal(out$summary$steady, direct$steady, tolerance = 1e-8)
  expect_equal(out$summary$halfLife, direct$halfLife)
  expect_identical(out$notes, I(as.character(direct$notes)))
  # every entry the request left out is the dialog's default, said in minutes
  seed <- page$seed
  expect_equal(out$schedule$start, seed$start)
  expect_equal(out$schedule$start, 28 * MINS_PER_DAY)     # the last level
  expect_equal(out$schedule$units, "mg/day PO")
  expect_equal(out$schedule$levelEvery, seed$levels)
  expect_equal(out$schedule$maintenance, seed$maintenance)
  expect_equal(out$schedule$reachBy, seed$reachBy)
  expect_equal(out$schedule$holdTo, seed$holdTo)
  expect_equal(out$schedule$step, seed$step)
  expect_false(out$schedule$course)
  expect_equal(out$schedule$changeMiss, 5)
  # the target is the drawn range, a concentration, in the plotted units
  expect_equal(out$schedule$target[c("metric", "value", "lower", "upper", "units")],
               list(metric = "concentration", value = 1.5, lower = 1, upper = 2.5, units = "mcg/mL"))
  expect_null(out$schedule$target$after)
  expect_null(out$schedule$target$from)
  # the request's doses with the schedule in them: the two rows before the
  # start are kept, the two at or after it are the plan it replaces
  expect_equal(out$summary$replaced, 2)
  expect_equal(out$doses$Time[1:2], c(0, 14) * MINS_PER_DAY)
  expect_equal(out$doses$Dose[1:2], c(1200, 800))
  expect_equal(out$doses[-(1:2), ], out$rows, ignore_attr = TRUE)
  expect_true(all(out$doses$Time[-(1:2)] >= out$schedule$start))
  # not asked for, the next level is not suggested
  expect_null(out$nextLevel)
})

test_that("what the request gives takes the default's place", {
  # the scenario's own schedule: on a step of 100 mg/day, counting a change
  # worth a 2% miss, the drug is held for two weeks and then given 300 mg/day
  out <- scheduled(schedule = list(step = 100, changeMiss = 2, nextLevel = TRUE))
  direct <- scheduleDirect(step = 100, changeCost = 0.02^2)
  expect_equal(out$rows, direct$rows)
  expect_equal(out$rows$Time, c(28, 42) * MINS_PER_DAY)
  expect_equal(out$rows$Dose, c(0, 300))
  expect_equal(out$schedule$step, 100)
  expect_equal(out$schedule$changeMiss, 2)
  expect_false(identical(out$rows, scheduleBaseline()$rows))
  # the next level, by the dialog's rule, in the request's unit
  n <- tdmScheduleNextLevel(direct, "mg/day PO", 28 * MINS_PER_DAY, "curve", MINS_PER_DAY)
  expect_equal(out$nextLevel, list(time = n$time, value = n$value, rule = n$rule,
                                   change = n$change, dose = n$dose))
  expect_gt(out$nextLevel$time, out$schedule$start)
})

test_that("each field reaches the engine as the dialog would pass it", {
  got <- scheduleCaptured(scheduleRequest(schedule = list(
    start = 30, units = "mg/day PO", levelEvery = 14, maintenance = 100, reachBy = 60, holdTo = 150,
    course = TRUE, step = 50, maxDose = 600, changeMiss = 10,
    target = list(metric = "auc", value = 900, lower = 800, upper = 1000, from = 2))))
  day <- MINS_PER_DAY
  expect_equal(got[[1]], "amiodarone")
  expect_equal(got$start, 30 * day)
  expect_equal(got$units, "mg/day PO")
  expect_equal(got$change, 14 * day)
  expect_equal(got$maintenance, 100 * day)
  # a course's area has no time to be reached by: the start, as the engine takes it
  expect_equal(got$reachBy, 30 * day)
  expect_equal(got$holdTo, 150 * day)
  expect_true(got$course)
  expect_equal(got$step, 50)
  expect_equal(got$maxDose, 600)
  expect_equal(got$changeCost, 0.10^2)
  expect_equal(got$target$metric, "auc")
  expect_equal(got$target[c("value", "lower", "upper")], list(value = 900, lower = 800, upper = 1000))
  expect_equal(got$target$from, 2 * day)
  # as the page passes them: the interactions on, and no change of dose at or
  # before the last level
  expect_true(got$antiseizureInteractions)
  expect_equal(got$notBefore, 28 * day)
  expect_equal(got$timeLimit, TDM_SCHEDULE_MAX_SECONDS)
  # the fit's own drugs: the patient the level found
  expect_equal(got[[2]]$amiodarone$bayesian$clearance,
               schedulePage()$fit$drugs$amiodarone$bayesian$clearance, tolerance = 1e-8)
  # any other reading is reached by the time given
  got <- scheduleCaptured(scheduleRequest(schedule = list(start = 30, reachBy = 60, holdTo = 150)))
  expect_equal(got$reachBy, 60 * day)
  # each of the API's names for what a target is read as
  for (metric in names(TDM_API_METRICS)) {
    got <- scheduleCaptured(scheduleRequest(schedule = list(
      course = TRUE, target = list(metric = metric, value = 2, after = 0.5))))
    expect_equal(got$target$metric, TDM_API_METRICS[[metric]], info = metric)
    expect_true(got$target$metric %in% TDM_SCHEDULE_METRICS, info = metric)
    if (metric == "after") expect_equal(got$target$after, 0.5 * day)
  }
  expect_setequal(unname(TDM_API_METRICS), unname(TDM_SCHEDULE_METRICS))
  # with nothing given, the default miss is the dialog's cost exactly
  got <- scheduleCaptured(scheduleRequest())
  expect_identical(got$changeCost, TDM_SCHEDULE_CHANGE_COST)
  expect_true(is.na(got$maxDose))
  # the request's variabilities reach the fit, as /tdm/v1/fit's do: a tight
  # prior and a loose residual leave the estimate nearer the model's
  got <- scheduleCaptured(scheduleRequest(variability = list(clearance = 10, volume = 10, residual = 50)))
  s <- scheduleScenario()
  tight <- suppressMessages(tdmEngineFit(
    "amiodarone", s$patient[c("age", "weight", "height", "sex", "adjustToFFM")], s$doses,
    ET = NULL, observations = s$measurements, pkVariability = 10, volumeVariability = 10,
    residualVariability = 50, maximum = s$options$maximum))$drugs$amiodarone$bayesian
  expect_equal(got[[2]]$amiodarone$bayesian$clearance, tight$clearance, tolerance = 1e-8)
  expect_equal(got[[2]]$amiodarone$bayesian$volume, tight$volume, tolerance = 1e-8)
  expect_gt(got[[2]]$amiodarone$bayesian$clearance,
            schedulePage()$fit$drugs$amiodarone$bayesian$clearance + 0.05)
  # with no level the schedule is the typical patient's, from the last dose
  got <- scheduleCaptured(scheduleRequest(levels = NULL))
  expect_true(is.na(got$notBefore))
  expect_null(got[[2]]$amiodarone$bayesian)
  expect_equal(got$start, 56 * day)
})

test_that("the defaults follow what the request chose", {
  page <- schedulePage()
  s <- page$scenario
  usual <- page$seed
  # nothing given: the dialog's own defaults, unchanged
  expect_identical(tdmEngineScheduleDefaults(page$fit, "amiodarone", s$doses, s$measurements,
                                             s$options$maximum, given = list()), usual)
  # a later start, and levels every two weeks: the reach-by time is three
  # levels after the start, as the dialog has it, not the default start's
  later <- tdmEngineScheduleDefaults(page$fit, "amiodarone", s$doses, s$measurements,
                                     s$options$maximum,
                                     given = list(start = 35 * MINS_PER_DAY, levels = 14 * MINS_PER_DAY))
  expect_equal(later$start, 35 * MINS_PER_DAY)
  expect_equal(later$levels, 14 * MINS_PER_DAY)
  expect_equal(later$reachBy, (35 + 3 * 14) * MINS_PER_DAY)
  expect_gte(later$maintenance, later$start)
  expect_gt(later$holdTo, later$reachBy)
  expect_false(isTRUE(all.equal(later$reachBy, usual$reachBy)))
  # and the endpoint hands the engine those, for a request that gives only the two
  got <- scheduleCaptured(scheduleRequest(schedule = list(start = 35, levelEvery = 14)))
  expect_equal(got$start, later$start)
  expect_equal(got$change, later$levels)
  expect_equal(got$reachBy, later$reachBy)
  expect_equal(got$maintenance, later$maintenance)
  expect_equal(got$holdTo, later$holdTo)
})

test_that("every response says whose schedule it is, and that it is not a prescription", {
  out <- scheduleBaseline()
  expect_length(out$caveats, 3)
  expect_match(out$caveats[1], "most likely patient", fixed = TRUE)
  expect_match(out$caveats[1], "carries no uncertainty", fixed = TRUE)
  expect_match(out$caveats[2], "rounded to a step", fixed = TRUE)
  expect_match(out$caveats[2], "not to the strengths", fixed = TRUE)
  expect_match(out$caveats[3], "not a prescription", fixed = TRUE)
  expect_match(out$caveats[3], "does not control drug delivery", fixed = TRUE)
  expect_match(out$caveats[3], "has not been reviewed or cleared by any regulatory agency", fixed = TRUE)
  # the engine's own notes come back as an array
  expect_s3_class(out$notes, "AsIs")
  json <- apiEngineJson(out)
  expect_match(json, '"notes":[', fixed = TRUE)
  expect_match(json, '"nextLevel":null', fixed = TRUE)
})

test_that("the schedule API refuses what it cannot schedule, before the engine is asked", {
  asked <- 0
  real <- tdmSchedule
  testthat::local_mocked_bindings(tdmSchedule = function(...) { asked <<- asked + 1; real(...) })
  # a field the service does not read would change the prescription unseen
  e <- scheduleRefused(scheduleRequest(schedule = list(roundTo = 25)), "`roundTo`")
  expect_match(conditionMessage(e), "refused", fixed = TRUE)
  expect_match(conditionMessage(e), "`step`", fixed = TRUE)
  scheduleRefused(scheduleRequest(schedule = list(target = list(level = 2))), "`level`")
  scheduleRefused(scheduleRequest(schedule = list(list(start = 30))), "must be a JSON object")
  scheduleRefused(scheduleRequest(schedule = list(target = list(metric = "peak"))), "schedule.target.metric")
  e <- scheduleRefused(scheduleRequest(schedule = list(target = list(metric = "auc", value = 900))),
                       "`schedule.course`")
  expect_match(conditionMessage(e), "auc24", fixed = TRUE)
  scheduleRefused(scheduleRequest(schedule = list(units = "mg")), "must be a unit amiodarone is infused or repeated in: mg/day PO")
  scheduleRefused(scheduleRequest(schedule = list(changeMiss = 0)), "schedule.changeMiss")
  scheduleRefused(scheduleRequest(schedule = list(changeMiss = 21)), "schedule.changeMiss")
  scheduleRefused(scheduleRequest(schedule = list(levelEvery = 0)), "levelEvery")
  scheduleRefused(scheduleRequest(schedule = list(maxDose = 0)), "maxDose")
  scheduleRefused(scheduleRequest(schedule = list(step = TRUE)), "not true or false")
  scheduleRefused(scheduleRequest(schedule = list(target = list(value = "high"))), "schedule.target.value")
  scheduleRefused(scheduleRequest(schedule = list(course = "perhaps")), "schedule.course")
  scheduleRefused(scheduleRequest(schedule = list(start = -1)), "schedule.start")
  scheduleRefused(scheduleRequest(duration = NULL), "duration")
  two <- scheduleRequest()
  two$doses[[2]]$Drug <- "vancomycin"
  two$doses[[2]]$Units <- "mg"
  scheduleRefused(two, "a schedule is of one drug")
  scheduleRefused(scheduleRequest(levels = list(list(Time = 28, Concentration = -1))), "above 0")
  # warfarin's update works and its schedule waits for step 2 of the review
  warfarin <- list(patient = list(weight = 70, height = 170, age = 60, sex = "male"),
                   duration = 10, timeUnit = "days",
                   doses = list(list(Drug = "warfarin", Time = 0, Dose = 5, Units = "mg PO qd")))
  e <- scheduleRefused(warfarin, "A schedule cannot be suggested for warfarin")
  expect_match(conditionMessage(e), "clearance and EC50", fixed = TRUE)
  # a drug with no range drawn has no target to default to
  propofol <- list(patient = list(weight = 70, height = 170, age = 60, sex = "male"),
                   duration = 24, timeUnit = "hours",
                   doses = list(list(Drug = "propofol", Time = 0, Dose = 100, Units = "mcg/kg/min")))
  scheduleRefused(propofol, "`schedule.target.value` is required")
  expect_equal(asked, 0)
  # what the engine itself refuses is a 422 with its reason
  scheduleRefused(scheduleRequest(schedule = list(start = 10)),
                  "The schedule was refused: The schedule must start at or after amiodarone's last measured level", 422L)
  scheduleRefused(scheduleRequest(schedule = list(maintenance = 20)),
                  "The schedule was refused: The maintenance must start at or after", 422L)
  expect_equal(asked, 2)
})

# ---- Devin's review of PR 1469: six findings, each reproduced first ---------

test_that("the drug's range gives a target only for the reading the range is", {
  # amiodarone's range is a concentration, 1.5 within 1 to 2.5 mcg/mL
  target <- function(...) scheduleCaptured(scheduleRequest(schedule = list(target = list(...))))$target
  # no reading named, or the range's own: the range's numbers
  for (own in list(target(), target(metric = "concentration"))) {
    expect_equal(own$metric, "curve")
    expect_equal(c(own$value, own$lower, own$upper), c(1.5, 1, 2.5))
  }
  # a value alone keeps the range's band, which is for that reading
  expect_equal(unlist(target(value = 2)[c("value", "lower", "upper")]),
               c(value = 2, lower = 1, upper = 2.5))
  # another reading takes none of them: the concentration band is no band
  # for an area, nor the concentration a target for one
  area <- target(metric = "auc24", value = 40)
  expect_equal(area$metric, "auc24")
  expect_equal(area$value, 40)
  expect_true(is.na(area$lower)); expect_true(is.na(area$upper))
  e <- scheduleRefused(scheduleRequest(schedule = list(target = list(metric = "auc24"))),
                       "`schedule.target.value` is required")
  expect_match(conditionMessage(e), 'read as "concentration"', fixed = TRUE)
  expect_match(conditionMessage(e), 'no target read as "auc24"', fixed = TRUE)
  # nor for another reading of a concentration: a band for the whole curve is
  # not a band for the troughs
  trough <- target(metric = "trough", value = 1.2)
  expect_true(is.na(trough$lower)); expect_true(is.na(trough$upper))
  scheduleRefused(scheduleRequest(schedule = list(target = list(metric = "trough"))),
                  "`schedule.target.value` is required")
  # what the request gives is what is used, whatever the reading
  given <- target(metric = "average", value = 2, lower = 1.5, upper = 3)
  expect_equal(c(given$value, given$lower, given$upper), c(2, 1.5, 3))
  # A range read a time after each dose is a range for that time alone
  testthat::local_mocked_bindings(tdmScheduleTargetDefault = function(...)
    list(metric = "after", after = 720, value = 10, lower = 5, upper = 15, source = NULL))
  same <- target(metric = "after")
  expect_equal(c(same$value, same$lower, same$upper, same$after), c(10, 5, 15, 720))
  same <- target(metric = "after", after = 0.5)          # days: the range's own 12 hours
  expect_equal(c(same$value, same$lower, same$upper, same$after), c(10, 5, 15, 720))
  other <- target(metric = "after", after = 2 / 24, value = 30)
  expect_equal(other$after, 120)
  expect_equal(other$value, 30)
  expect_true(is.na(other$lower)); expect_true(is.na(other$upper))
  e <- scheduleRefused(scheduleRequest(schedule = list(target = list(metric = "after", after = 2 / 24))),
                       "`schedule.target.value` is required")
  expect_match(conditionMessage(e), "720 minutes after a dose", fixed = TRUE)
})

test_that("a target with no band is scheduled, and says it has none", {
  out <- scheduled(schedule = list(target = list(metric = "average", value = 1.5)))
  expect_equal(out$schedule$target$metric, "average")
  expect_true(is.na(out$schedule$target$lower)); expect_true(is.na(out$schedule$target$upper))
  expect_gt(nrow(out$rows), 0)
  expect_match(apiEngineJson(out), '"lower":null,"upper":null', fixed = TRUE)
})

test_that("a dose after `duration` is refused, not ignored", {
  # the scenario's last rows are at day 56: with 28 days they were said to be
  # ignored while the default start moved to day 56
  asked <- 0
  testthat::local_mocked_bindings(tdmEngineFit = function(...) { asked <<- asked + 1; stop("fitted") })
  e <- scheduleRefused(scheduleRequest(duration = 28, levels = NULL), "a dose after `duration`")
  expect_match(conditionMessage(e), "raise `duration`", fixed = TRUE)
  scheduleRefused(scheduleRequest(duration = 55.9), "a dose after `duration`")
  expect_equal(asked, 0)
})

# vancomycin twice a day, with one level: a repeated unit
scheduleVancomycin <- function(...)
  list(patient = list(weight = 70, height = 170, age = 40, sex = "male", creatinine = 1),
       duration = 2, timeUnit = "days",
       doses = list(list(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg bid")),
       levels = list(list(Time = 1.4, Concentration = 12)),
       schedule = c(list(units = "mg bid", step = 250,
                         target = list(metric = "auc24", value = 500, lower = 400, upper = 600)),
                    list(...)))

test_that("the deadlines are counted in the time between levels as the engine uses it", {
  hour <- MINS_PER_HOUR
  # a level every 18 hours of a drug given every 12 is a level a day
  out <- suppressMessages(apiTdmSchedule(scheduleParsed(scheduleVancomycin(levelEvery = 0.75))))
  expect_equal(out$schedule$levelEvery, 24 * hour)
  expect_equal(out$schedule$reachBy - out$schedule$start, 3 * 24 * hour)
  expect_match(paste(out$notes, collapse = " "), "the nearest whole number of mg bid doses")
  got <- scheduleCaptured(scheduleVancomycin(levelEvery = 0.75))
  expect_equal(got$change, 18 * hour)               # as chosen: the engine says what it took it to
  expect_equal(got$reachBy - got$start, 3 * 24 * hour)
  expect_equal((got$maintenance - got$start) %% (24 * hour), 0)
  day <- scheduleCaptured(scheduleVancomycin(levelEvery = 1))
  expect_equal(got[c("start", "reachBy", "holdTo", "maintenance")],
               day[c("start", "reachBy", "holdTo", "maintenance")])
  # the dialogs' defaults are as they were: their user sees the reach-by time
  fit <- suppressMessages(tdmEngineFit(
    "vancomycin", list(age = 40, weight = 70, height = 170, sex = "male", creatinine = 1),
    data.frame(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg bid"), ET = NULL,
    observations = data.frame(Drug = "vancomycin", Time = 1.4 * MINS_PER_DAY, Concentration = 12),
    maximum = 2 * MINS_PER_DAY))
  seed <- function(...) tdmEngineScheduleDefaults(
    fit, "vancomycin", data.frame(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg bid"),
    data.frame(Drug = "vancomycin", Time = 1.4 * MINS_PER_DAY, Concentration = 12),
    2 * MINS_PER_DAY, given = list(units = "mg bid", levels = 18 * hour), ...)
  dialog <- seed()
  expect_equal(dialog$reachBy - dialog$start, 3 * 18 * hour)
  used <- seed(levelsAsUsed = TRUE)
  expect_equal(used$reachBy - used$start, 3 * 24 * hour)
  expect_equal(used$levels, 18 * hour)
})

test_that("a drug with a target recorded in a range's place starts from it", {
  # Vancomycin has no therapeutic range drawn, and its target is recorded
  # (inst/extdata/tdmTargets.csv; R/tdmTargets.R).  Asked for no `value`, the
  # schedule aims at the area under the curve over 24 hours, 500 in 400 to
  # 600; until 2027-01-01 that request was refused for want of a target, so
  # this adds an answer.
  with <- function(target) {
    request <- scheduleVancomycin()
    request$schedule["target"] <- list(target)
    request
  }
  asked <- function(target) suppressMessages(apiTdmSchedule(scheduleParsed(with(target))))
  numbers <- function(out) unlist(lapply(out$schedule$target[c("value", "lower", "upper")],
                                         function(x) if (is.null(x)) NA_real_ else x),
                                  use.names = FALSE)
  bare <- asked(NULL)
  expect_identical(bare$schedule$target$metric, "auc24")
  expect_equal(numbers(bare), c(500, 400, 600))
  # the schedule of the request that spells the same target out
  spelled <- suppressMessages(apiTdmSchedule(scheduleParsed(scheduleVancomycin())))
  expect_equal(bare$rows, spelled$rows)
  expect_equal(bare$schedule$target, spelled$schedule$target)
  # the reading it is recorded as, named with no numbers, takes them; and a
  # band given with no value keeps the recorded value
  named <- asked(list(metric = "auc24"))
  expect_equal(named$rows, spelled$rows)
  expect_equal(numbers(named), c(500, 400, 600))
  banded <- asked(list(lower = 450, upper = 550))
  expect_identical(banded$schedule$target$metric, "auc24")
  expect_equal(numbers(banded), c(500, 450, 550))
  # another reading has no number to take, and the refusal says whose the
  # recorded one is: a recorded target, not a therapeutic range
  e <- scheduleRefused(with(list(metric = "trough")),
                       "vancomycin's recorded target is read as \"auc24\"")
  expect_false(grepl("therapeutic range", conditionMessage(e), fixed = TRUE))
  # a drug with a range drawn is still said to have a range
  ranged <- scheduleRequest()
  ranged$schedule <- list(target = list(metric = "trough"))
  scheduleRefused(ranged, "amiodarone's therapeutic range is read as")
})

test_that("a request that gives its own value is read as it was before a target was recorded", {
  # Within /tdm/v1 a change may add an answer and never change one.  With
  # vancomycin's target recorded, `{"value": 20}` became an area over 24
  # hours of 20, and `{"metric": "auc24", "value": 350}` took a band of 400
  # to 600 that refused it: two requests that had been answered (Devin's
  # review of PR 1510, each reproduced against master first).  So the
  # recorded target answers only a request with no `value`.
  asked <- function(target) {
    request <- scheduleVancomycin()
    request$schedule["target"] <- list(target)
    suppressMessages(apiTdmSchedule(scheduleParsed(request)))
  }
  unbounded <- function(out)
    all(vapply(out$schedule$target[c("lower", "upper")], function(x) is.null(x) || is.na(x),
               logical(1)))
  # no reading named: the concentration, as before, and no band
  plain <- asked(list(value = 20))
  expect_identical(plain$schedule$target$metric, "concentration")
  expect_equal(plain$schedule$target$value, 20)
  expect_true(unbounded(plain))
  # the area named, with a value outside the recorded band: answered, no band
  low <- asked(list(metric = "auc24", value = 350))
  expect_identical(low$schedule$target$metric, "auc24")
  expect_equal(low$schedule$target$value, 350)
  expect_true(unbounded(low))
  expect_gt(nrow(low$rows), 0)
  # above the recorded band, and at the recorded value itself: no band either
  high <- asked(list(metric = "auc24", value = 650))
  expect_equal(high$schedule$target$value, 650)
  expect_true(unbounded(high))
  same <- asked(list(metric = "auc24", value = 500))
  expect_true(unbounded(same))
  # one bound given is that bound alone
  half <- asked(list(metric = "auc24", value = 500, upper = 650))
  expect_true(is.null(half$schedule$target$lower) || is.na(half$schedule$target$lower))
  expect_equal(half$schedule$target$upper, 650)
  # another reading with its own value, as ever
  trough <- asked(list(metric = "trough", value = 15))
  expect_identical(trough$schedule$target$metric, "trough")
  expect_true(unbounded(trough))

  # Held to the engine asked as it was before the table existed: with the
  # drug's default target taken away, each of these requests gives the same
  # schedule
  withoutTable <- function(target) {
    local_mocked_bindings(tdmTarget = function(drug) NULL)
    asked(target)
  }
  for (target in list(list(value = 20), list(metric = "auc24", value = 350),
                      list(metric = "auc24", value = 650),
                      list(metric = "auc24", value = 500),
                      list(metric = "auc24", value = 500, lower = 400, upper = 600),
                      list(metric = "trough", value = 15))) {
    now <- asked(target)
    before <- withoutTable(target)
    expect_equal(now$rows, before$rows, info = paste(names(target), unlist(target), collapse = " "))
    expect_equal(now$schedule$target, before$schedule$target,
                 info = paste(names(target), unlist(target), collapse = " "))
  }
  # and what was refused before is what the table now answers
  local({
    local_mocked_bindings(tdmTarget = function(drug) NULL)
    request <- scheduleVancomycin()
    request$schedule$target <- NULL
    scheduleRefused(request, "no therapeutic range drawn to take a target from")
  })
})

test_that("a course that ends in another unit keeps the unit chosen, and takes no step from the other", {
  course <- function(...) list(
    patient = list(weight = 70, height = 170, age = 40, sex = "male"),
    duration = 2, timeUnit = "days",
    doses = list(list(Drug = "methotrexate", Time = 0, Dose = 1000, Units = "mg/hr"),
                 list(Drug = "methotrexate", Time = 1, Dose = 0, Units = "mg/hr")),
    levels = list(list(Time = 0.25, Concentration = 30)),
    schedule = c(list(target = list(value = 30, lower = 20, upper = 40)), list(...)))
  # in the course's own unit: its step, from the 1,000 mg/hr given
  own <- scheduleCaptured(course())
  expect_equal(own$units, "mg/hr")
  expect_equal(own$step, 250)
  expect_true(own$course)
  expect_equal(own$holdTo, MINS_PER_DAY)
  # asked for per m2: still a course that ends with the stop, in the unit
  # chosen, and no step, no dose having been given in it
  other <- scheduleCaptured(course(units = "mg/m2/hr"))
  expect_equal(other$units, "mg/m2/hr")
  expect_true(is.na(other$step))
  expect_true(other$course)
  expect_equal(other$holdTo, MINS_PER_DAY)
  expect_equal(other[c("start", "reachBy", "maintenance")], own[c("start", "reachBy", "maintenance")])
  # a step given is the step
  expect_equal(scheduleCaptured(course(units = "mg/m2/hr", step = 10))$step, 10)
})

test_that("a course's area has no time to be reached by, and the response says the start", {
  # CodeRabbit on PR 1469: tdmSchedule() takes the start for an "auc" target,
  # and `schedule` is every entry as used
  course <- function(...) list(
    patient = list(weight = 70, height = 170, age = 40, sex = "male"),
    duration = 2, timeUnit = "days",
    doses = list(list(Drug = "methotrexate", Time = 0, Dose = 1000, Units = "mg/hr"),
                 list(Drug = "methotrexate", Time = 1, Dose = 0, Units = "mg/hr")),
    levels = list(list(Time = 0.25, Concentration = 30)),
    schedule = list(...))
  area <- list(metric = "auc", value = 700, lower = 580, upper = 950)
  out <- suppressMessages(apiTdmSchedule(scheduleParsed(course(target = area))))
  expect_equal(out$schedule$target$metric, "auc")
  expect_equal(out$schedule$reachBy, out$schedule$start)
  out <- suppressMessages(apiTdmSchedule(scheduleParsed(course(target = area, reachBy = 0.75))))
  expect_equal(out$schedule$reachBy, out$schedule$start)
  # any other reading keeps the time chosen
  kept <- suppressMessages(apiTdmSchedule(scheduleParsed(course(
    target = list(value = 30, lower = 20, upper = 40), reachBy = 0.75))))
  expect_equal(kept$schedule$reachBy, 0.75 * MINS_PER_DAY)
})

test_that("a time between levels too short to count is refused before the segments are built", {
  built <- 0
  real <- tdmScheduleSegments
  testthat::local_mocked_bindings(tdmScheduleSegments = function(...) { built <<- built + 1; real(...) })
  far <- list(maintenance = 200, reachBy = 100, holdTo = 300)
  # a level every millionth of a day, to a maintenance 172 days on: hundreds
  # of millions of times, which were a vector of that length before the count
  # was looked at (16 s and 8.9 GB)
  e <- scheduleRefused(scheduleRequest(schedule = c(list(levelEvery = 1e-6), far)),
                       "The schedule was refused: The schedule would have [0-9,]+ segments or more", 422L)
  expect_match(conditionMessage(e), "[0-9]{3},[0-9]{3},[0-9]{3} segments", perl = TRUE)
  expect_match(conditionMessage(e), "draw levels less often", fixed = TRUE)
  # the engine itself, for a time too short to divide by
  expect_error(scheduleDirect(levels = 1e-320), "more segments than can be counted",
               class = "tdmScheduleRefused")
  expect_equal(built, 0)
  # one past the limit is still counted exactly, by what was built
  start <- scheduleBaseline()$schedule$start / MINS_PER_DAY
  scheduleRefused(scheduleRequest(schedule = list(levelEvery = 1, maintenance = start + 17,
                                                  reachBy = start + 20, holdTo = start + 40)),
                  "would have 18 segments, more than the 16", 422L)
  expect_equal(built, 1)
})

test_that("a target read once a dose is scheduled on a step (fewer readings than dose changes)", {
  # Vancomycin twice a day to an area over 24 hours of 500, rounded to 250 mg:
  # the dialog's defaults give a level, and so a change of dose, at every
  # dose, and one reading for each.  The rounding's search stopped on R's own
  # error here until 2026-12-27 (tdmScheduleRoundClosest()).
  vancomycin <- list(
    patient = list(weight = 70, height = 170, age = 50, sex = "male"), timeUnit = "hours",
    duration = 48,
    doses = list(list(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg"),
                 list(Drug = "vancomycin", Time = 12, Dose = 1000, Units = "mg")),
    levels = list(list(Time = 11.5, Concentration = 14), list(Time = 23, Concentration = 22)),
    schedule = list(units = "mg bid", step = 250,
                    target = list(metric = "auc24", value = 500, lower = 400, upper = 600)))
  out <- suppressMessages(apiTdmSchedule(scheduleParsed(vancomycin)))
  expect_gt(nrow(out$segments), nrow(out$metric[out$metric$Time >= out$schedule$reachBy, ]))
  expect_true(all(out$rows$Units == "mg bid"))
  expect_true(all(out$rows$Dose %% 250 == 0))
  # the levels are high: the patient clears less than the model's, and is
  # given less than the 1000 mg twice a day so far
  expect_lt(out$estimate$clearance, 1)
  expect_true(all(out$rows$Dose > 0 & out$rows$Dose < 1000))
  # the area is in the band asked for, said in its own units
  expect_equal(out$summary$inBand, 1)
  expect_equal(out$schedule$target$units, "mcg/mL x h")
  expect_equal(out$schedule$target$metric, "auc24")
  # the schedule starts after the last level, and the two doses given are kept
  expect_gte(out$schedule$start, 23 * 60)
  expect_equal(out$doses$Dose[1:2], c(1000, 1000))
  # with no dose yet given in the unit there is no default step, and the
  # doses come back unrounded: the guide says to give one
  vancomycin$schedule$step <- NULL
  loose <- suppressMessages(apiTdmSchedule(scheduleParsed(vancomycin)))
  expect_true(is.na(loose$schedule$step))
  expect_false(all(loose$rows$Dose %% 250 == 0))
})

test_that("the search is given what the service's time limit leaves after the fit", {
  withr::local_envvar(STANPUMPR_API_MAX_SECONDS = "20")
  got <- scheduleCaptured(scheduleRequest())
  # 20 s, less the fit and the margin kept for what follows
  expect_lt(got$timeLimit, 20 - TDM_API_SCHEDULE_MARGIN)
  expect_gt(got$timeLimit, 1)
  # with no time left for it, the search is not started
  withr::local_envvar(STANPUMPR_API_MAX_SECONDS = as.character(TDM_API_SCHEDULE_MARGIN))
  asked <- 0
  testthat::local_mocked_bindings(tdmSchedule = function(...) { asked <<- asked + 1; stop("asked") })
  scheduleRefused(scheduleRequest(), "to leave time for the schedule", 422L)
  expect_equal(asked, 0)
})

test_that("the router serves it, as JSON and as CSV", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  body <- function(r) jsonlite::fromJSON(paste(r$body, collapse = ""))
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/schedule", scheduleRequest())))
  expect_equal(r$status, 200L)
  expect_match(r$headers[["Content-Type"]], "application/json")
  out <- body(r)
  base <- scheduleBaseline()
  expect_equal(out$rows$Dose, base$rows$Dose)
  expect_equal(out$rows$Time, base$rows$Time)
  expect_equal(out$schedule$target$metric, "concentration")
  expect_setequal(names(out$timeseries), c("Time", "Concentration"))
  expect_setequal(names(out$metric), c("Time", "Value"))
  expect_length(out$caveats, 3)
  expect_true(out$estimate$updated)
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/schedule", scheduleRequest(),
                                            query = "format=csv")))
  expect_match(r$headers[["Content-Type"]], "text/csv")
  expect_match(paste(r$body, collapse = ""), "Concentration")
  r <- suppressMessages(pr$call(rookRequest("POST", "/tdm/v1/schedule",
                                            scheduleRequest(schedule = list(start = 10)))))
  expect_equal(r$status, 422L)
  expect_match(body(r)$error, "The schedule was refused", fixed = TRUE)
  r <- pr$call(rookRequest("POST", "/tdm/v1/schedule", scheduleRequest(schedule = list(roundTo = 25))))
  expect_equal(r$status, 400L)
  r <- pr$call(rookRequest("GET", "/tdm/v1/schedule"))
  expect_equal(r$status, 405L)
  expect_equal(r$headers[["Allow"]], "POST")
})
