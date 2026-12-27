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
  expect_equal(got$reachBy, 60 * day)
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
