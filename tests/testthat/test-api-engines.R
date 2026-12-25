# The gas engine's and therapeutic drug monitoring's HTTP APIs, and the one
# router that serves every API of the package (R/api-engines.R).  In process,
# on hand-built Rook requests (rookRequest(), helpers.R): no network.

apiTestPatient <- list(weight = 70, height = 170, age = 50, sex = "male")
apiTestGasDoses <- list(
  list(Drug = "ventilation", Time = 0, Dose = 6.2, Units = "L/min (FGC)"),
  list(Drug = "oxygen", Time = 0, Dose = 6, Units = "L/min"),
  list(Drug = "sevoflurane", Time = 0, Dose = 2, Units = "%"))
# each argument takes the place of the request's field (NULL removes it)
apiTestReplace <- function(request, ...)
{
  given <- list(...)
  for (k in names(given)) request[k] <- list(given[[k]])
  request[!vapply(request, is.null, logical(1))]
}
apiTestGasRequest <- function(...)
  apiTestReplace(list(patient = apiTestPatient, doses = apiTestGasDoses, duration = 10,
                      output = list(interval = 5)), ...)
# as a client's JSON arrives
asRequest <- function(x)
  apiParseRequest(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA)))

test_that("the gas API returns what simulateGasesBatch() returns", {
  out <- apiGasSimulate(asRequest(apiTestGasRequest()))
  DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                   Dose = c(6.2, 6, 2), Units = c("L/min (FGC)", "L/min", "%"))
  direct <- simulateGasesBatch(DT, data.frame(weight = 70), c(0, 5, 10),
                               age = 50, height = 170, sex = "male", adjustToFFM = TRUE)
  expect_equal(out$timeseries$Time, c(0, 5, 10))
  for (k in setdiff(names(direct), "run"))
    expect_equal(out$timeseries[[k]], direct[[k]], info = k)
  expect_equal(nrow(out$errors), 0)
  expect_gt(out$timeseries$sevoflurane.brain[3], 1)
})

test_that("each run takes its own parameters and settings, and a failed run is named", {
  out <- apiGasSimulate(asRequest(apiTestGasRequest(
    settings = list(altitude = 0),
    runs = list(list(lambda_blood.sevoflurane = 0.5), list(temperature = 32),
                list(Q_cardiac = -1)))))
  expect_equal(unique(out$timeseries$run), 1:3)
  expect_equal(out$meta$runs, 3)
  expect_equal(out$errors$run, 3L)
  expect_match(out$errors$message, "Q_cardiac")
  expect_true(all(is.na(out$timeseries$MAC[out$timeseries$run == 3])))
  # a lower blood:gas coefficient fills the alveoli faster
  base <- apiGasSimulate(asRequest(apiTestGasRequest()))
  expect_gt(out$timeseries$sevoflurane.alveolar[2], base$timeseries$sevoflurane.alveolar[2])
  # the request's own parameters are the run's when there are no runs
  own <- apiGasSimulate(asRequest(apiTestGasRequest(parameters = list(lambda_blood.sevoflurane = 0.5))))
  expect_equal(own$timeseries$sevoflurane.alveolar, out$timeseries$sevoflurane.alveolar[1:3])
})

test_that("the gas API refuses what it cannot run", {
  refused <- function(request, pattern, status = 400L) {
    e <- tryCatch(apiGasSimulate(asRequest(request)), error = function(e) e)
    expect_s3_class(e, "stanpumpr_api_error")
    expect_match(conditionMessage(e), pattern)
    expect_equal(e$status, status)
  }
  refused(apiTestGasRequest(duration = NULL), "duration")
  refused(apiTestGasRequest(duration = GAS_API_MAX_MINUTES + 1), "duration")
  refused(apiTestGasRequest(doses = list(list(Drug = "propofol", Time = 0, Dose = 1, Units = "mg"))),
          "not a setting of the gas engine")
  refused(apiTestGasRequest(doses = list(list(Drug = "sevoflurane", Time = 0, Dose = 2, Units = "mg"))),
          "units of sevoflurane")
  refused(apiTestGasRequest(runs = list(list(bogus = 1))), "bogus")
  refused(apiTestGasRequest(settings = list(lambda_blood.sevoflurane = 1)), "settings")
  # the work is counted in the engine's steps, about 640 a run at the default
  # step whatever the duration: 30 one-minute runs are over 15,000
  refused(apiTestGasRequest(duration = 1, runs = rep(list(list(temperature = 36)), 30)),
          "steps of the gas engine")
  refused(apiTestGasRequest(settings = list(step = 0)), "step")
  stopped <- apiTestGasDoses
  stopped[[3]]$stopTime <- 5
  refused(apiTestGasRequest(doses = stopped), "stopTime")
  refused(apiTestGasRequest(parameters = list(Q_cardiac = -1)), "Q_cardiac", 422L)
})

tdmTestRequest <- function(...)
  apiTestReplace(list(
    patient = apiTestPatient, duration = 48, timeUnit = "hours", output = list(interval = 12),
    doses = list(list(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg"),
                 list(Drug = "vancomycin", Time = 12, Dose = 1000, Units = "mg")),
    levels = list(list(Time = 11.5, Concentration = 14), list(Time = 23, Concentration = 22))),
    ...)

test_that("the TDM API's estimate is tdmEngineFit()'s", {
  out <- suppressMessages(apiTdmFit(asRequest(tdmTestRequest())))
  DT <- data.frame(Drug = "vancomycin", Time = c(0, 720), Dose = 1000, Units = "mg")
  direct <- suppressMessages(tdmEngineFit(
    "vancomycin", list(weight = 70, height = 170, age = 50, sex = "male"), DT,
    observations = data.frame(Drug = "vancomycin", Time = c(690, 1380), Concentration = c(14, 22)),
    maximum = 2880))
  b <- direct$drugs$vancomycin$bayesian
  expect_true(out$estimate$updated)
  expect_equal(out$estimate$clearance, b$clearance, tolerance = 1e-6)
  expect_equal(out$estimate$volume, b$volume, tolerance = 1e-6)
  expect_equal(out$estimate$levelsUsed, 2)
  # high levels: the patient clears less than the model's, and the
  # individual's curve is nearer each level than the population's
  expect_lt(out$estimate$clearance, 1)
  expect_true(all(abs(out$levels$Individual - out$levels$Concentration) <
                  abs(out$levels$Population - out$levels$Concentration)))
  expect_setequal(out$timeseries$Model, c("individual", "population"))
  expect_equal(out$levels$Time, c(690, 1380))
})

test_that("without levels the TDM API returns the population model, and says so", {
  out <- suppressMessages(apiTdmFit(asRequest(tdmTestRequest(levels = NULL))))
  expect_false(out$estimate$updated)
  expect_equal(unique(out$timeseries$Model), "population")
  sim <- apiSimulate(asRequest(list(
    patient = apiTestPatient, duration = 48, timeUnit = "hours", output = list(interval = 12),
    doses = tdmTestRequest()$doses)))
  expect_equal(out$timeseries$Plasma, sim$timeseries$Plasma, tolerance = 1e-8)
})

test_that("the TDM API refuses two drugs, a wrong drug and a bad level", {
  refused <- function(request, pattern) {
    e <- tryCatch(apiTdmFit(asRequest(request)), error = function(e) e)
    expect_s3_class(e, "stanpumpr_api_error")
    expect_match(conditionMessage(e), pattern)
  }
  two <- tdmTestRequest()
  two$doses[[2]]$Drug <- "gentamicin"
  refused(two, "one drug")
  refused(tdmTestRequest(drug = "gentamicin"), "`drug` is")
  refused(tdmTestRequest(levels = list(list(Time = 1, Concentration = -1))), "above 0")
  refused(tdmTestRequest(variability = list(clearance = 0)), "variability.clearance")
})

test_that("one router serves every API, from the repository's own entry point too", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  body <- function(r) jsonlite::fromJSON(paste(r$body, collapse = ""))
  for (path in c("/health", "/tci/v1/health", "/gas/v1/health", "/tdm/v1/health")) {
    r <- pr$call(rookRequest("GET", path))
    expect_equal(r$status, 200L, info = path)
    expect_equal(body(r)$status, "ok", info = path)
  }
  expect_match(paste(pr$call(rookRequest("GET", "/"))$body, collapse = ""), "Simulation API")
  expect_true("sevoflurane" %in% body(pr$call(rookRequest("GET", "/gas/v1/gases")))$Drug)
  expect_true("lambda_blood.sevoflurane" %in%
                body(pr$call(rookRequest("GET", "/gas/v1/parameters")))$parameters)
  drugs <- body(pr$call(rookRequest("GET", "/tdm/v1/drugs")))
  expect_true(any(drugs$TDMEngineR) && "vancomycin" %in% drugs$Drug)
  expect_true("propofol" %in% body(pr$call(rookRequest("GET", "/tci/v1/drugs")))$drugs$drug ||
                pr$call(rookRequest("GET", "/tci/v1/drugs"))$status == 200L)

  r <- pr$call(rookRequest("POST", "/simulate", list(
    patient = apiTestPatient, duration = 10, output = list(interval = 5),
    doses = list(list(Drug = "propofol", Time = 0, Dose = 100, Units = "mg")))))
  expect_equal(r$status, 200L)
  r <- pr$call(rookRequest("POST", "/gas/v1/simulate", apiTestGasRequest()))
  expect_equal(r$status, 200L)
  expect_equal(body(r)$timeseries$Time, c(0, 5, 10))
  r <- pr$call(rookRequest("POST", "/gas/v1/simulate", apiTestGasRequest(), query = "format=csv"))
  expect_match(r$headers[["Content-Type"]], "text/csv")
  expect_match(paste(r$body, collapse = ""), "sevoflurane.alveolar")

  # errors in the APIs' shape
  r <- pr$call(rookRequest("POST", "/gas/v1/simulate", "{bad"))
  expect_equal(r$status, 400L)
  expect_match(body(r)$error, "not valid JSON")
  r <- pr$call(rookRequest("POST", "/tdm/v1/fit", "a=1", contentType = "application/x-www-form-urlencoded"))
  expect_equal(r$status, 415L)
  expect_equal(pr$call(rookRequest("GET", "/gas/v1/nothing"))$status, 404L)
  expect_equal(pr$call(rookRequest("GET", "/tci/v1/nothing"))$status, 404L)
  expect_equal(pr$call(rookRequest("GET", "/nothing"))$status, 404L)

  # the file a host that publishes from git runs
  entry <- testthat::test_path("..", "..", "plumber.R")
  skip_if_not(file.exists(entry), "the repository's plumber.R is not in a built package")
  text <- readLines(entry)
  expect_true(any(grepl("stanpumpR::apiRouter(pr)", text, fixed = TRUE)))
  expect_true(any(grepl("@plumber", text, fixed = TRUE)))
})

# Devin's review of PR 1421, each finding reproduced before it was fixed.

test_that("a step given buys more runs, by the engine's own count", {
  # 30 runs of 10 minutes at a step of 1 minute are 300 steps
  out <- apiGasSimulate(asRequest(apiTestGasRequest(
    settings = list(step = 1), output = list(times = list(10)),
    runs = rep(list(list(temperature = 36)), 30))))
  expect_equal(out$meta$runs, 30)
  expect_equal(nrow(out$errors), 0)
})

test_that("a gas run is run to its duration whichever times are read", {
  short <- apiGasSimulate(asRequest(apiTestGasRequest(duration = 40, output = list(times = list(5, 10)))))
  whole <- apiGasSimulate(asRequest(apiTestGasRequest(duration = 40, output = list(times = list(5, 10, 40)))))
  expect_equal(short$timeseries$Time, c(5, 10))
  for (k in setdiff(names(short$timeseries), "run"))
    expect_identical(short$timeseries[[k]], whole$timeseries[[k]][1:2], info = k)
})

test_that("the TDM API refuses a dose field it does not read", {
  request <- tdmTestRequest()
  request$doses[[1]]$stopTime <- 1
  e <- tryCatch(apiTdmFit(asRequest(request)), error = function(e) e)
  expect_s3_class(e, "stanpumpr_api_error")
  expect_match(conditionMessage(e), "stopTime")
})

test_that("the TDM API's curves carry carbamazepine's autoinduction, as the fit does", {
  request <- list(
    patient = apiTestPatient, duration = 14, timeUnit = "days", output = list(interval = 1),
    doses = list(list(Drug = "carbamazepine", Time = 0, Dose = 200, Units = "mg PO bid")))
  out <- suppressMessages(apiTdmFit(asRequest(request)))
  induced <- suppressMessages(apiSimulate(asRequest(request)))
  plain <- suppressMessages(apiSimulate(asRequest(c(
    request, list(options = list(antiseizureInteractions = FALSE))))))
  own <- function(x) x$timeseries$Plasma[x$timeseries$Drug == "carbamazepine"]
  expect_equal(own(out), own(induced), tolerance = 1e-8)
  expect_gt(max(abs(own(induced) - own(plain)) / max(own(plain))), 0.02)
})

test_that("the body limit is 1 MB everywhere but the TCI API", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  big <- paste0('{"pad": "', strrep("x", 1.2e6), '"}')
  for (path in c("/gas/v1/simulate", "/tdm/v1/fit", "/simulate"))
    expect_equal(pr$call(rookRequest("POST", path, big))$status, 413L, info = path)
  # a pump's long history reaches the TCI API, which answers for itself
  expect_false(pr$call(rookRequest("POST", "/tci/v1/drugs/propofol/rate", big))$status == 413L)
  expect_equal(plumber::options_plumber()$plumber.maxRequestSize, TCI_API_MAX_BODY_BYTES)
})

# CodeRabbit's review of PR 1421, each finding reproduced before it was fixed.

test_that("the step budget counts the engine's intervals and their sub-steps", {
  # as the engine takes them: one interval, the ramp and then the step
  expect_equal(apiGasRunSteps(c(0, 60), 60), length(gasSubSteps(60, 60 / 601)))
  expect_equal(apiGasChangeTimes(c(5, 0, 5, 90, NA), 60), c(0, 5, 60))
  # the count is the engine's own: the points it returns, less the start and
  # the repeat at each change of setting
  DT <- data.frame(Drug = c("ventilation", "oxygen", "oxygen", "oxygen"), Time = c(0, 0, 3, 7),
                   Dose = c(6.2, 6, 2, 4), Units = c("L/min (FGC)", "L/min", "L/min", "L/min"))
  sim <- simulateGases(DT, weight = 70, maximum = 10, step = 5)
  counted <- apiGasRunSteps(apiGasChangeTimes(DT$Time, 10), 10, 5)
  expect_equal(length(unique(sim$results$Time)) - 1, counted)
  # a run that changes its setting every minute, at a step of the whole
  # duration, was charged one step and held the worker 37 s
  doses <- c(apiTestGasDoses[1],
             lapply(0:497, function(t) list(Drug = "oxygen", Time = t, Dose = 6 + (t %% 2) / 10,
                                            Units = "L/min")))
  e <- tryCatch(apiGasSimulate(asRequest(apiTestGasRequest(
    doses = doses, duration = 720, settings = list(step = 720), output = list(interval = 360),
    runs = rep(list(list(temperature = 36)), 2)))), error = function(e) e)
  expect_s3_class(e, "stanpumpr_api_error")
  expect_equal(e$status, 400L)
  expect_match(conditionMessage(e), "steps of the gas engine")
})

test_that("a step too small to count is refused before its steps are listed", {
  started <- Sys.time()
  for (request in list(apiTestGasRequest(duration = 720, settings = list(step = 1e-6)),
                       apiTestGasRequest(duration = 720, runs = list(list(step = 1e-6))))) {
    e <- tryCatch(apiGasSimulate(asRequest(request)), error = function(e) e)
    expect_s3_class(e, "stanpumpr_api_error")
    expect_match(conditionMessage(e), "steps of the gas engine")
  }
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 10)
})

test_that("one warning is an array, as none and several are", {
  one <- jsonlite::fromJSON(apiEngineJson(list(a = 1, warnings = "only one")), simplifyVector = FALSE)
  expect_type(one$warnings, "list")
  expect_equal(one$a, 1)
  none <- jsonlite::fromJSON(apiEngineJson(list(warnings = character(0))), simplifyVector = FALSE)
  expect_length(none$warnings, 0)
  expect_match(apiEngineJson(list(warnings = "only one")), '"warnings":["only one"]', fixed = TRUE)
})

test_that("a response past the host's limit is a 413 that says so", {
  skip_if_not_installed("plumber")
  expect_true(is.na(apiMaxResponseBytes("")))
  expect_true(is.na(apiMaxResponseBytes("abc")))
  expect_true(is.na(apiMaxResponseBytes("-5")))
  expect_equal(apiMaxResponseBytes("30000000"), 3e7)

  expect_null(apiResponseTooLarge("{}", NA_real_))
  expect_null(apiResponseTooLarge("{}", 100))
  expect_match(apiResponseTooLarge(as.raw(rep(1, 200)), 100), "delivers at most")
  expect_match(apiResponseTooLarge(strrep("a", 200), 100), "delivers at most")

  # through the router: the same request passes without a limit and is
  # refused under one smaller than its response
  body <- '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"duration":10,"doses":[{"Drug":"propofol","Time":0,"Dose":100,"Units":"mg"}]}'
  ask <- function() {
    router <- apiRouter()
    router$call(rookRequest("POST", "/simulate", body = body))
  }
  withr::with_envvar(setNames("", API_MAX_RESPONSE_ENV), {
    whole <- ask()
    expect_equal(whole$status, 200L)
  })
  withr::with_envvar(setNames("500", API_MAX_RESPONSE_ENV), {
    cut <- ask()
    expect_equal(cut$status, 413L)
    expect_match(cut$body, "delivers at most")
    # a small response on another prefix still passes, a large one does not
    expect_equal(apiRouter()$call(rookRequest("GET", "/gas/v1/health"))$status, 200L)
    expect_equal(apiRouter()$call(rookRequest("GET", "/gas/v1/parameters"))$status, 413L)
  })
})
