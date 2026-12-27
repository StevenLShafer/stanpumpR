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

# ChatGPT's audit of the live API at 90c8d70 (2026-12-26), each finding
# reproduced on that commit before it was fixed.  The requests are JSON text,
# as a client sends them: several of the defects were in what reading JSON
# into tables loses.

auditPatient <- '"patient":{"weight":70,"height":170,"age":50,"sex":"male"}'
auditSim <- function(doses = '[{"drug":"fentanyl","time":0,"dose":100,"units":"mcg"}]',
                     output = '"output":{"interval":5}', extra = "", patient = auditPatient)
  sprintf('{%s,"duration":10,"doses":%s,%s%s}', patient, doses, output, extra)
auditGas <- function(extra = "", settings = '"settings":{"step":1}')
  paste0('{', auditPatient, ',"duration":20,"doses":[',
         '{"Drug":"ventilation","Time":0,"Dose":6.2,"Units":"L/min (FGC)"},',
         '{"Drug":"oxygen","Time":0,"Dose":6,"Units":"L/min"},',
         '{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}],"output":{"interval":10},',
         settings, extra, '}')
auditTdm <- function(extra = "", doses = paste0(
    '[{"Drug":"vancomycin","Time":0,"Dose":1000,"Units":"mg"},',
    '{"Drug":"vancomycin","Time":12,"Dose":1000,"Units":"mg"}]'), output = '"output":{"interval":12}')
  sprintf('{%s,"timeUnit":"hours","duration":48,"doses":%s,%s%s}', auditPatient, doses, output, extra)
# refused by the parser, or (given the API's own function) by that API
auditRefused <- function(text, pattern, status = 400L, api = identity) {
  e <- tryCatch(api(apiParseRequest(text)), stanpumpr_api_error = function(e) e)
  expect_s3_class(e, "stanpumpr_api_error")
  expect_equal(e$status, status)
  expect_match(conditionMessage(e), pattern, fixed = TRUE)
}

test_that("a key written twice inside a row, a run or a multiplier is refused (S2, S3)", {
  # the first value silently won: 10 mcg or 100 mcg by the order of the keys
  auditRefused(auditSim('[{"drug":"fentanyl","time":0,"dose":10,"dose":100,"units":"mcg"}]'),
               "`dose` is given more than once")
  auditRefused(auditSim('{"drug":["fentanyl"],"time":[0],"dose":[10],"dose":[100],"units":["mcg"]}'),
               "`dose` is given more than once")
  auditRefused(auditSim(extra = ',"pkMultipliers":{"fentanyl":{"V1":0.5},"fentanyl":{"V1":2}}'),
               "`fentanyl` is given more than once")
  auditRefused(auditGas(',"runs":[{"endobronchial":true,"endobronchial":false}]'),
               "`endobronchial` is given more than once")
  auditRefused(auditTdm(',"levels":[{"Time":11.5,"Concentration":14,"Concentration":6}]'),
               "`Concentration` is given more than once")
  # an R caller's list
  expect_error(apiPkMultipliers(list(fentanyl = list(V1 = 0.5), fentanyl = list(V1 = 2)), "fentanyl"),
               "more than once", class = "stanpumpr_api_error")
  # one key once is read as before
  expect_type(apiParseRequest(auditSim()), "list")
})

test_that("true or false is not a number (S4, T1)", {
  auditRefused(auditSim('[{"drug":"fentanyl","time":0,"dose":true,"units":"mcg"}]'),
               "`doses` row 1: `dose` must be a number, not true or false.", api = apiSimulate)
  # beside a number in another row, where reading the table makes it 1
  auditRefused(auditSim('[{"drug":"fentanyl","time":0,"dose":5,"units":"mcg"},{"drug":"fentanyl","time":true,"dose":5,"units":"mcg"}]'),
               "`doses` row 2: `time` must be a number", api = apiSimulate)
  auditRefused(auditTdm(',"levels":[{"Time":4,"Concentration":true}]'),
               "`levels` row 1: `Concentration` must be a number", api = apiTdmFit)
  auditRefused(auditTdm(',"levels":[{"Time":4,"Concentration":3},{"Time":5,"Concentration":true}]'),
               "`levels` row 2: `Concentration` must be a number", api = apiTdmFit)
  # CodeRabbit on PR 1435: the Simulation API does not read `levels`, so it
  # names the field in `warnings` whatever is in it
  unread <- apiSimulate(apiParseRequest(auditSim(extra = ',"levels":[{"Concentration":true}]')))
  expect_true(any(grepl("levels", unread$warnings, fixed = TRUE)))
  expect_error(apiSimulate(apiParseRequest(sub('"age":50', '"age":true', auditSim()))),
               "patient.age must be a number, not true or false", class = "stanpumpr_api_error")
  expect_error(apiSimulate(apiParseRequest(sub('"duration":10', '"duration":true', auditSim()))),
               "not true or false", class = "stanpumpr_api_error")
  expect_error(apiGasSimulate(apiParseRequest(auditGas(',"parameters":{"Q_cardiac":true}'))),
               "parameters.Q_cardiac` must be a number, not true or false", fixed = TRUE, class = "stanpumpr_api_error")
  # an R caller's table
  expect_error(apiGasSimulate(apiTestGasRequest(doses = list(
    list(Drug = "ventilation", Time = 0, Dose = TRUE, Units = "L/min (FGC)")))),
    "not true or false", class = "stanpumpr_api_error")
  # a flag is still a flag
  expect_equal(nrow(apiGasSimulate(apiParseRequest(auditGas(',"runs":[{"endobronchial":true}]')))$errors), 0)
})

test_that("an array is not an object, and a null is not a run (S5, G3)", {
  # a patient in an array read as that patient, without the unknown-field warning
  auditRefused(sub('"patient":\\{[^}]*\\}', '"patient":[{"weight":70,"height":170,"age":50,"sex":"male","creatnine":3}]',
                   auditSim()), "`patient` must be a JSON object, not an array.", api = apiSimulate)
  auditRefused(auditSim(extra = ',"options":[]'), "`options` must be a JSON object", api = apiSimulate)
  auditRefused(auditSim(output = '"output":[]'), "`output` must be a JSON object", api = apiSimulate)
  auditRefused(sub('"patient":\\{[^}]*\\}', '"patient":[{"weight":70,"height":170,"age":50,"sex":"male"}]', auditGas()),
               "`patient` must be a JSON object", api = apiGasSimulate)
  auditRefused(auditTdm(',"variability":[]'), "`variability` must be a JSON object", api = apiTdmFit)
  # the gas API and the fit do not read `options`: named in `warnings`, not refused
  expect_true(any(grepl("options", apiGasSimulate(apiParseRequest(auditGas(',"options":[]')))$warnings, fixed = TRUE)))
  expect_error(apiSimulate(list(patient = data.frame(weight = 70, height = 170, age = 50, sex = "male"),
                                duration = 10, doses = list(list(drug = "fentanyl", time = 0, dose = 1, units = "mcg")))),
               "`patient` must be a JSON object", class = "stanpumpr_api_error")
  gasRefused <- function(text, pattern)
    expect_error(apiGasSimulate(apiParseRequest(text)), pattern, fixed = TRUE, class = "stanpumpr_api_error")
  gasRefused(auditGas(',"runs":[{},null,{}]'), "`runs[2]` must be an object")
  gasRefused(auditGas(',"runs":[null]'), "`runs[1]` must be an object")
  gasRefused(auditGas(',"runs":[{"temperature":null},{"temperature":37}]'), "`runs[1].temperature` is null")
  gasRefused(auditGas(settings = '"settings":{"step":1,"temperature":null}'), "`settings.temperature` is null")
  gasRefused(auditGas(settings = '"settings":[]'), "`settings` must be a JSON object")
  # Devin's review of PR 1435: beside a number in another run, `true` had
  # already become 1 by the time the run was read
  gasRefused(auditGas(',"runs":[{"Q_cardiac":true},{"Q_cardiac":4}]'),
             "`runs[1].Q_cardiac` must be a number, not true or false.")
  gasRefused(auditGas(',"runs":[{"temperature":37},{"temperature":false}]'),
             "`runs[2].temperature` must be a number")
  # and one API's field is only an unknown field to another, which warns of it
  other <- apiSimulate(apiParseRequest(auditSim(extra = ',"parameters":[],"runs":[null]')))
  expect_true(any(grepl("parameters", other$warnings, fixed = TRUE)))
  expect_error(apiGasSimulate(apiParseRequest(auditGas(',"runs":[]'))), "`runs` is empty",
               class = "stanpumpr_api_error")
  # an object of nothing is still a run with nothing changed
  out <- apiGasSimulate(apiParseRequest(auditGas(',"runs":[{},{}]')))
  expect_equal(sort(unique(out$timeseries$run)), 1:2)
})

test_that("a setting that would mask a run's model parameter is refused (G2, G4)", {
  # three runs sweeping Q_cardiac under settings.cardiacOutput came back identical
  expect_error(apiGasSimulate(apiParseRequest(auditGas(
    ',"runs":[{},{"Q_cardiac":3.5},{"Q_cardiac":7}]', '"settings":{"step":1,"cardiacOutput":4}'))),
    "Run 2 has both the setting `cardiacOutput` and the model parameter `Q_cardiac`",
    class = "stanpumpr_api_error")
  # the sweep the client meant, as the setting or as the parameter
  bySetting <- apiGasSimulate(apiParseRequest(auditGas(',"runs":[{"cardiacOutput":3.5},{"cardiacOutput":7}]')))
  expect_false(isTRUE(all.equal(bySetting$timeseries$PaO2[bySetting$timeseries$run == 1],
                                bySetting$timeseries$PaO2[bySetting$timeseries$run == 2])))
  # deadSpace is in both lists: both at once made a column `deadSpace.1`
  expect_error(apiGasSimulate(apiParseRequest(auditGas(
    ',"parameters":{"deadSpace":0.5}', '"settings":{"step":1,"deadSpace":0.2}'))),
    "`deadSpace` is given in both `settings` and `parameters`", class = "stanpumpr_api_error")
  expect_equal(nrow(apiGasSimulate(apiParseRequest(auditGas(
    settings = '"settings":{"step":1,"deadSpace":0.2}')))$errors), 0)
})

test_that("the gas pressure label says its own scale (G1)", {
  units <- apiGasSimulate(apiParseRequest(auditGas()))$meta$units$partialPressure
  expect_match(units, "713 mmHg", fixed = TRUE)
  expect_false(grepl("of one atmosphere$", units))
})

test_that("an interval error names a remedy the endpoint takes (G5, T4)", {
  gas <- function(interval) tryCatch(
    apiGasSimulate(apiParseRequest(sub('"interval":10', paste0('"interval":', interval), auditGas()))),
    stanpumpr_api_error = conditionMessage)
  expect_equal(gas("0"), "output.interval must be greater than 0.")
  expect_match(gas('"native"'), "no native grid", fixed = TRUE)
  tiny <- gas("1e-05")
  expect_match(tiny, "2000 times at most", fixed = TRUE)
  # the interval it names is one the endpoint accepts
  named <- as.numeric(sub("^.*\\((\\S+) minutes or more.*$", "\\1", tiny))
  expect_lte(floor(20 / named) + 2, 2000)
  expect_equal(nrow(apiGasSimulate(apiParseRequest(sub('"interval":10', paste0('"interval":', named),
                                                       auditGas())))$errors), 0)
  tdm <- function(interval) tryCatch(
    apiTdmFit(apiParseRequest(auditTdm(output = paste0('"output":{"interval":', interval, '}')))),
    stanpumpr_api_error = conditionMessage)
  expect_equal(tdm("0"), "output.interval must be greater than 0.")
  expect_match(tdm('"native"'), "no native grid", fixed = TRUE)
  # the Simulation API, which has one, still offers it
  expect_error(apiSimulate(apiParseRequest(auditSim(output = '"output":{"interval":0}'))),
               'or "native"', fixed = TRUE, class = "stanpumpr_api_error")
})

test_that("the fit says a dose after the end was ignored, and refuses an illicit drug without a false remedy (T2, T3)", {
  late <- apiTdmFit(apiParseRequest(auditTdm(doses = '[{"Drug":"vancomycin","Time":49,"Dose":1000,"Units":"mg"}]')))
  expect_true(all(late$timeseries$Plasma == 0))
  expect_true(any(grepl("after the end of the simulation are ignored", late$warnings, fixed = TRUE)))
  # a dose AT the end is given, and nothing is said
  atEnd <- apiTdmFit(apiParseRequest(auditTdm(doses = '[{"Drug":"vancomycin","Time":48,"Dose":1000,"Units":"mg"}]')))
  expect_false(any(grepl("after the end", atEnd$warnings, fixed = TRUE)))
  expect_gt(utils::tail(atEnd$timeseries$Plasma, 1), 0)
  e <- tryCatch(apiTdmFit(apiParseRequest(paste0(
    '{', auditPatient, ',"timeUnit":"hours","duration":24,"doses":[{"Drug":"carfentanil","Time":0,"Dose":1,"Units":"mcg"}],',
    '"options":{"allowIllicitDrugs":true}}'))), stanpumpr_api_error = conditionMessage)
  expect_match(e, "which this endpoint does not take", fixed = TRUE)
  expect_false(grepl("allowIllicitDrugs", e, fixed = TRUE))
  # the Simulation API, which has the option, still names it
  expect_error(apiSimulate(apiParseRequest(auditSim('[{"drug":"carfentanil","time":0,"dose":1,"units":"mcg"}]'))),
               "set options.allowIllicitDrugs to true", fixed = TRUE, class = "stanpumpr_api_error")
})

test_that("an estimate held at the lower limit is not said to be at 20 times (T7)", {
  fit <- apiTdmFit(apiParseRequest(auditTdm(
    ',"levels":[{"Time":11.5,"Concentration":14000},{"Time":23,"Concentration":22000}]')))
  expect_equal(fit$estimate$clearance, 1 / BAYES_FACTOR_LIMIT)
  limit <- grep("limit of the search", fit$warnings, value = TRUE)
  expect_length(limit, 1)
  expect_match(limit, "a 20th of the model's clearance or volume, or 20 times it", fixed = TRUE)
})

test_that("the format and the layout are read as HTTP and the guide say (S6, S7, S8)", {
  expect_equal(apiNegotiateFormat(accept = "text/csv"), "csv")
  expect_equal(apiNegotiateFormat(accept = "Text/CSV"), "csv")
  expect_equal(apiNegotiateFormat(accept = "application/json;q=0, text/csv"), "csv")
  expect_equal(apiNegotiateFormat(accept = "text/csv;q=0.2, application/xml;q=0.9"), "xml")
  expect_equal(apiNegotiateFormat(accept = "text/csv, application/json"), "csv")
  expect_equal(apiNegotiateFormat(accept = "*/*"), "json")
  # JSON refused by name and nothing else accepted: not JSON all the same
  # (Devin's review of PR 1435)
  refused <- tryCatch(apiNegotiateFormat(accept = "application/json;q=0"), stanpumpr_api_error = function(e) e)
  expect_equal(refused$status, 406L)
  expect_equal(apiNegotiateFormat(accept = "image/png"), "json")
  # CodeRabbit on PR 1435: a range is matched most specific first (the type,
  # `type/*`, `*/*`), and q=0 on the type itself refuses it under any wildcard
  expect_equal(apiNegotiateFormat(accept = "application/json;q=0, */*;q=0.1"), "csv")
  expect_equal(apiNegotiateFormat(accept = "application/json;q=0, text/*"), "csv")
  expect_equal(apiNegotiateFormat(accept = "application/json;q=0, application/*"), "xlsx")
  expect_equal(apiNegotiateFormat(accept = "text/*"), "csv")
  expect_equal(apiNegotiateFormat(accept = "application/*"), "json")
  expect_equal(apiNegotiateFormat(accept = "text/csv;q=0.5, */*;q=0.4"), "csv")
  expect_equal(apiNegotiateFormat(accept = "*/*;q=0.9, text/csv;q=0.5"), "json")
  none <- tryCatch(apiNegotiateFormat(accept = "*/*;q=0"), stanpumpr_api_error = function(e) e)
  expect_equal(none$status, 406L)
  expect_equal(apiNegotiateFormat(accept = "text/xml"), "xml")
  expect_equal(apiNegotiateFormat(accept = NULL), "json")
  expect_equal(apiNegotiateFormat(query = "xml", accept = "text/csv"), "xml")
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  header <- function(body, query = "") {
    res <- pr$call(rookRequest("POST", "/simulate", body, query = query))
    list(status = res$status, first = strsplit(as.character(res$body), "\n", fixed = TRUE)[[1]][1])
  }
  # `Output` is `output`, layout included
  wide <- header(auditSim(output = '"Output":{"layout":"wide","format":"csv","interval":5}'))
  expect_match(wide$first, "fentanyl Plasma", fixed = TRUE)
  # an unknown `output2` is not `output`
  long <- header(auditSim(output = '"output2":{"layout":"wide","interval":5}'), "?format=csv")
  expect_match(long$first, '"Drug","Time"', fixed = TRUE)
  # a query parameter does not excuse a duplicate in the body
  expect_equal(header(auditSim(output = '"output":{"layout":"wide","layout":"long","interval":5}'),
                      "?layout=wide&format=csv")$status, 400L)
})

test_that("a wrong method is a 405 in each API's own shape, with its Allow header (R5)", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  expect_false(plumber::options_plumber()$plumber.methodNotAllowed)
  ask <- function(method, path) {
    res <- pr$call(rookRequest(method, path, if (method == "POST") "{}"))
    list(status = res$status, allow = res$headers$Allow,
         body = jsonlite::fromJSON(res$body, simplifyVector = FALSE))
  }
  # the two TCI paths whose names the Simulation API also has
  for (path in c("/tci/v1/health", "/tci/v1/drugs", "/tci/v1/openapi.json")) {
    r <- ask("POST", path)
    expect_equal(r$status, 405L, info = path)
    expect_equal(r$allow, "GET", info = path)
    expect_equal(r$body$errors[[1]]$code, "METHOD_NOT_ALLOWED", info = path)
    expect_equal(r$body$apiVersion, TCI_API_VERSION, info = path)
  }
  expect_equal(ask("GET", "/tci/v1/drugs/propofol/rate")$allow, "POST")
  wrong <- list(c("POST", "/health", "GET"), c("GET", "/simulate", "POST"), c("POST", "/drugs", "GET"),
                c("POST", "/gas/v1/health", "GET"), c("POST", "/gas/v1/gases", "GET"),
                c("GET", "/gas/v1/simulate", "POST"), c("GET", "/tdm/v1/fit", "POST"),
                c("POST", "/tdm/v1/drugs", "GET"), c("POST", "/digests/v1/health", "GET"),
                c("POST", "/digests/v1/search", "GET"), c("POST", "/digests/v1/kinds", "GET"),
                c("POST", "/digests/v1/cards/1001354", "GET"))
  for (w in wrong) {
    r <- ask(w[1], w[2])
    expect_equal(r$status, 405L, info = w[2])
    expect_equal(r$allow, w[3], info = w[2])
    expect_match(r$body$error, "is not allowed on this path", fixed = TRUE, info = w[2])
    # every answer under the digests' prefix carries their notice
    expect_equal(is.null(r$body$notice), !startsWith(w[2], "/digests/"), info = w[2])
  }
  # the right method still answers
  expect_equal(ask("GET", "/health")$status, 200L)
  expect_equal(ask("GET", "/tci/v1/health")$status, 200L)
  expect_equal(ask("GET", "/gas/v1/health")$status, 200L)
  # and no such path is a 404, in JSON
  expect_equal(ask("GET", "/nothing")$status, 404L)
  expect_equal(ask("GET", "/gas/v1/nothing")$status, 404L)
  expect_equal(ask("GET", "/digests/v1/nothing")$body$notice, DIGEST_NOTICE)
})

test_that("a prefix without its slash is that API's (R3), and the digests' 413 has the notice (R2)", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  body <- function(res) jsonlite::fromJSON(res$body, simplifyVector = FALSE)
  bare <- pr$call(rookRequest("GET", "/tci/v1"))
  expect_equal(bare$status, 404L)
  expect_equal(body(bare)$errors[[1]]$code, "NOT_FOUND")
  for (prefix in c("/gas/v1", "/tdm/v1", "/digests/v1"))
    expect_equal(pr$call(rookRequest("GET", prefix))$status, 404L, info = prefix)
  expect_equal(body(pr$call(rookRequest("GET", "/digests/v1")))$notice, DIGEST_NOTICE)
  big <- paste0("{}", strrep(" ", 1e6))
  over <- pr$call(rookRequest("POST", "/digests/v1/search", big))
  expect_equal(over$status, 413L)
  expect_equal(body(over)$notice, DIGEST_NOTICE)
  expect_null(body(pr$call(rookRequest("POST", "/gas/v1/simulate", big)))$notice)
})

# ---- Gemini's API audit of 2026-12-26 (build a7ac4eb) ------------------------

geminiGas <- function(extra = "", output = '{"interval":10}') {
  apiParseRequest(paste0(
    '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"duration":20,',
    '"doses":[{"Drug":"ventilation","Time":0,"Dose":6.2,"Units":"L/min (FGC)"},',
    '{"Drug":"oxygen","Time":0,"Dose":6,"Units":"L/min"},',
    '{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}],',
    '"output":', output, ',"settings":{"step":1}', extra, '}'))
}

test_that("B1: an object or an array where a run's value belongs is refused, never dropped", {
  # read into a table, an object of two keys, an empty object and any object
  # under an unknown name were dropped, and the run was simulated at the
  # model's own cardiac output with a 200
  for (value in c('{"value":2.5,"units":"L/min"}', '{}', '{"value":2.5}', '[2.5,3]', '[]')) {
    expect_error(apiGasSimulate(geminiGas(paste0(',"runs":[{"Q_cardiac":', value, '}]'))),
                 "`runs[1].Q_cardiac` must be a single value", fixed = TRUE,
                 class = "stanpumpr_api_error")
  }
  expect_error(apiGasSimulate(geminiGas(',"runs":[{},{"bogus_param":{"a":1,"b":2}}]')),
               "`runs[2].bogus_param` must be a single value", fixed = TRUE)
  expect_error(apiGasSimulate(geminiGas(',"parameters":{"Q_cardiac":{"value":2.5,"units":"x"}}')),
               "`parameters.Q_cardiac` must be a single value", fixed = TRUE)
  # and a value that is one number still changes the run
  plain <- apiGasSimulate(geminiGas())$timeseries[["sevoflurane.alveolar"]]
  low <- apiGasSimulate(geminiGas(',"runs":[{"Q_cardiac":2.5}]'))$timeseries[["sevoflurane.alveolar"]]
  expect_gt(low[2], plain[2])
})

test_that("B2: a number is a time whatever way R would write it out", {
  # as.character() gives "5e-05" and "1e+05", which the reader of typed times
  # refused: a time under a ten-thousandth of the unit, and 100000.0
  expect_equal(apiTimes(c(0, 0.00005, 100000, 1e15), "minutes", "x"), c(0, 0.00005, 100000, 1e15))
  expect_equal(apiTimes(0.00005, "days", "x"), minutesInUnit(0.00005, "days"))
  expect_equal(apiTimes(c("5e-05", "1E+05", "1:30", " 7 "), "minutes", "x"), c(0.00005, 100000, 90, 7))
  expect_error(apiTimes(c(1, -1), "minutes", "x"), "row 2", class = "stanpumpr_api_error")
  expect_error(apiTimes(c(1, NA), "minutes", "x"), "row 2", class = "stanpumpr_api_error")
  expect_error(apiTimes(c("1", "-1e3"), "minutes", "x"), "row 2", class = "stanpumpr_api_error")
  expect_error(apiTimes(Inf, "minutes", "x"), class = "stanpumpr_api_error")
  sim <- function(time) apiSimulate(apiParseRequest(sprintf(paste0(
    '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"duration":200000,',
    '"doses":[{"drug":"fentanyl","time":0,"dose":100,"units":"mcg"},',
    '{"drug":"fentanyl","time":%s,"dose":100,"units":"mcg"}],"output":{"times":[0,%s]}}'), time, time)))
  expect_equal(sim("100000.0")$doses$Time, c(0, 100000))
  expect_equal(sim("1e5")$timeseries$Time, c(0, 100000))
  expect_equal(sim("0.00005")$doses$Time, c(0, 0.00005))
  expect_equal(nrow(apiGasSimulate(geminiGas(output = '{"times":[0,0.00005,10]}'))$timeseries), 3)
})

test_that("B3: too many output times are refused with the endpoint's own limit", {
  many <- paste(seq(0, 20, length.out = API_MAX_POINTS + 1), collapse = ",")
  expect_error(apiGasSimulate(geminiGas(output = paste0('{"times":[', many, ']}'))),
               paste("more than", GAS_API_MAX_TIMES, "times"), class = "stanpumpr_api_error")
})

test_that("B4: an inhaled agent sent to another endpoint is pointed to the gas API", {
  doses <- '"doses":[{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}]'
  patient <- '"patient":{"weight":70,"height":170,"age":50,"sex":"male"}'
  for (run in list(function() apiSimulate(apiParseRequest(paste0('{', patient, ',"duration":60,', doses, '}'))),
                   function() apiTdmFit(apiParseRequest(paste0('{', patient, ',"duration":60,', doses, ',"levels":[]}'))))) {
    message <- tryCatch(run(), error = conditionMessage)
    expect_match(message, "/gas/v1/simulate", fixed = TRUE)
    expect_no_match(message, "yet", fixed = TRUE)
  }
})

test_that("C3: the fit's levels come back in order of time", {
  fit <- apiTdmFit(apiParseRequest(paste0(
    '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"timeUnit":"hours","duration":24,',
    '"doses":[{"Drug":"vancomycin","Time":0,"Dose":1000,"Units":"mg"}],',
    '"levels":[{"Time":23,"Concentration":8},{"Time":11.5,"Concentration":14}]}')))
  expect_equal(fit$levels$Time, c(690, 1380))
  expect_equal(fit$levels$Concentration, c(14, 8))
})

test_that("A5: one past each of the gas API's limits is refused before a run is started", {
  runs <- paste0(',"runs":[', paste(rep("{}", GAS_API_MAX_RUNS + 1), collapse = ","), ']')
  expect_error(apiGasSimulate(geminiGas(runs)), "runs", class = "stanpumpr_api_error")
  times <- paste(seq(0, 20, length.out = GAS_API_MAX_TIMES + 1), collapse = ",")
  expect_error(apiGasSimulate(geminiGas(output = paste0('{"times":[', times, ']}'))),
               paste(GAS_API_MAX_TIMES, "times"), class = "stanpumpr_api_error")
  rows <- paste(rep('{"Drug":"oxygen","Time":0,"Dose":6,"Units":"L/min"}', MAX_DOSE_ROWS + 1), collapse = ",")
  request <- apiParseRequest(paste0(
    '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"duration":20,"doses":[', rows, ']}'))
  expect_error(apiGasSimulate(request), "rows", class = "stanpumpr_api_error")
})

# ---- Devin's API audit of 2026-12-26 (build e59fe92) -------------------------

test_that("a query string that cannot be decoded is the caller's, on every API (B2)", {
  skip_if_not_installed("plumber")
  pr <- apiRouter()
  for (path in c("/health", "/drugs", "/gas/v1/gases", "/tdm/v1/drugs")) {
    res <- pr$call(rookRequest("GET", path, query = "?x=a%00b"))
    expect_equal(res$status, 400L, info = path)
    expect_match(jsonlite::fromJSON(res$body)$error, "query string", info = path)
  }
  # the TCI API's codes are a closed list with none for this: its own shape
  res <- suppressMessages(pr$call(rookRequest("GET", "/tci/v1/drugs", query = "?x=%00")))
  expect_equal(res$status, 500L)
  expect_equal(jsonlite::fromJSON(res$body, simplifyVector = FALSE)$errors[[1]]$code, "INTERNAL")
  expect_true(apiQueryReadable("?q=100%25&x=a+b"))
  expect_true(apiQueryReadable(""))
  expect_false(apiQueryReadable("?q=%00"))
})

test_that("mannitol's Population beside a level is the model's mannitol on the patient's own gap (B1)", {
  fit <- function(a, b) apiTdmFit(apiParseRequest(sprintf(paste0(
    '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"timeUnit":"hours","duration":8,',
    '"doses":[{"Drug":"mannitol","Time":0,"Dose":50,"Units":"g/hr"},{"Drug":"mannitol","Time":1,"Dose":0,"Units":"g/hr"}],',
    '"levels":[{"Time":3,"Concentration":%s},{"Time":6,"Concentration":%s}]}'), a, b)))
  low <- fit(25, 18)
  high <- fit(80, 60)
  # the baseline is the patient's, so the column moves with the levels ...
  expect_gt(high$drug$BaselineGap, low$drug$BaselineGap + 10)
  # ... and less that baseline it is the population model's, whatever they are
  expect_equal(low$levels$Population - low$drug$BaselineGap,
               high$levels$Population - high$drug$BaselineGap, tolerance = 1e-9)
})

# ---- ChatGPT's security audit of 2026-12-26 (build 19989e4) ------------------

test_that("a model parameter far from the model's own value is refused (F1)", {
  # V_alveolar of 1e-100 L passed every check and cost 330 squarings a step:
  # 341 bytes held a worker of the public service 65 seconds
  expect_error(simulateGases(data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                                        Dose = c(6.2, 6, 2), Units = c("L/min (FGC)", "L/min", "%")),
                             weight = 70, maximum = 5, parameters = c(V_alveolar = 1e-100)),
               "V_alveolar.*outside")
  body <- getGasBody(70)
  inside <- function(p) expect_silent(gasParameterRange(body, checkGasParameters(p)))
  outside <- function(p, what) expect_error(gasParameterRange(body, checkGasParameters(p)), what)
  inside(c(V_alveolar = body$V_alveolar / GAS_PARAMETER_FACTOR_MAX))
  inside(c(V_alveolar = body$V_alveolar * GAS_PARAMETER_FACTOR_MAX))
  outside(c(V_alveolar = body$V_alveolar / GAS_PARAMETER_FACTOR_MAX * 0.99), "V_alveolar")
  outside(c(Q_cardiac = body$Q_cardiac * GAS_PARAMETER_FACTOR_MAX * 1.01), "Q_cardiac")
  outside(c(VO2 = 1e6), "VO2")
  outside(c(V_fat = 1e-9), "V_fat")
  sevoflurane <- getGasProperties()
  blood <- sevoflurane$lambda_blood[sevoflurane$gas == "sevoflurane"]
  inside(c(lambda_blood.sevoflurane = blood * 2))
  outside(c(lambda_blood.sevoflurane = blood * 1000), "lambda_blood.sevoflurane")
  outside(c(tg_brain.desflurane = 1e-50), "tg_brain.desflurane")
  expect_error(apiGasSimulate(geminiGas(',"runs":[{"cardiacOutput":1e200}]')), "cardiacOutput",
               class = "stanpumpr_api_error")
  expect_error(apiGasSimulate(geminiGas(',"runs":[{"cardiacOutput":0.001}]')), "cardiacOutput",
               class = "stanpumpr_api_error")
  # through the API the run is refused, and the request with it
  expect_error(apiGasSimulate(geminiGas(',"parameters":{"V_alveolar":1e-100}')),
               "V_alveolar", class = "stanpumpr_api_error")
})

test_that("a request's work is stopped at the service's time limit, where it has one", {
  expect_true(is.na(apiMaxSeconds("")))
  expect_true(is.na(apiMaxSeconds("abc")))
  expect_true(is.na(apiMaxSeconds("0")))
  expect_equal(apiMaxSeconds("55"), 55)
  # no limit: the work is run as it is
  expect_equal(apiTimeLimited(function() 3, limit = NA_real_), 3)
  spin <- function() { A <- diag(4); repeat A <- A %*% A }
  started <- Sys.time()
  e <- tryCatch(apiTimeLimited(spin, limit = 0.5), error = function(e) e)
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 5)
  expect_match(conditionMessage(e), API_TIME_LIMIT_TEXT, fixed = TRUE)
  # R clears the limit as it raises it, so work that catches the error and
  # returns late is refused all the same, and code that catches a run's error
  # passes this one on
  late <- function() { tryCatch(spin(), error = function(e) NULL); "finished" }
  e <- tryCatch(apiTimeLimited(late, limit = 0.5), error = function(e) e)
  expect_s3_class(e, "error")
  expect_true(isTimeLimitError(e))
  expect_false(isTimeLimitError(simpleError("the gas engine could not run")))
  # and the limit is gone afterwards
  expect_equal({ Sys.sleep(0.7); sum(1:10) }, 55)
  # sent as a 422 that says how to ask for less; any other error is itself
  sent <- apiTimeLimitError(e, limit = 55)
  expect_s3_class(sent, "stanpumpr_api_error")
  expect_equal(sent$status, 422L)
  expect_match(conditionMessage(sent), "(55 s)", fixed = TRUE)
  other <- simpleError("something else")
  expect_identical(apiTimeLimitError(other), other)
})

test_that("the time limit answers through the router, and a repeated query parameter is refused", {
  skip_if_not_installed("plumber")
  withr::local_envvar(STANPUMPR_API_MAX_SECONDS = "1")
  pr <- apiRouter()
  slow <- paste0('{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"doses":[',
                 '{"Drug":"ventilation","Time":0,"Dose":6.2,"Units":"L/min (FGC)"},',
                 '{"Drug":"oxygen","Time":0,"Dose":6,"Units":"L/min"},',
                 '{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}],"duration":600,',
                 '"settings":{"step":0.05}}')
  started <- Sys.time()
  res <- suppressMessages(pr$call(rookRequest("POST", "/gas/v1/simulate", slow)))
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 20)
  expect_equal(res$status, 422L)
  expect_match(jsonlite::fromJSON(res$body)$error, "took longer than this service gives one request (1 s)", fixed = TRUE)
  # the next request is answered: the limit was the last request's
  expect_equal(pr$call(rookRequest("GET", "/gas/v1/health"))$status, 200L)
  withr::local_envvar(STANPUMPR_API_MAX_SECONDS = "")
  quick <- '{"patient":{"weight":70,"height":170,"age":50,"sex":"male"},"doses":[{"Drug":"propofol","Time":0,"Dose":100,"Units":"mg"}],"duration":10}'
  for (query in c("?format=csv&format=json", "?layout=wide&layout=long")) {
    res <- pr$call(rookRequest("POST", "/simulate", quick, query = query))
    expect_equal(res$status, 400L, info = query)
    expect_match(jsonlite::fromJSON(res$body)$error, "more than once", info = query)
  }
  res <- pr$call(rookRequest("POST", "/gas/v1/simulate", slow, query = "?format=csv&format=json"))
  expect_equal(res$status, 400L)
  expect_equal(pr$call(rookRequest("POST", "/simulate", quick, query = "?format=json"))$status, 200L)
})

# ---- ChatGPT's second security audit, 2026-12-27 (build e5e23ac) -------------

secondAuditPatient <- '"patient":{"weight":70,"height":170,"age":50,"sex":"male"}'

test_that("a cell that is an array or an object is refused beside ordinary rows (F2)", {
  # `[true]` beside a number in another row came out as 1: a dose of 1 mg, a
  # dose at 1 minute, a level of 1 mcg/mL that entered the fit, each with 200
  sim <- function(doses) apiSimulate(apiParseRequest(paste0(
    '{', secondAuditPatient, ',"duration":1,"doses":', doses, ',"output":{"times":[0,1]}}')))
  expect_error(sim('[{"Drug":"propofol","Time":0,"Dose":[true],"Units":"mg"},{"Drug":"propofol","Time":1,"Dose":100,"Units":"mg"}]'),
               "row 1: `Dose` must be a single value", class = "stanpumpr_api_error")
  expect_error(sim('[{"Drug":"propofol","Time":0,"Dose":100,"Units":"mg"},{"Drug":"propofol","Time":[true],"Dose":100,"Units":"mg"}]'),
               "row 2: `Time` must be a single value", class = "stanpumpr_api_error")
  expect_error(sim('[{"Drug":"propofol","Time":0,"Dose":[5],"Units":"mg"},{"Drug":"propofol","Time":1,"Dose":100,"Units":"mg"}]'),
               "row 1: `Dose` must be a single value", class = "stanpumpr_api_error")
  expect_error(sim('[{"Drug":["propofol"],"Time":0,"Dose":5,"Units":"mg"},{"Drug":"propofol","Time":1,"Dose":100,"Units":"mg"}]'),
               "row 1: `Drug` must be a single value", class = "stanpumpr_api_error")
  # a table written as columns
  expect_error(sim('{"Drug":["propofol","propofol"],"Time":[0,1],"Dose":[[true],100],"Units":["mg","mg"]}'),
               "row 1: `Dose` must be a single value", class = "stanpumpr_api_error")
  expect_equal(sim('{"Drug":["propofol","propofol"],"Time":[0,1],"Dose":[50,100],"Units":["mg","mg"]}')$doses$Dose,
               c(50, 100))
  # the gas engine's table and the fit's levels
  expect_error(apiGasSimulate(apiParseRequest(paste0(
    '{', secondAuditPatient, ',"duration":10,"doses":[{"Drug":"ventilation","Time":0,"Dose":6.2,"Units":"L/min (FGC)"},',
    '{"Drug":"oxygen","Time":0,"Dose":[true],"Units":"L/min"},{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}],',
    '"output":{"times":[0,10]},"settings":{"step":1}}'))),
    "row 2: `Dose` must be a single value", class = "stanpumpr_api_error")
  expect_error(apiTdmFit(apiParseRequest(paste0(
    '{', secondAuditPatient, ',"timeUnit":"hours","duration":48,"doses":[{"Drug":"vancomycin","Time":0,"Dose":1000,"Units":"mg"}],',
    '"levels":[{"Time":11.5,"Concentration":[true]},{"Time":23,"Concentration":22}],"output":{"times":[0,12]}}'))),
    "`levels` row 1: `Concentration` must be a single value", class = "stanpumpr_api_error")
})

test_that("an output time is a number or a string, one to an element (F4)", {
  sim <- function(times) apiSimulate(apiParseRequest(paste0(
    '{', secondAuditPatient, ',"duration":1,"doses":[{"Drug":"propofol","Time":0,"Dose":100,"Units":"mg"}],',
    '"output":{"times":', times, '}}')))$timeseries$Time
  # [true, 0] was read as 0 and 1 minute
  expect_error(sim("[true,0]"), "not true or false", class = "stanpumpr_api_error")
  expect_error(sim("[0,false]"), "not true or false", class = "stanpumpr_api_error")
  expect_error(sim("[[0],[1]]"), "single times", class = "stanpumpr_api_error")
  expect_error(sim('{"a":0}'), "not an object", class = "stanpumpr_api_error")
  expect_equal(sim("[0,1]"), c(0, 1))
  expect_equal(sim('[0,"1"]'), c(0, 1))
  expect_equal(sim("1"), 1)
  expect_error(apiGasSimulate(geminiGas(output = '{"times":[true,0]}')), "not true or false",
               class = "stanpumpr_api_error")
  expect_error(apiTdmFit(apiParseRequest(paste0(
    '{', secondAuditPatient, ',"timeUnit":"hours","duration":48,"doses":[{"Drug":"vancomycin","Time":0,"Dose":1000,"Units":"mg"}],',
    '"levels":[],"output":{"times":[true,0]}}'))), "not true or false", class = "stanpumpr_api_error")
})

test_that("a body with an escaped NUL is refused, never read as the text before it (F3)", {
  # "propofol\u0000system" was read as propofol and simulated with 200
  expect_true(apiEscapedNul('{"a":"x\\u0000y"}'))
  expect_true(apiEscapedNul('{"a":"x\\\\\\u0000y"}'))     # an escaped backslash, then the NUL
  expect_false(apiEscapedNul('{"a":"x\\\\u0000y"}'))      # a backslash, then the text u0000
  expect_false(apiEscapedNul('{"a":"x\\u0001y","b":"u0000"}'))
  body <- function(drug) paste0('{', secondAuditPatient, ',"duration":1,"doses":[{"Drug":"', drug,
                                '","Time":0,"Dose":100,"Units":"mg"}],"output":{"times":[0,1]}}')
  expect_error(apiParseRequest(body("propofol\\u0000system")), "NUL", class = "stanpumpr_api_error")
  expect_equal(apiSimulate(apiParseRequest(body("propofol")))$doses$Drug, "propofol")
  expect_error(apiParseRequest('{"doses":[{"Drug":"oxygen\\u0000system"}]}'), "NUL",
               class = "stanpumpr_api_error")
})

test_that("the rows of a gas answer are bounded before anything is run (F1)", {
  # 500 runs read at 2,000 times over a hundredth of a minute kept every
  # other bound and asked for a million rows; the host answered a bare 503
  many <- paste0("[", paste(sprintf("%.10f", 0.01 * (0:1999) / 1999), collapse = ","), "]")
  request <- function(runs) apiParseRequest(paste0(
    '{', secondAuditPatient, ',"duration":0.01,"doses":[{"Drug":"ventilation","Time":0,"Dose":6.2,"Units":"L/min (FGC)"},',
    '{"Drug":"oxygen","Time":0,"Dose":6,"Units":"L/min"},{"Drug":"sevoflurane","Time":0,"Dose":2,"Units":"%"}],',
    '"output":{"times":', many, '},"settings":{"step":720},"runs":[', paste(rep("{}", runs), collapse = ","), ']}'))
  started <- Sys.time()
  expect_error(apiGasSimulate(request(500)), "1,000,000 rows", class = "stanpumpr_api_error")
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 10)
  expect_error(apiGasSimulate(request(26)), "52,000 rows", class = "stanpumpr_api_error")
  expect_equal(GAS_API_MAX_ROWS, 50000L)
  # at the bound it runs
  expect_equal(nrow(apiGasSimulate(request(25))$timeseries), 50000L)
})

test_that("the arterial oxygen's reading passes the request's time limit on", {
  # caught there, R having cleared the limit, the batch ran on unbounded
  local_mocked_bindings(gasArterialOxygen = function(sim) stop("reached elapsed time limit"))
  gases <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                      Dose = c(6.2, 6, 2), Units = c("L/min (FGC)", "L/min", "%"))
  expect_error(simulateGasesBatch(gases, data.frame(weight = 70), times = c(0, 5), step = 1),
               "elapsed time limit")
  # any other failure is the run's own, recorded and not thrown
  local_mocked_bindings(gasArterialOxygen = function(sim) stop("something else"))
  out <- simulateGasesBatch(gases, data.frame(weight = 70), times = c(0, 5), step = 1)
  expect_equal(attr(out, "errors")[[1]], "something else")
})


# Steven L. Shafer, 2026-12-27: the sites are to be found by search engines.
test_that("/robots.txt lets every crawler read everything", {
  skip_if_not_installed("plumber")
  r <- apiRouter()$call(rookRequest("GET", "/robots.txt"))
  expect_equal(r$status, 200L)
  expect_match(r$headers[["Content-Type"]], "text/plain", fixed = TRUE)
  body <- paste(as.character(r$body), collapse = "")
  expect_match(body, "User-agent: *", fixed = TRUE)
  expect_match(body, "Allow: /", fixed = TRUE)
  expect_false(grepl("Disallow", body, fixed = TRUE))
  head <- apiRouter()$call(rookRequest("HEAD", "/robots.txt"))
  expect_equal(head$status, 200L)
  expect_true(!nzchar(paste(as.character(head$body), collapse = "")))
  # Nothing else at that depth is taken for it.
  expect_equal(apiRouter()$call(rookRequest("GET", "/robots.txt.bak"))$status, 404L)
})
