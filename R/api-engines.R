# The HTTP APIs of the gas engine and of therapeutic drug monitoring, and the
# one router that serves every API of the package
#
# stanpumpR had two HTTP APIs written and none hosted: the Simulation API
# (R/api.R, inst/plumber/plumber.R) and the TCI API (R/tci-api.R).  The gas
# engine had an R API and deliberately no HTTP endpoint (R/gasEngineApi.R:
# "the Simulation API's host rule"), and TDMEngineR had none, because
# shinyapps.io serves only Shiny apps.  With the three apps on Posit Connect
# Cloud (Steven L. Shafer, 2026-12-25: "All have now migrated to
# connect.posit.cloud.  Can we now implement the API?") this file was written
# for that host, which turned out to publish no R content but Shiny apps
# (its user guide: "Shiny for R is the only R application type on Connect
# Cloud"; found at the publish form, the day the router merged).  The
# service runs instead as a container on Google Cloud Run, his choice of the
# same day (deploy/cloudrun/, docs/api-hosting.md).  This file adds:
#
#   * apiGasSimulate(): POST /gas/v1/simulate, one or many runs of the gas
#     engine, through simulateGasesBatch() and so through simulateGases(),
#     the engine GasEngineR and stanpumpR run;
#   * apiTdmFit(): POST /tdm/v1/fit, the Bayesian update of one drug in one
#     patient from measured levels, through tdmEngineFit(), the function
#     TDMEngineR's page calls, so the page and the API give the same numbers;
#   * apiTdmAttainment(): POST /tdm/v1/attainment, the probability of target
#     attainment, through targetAttainment(), the calculation of the app's
#     panel: a priori, with no measured level (added 2026-12-27);
#   * apiTdmSchedule(): POST /tdm/v1/schedule, the fit and then a dose
#     schedule that holds a target, through tdmSchedule(), the engine of
#     TDMEngineR's Suggest a schedule (added 2026-12-27);
#   * apiRouter() / run_apis(): the Simulation API at /, the TCI API at
#     /tci/v1, and these two, in ONE plumber router, which the repository's
#     root plumber.R hands a host that publishes from git.
#
# Like the Simulation API, each takes the request as jsonlite::fromJSON(txt)
# gives it, raises a `stanpumpr_api_error` (apiError()) for a request that is
# wrong, and returns a list the HTTP layer writes as JSON.  Within /gas/v1
# and /tdm/v1 only add, never change a meaning.
# One exception, a dated correction (Steven L. Shafer, 2026-12-26): a level of
# an osmotic agent (mannitol) in /tdm/v1/fit is its osmolar gap, where until
# that day it was the serum osmolality, which could not move the estimate
# (R/osmolarGap.R).  No new version and no opt-in; not a precedent.

GAS_API_VERSION <- "1"
TDM_API_VERSION <- "1"

# The gas engine's bounds.  A worker answers one request at a time, so the
# work one request may ask for is bounded, and in the engine's own STEPS, not
# in minutes.  The engine advances each interval between two changes of
# setting on its own, in sub-steps that start short and grow to `step`
# (gasSubSteps()); with no `step` given, its step is the duration over its
# resolution, so a one-minute run costs what an hour's does: about 640 steps
# with one change of setting, about 1.5 s here.  apiGasRunSteps() counts them
# as the engine takes them.  15,000 steps is 23 such runs, about 40 s, or
# about 140 one-hour runs at a step of 1 minute.  (Until Devin's review of
# PR 1421 the bound was run-minutes, which let 500 one-minute runs, some
# twelve minutes of one worker, through; until CodeRabbit's it was
# duration / step, which charged a run with 499 changes of setting and a step
# of 720 minutes one step where the engine took 13,000, 37 s here.)
GAS_API_MAX_MINUTES <- 720         # GasEngineR's own 12 hours
GAS_API_MAX_RUNS <- 500L
GAS_API_MAX_STEPS <- 15000
GAS_API_MAX_TIMES <- 2000L
# Runs x times read, the rows of the answer.  Each bound above was kept by a
# request of 500 runs read at 2,000 times over a hundredth of a minute, a
# million rows: about 275 bytes a row as JSON, so 275 MB built in a 1 GiB
# instance before the response's own limit could refuse it, and the host
# answered a bare 503 after 33 and 40 seconds (ChatGPT's second security
# audit, 2026-12-27, F1; measured here at 27 MB for 100,000 rows).  50,000
# rows is about 14 MB with one agent.
GAS_API_MAX_ROWS <- 50000L
# A body over this is refused: a dose table of at most MAX_DOSE_ROWS rows is
# far smaller.  The TCI API's own bound is its 20,000 history events
# (TCI_API_MAX_HISTORY), which at about 150 bytes each need more room.
API_MAX_BODY_BYTES <- 1e6
TCI_API_MAX_BODY_BYTES <- 8e6

GAS_API_REQUEST_FIELDS <- c("patient", "doses", "duration", "output", "settings",
                            "parameters", "runs")
GAS_API_PATIENT_FIELDS <- c("weight", "height", "age", "sex", "weightUnit", "heightUnit",
                            "ageUnit", "adjustToFFM")
GAS_API_OUTPUT_FIELDS <- c("times", "interval")
# the cardiac outputs the gas API takes as a setting, L/min
GAS_API_CARDIAC_OUTPUT <- c(0.01, 100)
# The settings of simulateGases() a request may give, each one value for the
# whole run (a physiology event table is not offered in version 1)
GAS_API_SETTINGS <- c("temperature", "altitude", "haemoglobin", "shunt", "endobronchial",
                      "ieRatio", "metabolism", "respiratoryQuotient", "bicarbonate",
                      "deadSpace", "cardiacOutput", "step")
GAS_API_FLAG_SETTINGS <- "endobronchial"

TDM_API_REQUEST_FIELDS <- c("drug", "patient", "doses", "levels", "duration", "timeUnit",
                            "variability", "output")
TDM_API_LEVEL_FIELDS <- c("Time", "Concentration")
TDM_API_VARIABILITY_FIELDS <- c("clearance", "volume", "residual")
TDM_API_OUTPUT_FIELDS <- c("times", "interval")

apiMeta <- function(version, ...)
{
  c(list(apiVersion = version,
         stanpumpRVersion = as.character(utils::packageVersion("stanpumpR")),
         build = stanpumpRBuild()$commit,
         generated = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
         timeUnit = "minutes"),
    list(...))
}

# ---- The gas engine ------------------------------------------------------

# The gases a request may set, with the units each takes
apiGasCatalog <- function(drugDefaults = getDrugDefaultsGlobal())
{
  dd <- drugDefaults[isGasDrug(drugDefaults$Drug), , drop = FALSE]
  units <- lapply(dd$Units, function(u) { u <- unlist(u); u[!is.na(u) & nzchar(u)] })
  keep <- vapply(units, length, 1L) > 0
  out <- data.frame(Drug = dd$Drug[keep],
                    Units = vapply(units[keep], paste, character(1), collapse = ","),
                    stringsAsFactors = FALSE, row.names = NULL)
  out[order(tolower(out$Drug), method = "radix"), , drop = FALSE]
}

# A dose-row field the service does not read (a "stopTime" on an infusion)
# would vanish while the client believes it took effect, and change the
# regimen run, so it is refused, as the Simulation API refuses it by default
# (Devin's review of PR 1421: the TDM fit ran an infusion on past its
# "stopTime").
apiRefuseUnknownDoseFields <- function(doses)
{
  unknown <- apiUnknownFields(apiTableFields(doses), API_DOSE_FIELDS, "`doses`")
  if (!is.null(unknown))
    apiError(sub(" ignored: ", " refused: ", unknown, fixed = TRUE),
             " The service reads only Drug, Time, Dose and Units (an infusion or a setting is ",
             "stopped by a row of 0). Remove the field.")
  invisible(NULL)
}

# The times at which the engine starts a new interval: every row's, 0 and the
# end (advanceClosedFormGas()'s `changes`)
apiGasChangeTimes <- function(times, maximum)
{
  times <- suppressWarnings(as.numeric(times))
  sort(unique(c(0, times[is.finite(times) & times >= 0 & times <= maximum], maximum)))
}

# The engine's sub-steps for one run, counted as it takes them: each interval
# on its own, the ramp started afresh at each (the engine carries it on only
# across a row that repeats the settings in force, so this is never less)
apiGasRunSteps <- function(changeTimes, maximum, step = NULL)
{
  dt <- if (is.null(step)) maximum / formals(advanceClosedFormGas)$resolution else step
  sum(vapply(diff(changeTimes), function(len) length(gasSubSteps(len, dt)), numeric(1)))
}

# The gas rows of a request, times in minutes
apiGasDoses <- function(doses, maximum)
{
  apiRefuseUnknownDoseFields(doses)
  DT <- apiTable(doses, "`doses`", API_DOSE_FIELDS)
  if (nrow(DT) == 0) apiError("`doses` is empty: give at least a ventilation row and a fresh gas.")
  if (nrow(DT) > MAX_DOSE_ROWS) apiError("`doses` has more than ", MAX_DOSE_ROWS, " rows.")
  catalog <- apiGasCatalog()
  DT$Drug <- trimws(as.character(DT$Drug))
  DT$Units <- trimws(as.character(DT$Units))
  if (is.logical(DT$Dose) && any(!is.na(DT$Dose)))
    apiError("`doses` row ", which(!is.na(DT$Dose))[1], ": `Dose` must be a number, not true or false.")
  dose <- suppressWarnings(as.numeric(DT$Dose))
  for (i in seq_len(nrow(DT))) {
    row <- match(DT$Drug[i], catalog$Drug)
    if (is.na(row))
      apiError("`doses` row ", i, ": '", DT$Drug[i], "' is not a setting of the gas engine. ",
               "GET /gas/v1/gases lists them; intravenous drugs are simulated by POST /simulate.")
    allowed <- strsplit(catalog$Units[row], ",", fixed = TRUE)[[1]]
    if (is.na(DT$Units[i]) || !DT$Units[i] %in% allowed)
      apiError("`doses` row ", i, ": the units of ", DT$Drug[i], " are: ",
               paste(allowed, collapse = ", "), ".")
    if (!is_valid_number(dose[i], 0, MAX_DOSE_VALUE))
      apiError("`doses` row ", i, ": dose '", DT$Dose[i], "' must be a non-negative number.")
  }
  DT$Dose <- dose
  DT$Time <- apiTimes(DT$Time, "minutes", "`doses`")
  DT <- DT[order(DT$Time), , drop = FALSE]
  rownames(DT) <- NULL
  DT
}

# The gas request as it was sent (apiParseRequest() keeps it), for what
# reading `runs` into a table loses: a null among the runs or inside one
# reads as nothing given (ChatGPT's API audit, 2026-12-26, G3), and `true`
# for a number becomes 1 as soon as another run gives the same name a number
# (`[{"Q_cardiac": true}, {"Q_cardiac": 4}]` was run at 1 L/min; Devin's
# review of PR 1435).  NULL for an R caller's list, which has lost nothing.
apiGasShape <- function(sent)
{
  if (!is.list(sent) || is.null(names(sent))) return(invisible(NULL))
  key <- function(s) gsub("[_ .]", "", tolower(s))
  isObject <- function(x) is.list(x) && !is.null(names(x))
  values <- function(x, where, inherit) {
    for (k in names(x)) {
      if (is.null(x[[k]]))
        apiError("`", where, ".", k, "` is null; leave it out", inherit, ".")
      # an object or an array is not one value.  Read into a table, a run's
      # object of two keys (`{"value": 2.5, "units": "L/min"}`), an empty
      # one, and any object under a name the API does not know were dropped
      # without a word, and the run was simulated at the model's own value
      # with a 200 (Gemini's API audit, 2026-12-26, B1)
      if (is.list(x[[k]]) || length(x[[k]]) != 1)
        apiError("`", where, ".", k, "` must be a single value, not an object or an array.")
      if (is.logical(x[[k]]) && !k %in% GAS_API_FLAG_SETTINGS)
        apiError("`", where, ".", k, "` must be a number, not true or false.")
    }
  }
  for (i in seq_along(sent)) {
    name <- names(sent)[i]
    value <- sent[[i]]
    if (key(name) %in% c("settings", "parameters")) {
      if (is.list(value) && is.null(names(value)))
        apiError("`", name, "` must be a JSON object, not an array.")
      if (isObject(value)) values(value, name, ", or give it a value")
    }
    if (key(name) == "runs" && is.list(value) && is.null(names(value)))
      for (r in seq_along(value)) {
        where <- paste0(name, "[", r, "]")
        if (!isObject(value[[r]]))
          apiError("`", where, "` must be an object (`{}` for a run with nothing changed).")
        values(value[[r]], where, " to take the request's own value")
      }
  }
  invisible(NULL)
}

# One object of named numbers (a run's parameters or a request's settings)
apiGasNumbers <- function(x, what, allowed)
{
  x <- apiObject(x, what)
  if (length(x) == 0) return(list())
  unknown <- setdiff(names(x), allowed)
  if (length(unknown))
    apiError("`", what, "` does not take ", paste0("`", unknown, "`", collapse = ", "),
             ". GET /gas/v1/parameters lists what it takes.")
  if (anyDuplicated(names(x))) apiError("`", what, "` gives a name twice.")
  out <- list()
  for (k in names(x)) {
    out[[k]] <- if (k %in% GAS_API_FLAG_SETTINGS) apiFlag(x[[k]], paste0(what, ".", k))
                else apiNumber(x[[k]], paste0(what, ".", k))
  }
  out
}

#' Run the gas engine for an API request
#'
#' The work behind `POST /gas/v1/simulate`: one run of the gas engine, or one
#' run per element of `runs`, each read at the same times.  It is
#' [simulateGasesBatch()], and so [simulateGases()], with the request checked
#' first.
#'
#' @param request the request as a list (a parsed JSON object): `patient`
#'   (weight, height, age, sex), `doses` (the gas rows: Drug, Time in minutes,
#'   Dose, Units), `duration` in minutes, and optionally `output` (`times` or
#'   `interval`), `settings` (one value each of temperature, altitude and the
#'   other whole-run settings), `parameters` (the model's own parameters, as
#'   `simulateGases(parameters =)` takes them) and `runs` (an array of
#'   objects, each a run's `parameters` and `settings` together, which take
#'   the place of the request's own for that run).
#' @returns a list: `meta`, `patient`, `doses`, `timeseries` (one row per run
#'   and time), `errors` (one row per run that failed) and `warnings`.
#' @export
apiGasSimulate <- function(request)
{
  if (!is.list(request) || is.data.frame(request))
    apiError("The request must be a JSON object with `patient`, `doses` and `duration`.")
  apiRequestShape(attr(request, "sent"), objects = c("patient", "output"), tables = "doses")
  apiGasShape(attr(request, "sent"))
  output <- apiObject(apiField(request, "output"), "output")
  duration <- apiField(request, "duration")
  if (is.null(duration)) apiError("`duration` is required: the length of the run in minutes.")
  maximum <- apiNumber(duration, "duration", 0, GAS_API_MAX_MINUTES)
  if (maximum <= 0) apiError("`duration` must be greater than 0.")

  rawPatient <- apiField(request, "patient")
  patient <- apiPatient(rawPatient)
  DT <- apiGasDoses(apiField(request, "doses"), maximum)
  times <- apiOutputTimes(if (is.null(apiField(output, "times")) && is.null(apiField(output, "interval")))
                            list(interval = max(1, ceiling(maximum / (GAS_API_MAX_TIMES - 1))))
                          else output,
                          "minutes", maximum, maxPoints = GAS_API_MAX_TIMES,
                          pointsName = "times at most", native = FALSE)
  if (length(times) > GAS_API_MAX_TIMES)
    apiError("`output` asks for ", length(times), " times; ", GAS_API_MAX_TIMES, " at most.")

  parameterNames <- gasParameterNames()
  settings <- apiGasNumbers(apiField(request, "settings"), "settings", GAS_API_SETTINGS)
  parameters <- apiGasNumbers(apiField(request, "parameters"), "parameters", parameterNames)
  # `deadSpace` is in both lists (a setting and a parameter of the model are
  # one number here); given in both it became two columns, and the engine
  # refused a `deadSpace.1` nobody sent (ChatGPT's API audit, 2026-12-26, G4)
  both <- intersect(names(settings), names(parameters))
  if (length(both))
    apiError("`", both[1], "` is given in both `settings` and `parameters`; give it in one.")

  runs <- apiField(request, "runs")
  if (is.data.frame(runs))
    runs <- lapply(seq_len(nrow(runs)), function(i) {
      r <- as.list(runs[i, , drop = FALSE])
      r[!vapply(r, function(v) length(v) != 1 || is.na(v), TRUE)]
    })
  if (!is.null(runs) && (!is.list(runs) || !is.null(names(runs))))
    apiError("`runs` must be an array of objects, one per run.")
  # an empty array is no run asked for, not one run (the same audit, G3)
  if (!is.null(runs) && length(runs) == 0)
    apiError("`runs` is empty; leave it out for one run, or give one object per run.")
  if (is.null(runs)) runs <- list(list())
  for (i in seq_along(runs)) if (is.null(runs[[i]]))
    apiError("`runs[", i, "]` must be an object (`{}` for a run with nothing changed).")
  if (length(runs) > GAS_API_MAX_RUNS)
    apiError("`runs` has ", length(runs), " runs; ", GAS_API_MAX_RUNS, " at most.")
  runs <- lapply(seq_along(runs), function(i)
    apiGasNumbers(runs[[i]], paste0("runs[", i, "]"), c(parameterNames, GAS_API_SETTINGS)))

  # One row per run: the request's own settings and parameters, with the
  # run's in their place where it gives them.  A column is a run's whenever
  # any run has it, so a run that lacks it is run alone below.
  base <- c(settings, parameters)
  rows <- lapply(runs, function(r) utils::modifyList(base, r))
  # The setting `cardiacOutput` replaces the model's own cardiac output, so a
  # run that also gives the model parameter `Q_cardiac` would be run at the
  # setting whatever its Q_cardiac: three runs sweeping Q_cardiac under one
  # setting came back identical, with nothing said (the same audit, G2).
  for (i in seq_along(rows)) if (all(c("cardiacOutput", "Q_cardiac") %in% names(rows[[i]])))
    apiError("Run ", i, " has both the setting `cardiacOutput` and the model parameter `Q_cardiac`. ",
             "The setting takes the place of the model's cardiac output, so `Q_cardiac` would ",
             "change nothing; give one of them.")
  # A cardiac output no body has: 1e200 L/min reached the engine and came
  # back as R's own "missing value where TRUE/FALSE needed" (found beside
  # ChatGPT's security audit of 2026-12-26, F1)
  for (i in seq_along(rows)) {
    flow <- rows[[i]][["cardiacOutput"]]
    if (!is.null(flow) && (!is.finite(flow) || flow < GAS_API_CARDIAC_OUTPUT[1] || flow > GAS_API_CARDIAC_OUTPUT[2]))
      apiError("Run ", i, ": `cardiacOutput` must be from ", GAS_API_CARDIAC_OUTPUT[1], " to ",
               GAS_API_CARDIAC_OUTPUT[2], " L/min.")
  }
  # the work, in the engine's steps, before any run is started
  changeTimes <- apiGasChangeTimes(DT$Time, maximum)
  counted <- list()
  steps <- vapply(rows, function(r) {
    step <- r[["step"]]
    if (!is.null(step) && (!is.finite(step) || step <= 0))
      apiError("`step` must be above 0 (minutes).")
    # never fewer steps than duration / step, so a step this small is refused
    # before its steps are listed (CodeRabbit on PR 1421: a step of 1e-6
    # minute asked gasSubSteps() for 720 million values)
    if (!is.null(step) && maximum / step > GAS_API_MAX_STEPS)
      apiError("`step` of ", format(step), " minutes is ", format(round(maximum / step), big.mark = ","),
               " steps of the gas engine in one run; ", format(GAS_API_MAX_STEPS, big.mark = ","),
               " at most in one request. Give a larger `settings.step`.")
    key <- if (is.null(step)) "default" else format(step, digits = 17)
    if (is.null(counted[[key]])) counted[[key]] <<- apiGasRunSteps(changeTimes, maximum, step)
    counted[[key]]
  }, numeric(1))
  if (sum(steps) > GAS_API_MAX_STEPS)
    apiError("The request asks for about ", format(round(sum(steps)), big.mark = ","),
             " steps of the gas engine over ", length(rows), " runs; ",
             format(GAS_API_MAX_STEPS, big.mark = ","), " at most in one request. The engine ",
             "advances each interval between two changes of setting in steps that start short ",
             "and grow to `step` (the duration / 601 where none is given), so a run costs more ",
             "with more rows at different times. Send fewer runs, fewer changes of setting, or ",
             "a larger `settings.step`.")
  if (length(rows) * length(times) > GAS_API_MAX_ROWS)
    apiError("The request asks for ", format(length(rows) * length(times), big.mark = ","),
             " rows (", length(rows), " runs read at ", length(times), " times); ",
             format(GAS_API_MAX_ROWS, big.mark = ","), " at most in one request. Read fewer ",
             "times (`output.times`, or a larger `output.interval`) or send fewer runs.")
  fixed <- list(weight = patient$weight, age = patient$age, height = patient$height,
                sex = patient$sex, adjustToFFM = patient$adjustToFFM)

  # Every run is run to `duration`, whatever times are read: the batch runs
  # to its last time and the engine's default step follows the run's length,
  # so times that stopped short gave other values at the times they shared
  # (Devin's review of PR 1421).  The end is read too and then left out.
  runTimes <- sort(unique(c(times, maximum)))
  errors <- list()
  series <- lapply(seq_along(rows), function(i) {
    r <- rows[[i]]
    one <- as.data.frame(c(list(.run = i), r), stringsAsFactors = FALSE)
    one$.run <- NULL
    if (ncol(one) == 0) {
      # no parameter and no setting: the patient's own run
      one <- data.frame(weight = fixed$weight)
      extra <- fixed[setdiff(names(fixed), "weight")]
    } else extra <- fixed
    out <- tryCatch(do.call(simulateGasesBatch, c(list(DT, one, runTimes), extra)),
                    error = function(e) {
                      if (isTimeLimitError(e)) stop(e)
                      errors[[as.character(i)]] <<- conditionMessage(e)
                      NULL
                    })
    failed <- attr(out, "errors")
    if (length(failed)) errors[[as.character(i)]] <<- failed[[1]]
    if (is.null(out)) out <- data.frame(run = i, Time = runTimes)
    out$run <- i
    out[out$Time %in% times, , drop = FALSE]
  })
  if (length(errors) == length(rows))
    apiError("The gas engine could not run the request: ", errors[[1]], status = 422L)
  timeseries <- gasBatchBind(series)
  rownames(timeseries) <- NULL

  warnings <- as.character(c(
    apiUnknownFields(request, GAS_API_REQUEST_FIELDS, "the request"),
    apiUnknownFields(rawPatient, GAS_API_PATIENT_FIELDS, "`patient`"),
    apiUnknownFields(output, GAS_API_OUTPUT_FIELDS, "`output`")))
  if (any(DT$Time > maximum))
    warnings <- c(warnings, "Settings after the end of the run are ignored.")

  list(
    meta = apiMeta(GAS_API_VERSION, duration = maximum, runs = length(rows),
                   # the engine's unit, said whole: read as per cent of 760 mmHg
                   # it is 6.6% too large (the same audit, G1)
                   units = list(partialPressure = "% (100% = 713 mmHg, the dry gas of one atmosphere at 37 C)",
                                MAC = "MAC",
                                PETCO2 = "mmHg", PaCO2 = "mmHg", PaO2 = "mmHg", SaO2 = "%"),
                   reference = "https://stanpumpr.io"),
    patient = list(weight = patient$weight, weightUnit = "kg",
                   height = patient$height, heightUnit = "cm",
                   age = patient$age, ageUnit = "years", sex = patient$sex,
                   adjustToFFM = patient$adjustToFFM),
    doses = DT,
    timeseries = timeseries,
    errors = data.frame(run = as.integer(names(errors)),
                        message = as.character(unlist(errors)), stringsAsFactors = FALSE),
    warnings = unique(warnings))
}

# ---- Therapeutic drug monitoring -----------------------------------------

# The patient block as recalculatePK() takes it
apiTdmPatient <- function(patient)
{
  out <- patient[c("weight", "height", "age", "sex", "cyp2d6", "cyp2c19", "cyp2c9",
                   "cyp2b6", "vkorc1", "cyp4f2", "adjustToFFM", "osmolality", "creatinine",
                   "pregnant", "pulmonaryHypertension", "heartFailure", "infection", "race", "ethnicity",
                   "gestationalAge", "albumin", "ast", "opioidTolerance")]
  out <- out[!vapply(out, is.null, logical(1))]
  if (length(patient$factorBaselines)) out$factorBaselines <- patient$factorBaselines
  out[intersect(names(out), names(formals(recalculatePK)))]
}

# The time unit and the length of a TDM request, minutes
apiTdmDuration <- function(request)
{
  unit <- apiChoice(apiField(request, "timeUnit", TIME_UNIT_DEFAULT), "timeUnit", names(TIME_UNITS))
  duration <- apiField(request, "duration")
  if (is.null(duration)) apiError("`duration` is required: the length of the simulation in ", unit, ".")
  maximum <- minutesInUnit(apiNumber(duration, "duration", 0, Inf), unit)
  if (maximum <= 0 || maximum > BAYES_MAX_TIME)
    apiError("`duration` must be greater than 0 and at most ", BAYES_MAX_TIME / MINS_PER_DAY, " days.")
  list(unit = unit, maximum = maximum)
}

# The doses of a TDM request: one drug's, times in minutes.  `what` is what
# the endpoint computes ("a fit"), for the messages.
#
# `product` is for an endpoint that can answer about ONE DRAWN COMPONENT of a
# combination product (the probability of target attainment, which is of one
# drug whatever it was dosed as).  With it, a product's rows are accepted and
# returned EXPANDED into the component's, and `drug` may name a component
# rather than the product; the caller then reads `drug` from the request, not
# from the table, because the table no longer holds the name that was sent.
# Without it a product is refused as before, which is what /tdm/v1/fit and
# /tdm/v1/schedule want: those are of one drug AS DOSED, and a product names
# two moieties of which only one is modelled.  A drug drawn only as a
# component (ampicillin, given as Unasyn) is still refused by apiDoses() on
# its own rows, having no dose units, so the product's rows are the only way
# to give it.
apiTdmDoses <- function(request, unit, maximum, what, product = FALSE)
{
  apiRefuseUnknownDoseFields(apiField(request, "doses"))
  DT <- apiDoses(apiField(request, "doses"), unit, maximum, allowIllicit = FALSE,
                 illicitOption = FALSE)
  drug <- unique(DT$Drug)
  if (length(drug) != 1)
    apiError("`doses` names ", length(drug), " drugs (", paste(drug, collapse = ", "),
             "); ", what, " is of one drug.")
  isProduct <- drug %in% names(COMBINATION_PRODUCTS)
  # The names `drug` may take: the table's own, and, for an endpoint that
  # takes a product, the components that product is drawn as
  named <- apiField(request, "drug")
  allowed <- if (isTRUE(product) && isProduct)
    c(drug, combinationExpandDrugNames(drug)) else drug
  if (!is.null(named) && !as.character(apiScalar(named, "drug")) %in% allowed)
    apiError("`drug` is '", named, "' and `doses` gives ", drug,
             if (isTRUE(product) && isProduct)
               paste0(", which is drawn as ",
                      paste(combinationExpandDrugNames(drug), collapse = ", ")), ".")
  if (isTRUE(product) && isProduct)
    # Expanded here and NOT returned early: the repeats bound below is a bound
    # on the work the request causes and no path may skip it
    DT <- expandCombinationProducts(DT)
  else if (!is.na(combinationProductFor(drug)) || isProduct)
    apiError(drug, " is a combination product; ", what, " is of one drug.")
  repeats <- scheduledDoseCount(DT, maximum)
  if (repeats > MAX_SCHEDULED_DOSES)
    apiError("The scheduled doses repeat ", repeats, " times over `duration`, more than the ",
             MAX_SCHEDULED_DOSES, " the service simulates.")
  DT
}

# The measured concentrations of a TDM request, in order of time, minutes
apiTdmLevels <- function(request, drug, unit)
{
  levels <- apiTable(apiField(request, "levels"), "`levels`", TDM_API_LEVEL_FIELDS)
  if (nrow(levels) > MAX_DOSE_ROWS) apiError("`levels` has more than ", MAX_DOSE_ROWS, " rows.")
  if (nrow(levels) == 0)
    return(data.frame(Drug = character(0), Time = numeric(0), Concentration = numeric(0)))
  if (is.logical(levels$Concentration) && any(!is.na(levels$Concentration)))
    apiError("`levels` row ", which(!is.na(levels$Concentration))[1],
             ": the concentration must be a number above 0, not true or false.")
  conc <- suppressWarnings(as.numeric(levels$Concentration))
  bad <- which(!is.finite(conc) | conc <= 0)
  if (length(bad))
    apiError("`levels` row ", bad[1], ": the concentration must be a number above 0.")
  levels <- data.frame(Drug = drug, Time = apiTimes(levels$Time, unit, "`levels`"),
                       Concentration = conc, stringsAsFactors = FALSE)
  levels[order(levels$Time), , drop = FALSE]
}

# The three variabilities of the Bayesian update, CV per cent
apiTdmVariability <- function(variability)
{
  cv <- function(name, default) {
    v <- apiField(variability, name)
    if (is.null(v)) default else apiNumber(v, paste0("variability.", name), 1, 200)
  }
  list(clearance = cv("clearance", BAYES_PK_VARIABILITY_DEFAULT),
       volume = cv("volume", BAYES_VOLUME_VARIABILITY_DEFAULT),
       residual = cv("residual", BAYES_RESIDUAL_VARIABILITY_DEFAULT))
}

#' The Bayesian update of one drug for an API request
#'
#' The work behind `POST /tdm/v1/fit`: the patient's own clearance and volume
#' of one drug, as multiples of the published model's, found from measured
#' concentrations, with the concentrations the individual and the population
#' model predict.  It is the update TDMEngineR's page and stanpumpR's
#' Therapeutic Drug Monitoring panel make (`bayesianUpdateDrugs()`), at
#' normal physiology.
#'
#' @param request the request as a list (a parsed JSON object): `patient`,
#'   `doses` (of one drug) and `duration` as [apiSimulate()] takes them,
#'   `levels` (Time, Concentration in the units the drug is plotted in),
#'   and optionally `timeUnit`, `variability` (`clearance`, `volume`,
#'   `residual`, each a CV in per cent) and `output` (`times` or `interval`).
#' @returns a list: `meta`, `patient`, `drug`, `estimate` (the clearance and
#'   volume factors and the number of levels used, or `updated` FALSE),
#'   `levels` (each with what the individual and the population model
#'   predict), `timeseries` and `warnings`.
#' @export
apiTdmFit <- function(request)
{
  if (!is.list(request) || is.data.frame(request))
    apiError("The request must be a JSON object with `patient`, `doses`, `levels` and `duration`.")
  apiRequestShape(attr(request, "sent"), objects = c("patient", "output", "variability"),
                  tables = c("doses", "levels"))
  output <- apiObject(apiField(request, "output"), "output")
  span <- apiTdmDuration(request)
  unit <- span$unit
  maximum <- span$maximum

  rawPatient <- apiField(request, "patient")
  patient <- apiPatient(rawPatient)
  DT <- apiTdmDoses(request, unit, maximum, "a fit")
  drug <- unique(DT$Drug)

  levels <- apiTdmLevels(request, drug, unit)
  variability <- apiObject(apiField(request, "variability"), "variability")
  cv <- apiTdmVariability(variability)
  pkCV <- cv$clearance
  volumeCV <- cv$volume
  residualCV <- cv$residual
  times <- apiOutputTimes(output, unit, maximum, native = FALSE)

  warnings <- as.character(c(
    apiUnknownFields(request, TDM_API_REQUEST_FIELDS, "the request"),
    apiUnknownFields(rawPatient, API_PATIENT_FIELDS, "`patient`"),
    apiUnknownFields(variability, TDM_API_VARIABILITY_FIELDS, "`variability`"),
    apiUnknownFields(output, TDM_API_OUTPUT_FIELDS, "`output`"),
    apiUnknownFields(apiTableFields(apiField(request, "levels")), TDM_API_LEVEL_FIELDS, "`levels`"),
    # as the Simulation API says it: a history wholly after the end came back
    # as a curve of zeros with nothing said (ChatGPT's API audit, T2)
    if (any(DT$Time > maximum))
      paste0("Doses after the end of the simulation are ignored (", drug, ").")))

  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  # every level is among the output times, so its prediction is simulated
  # and not interpolated
  at <- sort(unique(c(times, levels$Time[levels$Time <= maximum])))
  work <- function() {
    fit <- tdmEngineFit(drug, apiTdmPatient(patient), DT, ET = NULL, observations = levels,
                        pkVariability = pkCV, volumeVariability = volumeCV,
                        residualVariability = residualCV, maximum = maximum)
    # with the antiseizure interactions on, as the fit has them
    # (tdmEngineFit()): one drug has no interacting partner, but
    # carbamazepine induces its own clearance, and the curves returned beside
    # an estimate must be the model that estimate was fitted on (Devin's
    # review of PR 1421)
    simulate <- function(entries)
      withOutputTimes(at, processdoseTable(DT, noEvents, drawnDrugEntries(entries, drug),
                                           maximum, FALSE, antiseizureInteractions = TRUE))
    list(fit = fit, individual = simulate(fit$drugs), population = simulate(fit$priors))
  }
  done <- withCallingHandlers(
    tryCatch(work(), error = function(e) {
      if (inherits(e, "stanpumpr_api_error")) stop(e)
      apiError("The fit failed: ", conditionMessage(e), status = 422L)
    }),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  fit <- done$fit
  warnings <- c(warnings, as.character(unlist(fit$problems)))

  series <- function(sim, model) {
    sim <- Filter(function(d) !is.null(d$wide) && nrow(d$wide) > 0 && is.null(d$companionOf), sim)
    do.call(rbind, lapply(names(sim), function(d)
      cbind(Drug = d, Model = model, apiSeries(sim[[d]]$wide, times, FALSE),
            ConcentrationUnits = apiConcentrationUnits(sim[[d]]$Concentration.Units),
            stringsAsFactors = FALSE)))
  }
  predicted <- function(sim) {
    w <- sim[[drug]]$wide
    if (is.null(w) || nrow(levels) == 0) return(rep(NA_real_, nrow(levels)))
    w <- w[order(w$Time), ]
    y <- stats::approx(w$Time, w$Plasma, xout = levels$Time,
                       ties = list("ordered", function(y) y[length(y)]), rule = 1)$y
    # An osmotic agent's level is its osmolar gap, not the serum osmolality
    # its curve is (R/osmolarGap.R): the prediction beside each level is of
    # the gap, the patient's own (the fit's estimate) plus the mannitol
    if (isOsmolarGapDrug(sim[[drug]]))
      y <- osmolarGapPredicted(osmolarGapConcentration(sim[[drug]]$osmotic, y),
                               osmolarGapBaselineOf(fit$drugs[[drug]]))
    y
  }
  b <- fit$drugs[[drug]]$bayesian
  updated <- !is.null(b) && !is.null(b$clearance) && !is.null(b$volume)
  timeseries <- rbind(if (updated) series(done$individual, "individual"),
                      series(done$population, "population"))
  rownames(timeseries) <- NULL

  list(
    meta = apiMeta(TDM_API_VERSION, duration = maximum,
                   variability = list(clearance = pkCV, volume = volumeCV, residual = residualCV),
                   reference = "https://stanpumpr.io"),
    patient = patient[c("weight", "height", "age", "sex")],
    drug = c(list(Drug = drug,
                  ConcentrationUnits = apiConcentrationUnits(fit$priors[[drug]]$Concentration.Units)),
             # what a level of an osmotic agent is, and the patient's own gap
             # the fit found (R/osmolarGap.R); no other drug has the fields
             if (isOsmolarGapDrug(fit$priors[[drug]]))
               list(LevelBasis = "osmolar gap, mOsm/kg",
                    BaselineGap = osmolarGapBaselineOf(fit$drugs[[drug]]))),
    estimate = if (updated)
      list(updated = TRUE, clearance = b$clearance, volume = b$volume, levelsUsed = b$n)
    else list(updated = FALSE, clearance = 1, volume = 1, levelsUsed = 0L),
    levels = data.frame(Time = levels$Time, Concentration = levels$Concentration,
                        Individual = if (updated) predicted(done$individual) else rep(NA_real_, nrow(levels)),
                        Population = predicted(done$population)),
    timeseries = timeseries,
    warnings = unique(warnings))
}

# ---- The probability of target attainment --------------------------------
#
# POST /tdm/v1/attainment: targetAttainment() (R/targetAttainment.R) with the
# request checked first, as the gas API is simulateGasesBatch() and the fit
# is tdmEngineFit().  It is what the Simulation API has no endpoint for: a
# caller of /simulate can scale a patient's parameters (`pkMultipliers`) but
# would have to find each drug's published variability, sample it, run every
# sampled patient and count for itself.
#
# THE BLOCKING TIME, AND WHAT WAS DONE ABOUT IT (2026-12-27).  The request
# this was written from gave one sample as 0.067 s and so 400 samples, the
# app's own number, as 27 s, and asked for a deliberate choice between fewer
# samples, a cache and an asynchronous job.  Measured before choosing: 83% of
# one sample was antibioticMbcTable() rebuilding a constant table inside the
# drug's model (R/antibioticMbc.R), not simulating.  With the table built
# once a sample is 0.012 to 0.022 s here (cefazolin, cefepime, tobramycin,
# amikacin; an 8-hour run with two doses to a 30-day run with ninety), so
# the app's 400 samples are 5 to 9 s (5.7 s for cefazolin's reference
# regimen, the same called directly and through the router) and the request
# answers in line, with no job and no cache (3 to 7 s and 4.3 s since
# 2026-12-28, when the tidyr::gather() on every simulation's path went, and
# about a quarter less since 2026-12-29, when the population model stopped
# being built beside each sampled patient's own: R/targetAttainment.R, WHAT
# IT COSTS):
#   * an asynchronous job needs somewhere to keep it, and this service keeps
#     nothing: Cloud Run starts an instance per caller (--concurrency 1), a
#     poll may reach another instance, and an instance gets no CPU between
#     requests (docs/api-hosting.md);
#   * a cache answers only a request already made to the same instance, and
#     a study sweeps patients and regimens, each a request not made before.
# So the default is the app's TARGET_ATTAINMENT_SAMPLES, the same patients
# (the same seed) the app's panel and targetAttainment() sample, and the
# Monte-Carlo error that goes with the number of samples is in the response
# beside every share it qualifies: a 95% interval at each time
# (apiAttainmentInterval()), the standard error at the probability asked for
# (1.1 points of a per cent at 400 samples and 95%, 2.2 at 100, 0.7 at 1,000),
# and the times between which the samples cannot place the crossing
# (apiAttainmentCrossing()).
TDM_ATTAINMENT_REQUEST_FIELDS <- c("drug", "patient", "doses", "duration", "timeUnit",
                                   "target", "mic", "probability", "samples", "seed", "output")
TDM_ATTAINMENT_OUTPUT_FIELDS <- c("times", "interval")
# What makes the patient an individual, which this calculation cannot take
# (targetAttainmentProblem(): the posterior is narrower than the published
# variability, so sampling that variability about a fitted patient overstates
# the spread).  Refused with the reason, never ignored with a warning.
TDM_ATTAINMENT_INDIVIDUAL_FIELDS <- c("levels", "pkMultipliers")
# The patients sampled.  Fewer than 100 cannot show a share of 95% at all:
# with every one of n samples above the target the 95% lower bound of the
# share is n / (n + 3.84), which passes 0.95 only from n = 73.  1,000 is
# about 13 to 22 s here.
TDM_ATTAINMENT_MIN_SAMPLES <- 100L
TDM_ATTAINMENT_MAX_SAMPLES <- 1000L
# The work, bounded before a patient is sampled: samples x the doses given
# (the rows, and what the scheduled rows repeat to), each sample costing
# about 0.012 s and 0.0001 s more per dose.  400 samples of a regimen of 250
# doses, or 1,000 of one of 100, are about 15 to 25 s.
TDM_ATTAINMENT_MAX_WORK <- 100000
# the share of patients to hold: the app's 95% unless the request says
TDM_ATTAINMENT_PROBABILITY <- c(0.5, 0.99)
# The crossing is looked for on a grid of its own, every
# TARGET_ATTAINMENT_ROUNDING minutes (more for a run too long for this many
# points), so that it does not move with the times a request asks to read
TDM_ATTAINMENT_MAX_GRID <- 2000L
# The instant before each dose is on that grid too.  A dose's own time is
# read after the dose, so the lowest share of a regimen of boluses, the one
# just before a redose, is at no time a regular grid holds: with a redose at
# 200 minutes the share was 0.95 at 195, 0.94 at 199 and 1 at 200, and the
# crossing was reported as held (Devin's review of PR 1469).  What a redose
# restores is not what was held.  The doses' times and that instant are the
# app's own, targetAttainmentDoseTimes() and TARGET_ATTAINMENT_BEFORE_DOSE
# (R/targetAttainment.R, R/constants.R), so that the endpoint and the panel
# read the same instants; this file had copies of both until pull request
# 1473 gave the panel them.
TDM_ATTAINMENT_MAX_TIMES <- 2000L
# the level of the Monte-Carlo interval
TDM_ATTAINMENT_LEVEL <- 0.95

# The pairs of parameters that were drawn with a published covariance: one row
# for each, read off the matrix the samples were drawn from (the result's
# `omegaMatrix`, pkVariabilityOmegaMatrix() in R/pkVariability.R), so that the
# response says what was done.  No row for a drug whose record holds each
# parameter's variability alone, which is every drug but gentamicin today
# (Smit 2020's clearance and central volume, drawn together since pull request
# 1471 of 2026-12-28).
apiAttainmentCorrelations <- function(drug, Omega)
{
  registry <- pkVariabilityTable()
  registry <- registry[registry$drug == drug & registry$scale == PK_VARIABILITY_COVARIANCE_SCALE, ,
                       drop = FALSE]
  none <- data.frame(Parameters = character(0), Correlation = numeric(0), Covariance = numeric(0),
                     Source = registry$source[0], PMID = registry$pmid[0], stringsAsFactors = FALSE)
  if (!is.matrix(Omega) || nrow(Omega) < 2) return(none)
  pairs <- which(upper.tri(Omega) & Omega != 0, arr.ind = TRUE)
  if (nrow(pairs) == 0) return(none)
  key <- function(pair) paste(sort(pair), collapse = ":")
  known <- vapply(strsplit(registry$parameter, ":", fixed = TRUE), key, "")
  parameters <- rownames(Omega)
  rows <- lapply(seq_len(nrow(pairs)), function(k) {
    a <- parameters[pairs[k, 1]]
    b <- parameters[pairs[k, 2]]
    at <- match(key(c(a, b)), known)
    data.frame(Parameters = paste(toupper(a), toupper(b), sep = ":"),
               Correlation = Omega[a, b] / sqrt(Omega[a, a] * Omega[b, b]),
               Covariance = Omega[a, b],
               Source = registry$source[at], PMID = registry$pmid[at], stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# How the parameters were sampled, in one sentence for THIS drug.  It says
# what was done, never what the sources print: the first wording said the
# sources print no covariance, which gentamicin's does (CodeRabbit on PR
# 1469), and the second that none is used, which stopped being true for
# gentamicin a day later.  `sampled` is the number of parameters sampled.
apiAttainmentSampling <- function(correlations, sampled)
{
  alone <- paste("A correlation between clearance and volume would move the probability by a few",
                 "points, up or down by its sign.")
  if (is.null(correlations) || nrow(correlations) == 0)
    return(paste("Each parameter is sampled on its own: the record of this drug's published",
                 "variability holds no covariance between them.", alone))
  pairs <- paste0(sub(":", " and ", correlations$Parameters, fixed = TRUE), " (correlation ",
                  formatC(correlations$Correlation, digits = 2, format = "f"), ")")
  drawn <- paste0("Sampled with the covariance this drug's source prints between ",
                  paste(pairs, collapse = ", "), ".")
  if (nrow(correlations) >= sampled * (sampled - 1) / 2) return(drawn)
  paste(drawn, "Every other pair of parameters is sampled on its own.", alone)
}

# What a caller acting on the number needs to know, said in every response
# (a function, this file being read before R/constants.R).  How the
# parameters were sampled is said apart from the optimism: leaving out
# between-occasion variability can only flatter a regimen, while a
# correlation between clearance and volume moves the share either way
# (R/targetAttainment.R: 87% to 93% or to 82% at +/-0.7).
apiAttainmentCaveats <- function(correlations = NULL, sampled = 2L) c(
  paste("A priori: the probability is computed from the patient's covariates and the drug's",
        "published between-patient variability. No measured concentration is used, and it",
        "cannot be combined with an individualized fit (POST /tdm/v1/fit)."),
  paste("A little optimistic: between-occasion variability is not included, because almost no",
        "source publishes it."),
  apiAttainmentSampling(correlations, sampled),
  paste("The crossing time is far noisier than the probability. It is rounded down to",
        TARGET_ATTAINMENT_ROUNDING, "minutes and must not be reported to the minute;",
        "`earliest` and `latest` are the times between which the samples cannot place it."))

# The drugs whose target attainment can be computed: a published variability
# read in its source (the registry read once, where
# targetAttainmentCandidates() reads it once per drug)
apiAttainmentDrugs <- function()
{
  x <- pkVariabilityTable()
  unique(x$drug[x$parameter %in% PK_MULTIPLIER_PARAMETERS & x$verification %in% PK_VARIABILITY_READ])
}

# The Monte-Carlo interval of a share estimated from n sampled patients:
# Wilson's score interval, which stays inside 0 to 1 and has a width at a
# share of 0 or 1, where the usual p +/- z sqrt(p (1 - p) / n) has none.
apiAttainmentInterval <- function(p, n, level = TDM_ATTAINMENT_LEVEL)
{
  z <- stats::qnorm(1 - (1 - level) / 2)
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  list(lower = pmax(0, centre - half), upper = pmin(1, centre + half))
}

# The crossing a redose belongs at, and how well the samples place it.
# `time` is the app's own (targetAttainmentShortfall(), rounded down by
# targetAttainmentRoundedTime()): the first time the share is below
# `probability` after first reaching it.  `earliest` and `latest` are the ends
# of the run of times about it at which the share's Monte-Carlo interval
# holds `probability`, so that the samples cannot say on which side of it the
# true share lies; the run starts no earlier than the share first reached
# `probability`.  A regimen that never reaches it, or holds it to the end,
# has no time.
apiAttainmentCrossing <- function(pta, probability, n)
{
  none <- list(time = NULL, earliest = NULL, latest = NULL)
  reached <- which(pta$probability >= probability)
  if (length(reached) == 0) return(c(list(status = "never reached"), none))
  when <- targetAttainmentShortfall(pta, probability)
  if (is.na(when)) return(c(list(status = "held"), none))
  interval <- apiAttainmentInterval(pta$probability, n)
  unresolved <- interval$lower < probability & interval$upper >= probability
  i <- match(when, pta$Time)
  first <- i
  while (first > reached[1] && unresolved[first - 1]) first <- first - 1
  last <- i
  while (unresolved[last] && last < nrow(pta) && unresolved[last + 1]) last <- last + 1
  up <- function(t) ceiling(t / TARGET_ATTAINMENT_ROUNDING - 1e-9) * TARGET_ATTAINMENT_ROUNDING
  list(status = "falls",
       time = targetAttainmentRoundedTime(when),
       earliest = targetAttainmentRoundedTime(pta$Time[first]),
       latest = min(up(pta$Time[last]), up(max(pta$Time))))
}

#' The probability of target attainment for an API request
#'
#' The work behind `POST /tdm/v1/attainment`: the share of patients like this
#' one whose concentration of one drug is at or above a target at each time,
#' and the time that share falls below the probability asked for.  It is
#' [targetAttainment()], the calculation of the app's panel, with the request
#' checked first: an a priori calculation from the patient's covariates and
#' the drug's published between-patient variability, with no measured
#' concentration.
#'
#' @param request the request as a list (a parsed JSON object): `patient`,
#'   `doses` (of one drug) and `duration` as [apiSimulate()] takes them, and
#'   optionally `timeUnit`, `target` (a concentration in the units the drug
#'   is plotted in) or `mic` (free drug, mg/L, for an antibiotic; with
#'   neither, the drug's own threshold), `probability` (the share to hold,
#'   0.95), `samples` (the patients sampled, 400), `seed` and `output`
#'   (`times` or `interval`).  A request with `levels` or `pkMultipliers` is
#'   refused: the calculation cannot be combined with an individualized
#'   patient.
#' @returns a list: `meta`, `patient`, `drug`, `target`, `variability` (the
#'   published between-patient variability sampled), `correlations` (the
#'   pairs of parameters sampled together with a covariance the drug's source
#'   prints; no rows where each was sampled on its own), `attainment` (what
#'   was computed and the Monte-Carlo error that goes with the number of
#'   samples), `crossing` (when the share falls below the probability, rounded
#'   down to 5 minutes, and the times between which the samples cannot place
#'   it), `caveats`, `timeseries` (the share with its Monte-Carlo interval
#'   and the 5th, 50th and 95th percentiles of the concentration) and
#'   `warnings`.
#' @export
apiTdmAttainment <- function(request)
{
  if (!is.list(request) || is.data.frame(request))
    apiError("The request must be a JSON object with `patient`, `doses` and `duration`.")
  apiRequestShape(attr(request, "sent"), objects = c("patient", "output"), tables = "doses")
  for (field in TDM_ATTAINMENT_INDIVIDUAL_FIELDS) {
    given <- apiField(request, field)
    if (length(given) > 0 && !(is.data.frame(given) && nrow(given) == 0))
      apiError("`", field, "` cannot be used here. The probability of target attainment is an a ",
               "priori calculation: the patient's covariates and the drug's published ",
               "between-patient variability go in, and no measured concentration does. A patient ",
               "whose parameters have been individualized is no longer a draw from that ",
               "population, and sampling the published variability about the fitted patient ",
               "would overstate the spread. Send the request without `", field, "` for the a ",
               "priori probability; POST /tdm/v1/fit gives the individualized curve.")
  }
  output <- apiObject(apiField(request, "output"), "output")
  span <- apiTdmDuration(request)
  unit <- span$unit
  maximum <- span$maximum
  rawPatient <- apiField(request, "patient")
  patient <- apiPatient(rawPatient)
  # A combination product's rows are accepted and come back expanded into the
  # drawn component's (`product = TRUE`), because the probability of target
  # attainment is of ONE DRUG whatever it was dosed as, and a drug drawn only
  # as a component (ampicillin, given as Unasyn) has no dose units of its own,
  # so the product's rows are the only way to give it.  `drug` is then the
  # request's own, which may name the component; where the request names none,
  # the table's, which after the expansion is the component too.  Taking it
  # from the table alone named the PRODUCT, for which there is no model, no
  # threshold and no variability row (Devin's review of PR 1504).
  DT <- apiTdmDoses(request, unit, maximum, "a probability of target attainment",
                    product = TRUE)
  named <- apiField(request, "drug")
  drug <- if (!is.null(named)) as.character(apiScalar(named, "drug")) else unique(DT$Drug)
  if (length(drug) != 1)
    apiError("`doses` is drawn as ", length(drug), " drugs (", paste(drug, collapse = ", "),
             "); name the one to compute in `drug`.")

  whole <- function(name, default, min, max) {
    v <- apiField(request, name)
    if (is.null(v)) return(default)
    v <- apiNumber(v, name, min, max)
    if (v != round(v)) apiError("`", name, "` must be a whole number.")
    as.integer(v)
  }
  samples <- whole("samples", TARGET_ATTAINMENT_SAMPLES, TDM_ATTAINMENT_MIN_SAMPLES,
                   TDM_ATTAINMENT_MAX_SAMPLES)
  seed <- whole("seed", TARGET_ATTAINMENT_SEED, 0, .Machine$integer.max)
  probability <- apiField(request, "probability")
  probability <- if (is.null(probability)) TARGET_ATTAINMENT_PROBABILITY
                 else apiNumber(probability, "probability", TDM_ATTAINMENT_PROBABILITY[1],
                                TDM_ATTAINMENT_PROBABILITY[2])

  # The drug: one whose published variability has been read in its source.
  # Never a generic prior in its place.
  refuse <- function(why)
    apiError("The probability of target attainment cannot be computed for ", drug, " because ",
             why, ". GET /tdm/v1/drugs marks the drugs it can be computed for (`Attainment`).")
  why <- targetAttainmentProblem(drug)
  if (!is.null(why)) refuse(why)
  # DT is already the component's rows where a product was sent, so this is a
  # plain membership test on the drug the request asked about
  if (!drug %in% positiveDoseDrugs(DT[DT$Time <= maximum, , drop = FALSE]))
    apiError("`doses` gives no dose of ", drug, " above 0 within `duration`.")
  # the drug as built for this patient: its structure, its threshold, its units
  entry <- tryCatch(
    do.call(recalculatePK, c(list(NULL, getDrugDefaultsGlobal(), DT), apiTdmPatient(patient)))[[drug]],
    error = function(e) {
      if (isTimeLimitError(e)) stop(e)
      apiError("The model of ", drug, " could not be built for this patient: ", conditionMessage(e),
               status = 422L)
    })
  why <- targetAttainmentProblem(drug, entry)
  if (!is.null(why)) refuse(why)
  units <- apiConcentrationUnits(entry$Concentration.Units)

  # The target: the request's, on the plotted curve; or its MIC, free drug,
  # put on the plotted curve as the drug's own threshold is; or that
  # threshold (for an antibiotic, free drug at the MIC of its main organism)
  given <- apiField(request, "target")
  mic <- apiField(request, "mic")
  if (!is.null(given) && !is.null(mic))
    apiError("Give `target` (a concentration on the plotted curve) or `mic` (free drug), not both.")
  row <- antibioticMic(drug)
  target <- list(units = units)
  if (!is.null(mic)) {
    if (is.null(row) || !identical(entry$Concentration.Units, "mcg"))
      apiError("`mic` is for an antibiotic whose curve is in mg/L (mcg/mL); for ", drug,
               " give `target`, a concentration in ", units, ".")
    mic <- apiNumber(mic, "mic", 0, MAX_DOSE_VALUE)
    if (mic <= 0) apiError("`mic` must be above 0.")
    target <- c(list(value = antibioticPlottedConcentration(drug, mic)), target,
                list(basis = "mic", mic = mic, plotted = row$Plotted))
  } else if (!is.null(given)) {
    given <- apiNumber(given, "target", 0, MAX_DOSE_VALUE)
    if (given <= 0) apiError("`target` must be above 0.")
    target <- c(list(value = given), target, list(basis = "target"))
  } else {
    target <- c(list(value = targetAttainmentTarget(entry)), target, list(basis = "threshold"),
                if (!is.null(row)) list(mic = row$MIC, organism = row$Organism, plotted = row$Plotted))
  }

  times <- apiOutputTimes(output, unit, maximum, maxPoints = TDM_ATTAINMENT_MAX_TIMES,
                          pointsName = "times at most", native = FALSE)
  step <- TARGET_ATTAINMENT_ROUNDING *
    max(1, ceiling(maximum / (TARGET_ATTAINMENT_ROUNDING * (TDM_ATTAINMENT_MAX_GRID - 1))))
  given <- targetAttainmentDoseTimes(DT, maximum)
  before <- given - TARGET_ATTAINMENT_BEFORE_DOSE
  before <- before[before >= 0]
  grid <- sort(unique(c(seq(0, maximum, by = step), maximum, given, before)))

  doses <- nrow(DT) + scheduledDoseCount(DT, maximum)
  if (samples * doses > TDM_ATTAINMENT_MAX_WORK)
    apiError("The request asks for ", format(samples, big.mark = ","), " samples of a regimen of ",
             format(doses, big.mark = ","), " doses; samples x doses is ",
             format(TDM_ATTAINMENT_MAX_WORK, big.mark = ","), " at most in one request. Ask for ",
             "fewer `samples` (", TDM_ATTAINMENT_MIN_SAMPLES, " at least) or a shorter regimen.")

  warnings <- as.character(c(
    apiUnknownFields(request, c(TDM_ATTAINMENT_REQUEST_FIELDS, TDM_ATTAINMENT_INDIVIDUAL_FIELDS),
                     "the request"),
    apiUnknownFields(rawPatient, API_PATIENT_FIELDS, "`patient`"),
    apiUnknownFields(output, TDM_ATTAINMENT_OUTPUT_FIELDS, "`output`"),
    if (any(DT$Time > maximum))
      paste0("Doses after the end of the simulation are ignored (", drug, ").")))

  covariates <- patient[setdiff(intersect(names(patient), names(formals(simulateDrugsWithCovariates))),
                                c("weight", "height", "age", "sex"))]
  covariates <- covariates[!vapply(covariates, is.null, logical(1))]
  at <- sort(unique(c(grid, times)))
  pta <- withCallingHandlers(
    tryCatch(
      do.call(targetAttainment, c(
        list(dose = DT, events = data.frame(Time = numeric(0), Event = character(0)),
             weight = patient$weight, height = patient$height, age = patient$age,
             sex = patient$sex, maximum = maximum, drug = drug, target = target$value,
             times = at, n = samples, seed = seed),
        covariates)),
      error = function(e) {
        if (inherits(e, "stanpumpr_api_error") || isTimeLimitError(e)) stop(e)
        apiError("The probability of target attainment failed: ", conditionMessage(e), status = 422L)
      }),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  if (is.null(pta))
    apiError("The probability of target attainment could not be computed for ", drug, ".",
             status = 422L)

  interval <- apiAttainmentInterval(pta$probability, samples)
  series <- data.frame(Time = pta$Time, Probability = pta$probability,
                       ProbabilityLow = interval$lower, ProbabilityHigh = interval$upper,
                       P05 = pta$p05, P50 = pta$p50, P95 = pta$p95)
  series <- series[match(times, pta$Time), , drop = FALSE]
  rownames(series) <- NULL
  crossing <- apiAttainmentCrossing(pta[pta$Time %in% grid, , drop = FALSE], probability, samples)

  omega <- attr(pta, "omega")
  registry <- pkVariabilityTable()
  registry <- registry[match(paste(drug, names(omega)), paste(registry$drug, registry$parameter)), ]
  correlations <- apiAttainmentCorrelations(drug, attr(pta, "omegaMatrix"))
  list(
    meta = apiMeta(TDM_API_VERSION, duration = maximum, reference = "https://stanpumpr.io"),
    patient = patient[c("weight", "height", "age", "sex")],
    drug = list(Drug = drug, ConcentrationUnits = units),
    target = target,
    variability = data.frame(Parameter = toupper(names(omega)),
                             CV = 100 * sqrt(exp(as.numeric(omega)^2) - 1),
                             LogSD = as.numeric(omega),
                             Source = registry$source, PMID = registry$pmid,
                             stringsAsFactors = FALSE),
    correlations = correlations,
    attainment = list(
      basis = "a priori",
      measuredConcentrations = "not used",
      betweenOccasionVariability = "not included",
      parameterCorrelation = if (nrow(correlations) > 0) "as published" else "not included",
      residualError = "not included",
      bias = "optimistic",
      probability = probability,
      samples = samples,
      seed = seed,
      standardError = sqrt(probability * (1 - probability) / samples),
      intervalLevel = TDM_ATTAINMENT_LEVEL),
    crossing = c(crossing, list(roundedDownTo = TARGET_ATTAINMENT_ROUNDING, step = step)),
    caveats = I(apiAttainmentCaveats(correlations, length(omega))),
    timeseries = series,
    warnings = unique(warnings))
}

# ---- Suggest a schedule ---------------------------------------------------
#
# POST /tdm/v1/schedule (Steven L. Shafer, 2026-12-27: "Build schedule
# endpoint"): what TDMEngineR's Suggest a schedule does, in one request.  The
# fit of /tdm/v1/fit (tdmEngineFit()), then tdmSchedule() for the patient the
# levels found, with what the page's dialog passes it: the antiseizure
# interactions on, no change of dose at or before the last level.  Each entry
# of the dialog is a field of `schedule`, and one left out takes the dialog's
# own default (tdmScheduleDefaults()), worked out from the fields that were
# given, a caller having no form to see the defaults in.
#
# THE RULES ARE PHASE 1's, AND THE GUIDE SAYS SO.  docs/tdm-dose-schedule.md
# marks the schedule's decisions provisional, and its rounding is to a step
# where it will be to the strengths a product is supplied in.  A path under
# /tdm/v1 may only add, so what is fixed here is the request's and the
# response's shape and what each field means, not the schedule a request
# returns: a better rule may return a different schedule for the same request,
# as a corrected model returns a different curve.
TDM_API_SCHEDULE_REQUEST_FIELDS <- c("drug", "patient", "doses", "levels", "duration", "timeUnit",
                                     "variability", "schedule")
TDM_API_SCHEDULE_FIELDS <- c("start", "units", "levelEvery", "maintenance", "target", "reachBy",
                             "holdTo", "course", "step", "maxDose", "changeMiss", "nextLevel")
TDM_API_TARGET_FIELDS <- c("metric", "value", "lower", "upper", "after", "from")
# What a target is read as: the API's names, and tdmSchedule()'s
# (TDM_SCHEDULE_METRICS, where the concentration at every time is "curve")
TDM_API_METRICS <- c(concentration = "curve", trough = "trough", after = "after",
                     average = "average", auc24 = "auc24", auc = "auc")
# Fewer changes or closer to the target: the steady miss, per cent of the
# target, that a change of dose must be worth.  The dialog's range
# (TDM_SCHEDULE_CHANGE_MISSES), and no 0, at which a schedule changes dose by
# turns for a fraction of a per cent.
TDM_API_CHANGE_MISS <- c(1, 20)
# Seconds kept back from the service's time limit for what follows the search
TDM_API_SCHEDULE_MARGIN <- 5

# What a caller acting on the schedule needs to know, said in every response
apiScheduleCaveats <- function() c(
  paste("For the most likely patient: the schedule is computed for the single most probable",
        "clearance and volume the measured levels give (with no level used, the model's typical",
        "patient) and carries no uncertainty. The next level is what corrects it."),
  paste("Doses are rounded to a step (`schedule.step`), not to the strengths the product is",
        "supplied in."),
  paste("Advisory: a suggested schedule for a clinician to judge, not a prescription. stanpumpR",
        "does not control drug delivery and has not been reviewed or cleared by any regulatory",
        "agency."))

# A field of an object the service does not read is refused where it would
# change what is prescribed (a `roundTo` for `step` would be ignored and the
# schedule rounded to the default), as a dose-row field is
apiRefuseUnknownFields <- function(x, known, where)
{
  unknown <- apiUnknownFields(x, known, where)
  if (!is.null(unknown))
    apiError(sub(" ignored: ", " refused: ", unknown, fixed = TRUE), " It takes: ",
             paste0("`", known, "`", collapse = ", "), ".")
  invisible(NULL)
}

#' Suggest a dose schedule for an API request
#'
#' The work behind `POST /tdm/v1/schedule`: the Bayesian update of
#' [apiTdmFit()], then a dose schedule from a start time on that holds a
#' target, for the patient the measured levels found.  It is the fit and the
#' schedule engine of TDMEngineR's page and of stanpumpR's Suggest a schedule
#' dialog, with the dialog's defaults for every entry the request leaves out.
#'
#' @param request the request as a list (a parsed JSON object): `patient`,
#'   `doses` (of one drug), `levels`, `duration`, `timeUnit` and `variability`
#'   as [apiTdmFit()] takes them, except that a dose after `duration` is
#'   refused, and optionally `schedule`, an object of `start`, `units`,
#'   `levelEvery`, `maintenance`, `reachBy`, `holdTo` (times in `timeUnit`),
#'   `target` (`metric`, `value`, `lower`, `upper`, `after`, `from`),
#'   `course`, `step`, `maxDose`, `changeMiss` and `nextLevel`.  The drug's
#'   therapeutic range gives the target's `value`, `lower` and `upper` only
#'   for the reading the range itself is; another `metric` needs its own
#'   `value` and has no band unless one is given.
#' @returns a list: `meta`, `patient`, `drug`, `estimate` (the fit's),
#'   `schedule` (every entry as used), `rows` (the dose rows the schedule
#'   writes), `doses` (the request's doses with the schedule in them),
#'   `segments`, `summary`, `metric`, `timeseries` (the concentration the
#'   schedule predicts), `nextLevel`, `notes`, `caveats` and `warnings`.
#' @export
apiTdmSchedule <- function(request)
{
  if (!is.list(request) || is.data.frame(request))
    apiError("The request must be a JSON object with `patient`, `doses` and `duration`.")
  apiRequestShape(attr(request, "sent"), objects = c("patient", "variability", "schedule"),
                  tables = c("doses", "levels"))
  began <- proc.time()[["elapsed"]]
  span <- apiTdmDuration(request)
  unit <- span$unit
  maximum <- span$maximum
  rawPatient <- apiField(request, "patient")
  patient <- apiPatient(rawPatient)
  DT <- apiTdmDoses(request, unit, maximum, "a schedule")
  drug <- unique(DT$Drug)
  # A dose after `duration` is no part of the fit, which /tdm/v1/fit says and
  # ignores.  Here it would also be a row of the plan the schedule keeps or
  # replaces, and of what its defaults are worked out from: one at day 56 of
  # a request of 28 days moved the default start to day 56 under a warning
  # that it was ignored (Devin's review of PR 1469).  So it is refused, a
  # schedule not being something to change unseen.
  if (any(DT$Time > maximum))
    apiError("`doses` has a dose after `duration`. A schedule keeps the doses before its start ",
             "and replaces the ones from it, so every dose it is given has to be inside the ",
             "simulation: raise `duration` to include that dose, or leave it out.")
  levels <- apiTdmLevels(request, drug, unit)
  variability <- apiObject(apiField(request, "variability"), "variability")
  cv <- apiTdmVariability(variability)

  given <- apiObject(apiField(request, "schedule"), "schedule")
  apiRefuseUnknownFields(given, TDM_API_SCHEDULE_FIELDS, "`schedule`")
  target <- apiObject(apiField(given, "target"), "schedule.target")
  apiRefuseUnknownFields(target, TDM_API_TARGET_FIELDS, "`schedule.target`")
  # a time, or a length of time, in the request's unit; NULL where not given
  minutes <- function(x, name, what) {
    v <- apiField(x, name)
    if (is.null(v)) NULL else minutesInUnit(apiNumber(v, what, 0, BAYES_MAX_TIME / TIME_UNITS[[unit]]), unit)
  }
  number <- function(x, name, what, max = MAX_DOSE_VALUE) {
    v <- apiField(x, name)
    if (is.null(v)) NULL else apiNumber(v, what, 0, max)
  }
  flag <- function(name, default) {
    v <- apiField(given, name)
    if (is.null(v)) default else apiFlag(v, paste0("schedule.", name))
  }
  units <- apiField(given, "units")
  if (!is.null(units)) units <- trimws(as.character(apiScalar(units, "schedule.units")))
  start <- minutes(given, "start", "schedule.start")
  every <- minutes(given, "levelEvery", "schedule.levelEvery")
  if (!is.null(every) && every <= 0) apiError("`schedule.levelEvery` must be above 0.")
  metric <- apiField(target, "metric")
  if (!is.null(metric))
    metric <- apiChoice(metric, "schedule.target.metric", names(TDM_API_METRICS))
  miss <- apiField(given, "changeMiss")
  miss <- if (is.null(miss)) 100 * sqrt(TDM_SCHEDULE_CHANGE_COST)
          else apiNumber(miss, "schedule.changeMiss", TDM_API_CHANGE_MISS[1], TDM_API_CHANGE_MISS[2])

  warnings <- as.character(c(
    apiUnknownFields(request, TDM_API_SCHEDULE_REQUEST_FIELDS, "the request"),
    apiUnknownFields(rawPatient, API_PATIENT_FIELDS, "`patient`"),
    apiUnknownFields(variability, TDM_API_VARIABILITY_FIELDS, "`variability`"),
    apiUnknownFields(apiTableFields(apiField(request, "levels")), TDM_API_LEVEL_FIELDS, "`levels`")))
  collect <- function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
  failed <- function(what) function(e) {
    if (inherits(e, "stanpumpr_api_error") || isTimeLimitError(e)) stop(e)
    apiError(what, conditionMessage(e), status = 422L)
  }

  # The patient the levels found, as /tdm/v1/fit finds it
  fit <- withCallingHandlers(
    tryCatch(tdmEngineFit(drug, apiTdmPatient(patient), DT, ET = NULL, observations = levels,
                          pkVariability = cv$clearance, volumeVariability = cv$volume,
                          residualVariability = cv$residual, maximum = maximum),
             error = failed("The fit failed: ")),
    warning = collect)
  warnings <- c(warnings, as.character(unlist(fit$problems)))
  why <- tdmEngineScheduleEligibility(fit, drug)
  if (!is.null(why)) apiError("A schedule cannot be suggested for ", drug, ". ", why)
  entry <- fit$drugs[[drug]]
  concentrationUnits <- apiConcentrationUnits(entry$Concentration.Units)
  offered <- tdmScheduleEntryUnits(entry)
  if (!is.null(units) && !units %in% offered)
    apiError("`schedule.units` must be a unit ", drug, " is infused or repeated in: ",
             paste(offered, collapse = ", "), "; got '", units, "'.")

  # The dialog's defaults, from what the request gave
  seed <- tdmEngineScheduleDefaults(
    fit, drug, DT, levels, maximum,
    given = Filter(Negate(is.null), list(units = units, start = start, levels = every)),
    levelsAsUsed = TRUE)
  or <- function(value, default) if (is.null(value)) default else value
  units <- or(units, seed$units)
  start <- or(start, seed$start)
  every <- or(every, seed$levels)
  course <- flag("course", isTRUE(seed$course))
  # A target RECORDED in a range's place (vancomycin's area over 24 hours,
  # R/tdmTargets.R, 2027-01-01) answers only a request that gives no `value`,
  # which until then was refused.  A request that gives its own `value` is
  # read exactly as it was before the target was recorded: `metric` left out
  # is the concentration, and a bound left out is no bound.  Read as the
  # default for every request, the recorded target made `{"value": 20}` an
  # area of 20 and gave `{"metric": "auc24", "value": 350}` a band of 400 to
  # 600 that refused it, two requests that had been answered (Devin's review
  # of PR 1510): within /tdm/v1 a change may add an answer and never change
  # one.  A therapeutic range keeps the rule it had.
  seedTarget <- seed$target
  if (identical(seedTarget$basis, "recorded") &&
      !is.null(number(target, "value", "schedule.target.value")))
    seedTarget <- list(metric = "curve", after = NA_real_, value = NA_real_, lower = NA_real_,
                       upper = NA_real_, source = NULL, basis = NULL)
  metricCode <- if (is.null(metric)) seedTarget$metric else TDM_API_METRICS[[metric]]
  if (metricCode == "auc" && !course)
    apiError("`schedule.target.metric` \"auc\" is the area under the curve of a course: set ",
             "`schedule.course` to true, so that the drug stops at `schedule.holdTo`. For a ",
             "maintenance regimen's area over 24 hours the metric is \"auc24\".")
  # A target is a number and what it is read as, together.  The drug's range
  # gives the number and the band only for the reading the range is itself
  # (a trough, a level 12 hours after a dose): asked for another reading with
  # no numbers, tacrolimus's trough of 7.5 ng/mL, 4 to 11, became an area
  # over 24 hours of 7.5 ng/mL x h, and the schedule written for it stopped
  # the drug; with a value of 180 the band's top of 11 refused it (Devin's
  # review of PR 1469).
  after <- minutes(target, "after", "schedule.target.after")
  ranged <- identical(metricCode, seedTarget$metric) &&
    (metricCode != "after" || is.null(after) ||
       isTRUE(abs(after - seedTarget$after) < 1e-6))
  fromRange <- function(x) if (ranged) x else NA_real_
  value <- or(number(target, "value", "schedule.target.value"), fromRange(seedTarget$value))
  if (length(value) != 1 || !is.finite(value) || value <= 0)
    apiError("`schedule.target.value` is required and must be above 0: ",
             if (ranged || !isTRUE(is.finite(seedTarget$value)))
               paste0(drug, " has no therapeutic range drawn to take a target from.")
             else paste0(drug, "'s ", if (identical(seedTarget$basis, "recorded")) "recorded target"
                                      else "therapeutic range", " is read as \"",
                         names(TDM_API_METRICS)[match(seedTarget$metric, TDM_API_METRICS)],
                         "\"", if (identical(seedTarget$metric, "after"))
                           paste0(" (", seedTarget$after, " minutes after a dose)"),
                         ", so it gives no target read as \"", metric, "\"",
                         if (identical(metricCode, "after")) " at that time", "."))
  plan <- list(
    start = start, units = units, levelEvery = every,
    maintenance = or(minutes(given, "maintenance", "schedule.maintenance"), seed$maintenance),
    reachBy = or(minutes(given, "reachBy", "schedule.reachBy"), seed$reachBy),
    holdTo = or(minutes(given, "holdTo", "schedule.holdTo"), seed$holdTo),
    course = course,
    step = or(number(given, "step", "schedule.step"), seed$step),
    maxDose = or(number(given, "maxDose", "schedule.maxDose"), NA_real_),
    changeMiss = miss,
    target = list(
      metric = names(TDM_API_METRICS)[match(metricCode, TDM_API_METRICS)],
      value = value,
      lower = or(number(target, "lower", "schedule.target.lower"), fromRange(seedTarget$lower)),
      upper = or(number(target, "upper", "schedule.target.upper"), fromRange(seedTarget$upper)),
      after = or(after, if (identical(metricCode, seedTarget$metric)) seedTarget$after
                        else NA_real_),
      from = or(minutes(target, "from", "schedule.target.from"), seed$aucFrom)))
  if (isTRUE(plan$maxDose <= 0)) apiError("`schedule.maxDose` must be above 0.")
  # A course's area is one number, read at the course's end, and has no time
  # to be reached by: tdmSchedule() takes the start, so `schedule`, which is
  # every entry as used, says the start (CodeRabbit on PR 1469)
  if (metricCode == "auc") plan$reachBy <- plan$start
  wantNext <- flag("nextLevel", FALSE)

  # The search, in what the service's time limit leaves after the fit
  limit <- apiMaxSeconds()
  left <- if (is.na(limit)) TDM_SCHEDULE_MAX_SECONDS
          else min(TDM_SCHEDULE_MAX_SECONDS,
                   limit - (proc.time()[["elapsed"]] - began) - TDM_API_SCHEDULE_MARGIN)
  if (left < 1)
    apiError("The fit took too long to leave time for the schedule. Ask for less: fewer levels ",
             "or a shorter duration.", status = 422L)
  result <- withCallingHandlers(
    tryCatch(
      tdmSchedule(drug, fit$drugs, DT, data.frame(Time = numeric(0), Event = character(0)),
                  start = plan$start, units = plan$units, change = plan$levelEvery,
                  maintenance = plan$maintenance,
                  target = list(metric = metricCode, value = plan$target$value,
                                lower = plan$target$lower, upper = plan$target$upper,
                                after = plan$target$after, from = plan$target$from),
                  reachBy = plan$reachBy, holdTo = plan$holdTo, step = plan$step,
                  maxDose = plan$maxDose,
                  notBefore = if (nrow(levels)) max(levels$Time) else NA_real_,
                  antiseizureInteractions = TRUE, timeLimit = left, course = plan$course,
                  changeCost = (plan$changeMiss / 100)^2),
      tdmScheduleRefused = function(e)
        apiError("The schedule was refused: ", conditionMessage(e), status = 422L),
      error = failed("Suggest a schedule failed: ")),
    warning = collect)
  # the time between levels as used: a repeated unit's is a whole number of doses
  plan$levelEvery <- result$every
  # only the fields the metric reads
  if (metricCode != "after") plan$target$after <- NULL
  if (metricCode != "auc") plan$target$from <- NULL
  plan$target$units <- if (metricCode %in% c("auc", "auc24")) paste(concentrationUnits, "x h")
                       else concentrationUnits

  nextLevel <- if (wantNext)
    tdmScheduleNextLevel(result, plan$units, plan$start, metricCode, TIME_UNITS[[unit]])
  # The request's doses with the schedule in them: the drug's rows at or
  # after the start are the plan it replaces (tdmScheduleReplaced())
  kept <- DT[DT$Time < plan$start - 1e-6, c("Drug", "Time", "Dose", "Units"), drop = FALSE]
  doses <- rbind(kept, result$rows)
  rownames(doses) <- NULL

  b <- entry$bayesian
  updated <- !is.null(b) && !is.null(b$clearance) && !is.null(b$volume)
  list(
    meta = apiMeta(TDM_API_VERSION, duration = maximum,
                   variability = cv, reference = "https://stanpumpr.io"),
    patient = patient[c("weight", "height", "age", "sex")],
    drug = list(Drug = drug, ConcentrationUnits = concentrationUnits),
    estimate = if (updated)
      list(updated = TRUE, clearance = b$clearance, volume = b$volume, levelsUsed = b$n)
    else list(updated = FALSE, clearance = 1, volume = 1, levelsUsed = 0L),
    schedule = plan,
    rows = result$rows,
    doses = doses,
    segments = data.frame(Time = result$segments$Time, Dose = result$segments$Dose,
                          Unrounded = result$segments$Continuous),
    summary = list(inBand = result$inBand, highest = result$highest, steady = result$steady,
                   steadyTime = result$steadyTime, halfLife = result$halfLife,
                   courseEnds = result$course, replaced = result$removed),
    metric = result$metric,
    timeseries = result$curve,
    nextLevel = if (!is.null(nextLevel))
      list(time = nextLevel$time, value = nextLevel$value, rule = nextLevel$rule,
           change = nextLevel$change, dose = nextLevel$dose),
    notes = I(as.character(result$notes)),
    caveats = I(apiScheduleCaveats()),
    warnings = unique(warnings))
}

# ---- HTTP ----------------------------------------------------------------

apiEngineJson <- function(x)
{
  # `warnings` is an array for one warning as for none or several
  # (apiFormatResult() does the same; CodeRabbit on PR 1421)
  if (is.list(x) && !is.data.frame(x) && !is.null(x[["warnings"]]))
    x[["warnings"]] <- I(as.character(x[["warnings"]]))
  as.character(jsonlite::toJSON(x, dataframe = "rows", auto_unbox = TRUE, digits = NA,
                                null = "null", na = "null"))
}

# The longest one request may hold the R process, in seconds, or NA for no
# limit.  R answers one request at a time, so a request's time is every other
# caller's wait, and the work a request asks for is bounded before it starts
# only as well as each bound counts it: ChatGPT's security audit of
# 2026-12-26 (F1) found a 341-byte gas request that passed the step budget
# and ran 65 seconds.  This is the bound behind those bounds: R's own elapsed
# time limit, set for the request's work and cleared after it.  The container
# sets API_MAX_SECONDS_ENV; a service run elsewhere has no limit unless it
# sets one.  The TCI API is not under it (its error codes are a closed list).
API_MAX_SECONDS_ENV <- "STANPUMPR_API_MAX_SECONDS"

apiMaxSeconds <- function(value = Sys.getenv(API_MAX_SECONDS_ENV, "")) {
  seconds <- suppressWarnings(as.numeric(value))
  if (length(seconds) != 1 || is.na(seconds) || !is.finite(seconds) || seconds <= 0) NA_real_ else seconds
}

# Run a request's work under that limit.  R clears the limit as it raises
# it, so code that catches a run's error and carries on must pass this one on
# (isTimeLimitError(); the gas batch and the gas API's own loop do).  Work
# that caught it all the same and returned late is refused here: an answer
# that took longer than the limit is not sent.  The limit is cleared as this
# function is left, which is before the caller's own error handler runs.
apiTimeLimited <- function(work, limit = apiMaxSeconds())
{
  if (is.na(limit)) return(work())
  started <- proc.time()[["elapsed"]]
  setTimeLimit(elapsed = limit, transient = FALSE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  value <- work()
  if (proc.time()[["elapsed"]] - started > limit) stop(API_TIME_LIMIT_TEXT, call. = FALSE)
  value
}

# R's own words for a time limit reached, wherever in an error's message
# they arrive (the gas API quotes a run's error in its own).
API_TIME_LIMIT_TEXT <- "reached elapsed time limit"

# The error to send in an error's place: the time limit's is a 422 that says
# how to ask for less; any other is itself.
apiTimeLimitError <- function(e, limit = apiMaxSeconds())
{
  if (!isTimeLimitError(e)) return(e)
  tryCatch(apiError("The request took longer than this service gives one request",
                    if (is.na(limit)) "" else paste0(" (", format(limit), " s)"),
                    ", and was stopped. Ask for less: a shorter ",
                    "duration, fewer drugs, doses, runs or levels, or a larger step.", status = 422L),
           error = function(limitError) limitError)
}

apiEngineFail <- function(res, e)
{
  e <- apiTimeLimitError(e)
  known <- inherits(e, "stanpumpr_api_error")
  res$status <- if (known) e$status else 500L
  res$setHeader("Content-Type", "application/json")
  if (!known) message("stanpumpR API error: ", conditionMessage(e))
  res$body <- apiEngineJson(list(error = if (known) conditionMessage(e) else
    "Internal error; please report the request that caused it."))
  res
}

apiEngineSend <- function(res, body, type = "application/json")
{
  tooLarge <- apiResponseTooLarge(body)
  if (!is.null(tooLarge)) {
    res$status <- 413L
    res$setHeader("Content-Type", "application/json")
    res$body <- apiEngineJson(list(error = tooLarge))
    return(res)
  }
  res$status <- 200L
  res$setHeader("Content-Type", type)
  res$body <- body
  res
}

# A POST handler: the body is JSON, read by apiParseRequest() so that a
# malformed one is a 400 that says why; `?format=csv` returns the time series
# alone as CSV.
apiEnginePost <- function(work)
{
  force(work)
  function(req, res) {
    tryCatch({
      type <- req$HTTP_CONTENT_TYPE
      if (is.null(type) || !nzchar(type)) type <- req$CONTENT_TYPE
      if (!is.null(type) && nzchar(type) && !grepl("^\\s*application/json\\s*(;|$)", tolower(type)))
        apiError("Send the request body as application/json (its Content-Type was '", type, "').",
                 status = 415L)
      apiQueryOnce(req$argsQuery, "format")
      format <- req$argsQuery$format
      format <- apiChoice(if (is.null(format)) "json" else tolower(as.character(format)[1]),
                          "format", c("json", "csv"))
      body <- apiTimeLimited(function() {
        result <- work(apiParseRequest(req$postBody))
        if (format == "csv") apiCsv(result$timeseries) else apiEngineJson(result)
      })
      apiEngineSend(res, body, if (format == "csv") "text/csv" else "application/json")
    }, error = function(e) apiEngineFail(res, e))
  }
}

# A query parameter given twice is refused: the first was taken without a
# word (ChatGPT's security audit, 2026-12-26).
apiQueryOnce <- function(query, names)
{
  for (name in names) if (length(query[[name]]) > 1)
    apiError("The query parameter `", name, "` is given more than once.")
  invisible(NULL)
}

apiEngineGet <- function(value)
{
  force(value)
  function(req, res) tryCatch(apiEngineSend(res, apiEngineJson(value())),
                              error = function(e) apiEngineFail(res, e))
}

# A mounted router: its routes, a 404 and an error handler in the APIs' shape
# (a body plumber's own parser refuses arrives at the error handler)
apiEngineRouter <- function(gets, posts, notice = NULL)
{
  api <- plumber::pr()
  for (path in names(gets)) api <- plumber::pr_get(api, path, apiEngineGet(gets[[path]]))
  for (path in names(posts)) api <- plumber::pr_post(api, path, apiEnginePost(posts[[path]]))
  api <- plumber::pr_set_404(api, apiEngineNotFound(api, notice))
  plumber::pr_set_error(api, function(req, res, err) {
    # a body plumber's own parser refused: say why, as the handler would have.
    # Only for a POST, the one method with a body to misread: for any other,
    # an unrelated failure would be reported as an empty request (ChatGPT's
    # API audit, 2026-12-26, R6)
    parsed <- if (identical(req$REQUEST_METHOD, "POST"))
      tryCatch(apiParseRequest(req$postBody), error = function(e) e)
    apiEngineFail(res, if (inherits(parsed, "stanpumpr_api_error")) parsed else err)
  })
}

# The not-found handler of a router: 405 with an Allow header when the path
# exists under another method, else 404, both in the APIs' error shape, and
# with the digests' notice where the router is theirs.  plumber's own 405 is
# turned off in apiRouter(): inside a mount it looks the stripped path up in
# the OUTER router, so `POST /tci/v1/health` found the Simulation API's
# `/health`, answered in plumber's shape with an empty Allow header, and the
# TCI API's own handler never ran (ChatGPT's API audit, 2026-12-26, R5).
apiEngineNotFound <- function(router, notice = NULL)
{
  force(router)
  function(req, res) {
    allowed <- tciApiAllowedMethods(router, req$PATH_INFO)
    res$setHeader("Content-Type", "application/json")
    if (length(allowed)) {
      res$status <- 405L
      res$setHeader("Allow", paste(allowed, collapse = ", "))
      error <- paste0(req$REQUEST_METHOD, " is not allowed on this path; use ",
                      paste(allowed, collapse = " or "), ".")
    } else {
      res$status <- 404L
      error <- "No such endpoint; the guide is at / on this server."
    }
    res$body <- apiEngineJson(c(list(error = error), if (!is.null(notice)) list(notice = notice)))
    res
  }
}

# The public prefixes of the mounted APIs
# What every API host answers at /robots.txt: nothing is disallowed.
API_ROBOTS_TXT <- "User-agent: *\nAllow: /\n"

API_MOUNTS <- c("/tci/v1", "/gas/v1", "/tdm/v1", "/digests/v1")

apiHealth <- function(version)
  function() list(status = "ok", apiVersion = version,
                  stanpumpRVersion = as.character(utils::packageVersion("stanpumpR")),
                  build = stanpumpRBuild()$commit)

gasApiRouter <- function()
{
  apiEngineRouter(
    gets = list(
      "/health" = apiHealth(GAS_API_VERSION),
      "/gases" = function() {
        catalog <- apiGasCatalog()
        catalog$Units <- lapply(strsplit(catalog$Units, ",", fixed = TRUE), I)
        catalog
      },
      "/parameters" = function() list(parameters = I(gasParameterNames()),
                                      settings = I(GAS_API_SETTINGS))),
    posts = list("/simulate" = apiGasSimulate))
}

tdmApiRouter <- function()
{
  apiEngineRouter(
    gets = list(
      "/health" = apiHealth(TDM_API_VERSION),
      "/drugs" = function() {
        catalog <- apiDrugCatalog()
        # The registry is read ONCE for the whole catalog: apiAttainmentDrugs()
        # reaches pkVariabilityTable(), which reads and parses the CSV afresh
        # on every call and caches nothing, so asking it per row cost 1.189 s a
        # request against 0.034 s with one read, measured end to end through
        # plumber over this catalog's 384 rows, the answer identical
        # (CodeRabbit's review of PR 1504).
        eligible <- apiAttainmentDrugs()
        # Combination products are left out, /tdm/v1/fit and /tdm/v1/schedule
        # refusing them --- EXCEPT one whose drawn component the probability of
        # target attainment can compute, which the catalog must keep or a
        # caller cannot discover that it can be computed at all: the component
        # has no dose units of its own, so the product's rows are the only way
        # to give it, and without the product in the catalog neither name
        # appears (ampicillin, given as Unasyn; Devin's review of PR 1504).
        computable <- vapply(catalog$Drug, function(d)
          any(combinationExpandDrugNames(d) %in% eligible), logical(1))
        catalog <- catalog[!catalog$Drug %in% names(COMBINATION_PRODUCTS) |
                             computable, , drop = FALSE]
        # the drugs TDMEngineR's page offers: those with a drawn therapeutic
        # range, and those with a dosing target recorded in its place
        catalog$TDMEngineR <- catalog$Drug %in% tdmEngineDrugChoices()
        # those POST /tdm/v1/attainment can compute: a published
        # between-patient variability read in its source, named in
        # `AttainmentDrug` --- for a product, the drawn component it is
        # computed as, which is the name to send in `drug`
        catalog$Attainment <- vapply(catalog$Drug, function(d)
          any(combinationExpandDrugNames(d) %in% eligible), logical(1))
        catalog$AttainmentDrug <- vapply(catalog$Drug, function(d) {
          got <- intersect(combinationExpandDrugNames(d), eligible)
          if (length(got) == 1) got else NA_character_
        }, character(1))
        catalog$Units <- lapply(strsplit(catalog$Units, ",", fixed = TRUE), I)
        catalog
      }),
    posts = list("/fit" = apiTdmFit, "/attainment" = apiTdmAttainment,
                 "/schedule" = apiTdmSchedule))
}

# The largest response the host can deliver, in bytes, or NA for no limit.
# Google Cloud Run delivers at most 32 MiB of a response that is not streamed,
# and plumber does not stream, while the Simulation API's own bounds
# (API_MAX_ROWS) allow a response past that (Devin's review of PR 1428). The
# container sets API_MAX_RESPONSE_ENV; a service run elsewhere has no limit
# unless it sets one. A value that does not read as a positive number is none.
API_MAX_RESPONSE_ENV <- "STANPUMPR_API_MAX_RESPONSE_BYTES"

apiMaxResponseBytes <- function(value = Sys.getenv(API_MAX_RESPONSE_ENV, "")) {
  bytes <- suppressWarnings(as.numeric(value))
  if (length(bytes) != 1 || is.na(bytes) || !is.finite(bytes) || bytes <= 0) NA_real_ else bytes
}

# NULL for a body the host can deliver, else the message of the 413 that
# takes its place, which says how to ask for less, where the host would have
# dropped the response without a word.  Asked by the two functions that send
# a result: apiEngineSend() here and apiSend() in inst/plumber/plumber.R (the
# handlers return the response object itself, which plumber does not pass
# through its serializer hooks, so a hook cannot do this).
apiResponseTooLarge <- function(body, limit = apiMaxResponseBytes()) {
  if (is.na(limit)) return(NULL)
  bytes <- if (is.raw(body)) length(body) else if (is.character(body)) sum(nchar(body, type = "bytes")) else 0
  if (bytes <= limit) return(NULL)
  paste0("The response would be ", ceiling(bytes / 1e6), " MB, and this service delivers at most ",
         floor(limit / 1e6), " MB. Ask for fewer output times, fewer drugs or runs, ",
         "or a shorter duration, or split the request.")
}

#' Every HTTP API of the package in one router
#'
#' The Simulation API at `/` (`POST /simulate`, `GET /drugs`, `GET /health`
#' and the guide), the TCI API at `/tci/v1`, the gas engine's at `/gas/v1`
#' and therapeutic drug monitoring's at `/tdm/v1`.  The repository's root
#' `plumber.R` hands this router to a host that publishes a plumber API from
#' git (Posit Connect); [run_apis()] serves it locally and in the container
#' the public service runs on Google Cloud Run.  Needs the
#' plumber package.
#'
#' @param router the router to add the APIs to; a new one by default.
#' @param docs whether to serve plumber's interactive page at `/__docs__/`.
#' @returns the plumber router.
#' @export
apiRouter <- function(router = NULL, docs = FALSE)
{
  if (!requireNamespace("plumber", quietly = TRUE))
    stop('The APIs need the plumber package: install.packages("plumber")')
  if (is.null(router)) router <- plumber::pr()
  # The body's size: the transport takes what the TCI API's longest history
  # needs, and every other path keeps the Simulation API's 1 MB (a filter,
  # since plumber's own limit is one number for the whole process and is
  # applied before routing; Devin's review of PR 1421: at 1 MB a pump's
  # documented history of 20,000 events was refused before the TCI API saw it)
  # A prefix without its slash (`/tci/v1`) is that API's, not the Simulation
  # API's: it was answered by the mount at `/`, in the wrong API's error
  # shape (ChatGPT's API audit, 2026-12-26, R3)
  router <- plumber::pr_filter(router, "barePrefix", function(req, res) {
    if (as.character(req$PATH_INFO) %in% API_MOUNTS) req$PATH_INFO <- paste0(req$PATH_INFO, "/")
    plumber::forward()
  })
  # /robots.txt: every crawler may read everything.  Steven L. Shafer,
  # 2026-12-27: "I want stanpumpR, GasEngineR, TDMEngineR, and FauxTCI to all
  # be available to web crawlers so that they show up in search engines."
  # Without it the answer was the JSON 404, which a crawler also reads as no
  # restriction; this states the policy instead of leaving it to that reading.
  router <- plumber::pr_filter(router, "robots", function(req, res) {
    if (identical(as.character(req$PATH_INFO), "/robots.txt") &&
        toupper(as.character(req$REQUEST_METHOD)) %in% c("GET", "HEAD")) {
      res$status <- 200L
      res$setHeader("Content-Type", "text/plain; charset=utf-8")
      # A HEAD answer has the headers and no body.
      if (toupper(as.character(req$REQUEST_METHOD)) == "GET") res$body <- API_ROBOTS_TXT
      return(res)
    }
    plumber::forward()
  })
  router <- plumber::pr_filter(router, "bodySize", function(req, res) {
    bytes <- suppressWarnings(as.numeric(req$CONTENT_LENGTH))
    if (length(bytes) != 1 || is.na(bytes)) bytes <- length(req$bodyRaw)
    tci <- startsWith(as.character(req$PATH_INFO), "/tci/")
    if (!tci && isTRUE(bytes > API_MAX_BODY_BYTES)) {
      res$status <- 413L
      res$setHeader("Content-Type", "application/json")
      res$body <- apiEngineJson(c(
        list(error = "The request body is over 1 MB."),
        # every answer under the digests' prefix carries their notice
        if (startsWith(as.character(req$PATH_INFO), "/digests/")) list(notice = DIGEST_NOTICE)))
      return(res)
    }
    plumber::forward()
  })
  router <- plumber::pr_hook(router, "preroute", function(req) {
    req$tciApiReceivedAt <- Sys.time()
    invisible(NULL)
  })
  # A query string plumber cannot decode (`?q=a%00b`: R holds no NUL in a
  # string) fails in plumber's own filter, before any route or mounted
  # router, so it is answered here: plumber's default was a 500 in its own
  # shape, under the digests' prefix without their notice (Devin's API audit,
  # 2026-12-26, B2)
  router <- plumber::pr_set_error(router, apiRouterError)
  router <- plumber::pr_mount(router, "/tci/v1", tciApiMounted())
  router <- plumber::pr_mount(router, "/gas/v1", gasApiRouter())
  router <- plumber::pr_mount(router, "/tdm/v1", tdmApiRouter())
  router <- plumber::pr_mount(router, "/digests/v1", digestApiRouter())
  # last, so the three prefixes above are matched before the Simulation
  # API's own 404
  router <- plumber::pr_mount(router, "/",
                              plumber::pr(system.file("plumber", "plumber.R", package = "stanpumpR")))
  # after the Simulation API's file, which sets its own 1 MB for a service
  # hosted from that file alone
  # and plumber's own 405 off: each router's not-found handler answers a
  # wrong method itself (apiEngineNotFound(), tciApiNotFound())
  plumber::options_plumber(maxRequestSize = TCI_API_MAX_BODY_BYTES, methodNotAllowed = FALSE)
  plumber::pr_set_docs(router, docs)
}

# Whether a request's query string can be decoded, as plumber decodes it
apiQueryReadable <- function(query)
{
  query <- as.character(query)
  if (length(query) != 1 || is.na(query) || !nzchar(query)) return(TRUE)
  if (grepl("%00", query, fixed = TRUE)) return(FALSE)
  !inherits(tryCatch(utils::URLdecode(query), error = function(e) e), "error")
}

# The outer router's error handler: what fails before a request reaches its
# own API.  An unreadable query string is the caller's (400); anything else
# is internal (500).  The TCI API's errors are a closed list with no code for
# a query string, so under its prefix its own handler answers (500 INTERNAL,
# in its shape) until its owner decides otherwise.
apiRouterError <- function(req, res, err)
{
  path <- as.character(req$PATH_INFO)
  if (startsWith(path, "/tci/")) return(tciApiErrorHandler(req, res, err))
  if (!apiQueryReadable(req$QUERY_STRING))
    err <- tryCatch(apiError("The query string cannot be read: it holds a character a URL cannot carry (%00)."),
                    error = function(e) e)
  if (startsWith(path, "/digests/")) digestApiFail(res, err) else apiEngineFail(res, err)
}

#' Serve every HTTP API of the package
#'
#' [apiRouter()], served with `plumber::pr_run()` until interrupted.
#'
#' @param host,port where to listen
#' @param docs whether to serve the interactive page at `/__docs__/`
#' @returns does not return while the service runs
#' @export
run_apis <- function(host = "127.0.0.1", port = 8000, docs = FALSE)
{
  plumber::pr_run(apiRouter(docs = docs), host = host, port = port)
}
