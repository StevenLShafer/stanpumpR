# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code, 2026-10-11, at the request of Steven L. Shafer: an
# API that takes a dose table, the patient's covariates and the length of the
# simulation, and returns the simulated concentrations in a format a script in
# any language can read (JSON, CSV, Excel or XML).
#
# STATUS: run and verified on R 4.3.3 by tests/testthat/test-api.R.
# -----------------------------------------------------------------------------
#
# THE SIMULATION API
# ==================
# Three layers, so that each can be used without the one above it:
#
#   apiSimulate(request)          a request (a list, as parsed from JSON) to a
#                                 result (a list of data frames).  Pure R, no
#                                 Shiny and no HTTP: an R script or RStudio
#                                 session can call it directly.
#   apiFormatResult(result, fmt)  a result to the bytes of one format.
#   inst/plumber/plumber.R        the HTTP service (run_api()): POST /simulate,
#                                 GET /drugs, GET /health.
#
# The request and the result are specified in inst/apidocs/api.md, served
# as a web page at https://stanpumpr.io/api (R/api-docs.R).  The simulation
# itself is simulateDrugsWithCovariates(), the same Shiny-free entry point the
# tests and vignettes use, so the API returns what the app plots.
#
# Units.  The request may give its times in minutes, hours, days or weeks
# (`timeUnit`), weight in kg or lb, height in cm or in, and age in years or
# months; everything is converted on the way in.  The result is always in
# minutes, kg, cm and years, whatever the request used, so that a client never
# has to know how a request was written to read its answer.
#
# Time grid.  Each drug is simulated on its own adaptive time line, dense
# after every dose (R/simulationTimeGrid.R).  A client usually wants one row
# per time with every drug in it, so the requested output times (a regular
# grid by default) are added to every engine's time line with
# withOutputTimes().  The closed-form engines are exact at any point of their
# line, so the values returned are simulated at those times, not interpolated.
# `output.interval = "native"` returns each drug's own time line instead.

API_VERSION <- "1"
API_FORMATS <- c("json", "csv", "xlsx", "xml")
API_CONTENT_TYPES <- c(
  json = "application/json",
  csv  = "text/csv",
  xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
  xml  = "application/xml"
)
API_LAYOUTS <- c("long", "wide")
# The most rows one drug's series may have.  A request for a 1-minute grid
# over a year would otherwise ask for half a million rows per drug.  Applied
# to a requested grid before simulating and to the native grid after it.
API_MAX_POINTS <- 20000L
# The most rows a whole response may hold, every drug and metabolite
# together: the per-drug limit alone let 200 drugs ask for four million.
API_MAX_ROWS <- 500000L
# The fields each object of a request may carry; another is reported in the
# response's warnings, since a misspelt covariate would otherwise be defaulted
# in silence (apiUnknownFields()).
API_REQUEST_FIELDS <- c("patient", "doses", "events", "duration", "timeUnit", "options", "output",
                        "pkMultipliers")
API_PATIENT_FIELDS <- c("weight", "height", "age", "sex", "weightUnit", "heightUnit", "ageUnit",
                        "creatinine", "gestationalAge", "albumin", "ast", "pregnant", "pulmonaryHypertension", "heartFailure", "infection", "race", "ethnicity", "adjustToFFM",
                        "osmolality",
                        "cyp2d6", "cyp2c19", "cyp2c9", "cyp2b6", "vkorc1", "cyp4f2",
                        "opioidTolerance",
                        # The clotting-factor baselines (R/factorBaselines.R, which
                        # loads after this file; test-drugs-factorVIII.R holds the two
                        # lists together)
                        "factorVIIIBaseline", "factorIXBaseline",
                        "factorIIBaseline", "factorVIIBaseline", "factorXBaseline",
                        "fibrinogenBaseline", "igGBaseline",
                        "antithrombinBaseline", "vonWillebrandFactorBaseline")
API_OUTPUT_FIELDS  <- c("times", "interval", "recovery", "format", "layout")
API_OPTIONS_FIELDS <- c("allowIllicitDrugs", "antiseizureInteractions", "unknownDoseFields")
# What a dose-row field the service does not read does to the request: refuse
# it (the default), or ignore it with a warning.
API_UNKNOWN_DOSE_FIELDS <- c("reject", "warn")
API_DOSE_FIELDS    <- c("Drug", "Time", "Dose", "Units")
API_EVENT_FIELDS   <- c("Time", "Event")
# Default grid steps (minutes): the smallest that keeps a series to
# API_DEFAULT_POINTS steps (so API_DEFAULT_POINTS + 1 rows) or fewer: 0.1 minute up to 100 minutes, 1 minute up
# to 1000 minutes, an hour for 6 weeks.
API_DEFAULT_POINTS <- 1000L
API_GRID_STEPS <- c(0.1, 0.25, 0.5, 1, 2, 5, 10, 15, 30, 60, 120, 240, 360,
                    720, 1440, 2880, 10080)
# kg, cm and years per unit.  (Functions: R/constants.R is collated after
# this file.)
apiWeightUnits <- function() c(kg = UNIT_KG, lb = UNIT_LB)
apiHeightUnits <- function() c(cm = UNIT_CM, `in` = UNIT_INCH)
apiAgeUnits    <- function() c(years = 1, months = 1 / 12)

# An error in the request: the HTTP layer answers it with `status` and the
# message, where any other error is a 500.
apiError <- function(..., status = 400L) {
  stop(structure(
    class = c("stanpumpr_api_error", "error", "condition"),
    list(message = paste0(...), call = NULL, status = status)
  ))
}

# The value of `name` in a list, ignoring case and any "_", " " or "." in the
# name, so "effectSite", "effect_site" and "EffectSite" are the same field.
apiField <- function(x, name, default = NULL) {
  if (!is.list(x) || length(x) == 0 || is.null(names(x))) return(default)
  key <- function(s) gsub("[_ .]", "", tolower(s))
  hit <- which(key(names(x)) == key(name))
  if (length(hit) == 0) return(default)
  # Two spellings of one field ("weight" and "Weight", "weightUnit" and
  # "weight_unit"), or one key twice, could carry two values, and the first
  # silently won: refused, so the client and the service cannot disagree.
  if (length(hit) > 1) {
    apiError("`", name, "` is given more than once (",
             paste0("`", names(x)[hit], "`", collapse = ", "), "); give it once.")
  }
  value <- x[[hit]]
  if (is.null(value)) default else value
}

# The names in `x` that are none of `known` (matched as apiField() matches
# them), as a sentence for the response's warnings, or NULL
apiUnknownFields <- function(x, known, where) {
  if (!is.list(x) || is.data.frame(x) || is.null(names(x))) return(NULL)
  key <- function(s) gsub("[_ .]", "", tolower(s))
  unknown <- names(x)[nzchar(names(x)) & !key(names(x)) %in% key(known)]
  if (length(unknown) == 0) return(NULL)
  paste0("Unknown field", if (length(unknown) > 1) "s" else "", " in ", where, " ignored: ",
         paste0("`", unknown, "`", collapse = ", "), ".")
}

apiScalar <- function(x, what) {
  # A JSON object where a value belongs ({"value": 70}) is refused rather than
  # unwrapped, so a misshapen client payload is not read as something else.
  if (is.list(x) && !is.null(names(x))) apiError(what, " must be a single value, not an object.")
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1 || is.na(x)) apiError(what, " must be a single value.")
  x
}

apiNumber <- function(x, what, min = -Inf, max = Inf) {
  x <- apiScalar(x, what)
  # as.numeric(TRUE) is 1: a JSON true where a number belongs was read as 1
  # of whatever the field's unit is (ChatGPT's API audit, 2026-12-26, S4)
  if (is.logical(x)) apiError(what, " must be a number, not true or false.")
  v <- suppressWarnings(as.numeric(x))
  if (!is_valid_number(v, min, max)) {
    apiError(what, " must be a number from ", min, " to ", max, "; got '", x, "'.")
  }
  v
}

# The patient's own pharmacokinetics as multiples of a drug's population
# model: an object keyed by drug, each an object of any of V1, V2, V3, CL1,
# CL2 and CL3 (PK_MULTIPLIER_PARAMETERS), for drugs the request doses.  A TCI
# target still plans on the population model, so the response is what the
# pump delivers to this patient (Richard Epstein's question of 2026-12-10).
# A named list for simulateDrugsWithCovariates(pkMultipliers =), or NULL.
apiPkMultipliers <- function(x, drugs) {
  x <- apiObject(x, "pkMultipliers")
  if (length(x) == 0) return(NULL)
  if (anyDuplicated(names(x)))
    apiError("`pkMultipliers` names ", names(x)[duplicated(names(x))][1], " more than once; give it once.")
  out <- list()
  for (drug in names(x)) {
    if (!drug %in% drugs)
      apiError("`pkMultipliers` names ", drug, ", which the request does not dose.")
    m <- apiObject(x[[drug]], paste0("pkMultipliers.", drug))
    unknown <- setdiff(gsub("[_ .]", "", tolower(names(m))), PK_MULTIPLIER_PARAMETERS)
    if (length(unknown) > 0)
      apiError("`pkMultipliers.", drug, "` takes ", paste(toupper(PK_MULTIPLIER_PARAMETERS), collapse = ", "),
               "; got ", paste(unknown, collapse = ", "), ".")
    v <- numeric(0)
    for (p in PK_MULTIPLIER_PARAMETERS) {
      value <- apiField(m, p)
      if (!is.null(value))
        v[[p]] <- apiNumber(value, paste0("pkMultipliers.", drug, ".", toupper(p)),
                            1 / PK_MULTIPLIER_LIMIT, PK_MULTIPLIER_LIMIT)
    }
    if (length(v) > 0) out[[drug]] <- v
  }
  if (length(out) == 0) NULL else out
}

apiChoice <- function(x, what, choices) {
  x <- as.character(apiScalar(x, what))
  if (!x %in% choices) {
    apiError(what, " must be one of ", paste0("'", choices, "'", collapse = ", "),
             "; got '", x, "'.")
  }
  x
}

apiFlag <- function(x, what) {
  x <- apiScalar(x, what)
  if (is.logical(x)) return(x)
  x <- tolower(as.character(x))
  if (x %in% c("true", "yes", "1")) return(TRUE)
  if (x %in% c("false", "no", "0")) return(FALSE)
  apiError(what, " must be true or false.")
}

# Is `x` a JSON object (a named list, or the empty list `{}` or `[]` parses
# to)?  An array of objects parses to a data frame, which is not one.
apiObject <- function(x, what) {
  if (is.null(x)) return(list())
  if (!is.list(x) || is.data.frame(x) || (length(x) > 0 && is.null(names(x)))) {
    apiError("`", what, "` must be a JSON object.")
  }
  x
}

# The column names a table was sent with (the union over its rows, for an
# array of objects whose rows differ), as a named list apiUnknownFields() reads
apiTableFields <- function(x) {
  nm <- if (is.data.frame(x) || (is.list(x) && !is.null(names(x)))) names(x)
        else if (is.list(x)) unique(unlist(lapply(x, names)))
  if (length(nm) == 0) return(NULL)
  stats::setNames(vector("list", length(nm)), nm)
}

#' Parse a simulation request from JSON
#'
#' @param text the request body, a JSON string (or raw vector)
#' @returns the request as a list, ready for [apiSimulate()]
#' @export
apiParseRequest <- function(text) {
  if (is.raw(text)) text <- rawToChar(text)
  if (is.null(text) || length(text) == 0 || !nzchar(paste(text, collapse = ""))) {
    apiError("The request body is empty; send the request as JSON (see https://stanpumpr.io/api).")
  }
  if (apiEscapedNul(text)) {
    apiError("The request body contains an escaped NUL character (\\u0000), which no field takes.")
  }
  request <- tryCatch(
    jsonlite::fromJSON(paste(text, collapse = "\n"), simplifyVector = TRUE),
    error = function(e) apiError("The request body is not valid JSON: ", conditionMessage(e))
  )
  if (!is.list(request) || is.data.frame(request)) {
    apiError("The request must be a JSON object with `patient`, `doses` and `duration`.")
  }
  # the request as it was sent: a key written twice is refused here, for
  # every API, and the rest is kept for each API to check the fields it
  # reads (apiRequestShape(), apiGasShape())
  sent <- jsonlite::fromJSON(paste(text, collapse = "\n"), simplifyVector = FALSE)
  apiRequestDuplicates(sent)
  attr(request, "sent") <- sent
  request
}

# Whether a JSON text holds an escaped NUL, \u0000, that is an escape (its
# backslash not itself escaped).  jsonlite ends a string at it, so
# "propofol\u0000system" was read as "propofol" and matched the drug list, a
# unit or a sex the same way, and the request was answered 200 for a name
# that is not one (ChatGPT's second security audit, 2026-12-27, F3).  No
# field of any API takes a NUL, so the body is refused before it is parsed.
apiEscapedNul <- function(text) {
  text <- paste(text, collapse = "\n")
  grepl("(?<!\\\\)(?:\\\\\\\\)*\\\\u0000", text, perl = TRUE, useBytes = TRUE)
}

# The cells of a request's tables that are numbers (as apiField() matches names)
API_NUMERIC_CELLS <- c("dose", "time", "concentration")

# What reading a request into tables loses, checked on the request as it was
# sent (ChatGPT's API audit, 2026-12-26, each reproduced first).  The tables
# of a request are simplified to data frames before a field is read, and by
# then: a key given twice in one row has lost one of its two values (the
# first silently won: a dose of 10 and of 100 in one row, S2; two models for
# one drug in `pkMultipliers`, S3; and a `?format=` in the address returned
# before the body's own duplicate was looked for, S8); an array where an
# object belongs reads as that object (a `patient` in an array skipped the
# unknown-field warning, S5); and a true where a dose, a time or a measured
# concentration belongs has become 1 (S4, T1).  Each is a 400 that names the
# place.  An R caller's list has none of these to lose.
#
# A key written twice is refused for every API, by apiParseRequest().  The
# rest is asked by each API of the fields it reads (`objects`, `tables`, as
# apiField() matches names): one API's field is only an unknown field to
# another, which warns of it and must not refuse it (Devin's and CodeRabbit's
# reviews of PR 1435: a Simulation request with a `parameters` array, or
# with a `levels` it does not read, was a 400).
apiRequestDuplicates <- function(x, where = "the request") {
  if (!is.list(x)) return(invisible(NULL))
  nm <- names(x)
  if (!is.null(nm)) {
    dup <- nm[duplicated(nm)]
    if (length(dup))
      apiError("`", dup[1], "` is given more than once in ", where, "; give it once.")
  }
  for (i in seq_along(x))
    apiRequestDuplicates(x[[i]], if (is.null(nm)) paste0(where, " [", i, "]")
                                 else if (where == "the request") paste0("`", nm[i], "`")
                                 else paste0(where, " `", nm[i], "`"))
  invisible(NULL)
}

apiRequestShape <- function(raw, objects, tables) {
  key <- function(s) gsub("[_ .]", "", tolower(s))
  isObject <- function(x) is.list(x) && !is.null(names(x))
  isArray <- function(x) is.list(x) && is.null(names(x))
  if (!isObject(raw)) return(invisible(NULL))
  top <- key(names(raw))
  for (i in seq_along(raw)) {
    name <- names(raw)[i]
    value <- raw[[i]]
    if (top[i] %in% key(objects) && isArray(value))
      apiError("`", name, "` must be a JSON object, not an array.")
    # `output.times`: each time a number or a string.  A true beside a
    # number became 1 when the array was flattened (a sample at 1 minute, or
    # at 60 with `timeUnit` hours, that nobody asked for), and an array
    # inside the array was flattened too (the same audit, F4)
    if (top[i] == "output" && isObject(value)) {
      at <- which(key(names(value)) == "times")
      for (j in at) {
        times <- value[[j]]
        if (isObject(times)) apiError("`output.times` must be an array of times, not an object.")
        if (!is.list(times)) times <- list(times)
        for (cell in times) {
          if (is.list(cell)) apiError("`output.times` must be an array of single times.")
          if (is.logical(cell)) apiError("`output.times`: a time must be a number, not true or false.")
        }
      }
    }
    if (top[i] %in% key(tables) && is.list(value)) {
      logicalCell <- function(cell) is.logical(cell) && length(cell) == 1 && !is.na(cell)
      refuse <- function(row, column)
        apiError("`", name, "` row ", row, ": `", column, "` must be a number, not true or false.")
      # a cell is one value.  An array or an object in a cell is refused
      # here, on the request as sent: beside an ordinary cell in another row
      # the column became a list that was flattened, and a `[true]` came out
      # as 1 (a dose of 1 mg, a level of 1 mcg/mL that entered a fit; the
      # second security audit, 2026-12-27, F2)
      nested <- function(row, column)
        apiError("`", name, "` row ", row, ": `", column, "` must be a single value, ",
                 "not an array or an object.")
      if (isArray(value)) {
        # an array of rows
        for (r in seq_along(value)) if (isObject(value[[r]]))
          for (k in names(value[[r]])) {
            cell <- value[[r]][[k]]
            if (is.list(cell)) nested(r, k)
            if (key(k) %in% API_NUMERIC_CELLS && logicalCell(cell)) refuse(r, k)
          }
      } else {
        # an object of columns
        for (k in names(value)) {
          cells <- value[[k]]
          if (!is.list(cells)) cells <- list(cells)
          for (r in seq_along(cells)) {
            if (is.list(cells[[r]])) nested(r, k)
            if (key(k) %in% API_NUMERIC_CELLS && logicalCell(cells[[r]])) refuse(r, k)
          }
        }
      }
    }
  }
  invisible(NULL)
}

# A table from JSON: an array of objects (a data frame after fromJSON()), an
# object of equal-length columns, or a list of objects (when the rows do not
# all have the same fields).  Column names are matched as apiField() matches
# them and returned as `columns`.
apiTable <- function(x, what, columns, required = columns) {
  if (is.null(x) || length(x) == 0) {
    return(as.data.frame(stats::setNames(rep(list(character(0)), length(columns)), columns)))
  }
  if (!is.data.frame(x)) {
    if (is.list(x) && is.null(names(x))) {
      x <- tryCatch(
        do.call(rbind, lapply(x, function(r) as.data.frame(r, stringsAsFactors = FALSE))),
        error = function(e) apiError(what, " rows must all have the same fields."))
    } else if (is.list(x)) {
      lengths <- vapply(x, length, integer(1))
      if (length(unique(lengths)) != 1) apiError(what, " columns must all have the same length.")
      x <- as.data.frame(x, stringsAsFactors = FALSE)
    } else {
      apiError(what, " must be an array of rows or an object of columns.")
    }
  }
  out <- lapply(columns, function(col) apiField(as.list(x), col))
  names(out) <- columns
  missing <- columns[vapply(out, is.null, logical(1))]
  missing <- intersect(missing, required)
  if (length(missing) > 0) {
    apiError(what, " is missing the column(s) ", paste0("'", missing, "'", collapse = ", "), ".")
  }
  out[vapply(out, is.null, logical(1))] <- list(rep(NA, nrow(x)))
  # Every cell one value: an empty array ("Dose": []) or an object
  # ("Dose": {"value": 100}) is refused here, row by row, rather than failing
  # later as a server error or being read as a scalar.
  for (col in columns) {
    v <- out[[col]]
    bad <- if (is.data.frame(v)) 1L
           else if (is.list(v)) which(!vapply(v, function(cell) is.atomic(cell) && length(cell) == 1,
                                               logical(1)))
           else integer(0)
    if (length(bad) > 0) {
      apiError(what, " row ", bad[1], ": `", col, "` must be a single value.")
    }
  }
  as.data.frame(lapply(out, unlist), stringsAsFactors = FALSE)
}

# A time (a number in `unit`, or "H:MM" elapsed) to minutes
apiTimes <- function(x, unit, what) {
  # A number is converted as a number.  It was written out with
  # as.character() first, which gives "5e-05" for 0.00005 and "1e+05" for
  # 100000.0, and the reader of typed times takes no exponent: a time under
  # a ten-thousandth of the unit, and a whole number of 100,000 or more sent
  # with a decimal point or beside a fractional time, were refused (Gemini's
  # API audit, 2026-12-26, B2).  A string with an exponent is a number too:
  # a column of numbers with one "H:MM" in it arrives as strings.
  if (is.numeric(x)) {
    minutes <- minutesInUnit(as.numeric(x), unit)
  } else {
    text <- trimws(as.character(x))
    minutes <- displayTimeToMinutes(text, REFERENCE_TIME_NONE, unit)
    exponent <- is.na(minutes) & !is.na(text) &
      grepl("^([0-9]+\\.?[0-9]*|\\.[0-9]+)[eE][+-]?[0-9]+$", text)
    if (any(exponent)) minutes[exponent] <- minutesInUnit(as.numeric(text[exponent]), unit)
  }
  # is.finite: a few hundred digits read as Inf, which is not NA
  bad <- which(!is.finite(minutes) | minutes < 0)
  if (length(bad) > 0) {
    apiError(what, " row ", bad[1], ": time '", x[bad[1]], "' is not a non-negative number of ",
             unit, " (or elapsed H:MM).")
  }
  minutes
}

# The patient block to the covariates simulateDrugsWithCovariates() takes, in
# kg, cm and years.  Every field but weight, height, age and sex is optional
# and has the app's default.
apiPatient <- function(patient) {
  # one patient, as an object: a table of one row read as that patient, and
  # its unknown fields were then not named in `warnings` (ChatGPT's API
  # audit, 2026-12-26, S5)
  if (is.data.frame(patient) || (is.list(patient) && length(patient) > 0 && is.null(names(patient))))
    apiError("`patient` must be a JSON object, not an array.")
  if (!is.list(patient) || length(patient) == 0) {
    apiError("`patient` is required: weight, height, age and sex.")
  }
  get <- function(name, default = NULL) apiField(patient, name, default)
  required <- c("weight", "height", "age", "sex")
  missing <- required[vapply(required, function(n) is.null(get(n)), logical(1))]
  if (length(missing) > 0) {
    apiError("`patient` is missing ", paste0("'", missing, "'", collapse = ", "), ".")
  }

  weightUnit <- apiChoice(get("weightUnit", "kg"), "patient.weightUnit", names(apiWeightUnits()))
  heightUnit <- apiChoice(get("heightUnit", "cm"), "patient.heightUnit", names(apiHeightUnits()))
  ageUnit    <- apiChoice(get("ageUnit", "years"), "patient.ageUnit", names(apiAgeUnits()))
  weight <- apiNumber(get("weight"), "patient.weight") * apiWeightUnits()[[weightUnit]]
  height <- apiNumber(get("height"), "patient.height") * apiHeightUnits()[[heightUnit]]
  age    <- apiNumber(get("age"), "patient.age") * apiAgeUnits()[[ageUnit]]
  # The limits are the app's, checked after conversion so they mean the same
  # thing whatever unit the request used.
  if (!is_valid_number(weight, MIN_WEIGHT, MAX_WEIGHT)) {
    apiError("patient.weight must be from ", MIN_WEIGHT, " to ", MAX_WEIGHT, " kg.")
  }
  if (!is_valid_number(height, MIN_HEIGHT, MAX_HEIGHT)) {
    apiError("patient.height must be from ", MIN_HEIGHT, " to ", MAX_HEIGHT, " cm.")
  }
  if (!is_valid_number(age, MIN_AGE, MAX_AGE)) {
    apiError("patient.age must be from ", MIN_AGE, " to ", MAX_AGE, " years.")
  }

  creatinine <- get("creatinine")
  if (!is.null(creatinine)) {
    creatinine <- apiNumber(creatinine, "patient.creatinine", MIN_CREATININE, MAX_CREATININE)
  }
  # Read only by the neonatal models (dobutamineNeonatal); omitted is a term
  # birth.
  gestationalAge <- get("gestationalAge")
  if (!is.null(gestationalAge)) {
    gestationalAge <- apiNumber(gestationalAge, "patient.gestationalAge",
                                MIN_GESTATIONAL_AGE, MAX_GESTATIONAL_AGE)
  }
  # Read only by the models with an albumin term (methotrexate,
  # methotrexatePediatric); omitted is each model's reference albumin.
  albumin <- get("albumin")
  if (!is.null(albumin)) {
    albumin <- apiNumber(albumin, "patient.albumin", MIN_ALBUMIN, MAX_ALBUMIN)
  }
  # Read only by the models with an AST term (epirubicin); omitted is each
  # model's reference AST.
  ast <- get("ast")
  if (!is.null(ast)) {
    ast <- apiNumber(ast, "patient.ast", MIN_AST, MAX_AST)
  }
  # The clotting-factor baselines, each read only by its factor's
  # concentrates (R/factorBaselines.R); omitted is the model's source
  # population's.
  factorBaselines <- list()
  for (name in names(FACTOR_BASELINE_FIELDS)) {
    value <- get(name)
    if (!is.null(value)) {
      field <- FACTOR_BASELINE_FIELDS[[name]]
      factorBaselines[[name]] <- apiNumber(value, paste0("patient.", name), field$min, field$max)
    }
  }
  sex <- apiChoice(tolower(apiScalar(get("sex"), "patient.sex")), "patient.sex", SEX_VALUES)
  # Read only by the models with a measured change in pregnancy (R/pregnancy.R);
  # getDrugPK() would refuse it for a man, but the request is told why first.
  pregnant <- apiFlag(get("pregnant", FALSE), "patient.pregnant")
  if (pregnant && sex != SEX_FEMALE) {
    apiError("patient.pregnant is true, so patient.sex must be 'female'.")
  }
  list(
    weight      = weight,
    height      = height,
    age         = age,
    sex         = sex,
    pregnant    = pregnant,
    # Read only by the models of a drug with a separate PAH population
    # (sildenafil, tadalafil; R/pulmonaryHypertension.R)
    pulmonaryHypertension = apiFlag(get("pulmonaryHypertension", FALSE),
                                    "patient.pulmonaryHypertension"),
    # Read only by the models that fitted heart failure (R/heartFailure.R)
    heartFailure = apiFlag(get("heartFailure", FALSE),
                           "patient.heartFailure"),
    # Read only by the models with an infection term (R/infection.R)
    infection   = apiChoice(get("infection", INFECTION_DEFAULT), "patient.infection",
                            INFECTION_VALUES),
    # Read only by the models with a race or ethnicity term (R/race.R)
    race        = apiChoice(get("race", RACE_DEFAULT), "patient.race", RACE_VALUES),
    ethnicity   = apiChoice(get("ethnicity", ETHNICITY_DEFAULT), "patient.ethnicity",
                            ETHNICITY_VALUES),
    adjustToFFM = apiFlag(get("adjustToFFM", TRUE), "patient.adjustToFFM"),
    osmolality  = apiNumber(get("osmolality", OSMOLALITY_DEFAULT), "patient.osmolality",
                            MIN_OSMOLALITY, MAX_OSMOLALITY),
    creatinine  = creatinine,
    gestationalAge = gestationalAge,
    albumin     = albumin,
    ast         = ast,
    factorBaselines = factorBaselines,
    cyp2d6      = apiChoice(get("cyp2d6", CYP2D6_DEFAULT), "patient.cyp2d6", CYP2D6_VALUES),
    cyp2c19     = apiChoice(get("cyp2c19", CYP2C19_DEFAULT), "patient.cyp2c19", CYP2C19_VALUES),
    cyp2c9      = apiChoice(get("cyp2c9", CYP2C9_DEFAULT), "patient.cyp2c9", CYP2C9_VALUES),
    cyp2b6      = apiChoice(get("cyp2b6", CYP2B6_DEFAULT), "patient.cyp2b6", CYP2B6_VALUES),
    # The vitamin-K antagonists' two genotypes.  Both default to the most
    # sensitive genotype rather than the commonest, so a client that knows the
    # genotype must be able to say so: see VKORC1_DEFAULT in R/constants.R.
    vkorc1      = apiChoice(get("vkorc1", VKORC1_DEFAULT), "patient.vkorc1", VKORC1_VALUES),
    cyp4f2      = apiChoice(get("cyp4f2", CYP4F2_DEFAULT), "patient.cyp4f2", CYP4F2_VALUES),
    # The Patient Profile's Opioid tolerance: it raises each opioid's MEAC,
    # band and recovery threshold (opioidToleranceDefaults()), not its
    # concentrations.
    opioidTolerance = apiChoice(get("opioidTolerance", OPIOID_TOLERANCE_DEFAULT),
                                "patient.opioidTolerance", OPIOID_TOLERANCE_VALUES)
  )
}

# The dose table, checked row by row against the drug library, with Time in
# minutes.  The checks are validateDoseTableInput()'s, plus the one the app
# makes through its units dropdowns: each drug only takes its own units.
apiDoses <- function(doses, unit, maximum, allowIllicit,
                     drugDefaults = getDrugDefaultsGlobal(), illicitOption = TRUE) {
  DT <- apiTable(doses, "`doses`", API_DOSE_FIELDS)
  if (is.logical(DT$Dose) && any(!is.na(DT$Dose)))
    apiError("`doses` row ", which(!is.na(DT$Dose))[1], ": `Dose` must be a number, not true or false.")
  if (nrow(DT) == 0) apiError("`doses` is empty: give at least one dose.")
  if (nrow(DT) > MAX_DOSE_ROWS) apiError("`doses` has more than ", MAX_DOSE_ROWS, " rows.")

  DT$Drug  <- trimws(as.character(DT$Drug))
  DT$Units <- trimws(as.character(DT$Units))
  dose <- suppressWarnings(as.numeric(DT$Dose))
  for (i in seq_len(nrow(DT))) {
    drug <- DT$Drug[i]
    row <- match(drug, drugDefaults$Drug)
    if (is.na(row)) {
      apiError("`doses` row ", i, ": unknown drug '", drug, "'. GET /drugs lists the drugs.")
    }
    if (isGasDrug(drug)) {
      # ("the API does not simulate inhaled agents yet" until the gas API
      # was served beside this one; the same audit, B4)
      apiError("`doses` row ", i, ": ", drug, " is an inhaled agent, which this endpoint does ",
               "not simulate; the gas engine's API does (POST /gas/v1/simulate).")
    }
    if (!allowIllicit && isIllicitDrug(drug, drugDefaults)) {
      # the remedy is offered only where it exists: the fit has no such option,
      # and its message sent a client to set one (ChatGPT's API audit, T3)
      apiError("`doses` row ", i, ": ", drug, " is in the '", ILLICIT_DRUG_CATEGORY,
               "' category, an opt-in research model",
               if (illicitOption) "; set options.allowIllicitDrugs to true."
               else ", which this endpoint does not take.")
    }
    # A metabolite-only drug's Units are NA, and a unit sent as null reads
    # as NA, so `NA %in% NA` let enalaprilat or desmetramadol be dosed in no
    # unit and simulated (Carbon's fourth UI audit, 2026-11-15, H6).
    allowed <- unlist(drugDefaults$Units[[row]])
    allowed <- allowed[!is.na(allowed) & nzchar(allowed)]
    product <- combinationProductFor(drug)
    if (length(allowed) == 0 && !is.na(product)) {
      apiError("`doses` row ", i, ": ", drug, " is given as ", product, "; dose '", product,
               "', which is drawn as ", drug, ". GET /drugs lists the drugs.")
    }
    if (length(allowed) == 0) {
      apiError("`doses` row ", i, ": ", drug, " is formed as a metabolite of another drug and ",
               "cannot be dosed itself. GET /drugs lists the drugs that can.")
    }
    # A candidate of a model group (after the metabolite check, so that a
    # metabolite's candidate, doxorubicinolPerezBlanco, says it is a metabolite)
    if (drug %in% modelCandidates()) {
      apiError("`doses` row ", i, ": ", drug, " is one of the published models of ",
               modelCandidateGroup(drug), "; dose '", modelCandidateGroup(drug),
               "', and the model is chosen for the patient. GET /drugs lists the drugs.")
    }
    if (is.na(DT$Units[i]) || !nzchar(DT$Units[i])) {
      apiError("`doses` row ", i, ": `units` is missing. The units of ", drug, " are: ",
               paste(allowed, collapse = ", "), ".")
    }
    if (!DT$Units[i] %in% allowed) {
      apiError("`doses` row ", i, ": '", DT$Units[i], "' is not a unit of ", drug,
               ". Its units are: ", paste(allowed, collapse = ", "), ".")
    }
    if (!is_valid_number(dose[i], 0, MAX_DOSE_VALUE)) {
      apiError("`doses` row ", i, ": dose '", DT$Dose[i], "' must be a non-negative number.")
    }
  }
  DT$Dose <- dose
  DT$Time <- apiTimes(DT$Time, unit, "`doses`")
  if (any(DT$Units %in% tciUnits) && maximum > ACUTE_MAX_PLOT_MINUTES) {
    apiError("Target-controlled (", paste(tciUnits, collapse = ", "), ") doses are ",
             "simulated only up to a week; shorten `duration`.")
  }
  DT <- DT[order(DT$Drug, DT$Time), ]
  rownames(DT) <- NULL
  DT
}

apiEvents <- function(events, unit, eventDefaults = getEventDefaults()) {
  ET <- apiTable(events, "`events`", API_EVENT_FIELDS)
  if (nrow(ET) > MAX_EVENT_ROWS) apiError("`events` has more than ", MAX_EVENT_ROWS, " rows.")
  ET$Event <- as.character(ET$Event)
  unknown <- which(!ET$Event %in% eventDefaults$Event)
  if (length(unknown) > 0) {
    apiError("`events` row ", unknown[1], ": unknown event '", ET$Event[unknown[1]],
             "'. The events are: ", paste(eventDefaults$Event, collapse = ", "), ".")
  }
  ET$Time <- if (nrow(ET) == 0) numeric(0) else apiTimes(ET$Time, unit, "`events`")
  ET[, c("Time", "Event")]
}

# The output times (minutes): `times` if given, else a regular grid with step
# `interval`, else the default grid.  NULL means each drug's own points.
apiOutputTimes <- function(output, unit, maximum, maxPoints = API_MAX_POINTS,
                           pointsName = "rows at most per drug", native = TRUE) {
  times <- apiField(output, "times")
  if (!is.null(times)) {
    if (length(unlist(times)) == 0) {
      apiError("`output.times` is empty: give at least one time, or leave it out for the default grid.")
    }
    times <- sort(unique(apiTimes(unlist(times), unit, "`output.times`")))
    if (any(times > maximum)) apiError("`output.times` must not be later than `duration`.")
    # the endpoint's own limit: the gas API's 2,000 was reported as 20,000
    # for a list longer than that (the same audit, B3)
    if (length(times) > maxPoints) {
      apiError("`output.times` has more than ", maxPoints, " times.")
    }
    return(times)
  }
  interval <- apiField(output, "interval")
  if (identical(tolower(as.character(interval)), "native")) {
    if (!native) apiError("output.interval must be a number; this endpoint has no native grid.")
    return(NULL)
  }
  step <- if (is.null(interval)) {
    fits <- API_GRID_STEPS[maximum / API_GRID_STEPS <= API_DEFAULT_POINTS]
    if (length(fits) == 0) max(API_GRID_STEPS) else fits[1]
  } else {
    apiNumber(interval, "output.interval", 0, Inf) * TIME_UNITS[[unit]]
  }
  if (step <= 0) apiError("output.interval must be greater than 0", if (native) ", or \"native\"", ".")
  if (maximum / step + 1 > maxPoints) {
    # the smallest interval that fits, rounded UP at three figures: rounded
    # to nearest, the interval the message named could itself be refused
    least <- maximum / (maxPoints - 1) / TIME_UNITS[[unit]]
    digits <- 2 - floor(log10(least))
    apiError("output.interval is too small: ", maxPoints, " ", pointsName, " ",
             "(", format(ceiling(least * 10^digits) / 10^digits, scientific = FALSE), " ", unit,
             " or more for this duration).")
  }
  # Built from integers so 0.1-minute steps do not drift.
  times <- seq(0, floor(maximum / step + 1e-9)) * step
  gap <- maximum - utils::tail(times, 1)
  # A final grid point that is the endpoint to rounding IS the endpoint: left
  # as it fell it sat a few 1e-15 below, on the wrong side of a dose given
  # there, so the series ended pre-dose while the reported peak was post-dose
  # (Devin's finding on PR 1305)
  if (abs(gap) <= 1e-9) times[length(times)] <- maximum else if (gap > 1e-9) times <- c(times, maximum)
  times
}

# A drug's simulated series on `times` (NULL: its own points).  The engines
# simulated every one of `times` (withOutputTimes()), so approx() only picks
# them out; it interpolates only for a series built on some other line.
# Where the line has two points at one time, the last is reported.
apiSeries <- function(wide, times, recovery) {
  wide <- wide[order(wide$Time), ]
  if (is.null(times)) {
    out <- data.frame(Time = wide$Time, Plasma = wide$Plasma, EffectSite = wide$`Effect Site`)
    if (recovery) out$Recovery <- wide$Recovery
    return(out)
  }
  last <- list("ordered", function(y) y[length(y)])
  at <- function(y, naRm = TRUE) {
    if (sum(!is.na(y)) < 2) return(rep(NA_real_, length(times)))
    stats::approx(wide$Time, y, xout = times, ties = last, rule = 2, na.rm = naRm)$y
  }
  out <- data.frame(Time = times, Plasma = at(wide$Plasma), EffectSite = at(wide$`Effect Site`))
  # A stretch where the time until threshold could not be computed stays
  # missing rather than being interpolated across; see finishDrugSeries().
  if (recovery) out$Recovery <- at(wide$Recovery, naRm = FALSE)
  out
}

apiConcentrationUnits <- function(units) {
  switch(as.character(units),
         "mcg" = "mcg/mL", "ng" = "ng/mL", "mg" = "mg/mL", "pg" = "pg/mL",
         "mOsm" = "mOsm/kg",
         "mmol" = "mmol/L", "mcU" = "mcU/mL", "IU" = "IU/mL", "IUdL" = "IU/dL", "mgdL" = "mg/dL", "gL" = "g/L", "INR" = "INR",
         as.character(units))
}

#' Simulate a dose table for one patient
#'
#' The engine behind the HTTP API (`run_api()`), callable directly from R.
#' The request format is specified at <https://stanpumpr.io/api>; in short:
#'
#' ```
#' list(
#'   patient  = list(weight = 70, height = 170, age = 50, sex = "male"),
#'   duration = 4, timeUnit = "hours",
#'   doses    = data.frame(Drug = "propofol", Time = 0, Dose = 150, Units = "mg")
#' )
#' ```
#'
#' @param request a list, usually from [apiParseRequest()]: `patient`
#'   (weight, height, age, sex and the optional covariates), `doses` (Drug,
#'   Time, Dose, Units), `duration`, and optionally `timeUnit`, `events` and
#'   `output` (`interval`, `times`, `recovery`).
#' @returns a list: `meta` (versions and units), `patient` (the covariates as
#'   simulated, in kg, cm and years), `drugs` (one row per simulated drug:
#'   concentration units and peaks), `doses` (the full dose sequence,
#'   including target-controlled infusion rates and repeated scheduled doses),
#'   `events`, `timeseries` (Drug, Time, Plasma, EffectSite and optionally
#'   Recovery) and `warnings`.  Every time is in minutes.  Errors in the
#'   request are signalled with class `stanpumpr_api_error`.
#' @export
apiSimulate <- function(request) {
  if (!is.list(request)) apiError("The request must be a list (a JSON object).")
  apiRequestShape(attr(request, "sent"), objects = c("patient", "output", "options", "pkMultipliers"),
                  tables = c("doses", "events"))
  opts    <- apiObject(apiField(request, "options"), "options")
  output  <- apiObject(apiField(request, "output"), "output")
  unit <- apiChoice(apiField(request, "timeUnit", TIME_UNIT_DEFAULT), "timeUnit", names(TIME_UNITS))

  duration <- apiField(request, "duration")
  if (is.null(duration)) apiError("`duration` is required: the length of the simulation in ", unit, ".")
  # minutesInUnit(), the same conversion apiTimes() gives a dose time, so that
  # a dose at the duration's own number is not read as later than it
  maximum <- minutesInUnit(apiNumber(duration, "duration", 0, Inf), unit)
  longest <- max(MAX_TIME_VALUES)
  if (maximum <= 0 || maximum > longest) {
    apiError("`duration` must be greater than 0 and at most ", signif(longest / TIME_UNITS[[unit]], 4),
             " ", unit, " (", longest / MINS_PER_DAY, " days).")
  }

  patient <- apiPatient(apiField(request, "patient"))
  # A dose-row field the service does not read (a "stopTime" on an infusion,
  # say) would otherwise vanish while the client believes it took effect, and
  # change the regimen simulated, so by default it is refused (Steven L.
  # Shafer, 2026-11-02); "warn" ignores it and names it in `warnings`.
  unknownDoseFields <- apiChoice(apiField(opts, "unknownDoseFields", "reject"),
                                 "options.unknownDoseFields", API_UNKNOWN_DOSE_FIELDS)
  unknownDoses <- apiUnknownFields(apiTableFields(apiField(request, "doses")), API_DOSE_FIELDS, "`doses`")
  if (!is.null(unknownDoses) && unknownDoseFields == "reject") {
    apiError(sub(" ignored: ", " refused: ", unknownDoses, fixed = TRUE),
             " The service reads only Drug, Time, Dose and Units (an infusion is stopped by a row ",
             "with a rate of 0). Remove the field, or set options.unknownDoseFields to \"warn\" ",
             "to have it ignored.")
  }
  DT <- apiDoses(apiField(request, "doses"), unit, maximum,
                 allowIllicit = apiFlag(apiField(opts, "allowIllicitDrugs", FALSE),
                                        "options.allowIllicitDrugs"))
  # A combination product (Coartem) is simulated, counted and returned as its
  # components, each its own drug (R/combination-products.R).
  DT <- expandCombinationProducts(DT)
  ET <- apiEvents(apiField(request, "events"), unit)
  # On by default, as the app's Graph Options box is (Steven L. Shafer,
  # 2026-10-28), so the API returns what the app plots; it changes only a
  # dose table with an interacting pair of antiseizure drugs, or carbamazepine.
  asmInteractions <- apiFlag(apiField(opts, "antiseizureInteractions", TRUE),
                             "options.antiseizureInteractions")
  recovery <- apiFlag(apiField(output, "recovery", FALSE), "output.recovery")
  times <- apiOutputTimes(output, unit, maximum)
  pkMultipliers <- apiPkMultipliers(apiField(request, "pkMultipliers"), unique(DT$Drug))

  # The work and the response are bounded before anything is simulated: the
  # repeats a schedule expands to (the 500-row limit is on entered rows; see
  # MAX_SCHEDULED_DOSES), and the rows a requested grid asks for over every
  # drug.  The native grid and the metabolites are checked after.
  repeats <- scheduledDoseCount(DT, maximum)
  if (repeats > MAX_SCHEDULED_DOSES) {
    apiError("The scheduled doses repeat ", format(repeats, big.mark = ","), " times over `duration`, ",
             "more than the ", format(MAX_SCHEDULED_DOSES, big.mark = ","), " the service simulates; ",
             "shorten `duration` or choose less frequent schedules.")
  }
  nDrugs <- length(unique(DT$Drug))
  if (!is.null(times) && nDrugs * length(times) > API_MAX_ROWS) {
    apiError("`output` asks for ", format(nDrugs * length(times), big.mark = ","), " rows (", nDrugs,
             " drugs x ", length(times), " times), more than the ", format(API_MAX_ROWS, big.mark = ","),
             " a response may hold; use a coarser output.interval or fewer output.times.")
  }

  # as.character(): with nothing unknown every call returns NULL and c() of
  # them is NULL, which jsonlite writes as {} where the documented shape is []
  warnings <- as.character(c(
    apiUnknownFields(request, API_REQUEST_FIELDS, "the request"),
    apiUnknownFields(apiField(request, "patient"), API_PATIENT_FIELDS, "`patient`"),
    apiUnknownFields(output, API_OUTPUT_FIELDS, "`output`"),
    apiUnknownFields(opts, API_OPTIONS_FIELDS, "`options`"),
    unknownDoses,  # reached only with options.unknownDoseFields "warn"
    apiUnknownFields(apiTableFields(apiField(request, "events")), API_EVENT_FIELDS, "`events`")
  ))
  # After the end, not at it: a dose AT the end is given, as one at time 0
  # is (Shafer, 2026-12-13; simCpCe()).
  late <- unique(DT$Drug[DT$Time > maximum])
  if (length(late) > 0) {
    warnings <- c(warnings, paste0(
      "Doses after the end of the simulation are ignored (",
      paste(late, collapse = ", "), ")."))
  }

  sim <- withCallingHandlers(
    tryCatch(
      withOutputTimes(times, simulateDrugsWithCovariates(
        DT, ET, patient$weight, patient$height, patient$age, patient$sex,
        maximum, recovery,
        cyp2d6 = patient$cyp2d6, cyp2c19 = patient$cyp2c19, cyp2c9 = patient$cyp2c9,
        cyp2b6 = patient$cyp2b6, vkorc1 = patient$vkorc1, cyp4f2 = patient$cyp4f2,
        adjustToFFM = patient$adjustToFFM, osmolality = patient$osmolality,
        creatinine = patient$creatinine, pregnant = patient$pregnant,
        pulmonaryHypertension = patient$pulmonaryHypertension,
        heartFailure = patient$heartFailure,
        infection = patient$infection,
        race = patient$race, ethnicity = patient$ethnicity,
        gestationalAge = patient$gestationalAge,
        albumin = patient$albumin,
        ast = patient$ast,
        factorBaselines = patient$factorBaselines,
        antiseizureInteractions = asmInteractions,
        opioidTolerance = patient$opioidTolerance,
        pkMultipliers = pkMultipliers),
        # The peaks below are read off each drug's time line, so it must
        # sample the peak after a dose however long the simulation is.
        resolvePeaks = TRUE),
      error = function(e) {
        if (inherits(e, "stanpumpr_api_error")) stop(e)
        # a drug whose model cannot take pkMultipliers is the request's error
        if (grepl("^PK multipliers are not available", conditionMessage(e)))
          apiError("`pkMultipliers`: ", conditionMessage(e))
        apiError("The simulation failed: ", conditionMessage(e), status = 422L)
      }),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  sim <- Filter(function(d) !is.null(d$wide) && nrow(d$wide) > 0, sim)

  # The response's size, now that the native time lines and the metabolites
  # are known.  422: the request was valid, the result is too large to return.
  rows <- vapply(sim, function(d) if (is.null(times)) nrow(d$wide) else length(times), integer(1))
  if (is.null(times) && any(rows > API_MAX_POINTS)) {
    apiError("The native time line of ", paste(names(rows)[rows > API_MAX_POINTS], collapse = ", "),
             " has more than ", format(API_MAX_POINTS, big.mark = ","), " rows; give output.interval ",
             "or output.times instead of \"native\".", status = 422L)
  }
  if (sum(rows) > API_MAX_ROWS) {
    apiError("The response would have ", format(sum(rows), big.mark = ","), " rows over ", length(rows),
             " drugs, more than the ", format(API_MAX_ROWS, big.mark = ","), " it may hold; use a coarser ",
             "output.interval or simulate fewer drugs.", status = 422L)
  }

  series <- lapply(names(sim), function(drug) {
    s <- apiSeries(sim[[drug]]$wide, times, recovery)
    cbind(Drug = drug, s)
  })
  timeseries <- do.call(rbind, series)
  rownames(timeseries) <- NULL

  given <- unique(DT$Drug)
  peak <- function(t, y) {
    if (all(is.na(y))) return(c(NA_real_, NA_real_))
    i <- which.max(y)
    c(y[i], t[i])
  }
  drugs <- do.call(rbind, lapply(names(sim), function(drug) {
    d <- sim[[drug]]
    w <- d$wide
    cp <- peak(w$Time, w$Plasma)
    ce <- peak(w$Time, w$`Effect Site`)
    data.frame(
      Drug               = drug,
      Dosed              = drug %in% given,
      ConcentrationUnits = apiConcentrationUnits(d$Concentration.Units),
      MEAC               = if (is.null(d$MEAC) || d$MEAC == 0) NA_real_ else d$MEAC,
      PeakPlasma         = cp[1],
      TimePeakPlasma     = cp[2],
      PeakEffectSite     = ce[1],
      TimePeakEffectSite = ce[2],
      # The concentration `Recovery` counts down to (endCe, after any opioid
      # tolerance), in ConcentrationUnits; null for a drug with none.
      RecoveryThreshold  = if (isTRUE(d$endCe > 0)) d$endCe else NA_real_,
      stringsAsFactors   = FALSE
    )
  }))
  timeseries$ConcentrationUnits <- drugs$ConcentrationUnits[match(timeseries$Drug, drugs$Drug)]

  doses <- exportDoseTable(DT, sim)
  doses <- doses[, c("Drug", "Time", "Dose", "Units")]
  doses$Time <- as.numeric(doses$Time)
  # A row after the end of the simulation is listed (it was sent) but did
  # not enter it; a row AT the end did.
  doses$Simulated <- doses$Time <= maximum

  result <- list(
    meta = list(
      apiVersion       = API_VERSION,
      stanpumpRVersion = as.character(utils::packageVersion("stanpumpR")),
      # The commit the service was built from (stanpumpRBuild()), so an
      # estimate can be traced to the exact model code; null when it is not
      # recorded (a source install).
      build            = stanpumpRBuild()$commit,
      generated        = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      timeUnit         = "minutes",
      duration         = maximum,
      grid             = if (is.null(times)) "native" else "requested",
      antiseizureInteractions = asmInteractions,
      reference        = "https://stanpumpr.io"
    ),
    patient    = list(
      weight = patient$weight, weightUnit = "kg",
      height = patient$height, heightUnit = "cm",
      age    = patient$age,    ageUnit    = "years",
      sex    = patient$sex,
      pregnant = patient$pregnant,
      pulmonaryHypertension = patient$pulmonaryHypertension,
      heartFailure = patient$heartFailure,
      infection = patient$infection,
      race = patient$race,
      ethnicity = patient$ethnicity,
      adjustToFFM = patient$adjustToFFM,
      osmolality  = patient$osmolality,
      creatinine  = if (is.null(patient$creatinine)) NA_real_ else patient$creatinine,
      gestationalAge = if (is.null(patient$gestationalAge)) NA_real_ else patient$gestationalAge,
      albumin = if (is.null(patient$albumin)) NA_real_ else patient$albumin,
      ast = if (is.null(patient$ast)) NA_real_ else patient$ast,
      cyp2d6 = patient$cyp2d6, cyp2c19 = patient$cyp2c19, cyp2c9 = patient$cyp2c9,
      cyp2b6 = patient$cyp2b6, vkorc1 = patient$vkorc1, cyp4f2 = patient$cyp4f2,
      opioidTolerance = patient$opioidTolerance
    ) |> c(lapply(stats::setNames(nm = names(FACTOR_BASELINE_FIELDS)), function(name) {
      value <- patient$factorBaselines[[name]]
      if (is.null(value)) NA_real_ else value
    })),
    drugs      = drugs,
    doses      = doses,
    events     = ET,
    timeseries = timeseries,
    warnings   = unique(warnings)
  )
  # the multipliers applied, by drug and parameter; absent without them.  An
  # object in JSON; the flat formats (XML, the workbook's About sheet) take
  # it as text (apiMetaText())
  if (!is.null(pkMultipliers))
    result$meta$pkMultipliers <-
      lapply(pkMultipliers, function(v) stats::setNames(as.list(unname(v)), toupper(names(v))))
  result
}

# The time series with one row per time and two columns per drug
# ("propofol Plasma", "propofol EffectSite"); only when every drug shares the
# same times, i.e. not with output.interval = "native".
apiWideSeries <- function(result) {
  ts <- result$timeseries
  if (identical(result$meta$grid, "native")) {
    apiError("layout = \"wide\" needs a common time grid; use an output.interval or output.times, ",
             "not \"native\".")
  }
  value <- intersect(c("Plasma", "EffectSite", "Recovery"), names(ts))
  out <- data.frame(Time = ts$Time[ts$Drug == ts$Drug[1]])
  for (drug in unique(ts$Drug)) {
    s <- ts[ts$Drug == drug, ]
    for (v in value) out[[paste(drug, v)]] <- s[[v]]
  }
  out
}

# A meta value as text: a nested object (pkMultipliers) as
# "propofol: V1=0.5, CL1=0.5; remifentanil: ..."
apiMetaText <- function(v) {
  if (!is.list(v)) return(v)
  paste(vapply(names(v), function(d) paste0(d, ": ", paste0(names(v[[d]]), "=", unlist(v[[d]]), collapse = ", ")),
               character(1)), collapse = "; ")
}

apiKeyValue <- function(x) {
  x <- lapply(x, apiMetaText)
  data.frame(Field = names(x),
             Value = vapply(x, function(v) if (length(v) == 0 || is.na(v)) "" else as.character(v),
                            character(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

apiXmlEscape <- function(x) {
  # The characters XML 1.0 does not allow at all (C0 controls other than tab,
  # line feed and carriage return; U+FFFE, U+FFFF), which a request can put
  # into a warning through a field name, are dropped so the document parses.
  x <- gsub("(*UTF)[\\x{0}-\\x{8}\\x{B}\\x{C}\\x{E}-\\x{1F}\\x{FFFE}\\x{FFFF}]", "", enc2utf8(x), perl = TRUE)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

apiXmlValue <- function(v) {
  if (is.logical(v)) return(ifelse(is.na(v), "", tolower(as.character(v))))
  if (is.numeric(v)) return(ifelse(is.na(v), "", as.character(v)))
  ifelse(is.na(v), "", as.character(v))
}

# One element per data frame row, the columns as attributes:
#   <drug Drug="propofol" ConcentrationUnits="mcg/mL" ... />
apiXmlRows <- function(df, element) {
  if (is.null(df) || nrow(df) == 0) return(character(0))
  cols <- lapply(df, apiXmlValue)
  attrs <- Map(function(name, v) paste0(" ", gsub("[^A-Za-z0-9_]", "_", name), "=\"",
                                        apiXmlEscape(v), "\""), names(cols), cols)
  paste0("    <", element, do.call(paste0, unname(attrs)), "/>")
}

apiXmlList <- function(x, element) {
  vals <- vapply(lapply(x, apiMetaText), function(v) apiXmlValue(v)[1], character(1))
  paste0("  <", element, paste0(" ", names(x), "=\"", apiXmlEscape(vals), "\"", collapse = ""), "/>")
}

apiXml <- function(result) {
  section <- function(name, rows) c(paste0("  <", name, ">"), rows, paste0("  </", name, ">"))
  paste(c(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
    "<stanpumpR>",
    apiXmlList(result$meta, "meta"),
    apiXmlList(result$patient, "patient"),
    section("drugs", apiXmlRows(result$drugs, "drug")),
    section("doses", apiXmlRows(result$doses, "dose")),
    section("events", apiXmlRows(result$events, "event")),
    section("timeseries", apiXmlRows(result$timeseries, "point")),
    section("warnings", if (length(result$warnings)) {
      paste0("    <warning>", apiXmlEscape(result$warnings), "</warning>")
    }),
    "</stanpumpR>"
  ), collapse = "\n")
}

apiCsv <- function(df) {
  # A text cell a spreadsheet would read as a formula (=, +, -, @, or a tab
  # or carriage return first) is written after an apostrophe, OWASP's
  # defence against CSV injection.  No request reaches a text cell today
  # (Drug and ConcentrationUnits come from the library, the rest are
  # numbers, which are left alone), so this guards a column added later
  # (Carbon's third UI audit, 2026-11-15, L1).  Whitespace before the
  # formula character counts too, since some spreadsheets trim it on import
  # (Carbon's fourth UI audit, L2), and a cell that begins with any of
  # tab, carriage return or line feed is quoted whatever follows.
  text <- vapply(df, function(x) is.character(x) || is.factor(x), logical(1))
  df[text] <- lapply(df[text], function(x) {
    x <- as.character(x)
    risky <- !is.na(x) & grepl("^[[:space:]]*[=+@-]|^[\t\r\n]", x)
    x[risky] <- paste0("'", x[risky])
    x
  })
  con <- textConnection("out", "w", local = TRUE)
  on.exit(close(con))
  utils::write.csv(df, con, row.names = FALSE, na = "")
  paste(c(textConnectionValue(con), ""), collapse = "\n")
}

apiXlsx <- function(result, series) {
  wb <- openxlsx::createWorkbook("stanpumpR")
  sheet <- function(name, df) {
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, df)
  }
  sheet("Time Series", series)
  sheet("Drugs", result$drugs)
  sheet("Doses", result$doses)
  if (nrow(result$events) > 0) sheet("Events", result$events)
  sheet("Patient", apiKeyValue(result$patient))
  sheet("About", rbind(apiKeyValue(result$meta),
                       if (length(result$warnings)) {
                         data.frame(Field = "warning", Value = result$warnings)
                       }))
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  readBin(path, "raw", file.info(path)$size)
}

#' Serialise a simulation result
#'
#' @param result the value of [apiSimulate()]
#' @param format one of `"json"` (everything, nested), `"csv"` (the time
#'   series only: one table), `"xlsx"` (a workbook: Time Series, Drugs, Doses,
#'   Events, Patient, About) or `"xml"` (everything, one element per row)
#' @param layout for CSV and Excel, `"long"` (one row per drug and time, the
#'   default) or `"wide"` (one row per time, a column per drug and site)
#' @returns a list: `body` (a string, or a raw vector for xlsx), `contentType`
#'   and `filename`
#' @export
apiFormatResult <- function(result, format = "json", layout = "long") {
  format <- apiChoice(tolower(format), "format", API_FORMATS)
  layout <- apiChoice(tolower(layout), "layout", API_LAYOUTS)
  # JSON and XML carry the long time series whatever the layout says.
  series <- if (layout == "wide" && format %in% c("csv", "xlsx")) apiWideSeries(result) else result$timeseries
  # auto_unbox would write a single warning as a string; the spec promises an
  # array, which I() keeps for one warning as for none
  json <- result
  json$warnings <- I(result$warnings)
  body <- switch(format,
    json = as.character(jsonlite::toJSON(json, dataframe = "rows", auto_unbox = TRUE,
                                         na = "null", null = "null", digits = I(10),
                                         pretty = FALSE)),
    csv  = apiCsv(series),
    xlsx = apiXlsx(result, series),
    xml  = apiXml(result)
  )
  list(body = body, contentType = API_CONTENT_TYPES[[format]],
       filename = paste0("stanpumpR-simulation.", format))
}

#' Write a simulation result to a file
#'
#' @param result the value of [apiSimulate()]
#' @param path the file to write; its extension (.json, .csv, .xlsx, .xml)
#'   picks the format
#' @inheritParams apiFormatResult
#' @returns `path`, invisibly
#' @export
apiWriteResult <- function(result, path, layout = "long") {
  out <- apiFormatResult(result, tolower(tools::file_ext(path)), layout)
  if (is.raw(out$body)) writeBin(out$body, path) else writeLines(out$body, path, sep = "")
  invisible(path)
}

#' The drugs the API can simulate
#'
#' The drugs a request may dose.  An active metabolite that cannot be dosed
#' itself (desmetramadol, salicylate) is not listed; it appears in a result
#' as a row of `drugs` with `Dosed` false.
#'
#' @param allowIllicit include the opt-in `Illicit drugs` category
#' @returns a data frame: Drug, Category, ConcentrationUnits and Units (the
#'   dose units the drug takes, comma separated)
#' @export
apiDrugCatalog <- function(allowIllicit = FALSE) {
  dd <- getDrugDefaultsGlobal()
  # A metabolite-only entry (desmetramadol, salicylate) has no dose units:
  # it cannot be dosed and appears in a result only as its parent's metabolite.
  doseable <- vapply(dd$Units, function(u) any(!is.na(u) & nzchar(u)), logical(1))
  # A model group's candidate is not listed: its group is, and the model is
  # chosen for the patient (R/modelSelection.R).
  keep <- doseable & !isGasDrug(dd$Drug) & (allowIllicit | !isIllicitDrug(dd$Drug, dd)) &
    !dd$Drug %in% modelCandidates()
  dd <- dd[keep, ]
  out <- data.frame(
    Drug               = dd$Drug,
    Category           = dd$Category,
    ConcentrationUnits = vapply(dd$Concentration.Units, apiConcentrationUnits, character(1)),
    Units              = vapply(dd$Units, paste, character(1), collapse = ","),
    stringsAsFactors   = FALSE, row.names = NULL
  )
  out[order(tolower(out$Drug), method = "radix"), , drop = FALSE]
}

# The format a request asked for: `?format=`, then the request's
# output.format, then the Accept header, then JSON.
apiNegotiateFormat <- function(query = NULL, request = NULL, accept = NULL) {
  if (!is.null(query) && nzchar(query)) return(tolower(query))
  fromBody <- apiField(apiField(request, "output", list()), "format")
  if (!is.null(fromBody)) return(tolower(as.character(fromBody)))
  # The Accept header as HTTP reads it (RFC 9110).  Each format takes the q
  # of the most specific range that matches its media type: the type itself,
  # then `type/*`, then `*/*`, whatever their case; q=0 refuses it, even
  # under a broader range that allows it.  The highest q wins; among equals,
  # a format named exactly, in the header's order, before one a wildcard
  # allows, and JSON first among those.  A plain search of the text took
  # `Text/CSV` for nothing and `application/json;q=0, text/csv` for JSON
  # (ChatGPT's API audit, 2026-12-26, S7).  A header that names nothing the
  # service has is answered in JSON, the default; one that refuses JSON and
  # allows nothing else is a 406 (Devin's and CodeRabbit's reviews of PR 1435).
  if (!is.null(accept) && length(accept) == 1 && !is.na(accept) && nzchar(trimws(accept))) {
    media <- c(as.list(tolower(API_CONTENT_TYPES)), list(xml2 = "text/xml"))
    parts <- strsplit(strsplit(tolower(accept), ",", fixed = TRUE)[[1]], ";", fixed = TRUE)
    range <- vapply(parts, function(p) trimws(p[1]), "")
    q <- vapply(parts, function(p) {
      w <- sub("^\\s*q\\s*=\\s*", "", grep("^\\s*q\\s*=", p[-1], value = TRUE))
      w <- if (length(w)) suppressWarnings(as.numeric(w[1])) else 1
      if (is.na(w)) 1 else w
    }, 1)
    best <- lapply(names(media), function(f) {
      type <- media[[f]]
      for (level in 1:3) {
        hit <- which(range == c(type, sub("/.*$", "/*", type), "*/*")[level])
        if (length(hit)) return(list(format = sub("2$", "", f), q = q[hit[1]], level = level, at = hit[1]))
      }
      NULL
    })
    best <- Filter(Negate(is.null), best)
    if (length(best)) {
      allowed <- Filter(function(b) b$q > 0, best)
      if (length(allowed)) {
        rank <- order(-vapply(allowed, function(b) b$q, 1), vapply(allowed, function(b) b$level, 1L),
                      vapply(allowed, function(b) b$at, 1L),
                      match(vapply(allowed, function(b) b$format, ""), API_FORMATS))
        return(allowed[[rank[1]]]$format)
      }
      apiError("The Accept header allows none of the formats the service has ",
               "(application/json, text/csv, application/xml, or the xlsx media type).", status = 406L)
    }
  }
  "json"
}

#' Run the simulation API as an HTTP service
#'
#' Serves `POST /simulate`, `GET /drugs` and `GET /health`, with the guide
#' (<https://stanpumpr.io/api>) at `/`.  Needs the plumber package.
#'
#' @param host,port where to listen
#' @param docs also serve plumber's interactive (Swagger) page at
#'   `/__docs__/`.  Off by default: it is generated from annotations that
#'   cannot describe the request body, so it points to the guide at `/`
#'   rather than specifying the API.
#' @returns does not return while the service runs
#' @export
run_api <- function(host = "127.0.0.1", port = 8000, docs = FALSE) {
  if (!requireNamespace("plumber", quietly = TRUE)) {
    stop("run_api() needs the plumber package: install.packages(\"plumber\")")
  }
  file <- system.file("plumber", "plumber.R", package = "stanpumpR")
  # A request is a dose table of at most MAX_DOSE_ROWS rows: 1 MB is ample.
  plumber::options_plumber(maxRequestSize = 1e6)
  api <- plumber::pr(file)
  api <- plumber::pr_set_docs(api, docs)
  plumber::pr_run(api, host = host, port = port)
}
