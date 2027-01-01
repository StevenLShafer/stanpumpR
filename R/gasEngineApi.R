# The gas engine's API (Steven L. Shafer, 2026-12-07: "we need program the API
# for the gas engine", after Richard Epstein's review, which asked to "quickly
# replace the fixed PK constants and rerun" hundreds of thousands of times, as
# he and Frank Dexter did through GasMan's API).  Two parts:
#
#   * simulateGases(parameters =): one run with the caller's own values of the
#     model's parameters in place of the patient's (gasApplyParameters());
#   * simulateGasesBatch(): one run per row of a table of patients and
#     parameters, each read at the same times, returned as one long table.
#
# Each run is the app's own engine with the app's own physiology, so a value
# the caller gives is moved by temperature, hematocrit, cardiac output and the
# physiology events exactly as the library's own value would be.  The batch is
# serial; parallel::mclapply() over row blocks of `parameters` parallelizes it
# (inst/app-help/scripting.md).
#
# Over HTTP it is POST /gas/v1/simulate (apiGasSimulate(), R/api-engines.R),
# since the apps moved to a host that can serve an API (2026-12-25).

#' The model parameters a caller may set
#'
#' The body's (\code{getGasBody()}): the lungs' functional residual capacity
#' and the three tissue groups' volumes, L; the cardiac output, L/min, and the
#' share of it each group takes (all three together, summing to 1); the
#' oxygen consumption, L/min STPD; and the dead space, a fraction of each
#' breath.  And each soluble gas's coefficients (\code{getGasProperties()}),
#' named \code{"<coefficient>.<gas>"}: the blood:gas and the three tissue:gas
#' partition coefficients and the MAC at age 40, per cent of an atmosphere,
#' all at 37 C.
#' @keywords internal
GAS_PARAMETERS <- list(
  body = c("V_alveolar", "V_brain", "V_muscle", "V_fat", "Q_cardiac",
           "f_brain", "f_muscle", "f_fat", "VO2", "deadSpace"),
  coefficients = c("lambda_blood", "tg_brain", "tg_muscle", "tg_fat", "MAC40"))

#' The names simulateGases(parameters =) takes
#' @returns a character vector
#' @export
gasParameterNames <- function()
{
  props <- getGasProperties()
  gases <- props$gas[props$soluble]
  # nitrogen's MAC is GasMan's 200%, which nothing reads (MAC sums the
  # anesthetics), so it is not offered (Devin's audit for Charles Minto)
  setdiff(c(GAS_PARAMETERS$body,
            as.vector(outer(GAS_PARAMETERS$coefficients, gases, paste, sep = "."))),
          "MAC40.nitrogen")
}

#' Check a caller's parameters
#' @param parameters NULL, or a named list or numeric vector
#' @returns a named numeric vector (empty for none); an error naming what is
#'   wrong
#' @keywords internal
checkGasParameters <- function(parameters)
{
  if (is.null(parameters) || length(parameters) == 0) return(stats::setNames(numeric(0), character(0)))
  if (is.list(parameters)) {
    if (!all(vapply(parameters, function(v) is.numeric(v) && length(v) == 1, TRUE)))
      stop("Each gas engine parameter must be one number.", call. = FALSE)
    parameters <- unlist(parameters)
  }
  if (!is.numeric(parameters) || is.null(names(parameters)) || any(!nzchar(names(parameters))))
    stop("Gas engine parameters must be named numbers.", call. = FALSE)
  unknown <- setdiff(names(parameters), gasParameterNames())
  if (length(unknown))
    stop("Unknown gas engine parameter: ", paste(unknown, collapse = ", "),
         ". See gasParameterNames().", call. = FALSE)
  if (anyDuplicated(names(parameters)))
    stop("A gas engine parameter is given twice.", call. = FALSE)
  if (any(!is.finite(parameters)))
    stop("Gas engine parameters must be finite.", call. = FALSE)
  # the gases that can never be zero: every volume, flow, coefficient and MAC
  positive <- setdiff(names(parameters), c("deadSpace", "f_brain", "f_muscle", "f_fat"))
  if (any(parameters[positive] <= 0))
    stop("Gas engine parameters must be above 0: ",
         paste(positive[parameters[positive] <= 0], collapse = ", "), call. = FALSE)
  shares <- c("f_brain", "f_muscle", "f_fat")
  given <- intersect(shares, names(parameters))
  if (length(given)) {
    if (length(given) < 3)
      stop("The three blood-flow shares f_brain, f_muscle and f_fat are given together.", call. = FALSE)
    if (any(parameters[shares] <= 0) || abs(sum(parameters[shares]) - 1) > 1e-6)
      stop("The blood-flow shares must be above 0 and sum to 1.", call. = FALSE)
  }
  if ("deadSpace" %in% names(parameters)) checkDeadSpace(parameters[["deadSpace"]])
  parameters
}

#' Is an error R's own elapsed time limit?
#'
#' R clears a time limit as it raises it, so code that catches a run's error
#' and carries on would run the rest unbounded; such code asks this first and
#' passes the error on.
#' @param e a condition
#' @keywords internal
isTimeLimitError <- function(e) grepl("reached elapsed time limit", conditionMessage(e), fixed = TRUE)

#' How far a caller's parameter may be from the model's own value
#'
#' A volume, a flow, the oxygen consumption or a coefficient is taken within
#' this factor of the value the model has for the patient, either way.  The
#' engine's rates are quotients of these (a flow over a volume times a
#' coefficient), and the matrix exponential squares once for each doubling of
#' the largest rate, so a volume of 1e-100 L cost 330 squarings a step where
#' the model's costs about ten: one request of 341 bytes held a worker of the
#' public service 65 seconds (ChatGPT's security audit of 2026-12-26, F1).
#' A hundredfold either way is far outside any body or any anesthetic and
#' costs seven squarings.  \code{[decision]} The factor is Claude's choice.
#' @keywords internal
GAS_PARAMETER_FACTOR_MAX <- 100

#' Refuse a parameter outside that range
#' @param body the patient's body, before the parameters are applied
#' @param p checkGasParameters()'s value
#' @returns nothing; an error naming the parameter and its range
#' @keywords internal
gasParameterRange <- function(body, p)
{
  own <- list()
  for (k in intersect(names(p), c("V_alveolar", "V_brain", "V_muscle", "V_fat", "Q_cardiac", "VO2")))
    own[[k]] <- body[[k]]
  coefficient <- setdiff(names(p), GAS_PARAMETERS$body)
  if (length(coefficient)) {
    props <- getGasProperties()
    for (k in coefficient) {
      part <- strsplit(k, ".", fixed = TRUE)[[1]]
      own[[k]] <- props[[part[1]]][props$gas == part[2]]
    }
  }
  for (k in names(own)) {
    value <- own[[k]]
    if (length(value) != 1 || !is.finite(value) || value <= 0) next
    low <- value / GAS_PARAMETER_FACTOR_MAX
    high <- value * GAS_PARAMETER_FACTOR_MAX
    if (p[[k]] < low || p[[k]] > high)
      stop("Gas engine parameter ", k, " of ", format(p[[k]]), " is outside what the engine takes for ",
           "this patient: ", format(signif(low, 3)), " to ", format(signif(high, 3)),
           " (within ", GAS_PARAMETER_FACTOR_MAX, " times the model's ", format(signif(value, 4)),
           ", either way).", call. = FALSE)
  }
  invisible(NULL)
}

#' A body with the caller's parameters in place of the patient's
#' @param body getGasBody()'s value
#' @param parameters as for simulateGases(parameters =)
#' @returns the body
#' @keywords internal
gasApplyParameters <- function(body, parameters)
{
  p <- checkGasParameters(parameters)
  if (!length(p)) return(body)
  gasParameterRange(body, p)
  for (k in intersect(names(p), setdiff(GAS_PARAMETERS$body, "deadSpace")))
    body[[k]] <- unname(p[[k]])
  if ("deadSpace" %in% names(p)) body$deadSpace <- unname(p[["deadSpace"]])
  coefficient <- setdiff(names(p), GAS_PARAMETERS$body)
  if (length(coefficient)) {
    parts <- strsplit(coefficient, ".", fixed = TRUE)
    overrides <- list()
    for (i in seq_along(parts))
      overrides[[parts[[i]][1]]][[parts[[i]][2]]] <- unname(p[[coefficient[[i]]]])
    body$propertyOverrides <- overrides
  }
  body
}

#' Run the gas engine over a population
#'
#' One run of \code{simulateGases()} for each row of \code{parameters}, the
#' same dose table, read at the same times.  A column of \code{parameters}
#' named for one of \code{simulateGases()}'s patient arguments (weight, age,
#' height, sex, temperature, altitude, haemoglobin, metabolism, ...) sets it
#' for that row; a column named in \code{gasParameterNames()} replaces that
#' parameter of the model.  So a population study is a table of patients and
#' parameters, drawn however the study chooses.
#'
#' @param doseTable the gas rows, as for \code{simulateGases()} (times in
#'   minutes)
#' @param parameters a data frame, one row per run
#' @param times the times to report, minutes
#' @param ... further arguments for every run (for \code{simulateGases()})
#' @returns a data frame: \code{run} (the row of \code{parameters}),
#'   \code{Time}, each gas's end-tidal and brain partial pressure
#'   (\code{"<gas>.alveolar"}, \code{"<gas>.brain"}) in the engine's own
#'   unit, as \code{simulateGases()} returns it: per cent of a standard
#'   atmosphere, where in the alveoli and the tissues 100 per cent is its dry
#'   share at 37 C, 713 mmHg, so 1 per cent is 7.13 mmHg (the mathematics
#'   document, section 1.1),
#'   the summed alveolar MAC, the end-tidal and arterial carbon dioxide and
#'   the arterial oxygen tension and saturation; a run that stops for
#'   unsustainable hypoxia has NA after its stop, and a run that fails has
#'   NA throughout and its error in \code{attr(, "errors")}
#' @export
simulateGasesBatch <- function(doseTable, parameters, times, ...)
{
  if (!is.data.frame(parameters) || nrow(parameters) == 0)
    stop("parameters must be a data frame with a row per run.", call. = FALSE)
  times <- sort(unique(as.numeric(times)))
  if (!length(times) || any(!is.finite(times)) || any(times < 0))
    stop("times must be finite and not negative.", call. = FALSE)
  fixed <- list(...)
  # an argument given both as a column and in ..., or one the batch sets
  # itself, would reach simulateGases() twice and fail every run with R's
  # "matched by multiple actual arguments" (Devin's audit for Charles Minto)
  twice <- intersect(names(fixed), c(names(parameters), "doseTable", "maximum", "parameters"))
  if (length(twice))
    stop("Given both as a column of parameters and in ..., or set by the batch: ",
         paste(twice, collapse = ", "), call. = FALSE)
  model <- intersect(names(parameters), gasParameterNames())
  patient <- setdiff(names(parameters), model)
  arguments <- setdiff(names(formals(simulateGases)), c("doseTable", "parameters", "maximum"))
  unknown <- setdiff(patient, arguments)
  if (length(unknown))
    stop("Unknown column of parameters: ", paste(unknown, collapse = ", "), call. = FALSE)
  maximum <- max(times)
  errors <- list()
  rows <- lapply(seq_len(nrow(parameters)), function(i) {
    args <- c(list(doseTable = doseTable, maximum = maximum,
                   parameters = as.list(parameters[i, model, drop = FALSE])),
              lapply(as.list(parameters[i, patient, drop = FALSE]), function(v) if (is.factor(v)) as.character(v) else v),
              fixed)
    out <- tryCatch(gasBatchRead(do.call(simulateGases, args), times, unique(doseTable$Drug)),
                    error = function(e) {
                      # a caller's time limit ends the batch, not one run of it
                      if (isTimeLimitError(e)) stop(e)
                      errors[[as.character(i)]] <<- conditionMessage(e)
                      NULL
                    })
    if (is.null(out)) out <- data.frame(Time = times)
    cbind(run = i, out)
  })
  out <- gasBatchBind(rows)
  # Every run failed: the measurement columns a run would have had, all NA,
  # where only run and Time came back (CodeRabbit on PR 1227)
  # (in GasMan's mode, which carries no carbon dioxide, without its columns,
  # as a successful run there has none; Devin on PR 1232)
  if (length(errors) == nrow(parameters)) {
    gasMans <- all(vapply(seq_len(nrow(parameters)), function(i) {
      a <- c(fixed, as.list(parameters[i, patient, drop = FALSE]))
      identical(as.character(a[["circuit"]])[1], "semi-closed") || isFALSE(a[["volumeConversion"]])
    }, TRUE))
    for (k in setdiff(gasBatchColumns(doseTable$Drug, carbonDioxide = !gasMans), names(out))) out[[k]] <- NA_real_
  }
  if (length(errors)) attr(out, "errors") <- errors
  out
}

# The measurement columns of a run of these dose-table gases, in the order
# gasBatchRead() gives them: each soluble gas given, alveolar and brain;
# oxygen's alveolar; MAC and the blood gases
gasBatchColumns <- function(drugs, carbonDioxide = TRUE)
{
  props <- getGasProperties()
  gases <- intersect(props$gas[props$soluble], drugs)
  c(as.vector(t(outer(gases, c("alveolar", "brain"), paste, sep = "."))),
    "oxygen.alveolar", "MAC", if (carbonDioxide) c("PETCO2", "PaCO2"), "PaO2", "SaO2")
}

# One run read at the times asked for
gasBatchRead <- function(sim, times, given = NULL)
{
  if (is.null(sim)) stop("The dose table has no gas rows.", call. = FALSE)
  sim$given <- given
  # A missing sample (the end-tidal carbon dioxide while nothing is breathed)
  # stays missing between its neighbors (Devin on PR 1227), and a series with
  # one sample, a run of no length (times = 0), is read at that sample's own
  # time and NA elsewhere (CodeRabbit on PR 1227)
  at <- function(t, y) {
    ok <- !is.na(y)
    if (!any(ok)) return(rep(NA_real_, length(times)))
    if (length(unique(t[ok])) < 2) {
      v <- y[ok][length(y[ok])]
      return(ifelse(abs(times - t[ok][1]) < 1e-9, v, NA_real_))
    }
    stats::approx(t, y, xout = times, ties = "ordered", rule = 2, na.rm = FALSE)$y
  }
  r <- sim$results
  out <- data.frame(Time = times)
  # the gases the dose table gives, and oxygen (air is oxygen and nitrogen)
  given <- union(intersect(unique(r$Drug), sim$given), "oxygen")
  for (g in intersect(setdiff(unique(r$Drug), "MAC"), given)) {
    a <- r[r$Drug == g & r$Site == "Alveolar", ]
    b <- r[r$Drug == g & r$Site == "Brain", ]
    if (nrow(a)) out[[paste0(g, ".alveolar")]] <- at(a$Time, a$Y)
    if (nrow(b)) out[[paste0(g, ".brain")]] <- at(b$Time, b$Y)
  }
  m <- r[r$Drug == "MAC", ]
  if (nrow(m)) out$MAC <- at(m$Time, m$Y)
  co2 <- gasCarbonDioxide(sim)
  if (!is.null(co2)) {
    out$PETCO2 <- at(sim$timeLine, co2$PETCO2)
    out$PaCO2 <- at(sim$timeLine, co2$PaCO2)
  }
  # the request's time limit is passed on: caught here, R having cleared the
  # limit as it raised it, the rest of the batch ran on unbounded (the second
  # security audit, 2026-12-27, read in the source)
  o2 <- tryCatch(gasArterialOxygen(sim), error = function(e) {
    if (isTimeLimitError(e)) stop(e)
    NULL
  })
  if (!is.null(o2)) {
    out$PaO2 <- at(sim$timeLine, o2$PaO2)
    out$SaO2 <- at(sim$timeLine, o2$SaO2)
  }
  stop <- gasHypoxiaStop(sim)
  if (!is.null(stop)) out[out$Time > stop, setdiff(names(out), "Time")] <- NA
  out
}

# The runs' tables as one, every column in every row (NA where a run lacked it)
gasBatchBind <- function(rows)
{
  columns <- unique(unlist(lapply(rows, names)))
  do.call(rbind, lapply(rows, function(r) {
    for (k in setdiff(columns, names(r))) r[[k]] <- NA_real_
    r[, columns]
  }))
}
