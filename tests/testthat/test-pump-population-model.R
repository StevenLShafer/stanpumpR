# The population model a TCI pump plans on is built only where a pump is
# running (pumpPlansOnPopulation(), R/simulateDrugsWithCovariates.R).
#
# A patient given pkMultipliers is simulated on a model of their own, and a
# pump still plans on the population model (PK$tciModel).  Until 2026-12-29
# that second model was built for every such patient, target row or not,
# which is every sampled patient of targetAttainment() from a script and of
# POST /tdm/v1/attainment.  These tests hold the two things the change rests
# on: nothing a simulation returns moved, and the model is built once where
# it was built twice.

noEvents <- data.frame(Time = numeric(0), Event = character(0), stringsAsFactors = FALSE)

doseRows <- function(...) {
  rows <- list(...)
  data.frame(Drug  = vapply(rows, function(r) r[[1]], character(1)),
             Time  = vapply(rows, function(r) r[[2]], numeric(1)),
             Dose  = vapply(rows, function(r) r[[3]], numeric(1)),
             Units = vapply(rows, function(r) r[[4]], character(1)),
             stringsAsFactors = FALSE)
}

# The rule as it was: every patient with multipliers got the population model
ruleBefore <- function(individual, units) !is.null(individual)

simulatePatient <- function(dose, multipliers, events = noEvents, maximum = 240,
                            plotRecovery = FALSE)
  simulateDrugsWithCovariates(dose, events, 70, 170, 40, "male", maximum, plotRecovery,
                              pkMultipliers = multipliers)

propofolPatient  <- c(v1 = 0.5, v2 = 1.5, v3 = 0.5, cl1 = 0.5, cl3 = 1.5)
cefazolinPatient <- c(v1 = 1.3, cl1 = 0.7, cl2 = 1.2, v2 = 0.8)
fentanylPatient  <- c(v1 = 0.8, cl1 = 1.4)

cases <- list(
  "boluses, no target (the sampled patient of targetAttainment())" = list(
    dose = doseRows(list("cefazolin", 0, 2000, "mg"), list("cefazolin", 240, 2000, "mg")),
    multipliers = list(cefazolin = cefazolinPatient), maximum = 480, target = character(0)),
  "an effect-site target" = list(
    dose = doseRows(list("propofol", 0, 3, TCI_UNIT_EFFECT), list("propofol", 60, 4, TCI_UNIT_EFFECT)),
    multipliers = list(propofol = propofolPatient), maximum = 240, target = "propofol"),
  "a plasma target" = list(
    dose = doseRows(list("propofol", 0, 3, TCI_UNIT_PLASMA)),
    multipliers = list(propofol = propofolPatient), maximum = 120, target = "propofol"),
  "one drug on a pump beside one that is not" = list(
    dose = doseRows(list("propofol", 0, 3, TCI_UNIT_EFFECT), list("fentanyl", 0, 100, "mcg"),
                    list("fentanyl", 30, 1, "mcg/kg/hr")),
    multipliers = list(propofol = propofolPatient, fentanyl = fentanylPatient),
    maximum = 180, target = "propofol"),
  "a bolus and an infusion with the time until threshold" = list(
    dose = doseRows(list("propofol", 0, 2, "mg/kg"), list("propofol", 0, 100, "mcg/kg/min")),
    multipliers = list(propofol = propofolPatient), maximum = 120, target = character(0),
    plotRecovery = TRUE),
  "multipliers for one drug only" = list(
    dose = doseRows(list("propofol", 0, 2, "mg/kg"), list("fentanyl", 0, 100, "mcg")),
    multipliers = list(fentanyl = fentanylPatient), maximum = 120, target = character(0))
)

runCase <- function(case, ...)
  simulatePatient(case$dose, case$multipliers,
                  events = if (is.null(case$events)) noEvents else case$events,
                  maximum = case$maximum,
                  plotRecovery = isTRUE(case$plotRecovery), ...)

test_that("the population model is asked for only where the drug has a target row", {
  individual <- list(clearance = 1, volume = 1, parameters = c(v1 = 2))
  expect_false(pumpPlansOnPopulation(NULL, c("mg", TCI_UNIT_EFFECT)))
  expect_false(pumpPlansOnPopulation(individual, c("mg", "mg/kg/hr", "mg PO bid")))
  expect_false(pumpPlansOnPopulation(individual, character(0)))
  expect_false(pumpPlansOnPopulation(individual, NA))
  expect_true(pumpPlansOnPopulation(individual, c("mg", TCI_UNIT_EFFECT)))
  expect_true(pumpPlansOnPopulation(individual, TCI_UNIT_PLASMA))
  expect_true(pumpPlansOnPopulation(individual, factor(c("mg", TCI_UNIT_PLASMA))))
  # every target unit the dose table takes is one of the two
  expect_setequal(tciUnits, c(TCI_UNIT_PLASMA, TCI_UNIT_EFFECT))
})

test_that("nothing a simulation returns moved", {
  for (name in names(cases)) {
    case <- cases[[name]]
    now <- runCase(case)
    before <- with_mocked_bindings(runCase(case), pumpPlansOnPopulation = ruleBefore)
    expect_identical(now, before, label = name)
    # and the case is the one its name says: a pump only where a target is
    pumps <- names(now)[vapply(now, function(e) !is.null(e$tci), logical(1))]
    expect_setequal(pumps, case$target)
  }
})

test_that("nothing moved with physiology events either", {
  ET <- data.frame(Time = c(0, 40), Event = "Physiology",
                   Settings = c(physiologyEventEncode(c(cardiac = 0.7)),
                                physiologyEventEncode(c(liver = 0.5, temperature = 34))),
                   stringsAsFactors = FALSE)
  for (name in c("an effect-site target", "a bolus and an infusion with the time until threshold")) {
    case <- cases[[name]]
    case$events <- ET
    now <- runCase(case)
    before <- with_mocked_bindings(runCase(case), pumpPlansOnPopulation = ruleBefore)
    expect_identical(now, before, label = name)
  }
})

test_that("the model is built once where no pump runs, and twice where one does", {
  built <- character(0)
  real <- getDrugPK
  local_mocked_bindings(getDrugPK = function(drug, ...) {
    built <<- c(built, drug)
    real(drug, ...)
  })
  builds <- function(case, ...) {
    built <<- character(0)
    runCase(case, ...)
    table(built)
  }
  # the sampled patient: one build, where there were two
  expect_identical(as.vector(builds(cases[[1]])), 1L)
  before <- with_mocked_bindings(builds(cases[[1]]), pumpPlansOnPopulation = ruleBefore)
  expect_identical(as.vector(before), 2L)
  # a pump: the patient's model and the population's, as before
  n <- builds(cases[["an effect-site target"]])
  expect_identical(n[["propofol"]], 2L)
  # two drugs: only the one on a pump is built twice
  n <- builds(cases[["one drug on a pump beside one that is not"]])
  expect_identical(n[["propofol"]], 2L)
  expect_identical(n[["fentanyl"]], 1L)
  # a patient who is the model's own is built once, as ever
  n <- builds(cases[["multipliers for one drug only"]])
  expect_identical(n[["propofol"]], 1L)
  expect_identical(n[["fentanyl"]], 1L)
  # on a pump too: with no model of the patient's own there is nothing to
  # tell the pump's apart from
  onPump <- cases[["an effect-site target"]]
  onPump$multipliers <- NULL
  expect_identical(as.vector(builds(onPump)), 1L)
  # with physiology events each state is built, once
  ET <- data.frame(Time = 40, Event = "Physiology",
                   Settings = physiologyEventEncode(c(liver = 0.5)), stringsAsFactors = FALSE)
  withEvent <- cases[[1]]
  withEvent$events <- ET
  expect_identical(as.vector(builds(withEvent)), 2L)
  before <- with_mocked_bindings(builds(withEvent), pumpPlansOnPopulation = ruleBefore)
  expect_identical(as.vector(before), 4L)
})

test_that("the pump still plans on the population model", {
  case <- cases[["an effect-site target"]]
  patient <- runCase(case)$propofol
  model <- simulatePatient(case$dose, NULL, maximum = case$maximum)$propofol
  # the rates are the population model's, to the last digit
  expect_identical(patient$tci$rates, model$tci$rates)
  # and the patient who received them is not the model's
  expect_gt(max(abs(patient$results$Y / model$results$Y - 1), na.rm = TRUE), 0.2)
  # a pump planning on the patient's own model would have given other rates
  own <- with_mocked_bindings(runCase(case), pumpPlansOnPopulation = function(individual, units) FALSE)
  expect_false(isTRUE(all.equal(own$propofol$tci$rates, model$tci$rates)))
})

test_that("the probability of target attainment is the same to the last digit", {
  doses <- doseRows(list("cefazolin", 0, 2000, "mg"), list("cefazolin", 240, 2000, "mg"))
  run <- function()
    targetAttainment(doses, noEvents, 70, 170, 40, "male", 480,
                     drug = "cefazolin", target = 8, n = 12)
  now <- run()
  expect_true(is.data.frame(now) && nrow(now) > 100 && any(now$probability < 1))
  before <- with_mocked_bindings(run(), pumpPlansOnPopulation = ruleBefore)
  expect_identical(now, before)
})
