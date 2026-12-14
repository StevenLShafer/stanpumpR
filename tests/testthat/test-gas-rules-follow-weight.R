# The ventilation row the rules wrote follows a change of patient
# (Shafer, 2026-12-13, asked whether it should be recomputed when the
# weight changes: "Yes").  The rules otherwise only ever RAISE a rate, so
# a row written for the 60 kg default stayed at that rate for a 70 kg
# patient and settled his arterial carbon dioxide at 43.1 rather than 40
# (the round-1 Connect Cloud soak audit).

gasTable <- function(rate, units = GAS_VENTILATION_FGC_UNITS[1])
  data.frame(Drug = c("sevoflurane", "ventilation"), Time = c("0", "0"),
             Dose = c("2", rate), Units = c("%", units), stringsAsFactors = FALSE)

ventOf <- function(DT) as.character(DT$Dose[DT$Drug == "ventilation"])

test_that("a row the rules wrote follows the patient, up and down", {
  at60 <- as.character(defaultGasVentilation(60, compensated = TRUE))
  at70 <- as.character(defaultGasVentilation(70, compensated = TRUE))
  at100 <- as.character(defaultGasVentilation(100, compensated = TRUE))
  expect_false(identical(at60, at70))

  # Up, which the old rule could do only because it raises
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70,
                                         previous = list(weight = 60))), at70)
  # DOWN, which it could not: a 100 kg row for a 70 kg patient
  expect_equal(ventOf(applyGasTableRules(gasTable(at100), 70,
                                         previous = list(weight = 100))), at70)
  # And nothing moves when the patient has not changed
  expect_equal(ventOf(applyGasTableRules(gasTable(at70), 70,
                                         previous = list(weight = 70))), at70)
})

test_that("a rate the clinician set is theirs, and is left alone", {
  # Above the floor, so nothing else would touch it either
  expect_equal(ventOf(applyGasTableRules(gasTable("5"), 70,
                                         previous = list(weight = 60))), "5")
  # Even a rate that happens to equal ANOTHER patient's default is left
  # alone when it is not the one the rules last ran on
  at100 <- as.character(defaultGasVentilation(100, compensated = TRUE))
  expect_equal(ventOf(applyGasTableRules(gasTable(at100), 70,
                                         previous = list(weight = 60))), at100)
})

test_that("with no history nothing is rewritten, which is what a link gets", {
  at60 <- as.character(defaultGasVentilation(60, compensated = TRUE))
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70)), at60)
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70, previous = NULL)), at60)
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70, previous = list())), at60)
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70,
                                         previous = list(weight = NULL))), at60)
})

test_that("the unit decides which default the row is compared with", {
  # L/min and L/min (FGC) have different defaults; a row in the plain unit
  # must be compared with the plain unit's
  plain <- as.character(defaultGasVentilation(60))
  plainNow <- as.character(defaultGasVentilation(70))
  expect_false(identical(plain, as.character(defaultGasVentilation(60, compensated = TRUE))))
  expect_equal(ventOf(applyGasTableRules(gasTable(plain, "L/min"), 70,
                                         previous = list(weight = 60))), plainNow)
})

test_that("a later row is the clinician's, whatever the earliest one does", {
  at60 <- as.character(defaultGasVentilation(60, compensated = TRUE))
  DT <- data.frame(Drug = c("sevoflurane", "ventilation", "ventilation"),
                   Time = c("0", "0", "30"), Dose = c("2", at60, at60),
                   Units = c("%", GAS_VENTILATION_FGC_UNITS[1], GAS_VENTILATION_FGC_UNITS[1]),
                   stringsAsFactors = FALSE)
  out <- applyGasTableRules(DT, 70, previous = list(weight = 60))
  rows <- as.character(out$Dose[out$Drug == "ventilation"])
  expect_equal(rows[[1]], as.character(defaultGasVentilation(70, compensated = TRUE)))
  expect_equal(rows[[2]], at60)
})
