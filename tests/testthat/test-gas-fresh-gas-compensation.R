# Fresh gas compensation as the ventilation row's unit (Steven L. Shafer,
# 2026-12-01: "Can 'Fresh Gas Compensation' be a switch that is turned on and
# off? Maybe it can be part of the 'dose' field for the ventilator, e.g.,
# 'ml/min' vs 'ml/min (FGC).' The user selects FGC when there is fresh gas
# compensation, so we don't need to add more click boxes to the UI.")

fgcRun <- function(ventilation, air, units, maximum = 60, extra = NULL) {
  d <- data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = c(air, ventilation),
                  Units = c("L/min", units), stringsAsFactors = FALSE)
  simulateGases(rbind(d, extra), weight = 70, height = 170, age = 35, sex = "male",
                maximum = maximum)
}

test_that("the unit is the ventilation's alone", {
  expect_true(GAS_VENTILATION_FGC_UNITS %in% gasUnits)
  dd <- getDrugDefaultsGlobal()
  offers <- vapply(dd$Units, function(u) GAS_VENTILATION_FGC_UNITS %in% unlist(u), logical(1))
  expect_equal(as.character(dd$Drug[offers]), "ventilation")
})

test_that("with compensation the ventilation delivered is the ventilation set", {
  plain <- fgcRun(6, 6, "L/min")
  fgc <- fgcRun(6, 6, GAS_VENTILATION_FGC_UNITS)
  expect_gt(utils::tail(plain$ventilation, 1), 8)
  expect_equal(utils::tail(fgc$ventilation, 1), 6)
  # the fresh gas no longer moves the carbon dioxide
  low <- fgcRun(6, 8, GAS_VENTILATION_FGC_UNITS)
  expect_equal(utils::tail(gasCarbonDioxide(low)$PaCO2, 1),
               utils::tail(gasCarbonDioxide(fgc)$PaCO2, 1), tolerance = 1e-6)
  # rows without units are not compensated, as before
  bare <- simulateGases(data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = c(6, 6)),
                        weight = 70, height = 170, age = 35, sex = "male", maximum = 60)
  expect_equal(bare$ventilation, plain$ventilation)
})

test_that("compensation can be turned on and off during a case", {
  later <- data.frame(Drug = "ventilation", Time = 30, Dose = 6, Units = GAS_VENTILATION_FGC_UNITS,
                      stringsAsFactors = FALSE)
  sim <- fgcRun(6, 6, "L/min", extra = later)
  at <- function(t) sim$ventilation[which.min(abs(sim$timeLine - t))]
  expect_gt(at(20), 8)
  expect_equal(at(45), 6)
})

test_that("the default and the least starting ventilation follow the unit", {
  # the same ventilation delivered, so the same carbon dioxide
  expect_equal(defaultGasVentilation(70, compensated = TRUE), 6.2)
  expect_equal(minimumGasVentilation(70, compensated = TRUE), 4.8)
  sim <- fgcRun(6.2, 6.2, GAS_VENTILATION_FGC_UNITS)
  expect_equal(utils::tail(gasCarbonDioxide(sim)$PaCO2, 1), 40, tolerance = 0.005)
  mk <- function(dose) data.frame(Drug = "ventilation", Time = "0", Dose = dose,
                                  Units = GAS_VENTILATION_FGC_UNITS, stringsAsFactors = FALSE)
  named <- applyGasTableRules(mk("0"), 70)
  expect_equal(named$Dose, c("6.2", "6.2"))
  expect_equal(named$Units, c("L/min", GAS_VENTILATION_FGC_UNITS))
  slow <- applyGasTableRules(mk("3"), 70)
  expect_equal(slow$Dose[slow$Drug == "ventilation"], "4.8")
  expect_identical(applyGasTableRules(named, 70), named)
  expect_true(validateDoseTableInput(named))
  # rounded as a flow
  odd <- roundGasFlows(mk("6.234"))
  expect_equal(odd$Dose, "6.2")
})

test_that("the app's time until threshold reads the ventilation's unit", {
  # Devin on PR 1147: the app handed gasWashout() the rows without their units
  rows <- function(units) data.frame(Time = 0, Drug = c("oxygen", "sevoflurane", "ventilation"),
                                     # (3 L/min set: at 6 both units wash out at the
                                     # ventilation that gives an end-tidal carbon
                                     # dioxide of 35 mmHg, 2026-12-02)
                                     Dose = c(6, 2, 3), Units = c("L/min", "%", units),
                                     stringsAsFactors = FALSE)
  at <- function(units) {
    sim <- simulateGases(rows(units), weight = 70, height = 170, age = 35, sex = "male", maximum = 60)
    w <- gasWashout(sim, rows(units), weight = 70)
    utils::tail(gasRecoveryTime(w, "sevoflurane", 0.5), 1)
  }
  expect_gt(at(GAS_VENTILATION_FGC_UNITS), at("L/min"))
})

test_that("the time until threshold washes out at the ventilation set", {
  body <- getGasBody(70); body$ieRatio <- GAS_IE_DEFAULT
  expect_equal(gasWashoutVentilation(6, 0.3, body, compensated = TRUE), 6 * 0.7)
  expect_gt(gasWashoutVentilation(6, 0.3, body), 6 * 0.7)
})

# Since 2026-12-03 fresh gas compensation is the ventilation row's default
# unit (Shafer, 2026-12-02).  The Ventilation panel's band is 10% about the
# default of the unit the ventilation starts in, so the default table's line
# sits in the middle of its band in either unit.
test_that("the Ventilation panel's band follows the starting row's unit", {
  band <- function(units, dose) {
    d <- data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = dose,
                    Units = c("L/min", units), stringsAsFactors = FALSE)
    sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 60)
    e <- gasDrugEntries(sim, d, maximum = 60, age = 35, bloodGases = "carbonDioxide")[["minuteVentilation"]]
    c(e$lowerTypical, e$typical, e$upperTypical)
  }
  expect_equal(band(GAS_VENTILATION_FGC_UNITS, 6.2), c(0.9, 1, 1.1) * 6.2)
  expect_equal(band("L/min", 4.5), c(0.9, 1, 1.1) * 4.5)
  # Of two rows at the starting time the engine reads the last, and the
  # band is that row's (CodeRabbit on PR 1186: it was the first row's)
  d <- data.frame(Drug = c("air", "ventilation", "ventilation"), Time = 0, Dose = c(4.5, 6.2, 4.5),
                  Units = c("L/min", GAS_VENTILATION_FGC_UNITS, "L/min"), stringsAsFactors = FALSE)
  sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 60)
  e <- gasDrugEntries(sim, d, maximum = 60, age = 35, bloodGases = "carbonDioxide")[["minuteVentilation"]]
  expect_equal(e$typical, 4.5)
  expect_equal(defaultGasVentilation(70, compensated = TRUE), 6.2)
  expect_equal(defaultGasVentilation(70), 4.5)
})
