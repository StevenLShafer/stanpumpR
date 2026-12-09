# Devin's audit of the gas engine for Charles Minto (2026-12-09, of c4f33b5).
# Each test failed on 627d942b.

washin <- function() data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                                 Dose = c(6.2, 2, 2), Units = c("L/min (FGC)", "L/min", "%"))

test_that("simulateGases refuses what the app never sends", {
  bad <- washin(); bad$Dose[1] <- -6
  expect_error(simulateGases(bad, weight = 70, age = 35, maximum = 10), "Invalid gas row: ventilation")
  bad <- washin(); bad$Dose[3] <- -2
  expect_error(simulateGases(bad, weight = 70, age = 35, maximum = 10), "Invalid gas row: sevoflurane")
  expect_error(simulateGases(washin(), weight = 70, age = 35, maximum = 10, cardiacOutput = -5),
               "Invalid cardiac output")
  expect_error(simulateGases(washin(), weight = 70, age = 35, maximum = 10, deadSpace = -0.1),
               "Invalid dead space")
  expect_error(simulateGases(washin(), weight = 70, age = 35, maximum = 10, deadSpace = 1),
               "Invalid dead space")
  expect_error(simulateGases(washin(), weight = 70, age = 35, maximum = 10, height = -170, sex = "male"),
               "Invalid height")
  for (w in list(0, Inf, NA_real_))
    expect_error(simulateGases(washin(), weight = w, age = 35, maximum = 10), "Invalid weight")
  expect_error(simulateGases(washin(), weight = 70, age = -5, maximum = 10), "Invalid age")
})

test_that("a body temperature given in physiology is the run's", {
  brain <- function(s) max(s$results$Y[s$results$Drug == "sevoflurane" & s$results$Site == "Brain"])
  a <- simulateGases(washin(), weight = 70, age = 35, maximum = 20, physiology = c(temperature = 32))
  b <- simulateGases(washin(), weight = 70, age = 35, maximum = 20, temperature = 32)
  c <- simulateGases(washin(), weight = 70, age = 35, maximum = 20)
  expect_equal(brain(a), brain(b))
  expect_false(isTRUE(all.equal(brain(a), brain(c))))
  expect_error(simulateGases(washin(), weight = 70, age = 35, maximum = 20,
                             physiology = c(temperature = 32), temperature = 34),
               "Two body temperatures")
})

test_that("the batch says a table has no gas rows, and refuses an argument given twice", {
  r <- simulateGasesBatch(data.frame(Drug = "propofol", Time = 0, Dose = 1, Units = "mg"),
                          data.frame(weight = 70), times = c(0, 10))
  expect_equal(attr(r, "errors")[["1"]], "The dose table has no gas rows.")
  expect_error(simulateGasesBatch(washin(), data.frame(weight = 70), times = 10, weight = 80),
               "Given both as a column")
  expect_false("MAC40.nitrogen" %in% gasParameterNames())
})

test_that("the matrix exponential names a rate that is not finite", {
  expect_error(expmPade(matrix(c(-Inf, 0, 0, -1), 2)), "not finite")
})

test_that("a later ventilation of 0 is apnoea; the earliest is still given its start", {
  later <- applyGasTableRules(data.frame(Drug = c("ventilation", "oxygen", "ventilation"),
                                         Time = c("0", "0", "10"), Dose = c("6.2", "6", "0"),
                                         Units = c("L/min (FGC)", "L/min", "L/min (FGC)")), 70)
  expect_equal(as.numeric(later$Dose[later$Drug == "ventilation" & later$Time == "10"]), 0)
  first <- applyGasTableRules(data.frame(Drug = c("ventilation", "sevoflurane"), Time = "0",
                                         Dose = c("0", "2"), Units = c("L/min (FGC)", "%")), 70)
  expect_gt(as.numeric(first$Dose[first$Drug == "ventilation"]), 0)
  # Stop on the Ventilation panel writes a 0, which the rules now keep
  f <- c(unit = "minutes", mode = "relative")
  DT <- data.frame(Drug = c("ventilation", "oxygen"), Time = "0", Dose = c("6.2", "6"),
                   Units = c("L/min (FGC)", "L/min"))
  stopped <- applyGasTableRules(stopAdministration(DT, "ventilation", 10, 60, f)$table, 70)
  expect_equal(as.numeric(stopped$Dose[stopped$Drug == "ventilation" & stopped$Time == "10"]), 0)
  # and the engine stops breathing there: the end-tidal carbon dioxide is gone
  # and the arterial rises
  clean <- stopped[stopped$Drug != "", ]
  clean$Time <- as.numeric(clean$Time); clean$Dose <- as.numeric(clean$Dose)
  s <- simulateGases(clean, weight = 70, age = 35, maximum = 20)
  co2 <- gasCarbonDioxide(s)
  t <- s$timeLine
  expect_gt(co2$PaCO2[which.min(abs(t - 19))], co2$PaCO2[which.min(abs(t - 9))] + 10)
})

test_that("the MAC panel says it is adjusted for temperature when the run is cooled", {
  units <- function(temperature) {
    s <- simulateGases(washin(), weight = 70, age = 35, maximum = 10, temperature = temperature)
    gasDrugEntries(s, washin(), getDrugDefaultsGlobal(FALSE), 10, age = 35)[["MAC"]]$unitLabel
  }
  expect_equal(units(37), "age-adjusted")
  expect_equal(units(32), "age- and temperature-adjusted")
})
