# The round-3 audits of the gas engine (Devin, ChatGPT and Gemini, 2026-11-30,
# of 964b6fe; docs/gas-engine-audit/round3-synthesis.md).  Each test failed on
# ccdbeef.

r3Patient <- list(weight = 70, age = 40, height = 170, sex = "male")
r3Run <- function(doses, ...) do.call(simulateGases, c(list(doses), r3Patient, list(...)))
# The alveolar gases' partial pressures together, mmHg: what the engine's
# balance must hold at the pressure available (713 at sea level and 37 C)
r3AlveolarTotal <- function(sim)
{
  Reduce(`+`, lapply(sim$state, function(m) m[, 2])) * GAS_ALVEOLAR_TORR / 100 +
    sim$carbonDioxide[, 1]
}
r3At <- function(times, x) vapply(x, function(v) which.min(abs(times - v)), integer(1))

test_that("carbon dioxide leaves in all the gas exhaled: 60% nitrous oxide, then oxygen (Devin D-01, ChatGPT E-01, Gemini D-01)", {
  v <- 4.5
  doses <- data.frame(
    Drug = c("oxygen", "nitrousOxide", "ventilation", "nitrousOxide", "oxygen"),
    Time = c(0, 0, 0, 60, 60),
    Dose = c(0.8 * v, 1.2 * v, v, 0, 2 * v)
  )
  sim <- r3Run(doses, maximum = 90)
  total <- r3AlveolarTotal(sim)
  # No more gas in the alveoli than the pressure holds (716.2 before; what
  # is left is the coupling's step error)
  expect_lt(max(total), GAS_ALVEOLAR_TORR + 2)
  expect_gt(min(total[sim$timeLine > 1]), GAS_ALVEOLAR_TORR - 2)
  # The nitrous oxide pouring back dilutes the carbon dioxide: end-tidal
  # falls over the minutes after the switch (28.73 to 27.98 mmHg; it did not
  # move before)
  cd <- gasCarbonDioxide(sim)
  i <- r3At(cd$Time, c(59.9, 63))
  expect_lt(cd$PETCO2[i[2]], cd$PETCO2[i[1]] - 0.5)
})

test_that("apnoea on oxygen keeps the alveolar total at the pressure available", {
  doses <- data.frame(
    Drug = c("oxygen", "ventilation", "ventilation"),
    Time = c(0, 0, 10),
    Dose = c(10, 4.5, 0)
  )
  sim <- r3Run(doses, maximum = 60)
  total <- r3AlveolarTotal(sim)
  # 797 mmHg at 60 minutes before: the carbon dioxide accumulating in the
  # alveoli displaced nothing
  expect_lt(max(total), GAS_ALVEOLAR_TORR + 2)
  expect_gt(tail(total, 1), GAS_ALVEOLAR_TORR - 2)
})

test_that("a fall in ventilation keeps the alveolar total at the pressure available", {
  doses <- data.frame(
    Drug = c("oxygen", "ventilation", "ventilation"),
    Time = c(0, 0, 5),
    Dose = c(10, 4.5, 0.05)
  )
  sim <- r3Run(doses, maximum = 15)
  expect_lt(max(r3AlveolarTotal(sim)), GAS_ALVEOLAR_TORR + 2)
})

test_that("the default ventilation on air still holds the arterial carbon dioxide at 40", {
  v <- defaultGasVentilation(70)
  doses <- data.frame(Drug = c("air", "ventilation"), Time = 0, Dose = c(v, v))
  sim <- r3Run(doses, maximum = 120)
  cd <- gasCarbonDioxide(sim)
  expect_equal(cd$PaCO2[r3At(cd$Time, c(0, 30, 120))], rep(40, 3), tolerance = 5e-4)
})

# ChatGPT's round-3 audit, D-02: a physiology event with one field lost the
# field's name and was refused
test_that("a physiology event data frame with one field runs", {
  d <- data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(2, 5))
  one <- simulateGases(d, maximum = 40, physiologyEvents = data.frame(Time = 30, temperature = 32))
  two <- simulateGases(d, maximum = 40,
                       physiologyEvents = data.frame(Time = 30, temperature = 32, altitude = 0))
  expect_equal(one$state$oxygen, two$state$oxygen)
  expect_equal(one$bodySteps$body[[length(one$bodySteps$body)]]$temperature, 32)
  # a factor column is read by its label, not its level number
  asFactor <- physiologyEventStates(data.frame(Time = 30, endobronchial = factor("0")))
  expect_equal(asFactor[[2]][["endobronchial"]], 0)
})

# Gemini's round-3 audit, B-01: the semi-closed circuit has no carbon dioxide
# state for a pH to be read from
test_that("the semi-closed circuit refuses a bicarbonate", {
  d <- data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(2, 5))
  expect_error(simulateGases(d, maximum = 10, circuit = "semi-closed", bicarbonate = 30),
               "bicarbonate")
  expect_no_error(simulateGases(d, maximum = 10, circuit = "semi-closed"))
})
