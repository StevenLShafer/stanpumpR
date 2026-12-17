# The whole-machine run for the Visualizer's machine screen (R/gasMachine.R;
# Steven L. Shafer, 2026-12-02, docs/visualizer-machine-screen/README.md)

machineCase <- function(maximum = 60, temperature = NULL)
{
  DT <- data.frame(
    Drug = c("ventilation", "air", "oxygen", "isoflurane", "air", "oxygen"),
    Time = c(0, 0, 0, 0, 10, 10), Dose = c(6.2, 6.2, 0, 2.5, 0.8, 0.8),
    Units = c("L/min (FGC)", "L/min", "L/min", "%", "L/min", "L/min"),
    stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, maximum = maximum, age = 50, height = 170,
                       sex = "male", temperature = temperature)
  entries <- gasDrugEntries(sim, DT, maximum = maximum, age = 50, bloodGases = "carbonDioxide")
  list(DT = DT, sim = sim, entries = entries,
       run = viewerGasRun(entries$isoflurane, 0, maximum))
}

test_that("the machine run shows the gases the run gave, as the plot shows them", {
  case <- machineCase()
  m <- case$run$machine
  expect_identical(vapply(m$gases, function(g) g$gas, ""), c("oxygen", "nitrousOxide", "isoflurane"))
  expect_identical(vapply(m$gases, function(g) g$label, ""), c("O2", "N2O", "Iso"))
  n <- length(case$run$t)
  for (g in m$gases) {
    expect_length(g$inspired, n)
    expect_length(g$expired, n)
  }
  # the last point is the plot's own last point
  last <- function(v) v[[length(v)]]
  sim <- case$sim
  expect_equal(last(m$gases[[1]]$expired), last(gasEndTidalShown(sim, "oxygen", fraction = TRUE)))
  expect_equal(last(m$gases[[1]]$inspired), last(gasInspiredShown(sim, "oxygen", basis = "dry")))
  expect_equal(last(m$gases[[3]]$expired), last(gasEndTidalShown(sim, "isoflurane")))
  # MAC is the plot's MAC panel
  mac <- case$entries$MAC$results
  mac <- mac[mac$Site == "Plasma", ]
  expect_equal(last(m$mac), last(gasEndTidalMac(sim)))
  expect_equal(last(m$mac), mac$Y[which.max(mac$Time)], tolerance = 1e-6)
  expect_identical(m$age, 50)
  expect_true(all(m$temperature == 37))
  expect_equal(last(m$etCO2), last(gasShownBloodGases(sim)$PETCO2))
  expect_equal(last(m$spo2), last(gasRunArterialOxygen(sim)$SaO2))
})

test_that("the settings are the dose table's own, a step at each row", {
  m <- machineCase()$run$machine
  t <- machineCase()$run$t / 60
  flow <- function(gas) m$flows[[which(vapply(m$flows, function(f) f$gas, "") == gas)]]$flow
  expect_identical(vapply(m$flows, function(f) f$gas, ""), c("nitrousOxide", "air", "oxygen"))
  expect_true(all(flow("air")[t < 10 - 1e-9] == 6.2))
  expect_true(all(flow("air")[t >= 10] == 0.8))
  expect_true(all(flow("oxygen")[t >= 10] == 0.8))
  expect_true(all(flow("nitrousOxide") == 0))
  expect_equal(m$freshGas[t >= 10], rep(1.6, sum(t >= 10)))
  expect_true(all(m$vaporizers[[1]]$setting == 2.5))
  expect_true(all(m$ventilationSet == 6.2))
  expect_true(all(m$compensated))
  # compensated and above the fresh gas entering in inspiration: delivered as set
  expect_equal(m$ventilation[t >= 10], rep(6.2, sum(t >= 10)), tolerance = 1e-9)
  expect_identical(m$ieRatio, GAS_IE_DEFAULT)
})

test_that("the gas loss is the oxygen consumed and the agent taken up; the carbon dioxide absorbed is shown, not added", {
  case <- machineCase(maximum = 180)
  m <- case$run$machine
  body <- case$sim$body
  loss <- function(gas) m$loss[[which(vapply(m$loss, function(l) l$gas, "") == gas)]]$flow
  last <- function(v) v[[length(v)]]
  # Oxygen: 3.5 mL/kg/min STPD, in litres dry at 20 C at the flowmeters
  expect_equal(last(loss("oxygen")), 0.245 * 293.15 / 273.15, tolerance = 1e-3)
  expect_equal(last(loss("oxygen")),
               gasOxygenUptake(body) / gasLungPressureRatio(body) / gasFreshGasExpansion(body),
               tolerance = 1e-4)   # (settled: the venous pool's gain is all but 0)
  # Settled, the absorber takes the respiratory quotient's share of it
  expect_equal(last(loss("carbonDioxide")) / last(loss("oxygen")), GAS_RESPIRATORY_QUOTIENT,
               tolerance = 0.01)
  # The agent's uptake is positive during maintenance and falls with time
  iso <- loss("isoflurane")
  t <- case$run$t / 60
  expect_gt(iso[which.min(abs(t - 30))], iso[which.min(abs(t - 170))])
  expect_gt(last(iso), 0)
  # (the absorbed carbon dioxide was exhaled into the circle by the patient:
  # Devin's round-5 audit, V-01)
  expect_equal(m$lossTotal, loss("oxygen") + iso)
  # 12.4 L/min at the start is too much; 1.6 L/min against 0.28 is too much
  # by the 1 L/min rule (1.6 > 0.49 + 1)
  expect_identical(m$surplus, GAS_MACHINE_SURPLUS)
  expect_true(all(m$status[t > 0] == 1))
})

test_that("the status follows the econometer's rule", {
  DT <- data.frame(
    Drug = c("ventilation", "oxygen", "oxygen", "oxygen"),
    Time = c(0, 0, 20, 40), Dose = c(6.2, 6, 1, 0.2),
    Units = c("L/min (FGC)", "L/min", "L/min", "L/min"), stringsAsFactors = FALSE)
  DT <- rbind(DT, data.frame(Drug = "sevoflurane", Time = 0, Dose = 2, Units = "%"))
  sim <- simulateGases(DT, weight = 70, maximum = 45, age = 40, height = 170, sex = "male")
  entries <- gasDrugEntries(sim, DT, maximum = 45, age = 40, bloodGases = "carbonDioxide")
  run <- viewerGasRun(entries$sevoflurane, 0, 45)
  m <- run$machine
  t <- run$t / 60
  at <- function(minute) which.min(abs(t - minute))
  expect_identical(m$status[at(10)], 1)   # 6 L/min
  expect_identical(m$status[at(30)], 0)   # 1 L/min: above the loss, within 1 L/min of it
  expect_identical(m$status[at(42)], -1)  # 0.2 L/min: less than the oxygen consumed alone
  expect_lt(m$freshGas[at(42)], m$lossTotal[at(42)])
})

test_that("MAC and its label follow the body temperature", {
  warm <- machineCase()$run$machine
  cold <- machineCase(temperature = 32)$run$machine
  expect_true(all(cold$temperature == 32))
  # the same vaporizer setting is more MAC in a cooled patient
  expect_gt(cold$mac[[length(cold$mac)]], warm$mac[[length(warm$mac)]])
})

test_that("a run in GasMan's mode has no machine series", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                   Dose = c(5.7, 4, 2), Units = c("L/min", "L/min", "%"),
                   stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, maximum = 10, volumeConversion = FALSE)
  expect_null(gasMachineRun(sim))
})

test_that("the ventilation delivered follows the ventilation row's unit", {
  # 2% sevoflurane in oxygen at a set ventilation of 4.5 L/min, at a fresh gas
  # below and above the limit of compensation
  machineAt <- function(units, freshGas) {
    DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane"), Time = 0,
                     Dose = c(4.5, freshGas, 2), Units = c(units, "L/min", "%"),
                     stringsAsFactors = FALSE)
    sim <- simulateGases(DT, weight = 70, maximum = 20, age = 40, height = 170, sex = "male")
    entries <- gasDrugEntries(sim, DT, maximum = 20, age = 40, bloodGases = "carbonDioxide")
    list(sim = sim, m = viewerGasRun(entries$sevoflurane, 0, 20)$machine)
  }
  last <- function(v) v[[length(v)]]
  for (freshGas in c(2, 15)) {
    plain <- machineAt("L/min", freshGas)
    fgc <- machineAt(GAS_VENTILATION_FGC_UNITS, freshGas)
    body <- plain$sim$body
    # the fresh gas entering during inspiration, in the lungs' litres: the
    # flowmeters' total, the vaporizer's vapour added, at body conditions
    inspired <- gasInspiratoryFraction(body) * gasWithVapour(freshGas, 2) * gasFreshGasExpansion(body)
    # L/min: the fresh gas adds to the ventilation set
    expect_false(any(plain$m$compensated))
    expect_equal(last(plain$m$ventilation), 4.5 + inspired, tolerance = 1e-8)
    # L/min (FGC): delivered as set, until the fresh gas alone is more
    expect_true(all(fgc$m$compensated))
    expect_equal(last(fgc$m$ventilation), max(4.5, inspired), tolerance = 1e-8)
    # what is shown as set is what was entered, in either unit
    for (m in list(plain$m, fgc$m)) {
      expect_true(all(m$ventilationSet == 4.5))
      expect_true(all(m$freshGas == freshGas))
      expect_true(all(m$flows[[3]]$flow == freshGas))
      expect_true(all(m$vaporizers[[1]]$setting == 2))
    }
  }
  # pinned from the engine, 2026-12-03: 4.5 L/min set with 2 and 15 L/min of oxygen
  expect_equal(round(last(machineAt("L/min", 2)$m$ventilation), 3), 5.267)
  expect_equal(round(last(machineAt("L/min", 15)$m$ventilation), 3), 10.254)
  expect_equal(round(last(machineAt(GAS_VENTILATION_FGC_UNITS, 2)$m$ventilation), 3), 4.5)
  expect_equal(round(last(machineAt(GAS_VENTILATION_FGC_UNITS, 15)$m$ventilation), 3), 5.754)
})

test_that("the absorber takes the carbon dioxide in the gas pushed out of the lungs (Devin, PR 1188)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "nitrousOxide", "oxygen", "nitrousOxide"),
                   Time = c(0, 0, 0, 30, 30), Dose = c(6.2, 2, 4, 6, 0),
                   Units = c("L/min (FGC)", "L/min", "L/min", "L/min", "L/min"))
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 60, height = 170, sex = "male")
  m <- gasMachineRun(sim)
  body <- sim$body
  # what the alveolar ventilation alone carries, in the flowmeters' litres
  alone <- gasStpdFactor(body$temperature) / 1000 *
    gasCO2Excretion(sim$carbonDioxide[, 1], body, (1 - sim$deadSpace) * sim$ventilation) /
    gasLungPressureRatio(body) / gasFreshGasExpansion(body)
  net <- m$lossTotal - alone
  giving <- net < -0.01
  taking <- net > 0.01
  expect_true(any(giving) && any(taking))
  # while the blood takes gas up, the ventilation's share is all of it
  expect_equal(m$loss$carbonDioxide[taking], alone[taking])
  # while it gives gas back, the gas pushed out carries its share too: the
  # exhaled volume is VA - u, with u the net uptake solved with it
  expansion <- gasFreshGasExpansion(body)
  perLitre <- alone * expansion / ((1 - sim$deadSpace) * sim$ventilation)
  u <- net[giving] * expansion / (1 - perLitre[giving])
  expect_equal(m$loss$carbonDioxide[giving],
               alone[giving] - perLitre[giving] * u / expansion)
  expect_gt(max(m$loss$carbonDioxide[giving] / alone[giving]), 1.05)
})

test_that("the gas loss is the flow below which the circuit runs short (Devin's round-5 audit, V-01)", {
  run <- function(q) {
    DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane", "oxygen"), Time = c(0, 0, 0, 40),
                     Dose = c(6.2, 6, 2, q), Units = c("L/min (FGC)", "L/min", "%", "L/min"))
    sim <- simulateGases(DT, weight = 70, age = 40, maximum = 120, height = 170, sex = "male")
    m <- gasMachineRun(sim)
    n <- length(sim$timeLine)
    list(loss = m$lossTotal[[n]], inspired = m$gases$oxygen$inspired[[n]])
  }
  above <- run(0.30)
  below <- run(0.22)
  # 0.30 L/min of oxygen is more than the loss, and the circuit holds its oxygen
  expect_lt(above$loss, 0.30)
  expect_gt(above$inspired, 90)
  # 0.22 L/min is less than the loss, and the circuit does not
  expect_gt(below$loss, 0.22)
  expect_lt(below$inspired, 60)
})

test_that("the oxygen lost is what the lungs give the blood, and nothing before the ventilator starts (ChatGPT's round-5 audit, V-01)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "air"), Time = c(5, 0, 0), Dose = c(6.2, 1, 1),
                   Units = c("L/min (FGC)", "L/min", "L/min"))
  ET <- data.frame(Time = 20, Event = "Physiology",
                   Settings = physiologyEventEncode(c(endobronchial = 1, shunt = 0.5)),
                   stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 60, height = 170, sex = "male",
                       physiologyEvents = physiologyEventsFrom(ET))
  m <- gasMachineRun(sim)
  t <- sim$timeLine
  at <- function(x) max(which(t <= x))
  consumed <- gasOxygenUptake(sim$body) / gasLungPressureRatio(sim$body) / gasFreshGasExpansion(sim$body)
  expect_identical(m$lossTotal[at(4)], 0)                      # breathing room air
  expect_equal(m$loss$oxygen[at(19.9)], consumed, tolerance = 0.01)
  expect_lt(m$loss$oxygen[at(20.1)], 0.8 * consumed)           # the pool gives oxygen up
  # the two rows at the step: the one before it keeps its own side's rate
  step <- which(t == 20)
  expect_equal(m$loss$oxygen[step[[1]]], consumed, tolerance = 0.01)
  expect_lt(m$loss$oxygen[step[[2]]], 0.8 * consumed)
  expect_equal(m$loss$oxygen[at(59)], consumed, tolerance = 0.02)
})

test_that("a cooling step adds no agent to the circle's reservoir (ChatGPT's round-5 audit, M-02)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "sevoflurane", "sevoflurane"), Time = c(0, 0, 0, 10),
                   Dose = c(6.2, 2, 2, 0), Units = c("L/min (FGC)", "L/min", "%", "%"))
  ET <- data.frame(Time = 10, Event = "Physiology", Settings = physiologyEventEncode(c(temperature = 32)),
                   stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 20, height = 170, sex = "male",
                       physiologyEvents = physiologyEventsFrom(ET))
  rows <- which(sim$timeLine == 10)
  expect_length(rows, 2L)
  amount <- vapply(rows, function(i)
    sim$reservoir$sevoflurane[[i]] * gasMachineLitres(sim$bodySteps$body[[sim$bodyRow[[i]]]]), 0)
  expect_gt(amount[[1]], 0)
  expect_equal(amount[[2]], amount[[1]])
})

test_that("a step at the run's last sample reads the interval that ends on it (CodeRabbit, PR 1189)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "air"), Time = c(0, 0, 0), Dose = c(6.2, 1, 1),
                   Units = c("L/min (FGC)", "L/min", "L/min"))
  ET <- data.frame(Time = c(20, 22), Event = "Physiology",
                   Settings = c(physiologyEventEncode(c(endobronchial = 1, shunt = 0.5)),
                                physiologyEventEncode(c(cardiac = 0.5))),
                   stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 22, height = 170, sex = "male",
                       physiologyEvents = physiologyEventsFrom(ET))
  m <- gasMachineRun(sim)
  t <- sim$timeLine
  n <- length(t)
  consumed <- gasOxygenUptake(sim$body) / gasLungPressureRatio(sim$body) / gasFreshGasExpansion(sim$body)
  last <- which(t == 22)
  before <- max(which(t < 22))
  # the pool is still giving oxygen up two minutes after the tube moved, so
  # the last rows read less than the consumption, as the row before them does
  expect_lt(m$loss$oxygen[before], 0.95 * consumed)
  expect_equal(m$loss$oxygen[last], rep(m$loss$oxygen[before], length(last)), tolerance = 0.05)
  expect_true(all(is.finite(m$lossTotal)))
  expect_identical(max(last), n)
})

test_that("a vaporizer set to 0 is on the screen (Gemini's round-5 audit, V-06)", {
  DT <- data.frame(Drug = c("ventilation", "air", "sevoflurane"), Time = 0, Dose = c(6.2, 6.2, 0),
                   Units = c("L/min (FGC)", "L/min", "%"))
  sim <- simulateGases(DT, weight = 70, maximum = 10, age = 40, height = 170, sex = "male")
  expect_false("sevoflurane" %in% names(gasMachineRun(sim)$gases))
  expect_true("sevoflurane" %in% names(gasMachineRun(sim, agents = DT$Drug)$gases))
  expect_false("desflurane" %in% names(gasMachineRun(sim, agents = DT$Drug)$gases))
})

# Devin's round-6 audit, F-03: at time 0 the 2D view's circuit read 0.00
# beside the machine screen's 2.5%; the first inspired point is the second,
# as the plot shows it (gasInspiredShown())
test_that("the circuit and the machine screen show one inspired value at time 0", {
  run <- machineCase(maximum = 20)$run
  iso <- run$machine$gases[[which(vapply(run$machine$gases, function(g) g$gas, "") == "isoflurane")]]
  expect_equal(run$t[[1]], 0)
  expect_gt(run$p$circuit[[1]], 2)
  expect_equal(run$p$circuit[[1]], iso$inspired[[1]], tolerance = 1e-9)
})

# Codex's round-6 audit, P-01: the arterial oxygen and the carbon dioxide
# read a row at a time held a change of temperature for over 30 s; read at
# once, they are the same numbers
test_that("the tension of a content is the inverse of the content, row by row or at once", {
  p <- c(0, 5, 27, 40, 95, 160, 600, 2000)
  hb <- c(15, 7, 15, 20, 15, 4, 15, 15)
  pH <- c(7.4, 7.2, 7.5, 7.4, 7.3, 7.4, 7.4, 7.6)
  content <- oxygenContent(p, hb, pH, 40, 37)
  expect_equal(oxygenTensionOfContent(content, hb, pH = pH), p, tolerance = 1e-8)
  # one value carried on for every row after it, as each row read it
  expect_equal(oxygenTensionOfContent(content[1:3], hb[1:2], pH = pH[1]),
               c(0, oxygenTensionOfContent(content[2], hb[2], pH = 7.4),
                 oxygenTensionOfContent(content[3], hb[2], pH = 7.4)))
  expect_identical(oxygenTensionOfContent(c(NA, -1, 0)), c(0, 0, 0))
  expect_identical(oxygenTensionOfContent(numeric(0)), numeric(0))
})
