# Arterial oxygen through an endobronchial tube's shunt (R/arterialOxygen.R;
# Shafer, 2026-11-19).

test_that("the dissociation curve is Severinghaus 1979's equation 1", {
  # Its own normal points: P50 about 26.8 mmHg, 97.5% at 100 mmHg
  expect_equal(oxygenSaturation(26.86), 0.5, tolerance = 0.005)
  expect_equal(oxygenSaturation(100), 0.977, tolerance = 0.002)
  expect_equal(oxygenSaturation(0), 0)
  expect_true(all(diff(oxygenSaturation(seq(1, 600, 1))) > 0))
  # Content and its inverse agree
  p <- c(20, 40, 60, 100, 300, 600)
  expect_equal(oxygenTensionOfContent(oxygenContent(p)), p, tolerance = 1e-6)
  expect_equal(oxygenTensionOfContent(-1), 0)
})

test_that("without a shunt the arterial tension is the alveolar, to the last digit", {
  a <- arterialOxygen(c(14, 50, 93), shunt = 0, Qco = 5, VO2 = 0.25)
  expect_identical(a$PaO2, a$PAO2)
  expect_equal(a$arterial, c(14, 50, 93), tolerance = 1e-12)
})

test_that("a 50% shunt makes the patient hypoxaemic whatever the inspired oxygen", {
  # By hand: content leaving the ventilated lung at PAO2 700 mmHg is
  # 1.34 x 15 x S + d x 700, d the dissolved oxygen (0.00263 mL/dL/mmHg,
  # oxygenDissolved(); 0.003 until 2026-11-29); the shunt takes
  # (0.5/0.5) x 250 / 50 = 5 mL/dL
  expect_equal(oxygenDissolved(), 0.00263, tolerance = 2e-3)
  cc <- 1.34 * 15 * oxygenSaturation(700) + oxygenDissolved() * 700
  a <- arterialOxygen(700 / (GAS_ALVEOLAR_TORR / 100), shunt = 0.5, Qco = 5, VO2 = 0.25)
  expect_equal(oxygenContent(a$PaO2), cc - 5, tolerance = 1e-8)
  expect_lt(a$PaO2, 60)
  expect_lt(a$SaO2, 90)
  # More oxygen hardly helps: from 300 to 700 mmHg alveolar, PaO2 rises little
  b <- arterialOxygen(300 / (GAS_ALVEOLAR_TORR / 100), shunt = 0.5, Qco = 5, VO2 = 0.25)
  expect_lt(a$PaO2 - b$PaO2, 15)
})

test_that("the gas run carries it: the oxygen panel's second line and the hover", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 6, 0, 6))
  tube <- simulateGases(DT, 70, 40, maximum = 60, endobronchial = TRUE)
  # No shunt at all: since 2026-11-28 the default without the tube is the
  # 10% shunt under anesthesia (test-gas-shunt.R)
  plain <- simulateGases(DT, 70, 40, maximum = 60, shunt = 0)
  a <- gasArterialOxygen(tube)
  i <- which.min(abs(a$Time - 30))
  # (50.6 and 85.5 until 2026-11-24, when the alveolar tension was read at
  # 760 Torr per 100% rather than 713, Gemini's C-06)
  # (49.8 and 84.8 until Dash's dissociation curve, at the blood's own pH,
  # carbon dioxide and temperature, with Dash's dissolved oxygen, 2026-11-29)
  expect_equal(a$PaO2[i], 47.7, tolerance = 0.01)
  expect_equal(a$SaO2[i], 83.7, tolerance = 0.01)
  # The alveolar oxygen on oxygen stays within the dry share of the pressure
  # (it read 722.7 mmHg with no tube, above the 713 Torr there are)
  expect_lt(max(gasArterialOxygen(plain)$PAO2), GAS_ALVEOLAR_TORR)
  p <- gasArterialOxygen(plain)
  expect_identical(p$PaO2, p$PAO2)
  entries <- gasDrugEntries(tube, DT, maximum = 60, age = 40)
  ox <- entries$oxygen
  expect_false(is.null(ox$arterialOxygen))
  # the arterial tension has a panel of its own, in mmHg (2026-12-01); the
  # oxygen panel's line is the end-tidal oxygen
  pa <- entries[[GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]]]$results
  pa <- pa[pa$Site == "Effect Site", ]
  plasma <- ox$results[ox$results$Site == "Plasma", ]
  expect_lt(max(pa$Y[pa$Time > 1]), 0.10 * GAS_ALVEOLAR_TORR)
  expect_gt(min(plasma$Y[plasma$Time > 5]), 80)
})

test_that("an endobronchial physiology event steps the arterial oxygen", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 6, 0, 6))
  s <- physiologyEventNormal()
  s[["endobronchial"]] <- 1
  s[["shunt"]] <- gasShuntDefault(TRUE)
  ev <- data.frame(Time = 20)
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- s[[f]]
  sim <- simulateGases(DT, 70, 40, maximum = 60, physiologyEvents = ev)
  a <- gasArterialOxygen(sim)
  # Before the tube, the 10% shunt under anesthesia (above 600 mmHg with no
  # shunt, until 2026-11-28)
  # (478 until the fresh gas added its inspiratory share to the delivered
  # ventilation, the same day)
  # (489, then 487 with carbon dioxide a state, until Dash's curve and
  # dissolved oxygen, 2026-11-29: less oxygen is dissolved per mmHg, so the
  # same shunted deficit takes more tension)
  expect_equal(a$PaO2[which.min(abs(a$Time - 19))], 460.6, tolerance = 0.01)
  expect_lt(a$PaO2[which.min(abs(a$Time - 30))], 60)
})

test_that("the haemoglobin moves the arterial saturation through a shunt, and not without one", {
  lo <- arterialOxygen(700 / (GAS_ALVEOLAR_TORR / 100), shunt = 0.5, Qco = 5, VO2 = 0.245, hb = 7)
  hi <- arterialOxygen(700 / (GAS_ALVEOLAR_TORR / 100), shunt = 0.5, Qco = 5, VO2 = 0.245, hb = 17)
  # (69.0 and 86.9 on Severinghaus's curve, until 2026-11-29)
  expect_equal(lo$SaO2, 67.96, tolerance = 0.002)
  expect_equal(hi$SaO2, 85.80, tolerance = 0.002)
  none <- arterialOxygen(700 / (GAS_ALVEOLAR_TORR / 100), shunt = 0, Qco = 5, VO2 = 0.245, hb = 7)
  expect_identical(none$PaO2, none$PAO2)
  # The oxygen the ventilated lung loads is the body's use, whatever the haemoglobin
  for (hb in c(7, 15)) {
    a <- arterialOxygen(113 / (GAS_ALVEOLAR_TORR / 100), shunt = 0.5, Qco = 5, VO2 = 0.245, hb = hb)
    cc <- oxygenContent(a$PAO2, hb)
    cv <- oxygenContent(a$PaO2, hb) - 1000 * 0.245 / 50
    expect_equal(0.5 * 50 * (cc - cv) / 1000, 0.245, tolerance = 1e-9)
  }
})

test_that("the gas run carries the haemoglobin, and a physiology event records it", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 6, 0, 6))
  sim <- simulateGases(DT, 70, 40, maximum = 60, endobronchial = TRUE, haemoglobin = 7)
  a <- gasArterialOxygen(sim)
  expect_lt(a$SaO2[which.min(abs(a$Time - 30))], 71)
  expect_error(simulateGases(DT, 70, 40, maximum = 60, haemoglobin = 2), "haemoglobin")
  s <- physiologyEventNormal()
  s[["endobronchial"]] <- 1
  s[["shunt"]] <- gasShuntDefault(TRUE)
  s[["haemoglobin"]] <- 8
  expect_match(physiologyEventEncode(s), "haemoglobin=8")
  expect_equal(physiologyEventDecode(physiologyEventEncode(s))[["haemoglobin"]], 8)
  expect_null(physiologyEventDecode("haemoglobin=30"))
  expect_match(physiologyEventSummary(s), "haemoglobin 8 g/dL")
  ev <- data.frame(Time = 20)
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- s[[f]]
  stepped <- simulateGases(DT, 70, 40, maximum = 60, physiologyEvents = ev)
  b <- gasArterialOxygen(stepped)
  expect_lt(b$SaO2[which.min(abs(b$Time - 30))], 75)
  expect_gt(b$SaO2[which.min(abs(b$Time - 10))], 99)
})

test_that("altitude deepens the hypoxaemia: the arterial oxygen reads the engine's partial pressure", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 0, 6, 6))
  sat <- function(alt) {
    a <- gasArterialOxygen(simulateGases(DT, 70, 40, maximum = 60, endobronchial = TRUE,
                                         altitude = alt))
    a$SaO2[which.min(abs(a$Time - 30))]
  }
  s <- vapply(c(0, 3000, 5000), sat, 0)
  # (75.2, 68.0 and 47.0 at 760 Torr per 100%, until 2026-11-24; 74.7, 66.5
  # and 43.2 until 2026-11-28, when the oxygen consumed, an STPD volume, was
  # converted to the lungs' conditions: the alveolar oxygen had read about
  # 9 mmHg high at sea level, and more at altitude, gasStpdFactor())
  # (26.4 at 5000 m until the uptake's volume took the humidity there,
  # gasLungPressureRatio(), the same day)
  # (74.1, 62.1 and 26.7 until 2026-11-28, when the fresh gas, 6 L/min of
  # air here, added its inspiratory share to the delivered ventilation:
  # at 5000 m that is 6 L/min set and 8.4 delivered, on the steep part of
  # the dissociation curve)
  # (74.75, 66.83 and 45.97 until Dash's curve, 2026-11-29: at altitude the
  # ventilated patient is alkalotic, which holds more oxygen on the
  # haemoglobin at the same tension)
  # (74.56, 67.06 and 46.93 until 2026-12-02, when the vaporizer's vapour was
  # added to the fresh gas: 2% of a sea-level atmosphere is 3.7% of the gas at
  # 5000 m, so the fresh gas and the delivered ventilation are that much
  # larger, on the steep part of the curve)
  expect_equal(s, c(74.61, 67.44, 48.75), tolerance = 0.002)
})

test_that("the Visualizer carries the arterial saturation, with a shunt or without", {
  DT <- data.frame(Drug = c("sevoflurane", "oxygen", "air", "ventilation"), Time = 0,
                   Dose = c(2, 6, 0, 6))
  tube <- gasDrugEntries(simulateGases(DT, 70, 40, maximum = 60, endobronchial = TRUE),
                         DT, maximum = 60, age = 40)
  run <- viewerGasRun(tube$sevoflurane, 0, 60)
  expect_length(run$saturation, length(run$t))
  # (85.5 until Dash's curve, 2026-11-29)
  expect_equal(run$saturation[length(run$t)], 83.7, tolerance = 0.01)
  expect_length(run$paO2, length(run$t))
  # The series of the Visualizer's graphs (2026-11-30): alveolar oxygen above
  # arterial, end-tidal carbon dioxide below arterial, the pH with them
  for (k in c("alveolarO2", "etCO2", "paCO2", "pH")) expect_length(run[[k]], length(run$t))
  last <- length(run$t)
  expect_gt(run$alveolarO2[last], run$paO2[last])
  expect_lt(run$etCO2[last], run$paCO2[last])
  expect_gt(run$pH[last], 7)
  expect_lt(run$pH[last], 7.8)
  # With the shunt under anesthesia too, which every run from the app has
  usual <- gasDrugEntries(simulateGases(DT, 70, 40, maximum = 60), DT, maximum = 60, age = 40)
  expect_equal(utils::tail(viewerGasRun(usual$sevoflurane, 0, 60)$saturation, 1), 100,
               tolerance = 0.001)
  plain <- gasDrugEntries(simulateGases(DT, 70, 40, maximum = 60, shunt = 0), DT,
                          maximum = 60, age = 40)
  # and with no shunt at all, where the arterial blood is the end-capillary
  # blood (NULL until Codex's round-4 audit, F-03, 2026-12-02: the plot drew
  # the arterial oxygen and the Visualizer was sent none)
  none <- viewerGasRun(plain$sevoflurane, 0, 60)
  expect_length(none$saturation, length(none$t))
  expect_equal(none$paO2, none$alveolarO2, tolerance = 1e-6)
})

# ── The oxygen stored in venous blood (2026-12-02) ───────────────────────

storeRun <- function(rows, maximum, ...) {
  dt <- do.call(rbind, lapply(rows, function(r)
    data.frame(Drug = r[[2]], Time = r[[1]], Dose = r[[3]], Units = "L/min", stringsAsFactors = FALSE)))
  simulateGases(dt, weight = 70, age = 40, maximum = maximum, height = 170, sex = "male", ...)
}
AIR <- list(list(0, "air", 4.5), list(0, "ventilation", 4.5))

test_that("the venous store changes no settled value", {
  with <- storeRun(AIR, 60)
  without <- storeRun(AIR, 60, oxygenStore = FALSE)
  n <- length(with$timeLine)
  expect_null(without$venousOxygen)
  expect_length(with$venousOxygen, n)
  expect_equal(with$state$oxygen[n, 2], without$state$oxygen[n, 2], tolerance = 1e-5)
  expect_equal(gasArterialOxygen(with)$SaO2[n], gasArterialOxygen(without)$SaO2[n], tolerance = 1e-5)
  # the pool is in step with the lungs: Cc - VO2 / (Q (1 - s))
  body <- with$body
  settled <- gasVenousOxygenStart(
    gasEndCapillaryContent(with$state$oxygen[n, 2], body, gasCarbonDioxide(with)$PaCO2[n]),
    body, with$Qco)
  expect_equal(with$venousOxygen[n], settled, tolerance = 1e-4)
  # about 600 mL of oxygen at the reference man, against 335 mL in the lungs
  expect_equal(gasVenousBloodVolume(body), 42, tolerance = 1e-5)
  expect_equal(with$venousOxygen[n] * gasVenousBloodVolume(body), 605, tolerance = 0.02)
})

test_that("in apnoea the blood's oxygen is drawn on, and the lungs lose what blood and tissues take", {
  apnoea <- c(AIR, list(list(10, "air", 0), list(10, "ventilation", 0)))
  with <- storeRun(apnoea, 20)
  without <- storeRun(apnoea, 20, oxygenStore = FALSE)
  # the saturation reaches 50% later: 0.77 min into apnoea without, 1.59 with
  expect_equal(gasHypoxiaStop(without) - 10, 0.77, tolerance = 0.02)
  expect_equal(gasHypoxiaStop(with) - 10, 1.59, tolerance = 0.02)
  # Oxygen is conserved through the first minute of apnoea: what leaves the
  # lungs and the venous pool is what the tissues consumed
  t <- with$timeLine
  i <- max(which(t <= 10)); j <- max(which(t <= 11))
  body <- with$body
  lungs <- function(k) with$state$oxygen[k, 2] / 100 * body$V_alveolar /
    gasOxygenUptake(body) * (1000 * gasOxygenConsumption(body))     # mL STPD
  pool <- function(k) with$venousOxygen[k] * gasVenousBloodVolume(body)
  # (the reservoir's oxygen is not drawn on in apnoea: nothing is breathed)
  consumed <- 1000 * gasOxygenConsumption(body) * (t[j] - t[i])
  expect_equal((lungs(i) + pool(i)) - (lungs(j) + pool(j)), consumed, tolerance = 0.02)
})

test_that("before the ventilator's first row the patient breathes room air: nothing moves", {
  late <- list(list(5, "air", 4.5), list(5, "ventilation", 4.5))
  sim <- storeRun(late, 30)
  before <- sim$timeLine < 5
  expect_true(all(sim$state$oxygen[before, 2] == sim$state$oxygen[1, 2]))
  expect_true(all(sim$venousOxygen[before] == sim$venousOxygen[1]))
  expect_true(all(gasCarbonDioxide(sim)$PaCO2[before] == 40))
  expect_null(gasHypoxiaStop(sim))
  # ... and from then on it is the run that starts ventilated at 0, 5 minutes later
  from0 <- storeRun(AIR, 25)
  at <- function(s, x) stats::approx(s$timeLine, s$state$oxygen[, 2], x, ties = "ordered")$y
  expect_equal(at(sim, c(6, 10, 30)), at(from0, c(1, 5, 25)), tolerance = 1e-4)
  # a table with no ventilation at all is apnoea, as before
  none <- storeRun(list(list(0, "air", 4.5)), 10)
  expect_false(is.null(gasHypoxiaStop(none)))
})

test_that("an emptied venous pool shunts its 0 and is said as a shortfall in delivery", {
  # Until 2026-12-04 an emptied pool read an arterial saturation of 0 and
  # stopped the run at 0.  Shafer, 2026-12-04: the arterial reading is
  # computed as usual, the shunted half at the empty pool's 0, and the empty
  # pool is said as a warning of its own (gasOxygenDeliveryShortfall()).
  sim <- storeRun(AIR, 10, endobronchial = TRUE, shunt = 0.5, haemoglobin = 6)
  expect_equal(sim$venousOxygen[1], 0)
  expect_equal(gasOxygenDeliveryShortfall(sim), 0)
  a <- gasArterialOxygen(sim)
  # half of the end-capillary content: about half saturated
  expect_equal(a$SaO2[1], 50.4, tolerance = 2e-3)
  # which on air with half the output shunted falls below 50% within the minute
  expect_gt(gasHypoxiaStop(sim), 0)
  expect_lt(gasHypoxiaStop(sim), 2)
})

test_that("an emptied pool with a 10% shunt gives 0.9 of the end-capillary content, not 0", {
  hb <- 15
  cc <- oxygenContent(300, hb)
  a <- arterialOxygen(300 / GAS_ALVEOLAR_TORR * 100, shunt = 0.1, Qco = 5, VO2 = 0.25,
                      hb = hb, venous = 0)
  expect_equal(oxygenContent(a$PaO2, hb), 0.9 * cc, tolerance = 1e-6)
  expect_gt(a$SaO2, 90)
})

test_that("the shortfall in delivery is NULL without a store and where the pool never empties", {
  expect_null(gasOxygenDeliveryShortfall(NULL))
  expect_null(gasOxygenDeliveryShortfall(storeRun(AIR, 10)))
  expect_null(gasOxygenDeliveryShortfall(storeRun(AIR, 10, oxygenStore = FALSE)))
  expect_match(oxygenDeliveryMessage("12 minutes"),
               "Oxygen delivery is below consumption from 12 minutes: the venous blood's oxygen is exhausted.",
               fixed = TRUE)
  expect_match(oxygenDeliveryMessage(), "from the start", fixed = TRUE)
})

# ── Devin's review of PR 1180 ────────────────────────────────────────────

test_that("the plot's length does not turn a sustainable run into a hypoxia stop", {
  # On air at 4,000 m the saturation settles at 69%.  With the lungs' sink
  # and the pool advanced separately a 12-hour plot (steps of 1.2 min) swung
  # between 0 and 80% and stopped at 39 minutes.
  for (maximum in c(240, 720, 2880)) {
    sim <- storeRun(AIR, maximum, altitude = 4000)
    a <- gasArterialOxygen(sim)
    late <- sim$timeLine > maximum / 2
    expect_equal(range(a$SaO2[late]), c(68.8, 68.8), tolerance = 2e-3)
    expect_null(gasHypoxiaStop(sim))
  }
})

test_that("an emptied pool takes from the lungs only what the blood can carry", {
  # 1 L/min of cardiac output, no shunt: 10 dL/min at 20 mL/dL carries 200
  # mL/min, less than the 245 consumed
  sys <- list(A = matrix(c(0, 0, 0, -1), 2, 2), b = c(0, 0))
  store <- list(flow = 10, volume = 42, c0 = 20, slope = 0, F0 = 13, VO2 = 245,
                litres = 1e-3, emptied = TRUE)
  out <- gasOxygenWithStore(sys, store, sink = 0.245, Va = 2.5)
  # the alveolar row loses flow x content, in the engine's litres, and the
  # constant sink it was built with is taken back
  expect_equal(out$b[2], 100 * 0.245 / 2.5 - 100 * 1e-3 * 10 * 20 / 2.5)
  expect_true(all(out$A[3, ] == 0))
  # a run that empties its pool stays at 0 and never below
  sim <- storeRun(AIR, 10, endobronchial = TRUE, shunt = 0.5, haemoglobin = 6)
  expect_true(all(sim$venousOxygen >= 0))
})

test_that("with the uptake coupling off there is no venous pool", {
  sim <- storeRun(AIR, 20, uptakeEffect = FALSE)
  expect_null(sim$venousOxygen)
  expect_equal(tail(gasArterialOxygen(sim)$SaO2, 1),
               tail(gasArterialOxygen(storeRun(AIR, 20, uptakeEffect = FALSE,
                                               oxygenStore = FALSE))$SaO2, 1))
})

test_that("before the ventilator starts a cooling draws room air, not the machine's gas", {
  dt <- data.frame(Drug = c("air", "sevoflurane", "ventilation"), Time = c(0, 0, 5),
                   Dose = c(4.5, 2, 4.5), Units = c("L/min", "%", "L/min"), stringsAsFactors = FALSE)
  events <- data.frame(Time = 2, Event = "Physiology",
                       Settings = physiologyEventEncode(list(temperature = 32)), stringsAsFactors = FALSE)
  sim <- simulateGases(dt, weight = 70, age = 40, maximum = 20, height = 170, sex = "male",
                       physiologyEvents = events)
  before <- sim$timeLine < 5
  expect_true(all(sim$state$sevoflurane[before, ] == 0))
  expect_gt(tail(sim$state$sevoflurane[, 2], 1), 1)
})

test_that("the venous pool's content goes with the haemoglobin at a step (Gemini's round-5 audit, E-01)", {
  DT <- data.frame(Drug = c("ventilation", "oxygen", "air"), Time = 0, Dose = c(6.2, 1, 1),
                   Units = c("L/min (FGC)", "L/min", "L/min"))
  for (set in list(c(haemoglobin = 7), c(endobronchial = 1, shunt = 0.5, haemoglobin = 7),
                   c(haemoglobin = 18))) {
    ET <- data.frame(Time = 20, Event = "Physiology", Settings = physiologyEventEncode(set),
                     stringsAsFactors = FALSE)
    sim <- simulateGases(DT, weight = 70, age = 40, maximum = 30, height = 170, sex = "male",
                         physiologyEvents = physiologyEventsFrom(ET))
    ao <- gasArterialOxygen(sim)
    # shunted venous blood never raises the arterial tension above the alveolar
    expect_true(all(ao$PaO2 <= ao$PAO2 + 1e-6))
    step <- which(sim$timeLine == 20)
    expect_length(step, 2)
    expect_equal(sim$venousOxygen[step[[2]]] / sim$venousOxygen[step[[1]]],
                 set[["haemoglobin"]] / 15, tolerance = 1e-8)
  }
})

test_that("an emptied venous pool at a shunt of 0 reads the end-capillary blood and is said as a shortfall", {
  # Gemini's round-5 audit (M-01) found the emptied pool read 0 at a 1%
  # shunt and 100% at 0; the rule then read 0 at both.  Since 2026-12-04
  # (Shafer) the arterial reading is computed as usual at both, and the
  # emptied pool is said as a shortfall in delivery, which stops nothing.
  expect_equal(arterialOxygen(60, shunt = 0, Qco = 5, VO2 = 0.25, venous = 0)$SaO2,
               arterialOxygen(60, shunt = 0, Qco = 5, VO2 = 0.25, venous = 15)$SaO2)
  expect_gt(arterialOxygen(60, shunt = 0, Qco = 5, VO2 = 0.25, venous = 15)$SaO2, 99)
  DT <- data.frame(Drug = c("ventilation", "oxygen", "air"), Time = 0, Dose = c(6.2, 1, 1),
                   Units = c("L/min (FGC)", "L/min", "L/min"))
  ET <- data.frame(Time = 5, Event = "Physiology",
                   Settings = physiologyEventEncode(c(cardiac = 0.1, shunt = 0)), stringsAsFactors = FALSE)
  sim <- simulateGases(DT, weight = 70, age = 40, maximum = 20, height = 170, sex = "male",
                       physiologyEvents = physiologyEventsFrom(ET), shunt = 0)
  expect_true(any(sim$venousOxygen <= 0))
  # a tenth of the output from 5 minutes: the pool empties within minutes
  expect_gt(gasOxygenDeliveryShortfall(sim), 5)
  expect_lt(gasOxygenDeliveryShortfall(sim), 15)
  # and the arterial blood, the end-capillary blood at a shunt of 0, stays
  # saturated: no stop
  expect_null(gasHypoxiaStop(sim))
})
