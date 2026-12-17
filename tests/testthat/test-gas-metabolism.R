# Metabolism, the respiratory quotient and the Q10 of oxygen consumption (the
# fifth piece of the gas engine expansion, docs/gas-engine-expansion.md).
# Steven L. Shafer, 2026-11-26: "a slider for respiratory quotient ... The
# engine should also include the slider on changes in metabolism", and
# 2026-11-27: "Oxygen consumption absolutely follows the temperature slider."

metabolismTable <- function(air = 6, vent = 6)
  data.frame(Drug = c("oxygen", "air", "ventilation"), Time = 0,
             Dose = c(0, air, vent), stringsAsFactors = FALSE)

metabolismRun <- function(..., maximum = 60)
  simulateGases(metabolismTable(), weight = 70, height = 170, age = 35, sex = "male",
                maximum = maximum, ...)

# The arterial oxygen at the end of a run
metabolismEnd <- function(sim)
{
  a <- gasArterialOxygen(sim)
  a[nrow(a), ]
}

test_that("the metabolism slider's and the respiratory quotient's limits", {
  expect_equal(c(GAS_METABOLISM_MIN, GAS_METABOLISM_MAX, GAS_METABOLISM_DEFAULT), c(0.5, 2, 1))
  expect_equal(c(GAS_RQ_MIN, GAS_RQ_MAX, GAS_RESPIRATORY_QUOTIENT), c(0.7, 1, 0.8))
  expect_equal(GAS_METABOLIC_Q10, 2)
  expect_equal(checkMetabolism(NULL), 1)
  expect_equal(checkMetabolism(1.5), 1.5)
  expect_error(checkMetabolism(0.4), "Invalid metabolism")
  expect_error(checkMetabolism(2.1), "Invalid metabolism")
  expect_error(checkMetabolism("1"), "Invalid metabolism")
  expect_error(checkMetabolism(c(1, 1)), "Invalid metabolism")
  expect_error(checkMetabolism(NaN), "Invalid metabolism")
  expect_equal(checkRespiratoryQuotient(NULL), 0.8)
  expect_equal(checkRespiratoryQuotient(0.7), 0.7)
  expect_error(checkRespiratoryQuotient(0.6), "Invalid respiratory quotient")
  expect_error(checkRespiratoryQuotient(1.1), "Invalid respiratory quotient")
  expect_error(checkRespiratoryQuotient("0.8"), "Invalid respiratory quotient")
  # The panel's sliders, read: a link is untrusted, so nothing stops
  expect_equal(metabolismFromInput(1.25), 1.25)
  expect_equal(metabolismFromInput(NULL), 1)
  expect_equal(metabolismFromInput("junk"), 1)
  expect_equal(metabolismFromInput(list(1, 2)), 1)
  expect_equal(metabolismFromInput(Inf), 1)
  expect_equal(metabolismFromInput(9), 2)
  expect_equal(metabolismFromInput(0.1), 0.5)
  expect_equal(respiratoryQuotientFromInput(0.9), 0.9)
  expect_equal(respiratoryQuotientFromInput(NULL), 0.8)
  expect_equal(respiratoryQuotientFromInput("junk"), 0.8)
  expect_equal(respiratoryQuotientFromInput(c(0.7, 0.9)), 0.8)
  expect_equal(respiratoryQuotientFromInput(5), 1)
  expect_equal(respiratoryQuotientFromInput(0), 0.7)
})

test_that("oxygen consumption is the body's times the slider times a Q10 of 2", {
  body <- getGasBody(70)
  expect_equal(gasMetabolicFactor(body), 1)
  expect_equal(gasOxygenConsumption(body), body$VO2)
  expect_equal(gasRespiratoryQuotient(body), 0.8)
  body$metabolism <- 1.5
  expect_equal(gasMetabolicFactor(body), 1.5)
  expect_equal(gasOxygenConsumption(body), 1.5 * body$VO2)
  # Ten degrees halves it: 27 C is outside the slider and inside the algebra
  body$metabolism <- NULL
  body$temperature <- 27
  expect_equal(gasMetabolicFactor(body), 0.5)
  for (temperature in c(28, 32, 35, 37, 38)) {
    body$temperature <- temperature
    expect_equal(gasMetabolicFactor(body), 2^((temperature - 37) / 10))
  }
  # What the comments and the help page quote
  body$temperature <- 32
  expect_equal(round(gasMetabolicFactor(body), 2), 0.71)
  body$temperature <- 28
  expect_equal(round(gasMetabolicFactor(body), 2), 0.54)
  body$temperature <- 38
  expect_equal(round(gasMetabolicFactor(body), 2), 1.07)
  # The slider and the temperature multiply
  body$temperature <- 32
  body$metabolism <- 2
  expect_equal(gasMetabolicFactor(body), 2 * 2^(-0.5))
  # In the lungs' litres, the same multiple of the gas balance's oxygen
  expect_equal(gasOxygenUptake(body),
               gasOxygenConsumption(body) * gasStpdFactor(body$temperature))
  body$respiratoryQuotient <- 0.95
  expect_equal(gasRespiratoryQuotient(body), 0.95)
  # GasMan has neither: its body's oxygen consumption and 0.8, as stated
  body$volumesAsStated <- TRUE
  expect_equal(gasMetabolicFactor(body), 1)
  expect_equal(gasOxygenConsumption(body), body$VO2)
  expect_equal(gasRespiratoryQuotient(body), 0.8)
  expect_equal(gasMetabolicFactor(NULL), 1)
})

test_that("simulateGases() keeps a setting only away from normal, and checks it", {
  usual <- metabolismRun(maximum = 5)
  expect_null(usual$body$metabolism)
  expect_null(usual$body$respiratoryQuotient)
  # Normal, said: the same run, bit for bit
  said <- metabolismRun(maximum = 5, metabolism = 1, respiratoryQuotient = 0.8)
  expect_identical(said$state, usual$state)
  off <- metabolismRun(maximum = 5, metabolism = 1.5, respiratoryQuotient = 0.9)
  expect_equal(off$body$metabolism, 1.5)
  expect_equal(off$body$respiratoryQuotient, 0.9)
  expect_error(metabolismRun(metabolism = 3), "Invalid metabolism")
  expect_error(metabolismRun(respiratoryQuotient = 0.5), "Invalid respiratory quotient")
})

test_that("more metabolism lowers the alveolar and the arterial oxygen", {
  half <- metabolismEnd(metabolismRun(metabolism = 0.5))
  usual <- metabolismEnd(metabolismRun())
  twice <- metabolismEnd(metabolismRun(metabolism = 2))
  expect_gt(half$PAO2, usual$PAO2)
  expect_gt(usual$PAO2, twice$PAO2)
  expect_gt(half$SaO2, usual$SaO2)
  expect_gt(usual$SaO2, twice$SaO2)
  # Air at 6 L/min, 6 L/min set, 1:2, a 10% shunt, an hour (2026-11-28)
  # (129.38, 103.66 and 97.97; 109.32, 81.65 and 95.97; 68.52, 55.03 and
  # 88.20, until carbon dioxide became a state, 2026-11-29: at an hour its
  # stores are still emptying, so the alveoli hold a little more of it and
  # a little less oxygen.  Until then these pins passed a tolerance of 5
  # where five figures were meant, and held nothing.)
  # (the arterial 103.27 and 97.95, 81.55 and 95.95, 55.25 and 88.32 until
  # Dash's dissociation curve, 2026-11-29: at half the metabolism and this
  # ventilation the patient is alkalotic, at twice acidotic, and the curve
  # moves with the pH)
  # (half 128.67, 88.44 and 98.73, twice 68.99, 58.85 and 83.64, until the
  # cardiac output followed the metabolism, 2026-12-04: at half normal the
  # output falls 13%, so the shunt's Fick difference is wider and the
  # arterial tension lower; at twice it rises 27%, and the arterial tension
  # is higher.  The alveolar oxygen hardly moves.)
  expect_equal(c(half$PAO2, half$PaO2, half$SaO2), c(128.69, 84.76, 98.56), tolerance = 2e-4)
  expect_equal(c(usual$PAO2, usual$PaO2, usual$SaO2), c(109.06, 76.59, 96.33), tolerance = 2e-4)
  expect_equal(c(twice$PAO2, twice$PaO2, twice$SaO2), c(68.98, 60.58, 84.85), tolerance = 2e-4)   # 68.96, 58.83, 83.63 before the venous store, which is a little short of settled here
})

test_that("the arterial oxygen content takes the consumption in force", {
  # The steady-state Fick difference through the shunt, s/(1 - s) VO2/Q, at
  # twice the consumption (R/arterialOxygen.R)
  sim <- metabolismRun(metabolism = 2)
  body <- sim$body
  ox <- sim$state[["oxygen"]]
  n <- nrow(ox)
  # (on the blood's own curve since 2026-11-29: its pH and carbon dioxide)
  co2 <- gasCarbonDioxide(sim)[n, ]
  direct <- arterialOxygen(ox[n, 2], gasShunt(body), body$Q_cardiac, 2 * body$VO2,
                           hb = ARTERIAL_OXYGEN_HAEMOGLOBIN, pH = co2$pHinVivo,
                           pco2 = co2$PaCO2inVivo)
  # (the run's arterial blood mixes the venous pool's own content, a state
  # since 2026-12-02, which is within a few parts in 100,000 of settled)
  expect_equal(metabolismEnd(sim)$PaO2, direct$PaO2, tolerance = 1e-3)
  expect_equal(metabolismEnd(sim)$SaO2, direct$SaO2, tolerance = 1e-3)
  # and not the body's own
  own <- arterialOxygen(ox[n, 2], gasShunt(body), body$Q_cardiac, body$VO2,
                        hb = ARTERIAL_OXYGEN_HAEMOGLOBIN, pH = co2$pHinVivo,
                        pco2 = co2$PaCO2inVivo)
  expect_gt(own$PaO2, direct$PaO2 + 1)
})

test_that("cooling lowers the oxygen consumed, so the oxygen rises", {
  warm <- metabolismEnd(metabolismRun())
  cool <- metabolismEnd(metabolismRun(temperature = 32))
  cold <- metabolismEnd(metabolismRun(temperature = 28))
  expect_gt(cool$PAO2, warm$PAO2)
  expect_gt(cold$PAO2, cool$PAO2)
  # (123.27, 93.95 and 97.30; 131.62, 103.50 and 97.96, until carbon dioxide
  # became a state, 2026-11-29)
  # (the arterial 93.78 and 97.29, 103.25 and 97.95 until Dash's curve,
  # 2026-11-29: these are in vivo, and cold blood holds its oxygen at a
  # lower tension; as a blood gas machine reads the same blood at 37 C the
  # tension is higher, below)
  expect_equal(c(cool$PAO2, cool$PaO2, cool$SaO2), c(122.88, 71.09, 98.47), tolerance = 2e-4)
  expect_equal(c(cold$PAO2, cold$PaO2, cold$SaO2), c(131.14, 70.63, 99.32), tolerance = 2e-4)
  expect_gt(cool$PaO2at37, cool$PaO2 + 15)
  expect_gt(cold$PaO2at37, cold$PaO2 + 25)
  expect_equal(warm$PaO2at37, warm$PaO2)
  # Cooling to 27 C and halving the metabolism at 37 C consume the same
  # oxygen STPD; the lungs' litres differ with the temperature, so the runs
  # are close and not the same
  expect_equal(gasOxygenConsumption(metabolismRun(temperature = 32, maximum = 1)$body),
               2^(-0.5) * getGasBody(70, height = 170, age = 35, sex = "male")$VO2)
})

test_that("a higher respiratory quotient exhales more, and lowers the alveolar oxygen a little", {
  fat <- metabolismEnd(metabolismRun(respiratoryQuotient = 0.7))
  usual <- metabolismEnd(metabolismRun())
  sugar <- metabolismEnd(metabolismRun(respiratoryQuotient = 1))
  expect_gt(fat$PAO2, usual$PAO2)
  expect_gt(usual$PAO2, sugar$PAO2)
  # (109.98 and 107.99 until carbon dioxide became a state, 2026-11-29)
  expect_equal(c(fat$PAO2, sugar$PAO2), c(109.63, 107.94), tolerance = 2e-4)
  # The consumption does not move with it
  expect_equal(gasOxygenConsumption(metabolismRun(respiratoryQuotient = 1, maximum = 1)$body),
               gasOxygenConsumption(metabolismRun(maximum = 1)$body))
})

test_that("a physiology event records and applies both", {
  expect_true(all(c("metabolism", "respiratoryQuotient") %in% PHYSIOLOGY_EVENT_FIELDS))
  normal <- physiologyEventNormal()
  expect_equal(unname(normal[["metabolism"]]), 1)
  expect_equal(unname(normal[["respiratoryQuotient"]]), 0.8)
  expect_equal(physiologyEventEncode(normal), "normal")
  encoded <- physiologyEventEncode(c(metabolism = 1.5, respiratoryQuotient = 0.9))
  decoded <- physiologyEventDecode(encoded)
  expect_equal(unname(decoded[["metabolism"]]), 1.5)
  expect_equal(unname(decoded[["respiratoryQuotient"]]), 0.9)
  # A link's string is untrusted
  expect_null(physiologyEventDecode("metabolism=5"))
  expect_null(physiologyEventDecode("respiratoryQuotient=0.2"))
  # One made before the fields existed reads as normal
  old <- physiologyEventDecode("shunt=0.2")
  expect_equal(unname(old[["metabolism"]]), 1)
  expect_equal(unname(old[["respiratoryQuotient"]]), 0.8)

  # Twice the metabolism from 30 minutes: as the plain run before, and from
  # then toward the run at twice throughout
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology",
    Settings = physiologyEventEncode(c(metabolism = 2))))
  stepped <- metabolismRun(physiologyEvents = events, maximum = 240)
  plain <- metabolismRun(maximum = 240)
  twice <- metabolismRun(metabolism = 2, maximum = 240)
  at <- function(sim, t) {
    a <- gasArterialOxygen(sim)
    a$PAO2[max(which(a$Time <= t))]
  }
  # (the event adds a point to the time line, so to the stepping's error)
  expect_equal(at(stepped, 29), at(plain, 29), tolerance = 1e-5)
  expect_lt(at(stepped, 60), at(plain, 60) - 10)
  expect_equal(at(stepped, 240), at(twice, 240), tolerance = 1e-3)
  expect_equal(stepped$bodySteps$body[[2]]$metabolism, 2)
  expect_null(stepped$bodySteps$body[[1]]$metabolism)
})

test_that("GasMan's circuit takes neither", {
  d <- data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = 0, Dose = c(2, 6, 6))
  expect_error(simulateGases(d, maximum = 5, circuit = "semi-closed", metabolism = 1.5),
               "the metabolism slider")
  expect_error(simulateGases(d, maximum = 5, circuit = "semi-closed", respiratoryQuotient = 0.9),
               "respiratory quotient")
  # and with the volumes as stated the temperature's Q10 is not applied
  asStated <- getGasBody(70)
  asStated$volumesAsStated <- TRUE
  asStated$temperature <- 32
  expect_equal(gasOxygenConsumption(asStated), asStated$VO2)
})

test_that("the Visualizer and the workbook are told", {
  off <- metabolismRun(maximum = 1, metabolism = 1.5, respiratoryQuotient = 0.9)
  ph <- viewerPhysiology(NULL, off$body)
  expect_equal(ph$metabolism, 1.5)
  expect_equal(ph$respiratoryQuotient, 0.9)
  usual <- viewerPhysiology(NULL, metabolismRun(maximum = 1)$body)
  expect_equal(usual$metabolism, 1)
  expect_equal(usual$respiratoryQuotient, 0.8)
  # An intravenous drug's run has neither
  expect_null(viewerPhysiology(NULL)$metabolism)
  # The viewer says them only away from normal
  # (its source is not in the built package, which R CMD check tests)
  path <- test_path("..", "..", "tools", "viewer", "src", "player.js")
  skip_if_not(file.exists(path), "the viewer's source is not in the built package")
  player <- readLines(path, warn = FALSE)
  expect_true(any(grepl("mult('Metabolism', ph.metabolism)", player, fixed = TRUE)))
  expect_true(any(grepl("ph.respiratoryQuotient - 0.8", player, fixed = TRUE)))
})

# ---- Water vapour by body temperature ----------------------------------------
# Steven L. Shafer, 2026-11-27: "I accept your recommendation.  Exactly
# right."  Buck 1981, equation 3a with Table 2's curve e_w2.

test_that("the water vapour pressure is Buck's, and exactly 47 Torr at 37 C", {
  expect_equal(unname(BUCK_WATER_VAPOUR), c(6.1121, 17.368, 238.88))
  expect_identical(waterVapourPressure(NULL), 47)
  expect_equal(waterVapourPressure(37), 47)
  # Buck's own curve, in Torr, is 47.09 there: the scaling is 0.2%
  mb <- function(t) 6.1121 * exp(17.368 * t / (238.88 + t))
  expect_equal(mb(37) * 760 / 1013.25, 47.09, tolerance = 2e-4)
  # Against Buck's Table 1 (Wexler's values, mb): 20, 30 and 40 C
  expect_equal(mb(c(20, 30, 40)), c(23.385, 42.452, 73.813), tolerance = 5e-4)
  expect_equal(waterVapourPressure(c(28, 32, 38)), 47 * mb(c(28, 32, 38)) / mb(37))
  expect_equal(waterVapourPressure(c(28, 32, 38)), c(28.304, 35.608, 49.623), tolerance = 1e-4)
})

test_that("a cooled patient's lungs hold less water vapour, so more of everything else", {
  body <- getGasBody(70)
  expect_equal(gasWaterVapourPressure(body), 47)
  expect_equal(gasHumidityRatio(body), 1)
  body$temperature <- 37
  expect_equal(gasHumidityRatio(body), 1)
  body$temperature <- 32
  expect_equal(gasWaterVapourPressure(body), waterVapourPressure(32))
  P0 <- barometricPressure(0)
  expect_equal(gasHumidityRatio(body), (P0 - waterVapourPressure(32)) / (P0 - 47))
  # The dry gas pressure in the lungs, and a flowmeter's litre in them: it
  # takes up less water, P / (P - vapour)
  expect_equal(gasLungPressureRatio(body), (P0 - waterVapourPressure(32)) / (P0 - 47))
  expect_equal(gasFreshGasExpansion(body),
               (760 / 713) / gasHumidityRatio(body) * 305.15 / 293.15)
  # With altitude: the vapour is a larger share of a lower pressure
  high <- body
  high$altitude <- 5000
  P <- barometricPressure(5000)
  expect_equal(gasHumidityRatio(high),
               ((P - waterVapourPressure(32)) / P) / ((P0 - 47) / P0))
  # GasMan's mode keeps 47 Torr
  body$volumesAsStated <- TRUE
  expect_equal(gasWaterVapourPressure(body), 47)
  expect_equal(gasHumidityRatio(body), 1)
})

test_that("on oxygen the alveolar gases fill the dry pressure of the body's temperature", {
  d <- data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(10, 6))
  for (temperature in c(28, 32, 37)) {
    sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male",
                         maximum = 240, temperature = temperature, shunt = 0)
    n <- length(sim$timeLine)
    # Oxygen and what nitrogen is left, in mmHg, with the carbon dioxide the
    # engine takes at its steady value: the barometric pressure less the
    # water vapour
    body <- sim$body
    co2 <- gasRespiratoryQuotient(body) * gasOxygenUptake(body) /
      gasLungPressureRatio(body) /
      ((1 - GAS_DEAD_SPACE_FRACTION) *
         (6 + gasInspiratoryFraction(body) * 10 * gasFreshGasExpansion(body)))
    dry <- (sim$state$oxygen[n, 2] + sim$state$nitrogen[n, 2]) / 100 + co2
    expect_equal(dry * GAS_ALVEOLAR_TORR,
                 barometricPressure(0) - waterVapourPressure(temperature), tolerance = 2e-3)
  }
})

test_that("a step in temperature steps the dry gas pressure in the lungs", {
  body <- getGasBody(70)
  cold <- body
  cold$temperature <- 32
  state <- list(oxygen = c(100, 80, 0, 0, 0), nitrogen = c(0, 14, 14, 14, 14))
  # Cooling: the lungs draw gas in, here oxygen
  after <- gasStateAcrossPressure(state, body, cold, "ideal",
                                  inspired = c(oxygen = 100, nitrogen = 0))
  rise <- gasHumidityRatio(cold) - 1
  expect_equal(after$oxygen[2], 80 + 100 * rise)
  expect_equal(after$nitrogen[2], 14)
  # Rewarming: gas leaves at its composition
  back <- gasStateAcrossPressure(after, cold, body, "ideal",
                                 inspired = c(oxygen = 100, nitrogen = 0))
  expect_equal(back$nitrogen[2], 14 / gasHumidityRatio(cold))
  # No step, no change
  expect_identical(gasStateAcrossPressure(state, cold, cold, "ideal"), state)
})

test_that("an event table saved before the new fields is read as normal for them", {
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(cardiac = 0.5))))
  old <- events[, setdiff(names(events), c("metabolism", "respiratoryQuotient"))]
  expect_equal(physiologyEventStates(old), physiologyEventStates(events))
  expect_equal(metabolismRun(physiologyEvents = old, maximum = 40)$state,
               metabolismRun(physiologyEvents = events, maximum = 40)$state)
})

# Steven L. Shafer, 2026-12-04: "Let cardiac output follow oxygen consumption,
# so that a raised metabolism raises the output" (gasBodyMetabolism())
test_that("cardiac output follows the Metabolism slider, and composes with the cardiac slider", {
  body <- getGasBody(70, height = 170, age = 35, sex = "male")
  q0 <- body$Q_cardiac
  # Normal: nothing changes, the run bit for bit (above) and the output
  expect_identical(gasBodyMetabolism(body, 1), body)
  expect_equal(metabolismRun(maximum = 1)$body$Q_cardiac, q0)
  expect_equal(metabolismRun(maximum = 1, metabolism = 1)$body$Q_cardiac, q0)
  # Q = Q0 + k (VO2 - VO2 normal), the slider's part of VO2 only
  for (m in c(0.5, 1.5, 2)) {
    expected <- q0 + GAS_CARDIAC_OUTPUT_PER_VO2 * (m - 1) * body$VO2
    expect_equal(metabolismRun(maximum = 1, metabolism = m)$body$Q_cardiac, expected)
  }
  # 70 kg at twice normal: 5 L/min plus 5.5 x 0.245
  expect_equal(gasBodyMetabolism(getGasBody(70), 2)$Q_cardiac, 5 + 5.5 * 0.245)
  # the tissue flows are shares of the output, unchanged, so every flow
  # scales with it
  twice <- gasBodyMetabolism(body, 2)
  expect_equal(c(twice$f_brain, twice$f_muscle, twice$f_fat),
               c(body$f_brain, body$f_muscle, body$f_fat))
  # not applied twice
  expect_equal(gasBodyMetabolism(twice, 2)$Q_cardiac, twice$Q_cardiac)
  # With the cardiac slider: the two multiply
  half <- metabolismRun(maximum = 1, metabolism = 2, physiology = c(cardiac = 0.5))
  expect_equal(half$body$Q_cardiac, 0.5 * (q0 + GAS_CARDIAC_OUTPUT_PER_VO2 * body$VO2))
  # Not the temperature's Q10 (Shafer, 2026-11-16: temperature and cardiac
  # output are not coupled)
  expect_equal(metabolismRun(maximum = 1, temperature = 32)$body$Q_cardiac, q0)
  expect_equal(metabolismRun(maximum = 1, temperature = 32, metabolism = 2)$body$Q_cardiac,
               q0 + GAS_CARDIAC_OUTPUT_PER_VO2 * body$VO2)
  # GasMan's mode takes no metabolism, and so no change
  expect_equal(metabolismRun(maximum = 1, metabolism = 2, volumeConversion = FALSE)$body$Q_cardiac, q0)
  # A physiology event: each state's own output
  events <- physiologyEventsFrom(data.frame(
    Time = 10, Event = "Physiology", Settings = physiologyEventEncode(c(metabolism = 2)),
    stringsAsFactors = FALSE))
  stepped <- metabolismRun(maximum = 20, physiologyEvents = events)
  expect_equal(stepped$bodySteps$body[[1]]$Q_cardiac, q0)
  expect_equal(stepped$bodySteps$body[[2]]$Q_cardiac, q0 + GAS_CARDIAC_OUTPUT_PER_VO2 * body$VO2)
})

test_that("a raised metabolism with little haemoglobin no longer stops at time 0 (Shafer, 2026-12-04)", {
  # 6 L/min of oxygen, 7 g/dL, the default 10% shunt, twice normal
  # metabolism, a 60 kg woman of 50: at a fixed output the blood pumped
  # carried less oxygen than the tissues were set to consume, the venous
  # pool was empty from the start, the arterial reading was forced to 0 and
  # the run stopped at 0.  The output now rises 4.08 to 5.18 L/min, the pool
  # settles, and the arterial blood is saturated (5.23 until her oxygen
  # consumption followed her cardiac output, Richard Epstein's review of
  # 2026-12-07: 0.200 L/min where 3.5 mL/kg/min gave 0.210).
  vent <- defaultGasVentilation(60, compensated = TRUE)
  dt <- data.frame(Drug = c("ventilation", "oxygen"), Time = 0, Dose = c(vent, 6),
                   Units = c("L/min (FGC)", "L/min"), stringsAsFactors = FALSE)
  run <- function() simulateGases(dt, weight = 60, age = 50, height = 165, sex = "female",
                                  haemoglobin = 7, metabolism = 2, maximum = 60)
  sim <- run()
  expect_equal(sim$body$Q_cardiac, 5.175, tolerance = 1e-3)
  expect_null(gasHypoxiaStop(sim))
  expect_null(gasOxygenDeliveryShortfall(sim))
  a <- gasArterialOxygen(sim)
  expect_gt(min(a$SaO2), 89)
  expect_gt(tail(a$SaO2, 1), 99)
  expect_gt(tail(sim$venousOxygen, 1), 1)
  # at the output of before, the pool stays empty: said as a shortfall in
  # delivery, and the arterial blood still saturated, not 0
  local_mocked_bindings(GAS_CARDIAC_OUTPUT_PER_VO2 = 0)
  fixed <- run()
  expect_equal(fixed$body$Q_cardiac, 4.076, tolerance = 1e-3)
  expect_equal(gasOxygenDeliveryShortfall(fixed), 0)
  expect_null(gasHypoxiaStop(fixed))
  expect_gt(tail(gasArterialOxygen(fixed)$SaO2, 1), 99)
})
