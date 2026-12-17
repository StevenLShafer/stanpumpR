# Carbon dioxide as a state of the gas engine, with the body's stores, and
# the pH (the sixth piece of the gas engine expansion,
# docs/gas-engine-expansion.md; R/gasCarbonDioxide.R).  Steven L. Shafer,
# 2026-11-26: "I want to expand the gas engine to include end-tidal carbon
# dioxide".

co2Table <- function(flow = 2, vent = 6)
  data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = 0,
             Dose = c(2, flow, vent), stringsAsFactors = FALSE)

co2Run <- function(d = co2Table(), ..., maximum = 240)
  simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = maximum, ...)

# The reported carbon dioxide at a time
co2At <- function(sim, t)
{
  cd <- gasCarbonDioxide(sim)
  cd[max(which(cd$Time <= t)), ]
}

test_that("the constants are the sources'", {
  expect_equal(GAS_CO2_BLOOD_SLOPE, 4.5)
  expect_equal(GAS_CO2_STORES$capacitance,
               c(brain = 39.6, brainHeart = 8.2, vrgRest = 31.4, muscle = 120.2))
  expect_equal(GAS_CO2_STORES$production, c(brain = 164, brainHeart = 94, vrgRest = 70, muscle = 40))
  # Farhi and Rahn's split of the vessel-rich group adds up to the whole
  expect_equal(8.2 + 31.4, 39.6)
  expect_equal(94 + 70, 164)
  expect_equal(GAS_CO2_TEMPERATURE_SLOPE, 0.019)
  expect_equal(GAS_PH_PK, 6.1)
  expect_equal(GAS_CO2_SOLUBILITY, 0.0307)
  expect_equal(GAS_PH_TEMPERATURE_SLOPE, 0.0147)
  expect_equal(c(GAS_BICARBONATE_MIN, GAS_BICARBONATE_DEFAULT, GAS_BICARBONATE_MAX), c(20, 24, 32))
  expect_equal(checkBicarbonate(NULL), 24)
  expect_equal(checkBicarbonate(28), 28)
  expect_error(checkBicarbonate(19), "Invalid bicarbonate")
  expect_error(checkBicarbonate(33), "Invalid bicarbonate")
  expect_error(checkBicarbonate("24"), "Invalid bicarbonate")
  expect_error(checkBicarbonate(c(24, 24)), "Invalid bicarbonate")
})

test_that("the temperature factor and the gas capacity", {
  body <- getGasBody(70)
  expect_equal(gasCO2TemperatureFactor(body), 1)
  expect_equal(gasCO2TemperatureFactor(NULL), 1)
  # The reciprocal of the alveolar ventilation equation's 0.863
  expect_equal(1 / gasCO2GasCapacity(body), 0.863, tolerance = 1e-3)
  expect_equal(gasCO2GasCapacity(body), 1000 * 273.15 / (760 * 310.15))
  body$temperature <- 32
  expect_equal(gasCO2TemperatureFactor(body), 10^(0.019 * 5))
  expect_equal(round(gasCO2TemperatureFactor(body), 2), 1.24)
  expect_equal(gasCO2GasCapacity(body), 1000 * 273.15 / (760 * 305.15))
})

test_that("the stores scale with the engine's volumes, and share the production", {
  body <- getGasBody(70)
  stores <- gasCO2Stores(body, 70)
  expect_equal(stores$tissue, c("brain", "muscle"))
  expect_equal(unname(stores$C), c(39.6, 120.2))
  # 245 mL/min of oxygen at a quotient of 0.8, shared 164:40
  expect_equal(gasCO2Production(body), 196)
  expect_equal(sum(stores$M), 196)
  expect_equal(unname(stores$M), 196 * c(164, 40) / 204)
  # The lungs' gas and 2.4 L of arterial blood
  expect_equal(stores$CL, gasCO2GasCapacity(body) * 2.5 + 4.5 * 2.4)
  # The cardiac output slider splits the vessel-rich group: Farhi and Rahn's
  # heart and brain, and the rest
  low <- gasBodyPhysiology(body, 0.5)
  split <- gasCO2Stores(low, 70)
  expect_equal(split$tissue, c("brain", "muscle", "vrgRest"))
  expect_equal(unname(split$C), c(8.2, 120.2, 31.4))
  expect_equal(unname(split$M), 196 * c(94, 40, 70) / 204)
  # A larger patient holds more, by body composition
  big <- getGasBody(100, height = 180, age = 35, sex = "male")
  bigger <- gasCO2Stores(big, 100)
  expect_equal(unname(bigger$C), c(39.6 * big$V_brain / 6, 120.2 * big$V_muscle / 33))
  expect_gt(bigger$C[["muscle"]], 120.2)
  # The metabolism and the respiratory quotient set the production
  body$metabolism <- 1.5
  body$respiratoryQuotient <- 1
  expect_equal(gasCO2Production(body), 1.5 * 245)
})

test_that("the system conserves carbon dioxide, and its steady state is the alveolar ventilation equation", {
  set.seed(1)
  for (case in list(list(s = 0.1, cardiac = 1, T = 37, VA = 4.2),
                    list(s = 0.5, cardiac = 1, T = 37, VA = 6),
                    list(s = 0.1, cardiac = 0.5, T = 32, VA = 3),
                    list(s = 0, cardiac = 2, T = 28, VA = 8))) {
    body <- gasBodyPhysiology(getGasBody(70), case$cardiac)
    body$shunt <- case$s
    if (case$T != 37) body$temperature <- case$T
    Qco <- body$Q_cardiac
    sys <- gasCO2System(body, case$VA, Qco, 70)
    stores <- gasCO2Stores(body, 70)
    # What the body holds changes by production less excretion, whatever the
    # state
    y <- stats::runif(length(sys$b), 20, 80)
    held <- sum(c(stores$CL, stores$C) * as.vector(sys$A %*% y + sys$b))
    expect_equal(held, sum(stores$M) - gasCO2Excretion(y[1], body, case$VA), tolerance = 1e-10)
    # Steady: excretion is production, PACO2 = VCO2 / (gamma VA), whatever
    # the shunt
    steady <- solve(sys$A, -sys$b)
    expect_equal(steady[1], gasCO2Production(body) / (gasCO2GasCapacity(body) * case$VA))
    # The mixed venous to arterial difference carries the production
    expect_equal(4.5 * Qco * (sum(sys$venous * steady) - sum(sys$arterial * steady)),
                 gasCO2Production(body))
  }
  # Fenn, Rahn and Otis 1946, equation 17: V'a = 0.864 Yo / pC, and equation
  # 2, 272 / pCO2 for their 315 mL/min
  body <- getGasBody(70)
  body$shunt <- 0
  sys <- gasCO2System(body, 5, body$Q_cardiac, 70)
  alveolar <- solve(sys$A, -sys$b)[1]
  expect_equal(5, 0.864 * gasCO2Production(body) / alveolar, tolerance = 2e-3)
  expect_equal(0.864 * 315, 272, tolerance = 1e-3)
})

test_that("a run starts normocapnic, with every store in step", {
  body <- getGasBody(70)
  body$shunt <- 0.1
  start <- gasCO2Start(body, 5, 70)
  sys <- gasCO2System(body, 4.2, 5, 70)
  expect_equal(names(start), c("alveolar", "brain", "muscle"))
  expect_equal(sum(sys$arterial * start), GAS_CO2_ARTERIAL_START)
  # The tissues are steady for that arterial tension
  expect_equal(as.vector(sys$A %*% start + sys$b)[-1], c(0, 0), tolerance = 1e-12)
  # Cold: the arterial is 40 as read at 37 C, the alveolar lower in vivo
  body$temperature <- 32
  cold <- gasCO2Start(body, 5, 70)
  expect_equal(sum(gasCO2System(body, 4.2, 5, 70)$arterial * cold), 40)
  expect_lt(cold[["alveolar"]], start[["alveolar"]])
})

test_that("the engine carries the state, and it settles at the alveolar ventilation equation", {
  sim <- co2Run(maximum = 1440)
  expect_equal(nrow(sim$carbonDioxide), length(sim$timeLine))
  expect_equal(colnames(sim$carbonDioxide), c("alveolar", "brain", "muscle"))
  cd <- gasCarbonDioxide(sim)
  expect_equal(names(cd), c("Time", "PACO2", "PETCO2", "PaCO2", "PaCO2inVivo", "PvCO2",
                            "pH", "pHinVivo"))
  expect_equal(cd$PaCO2[1], 40)
  # The delivered alveolar ventilation: 70% of 6 L/min set plus a third of
  # the fresh gas in the lungs' litres
  body <- sim$body
  # (2 L/min at the flowmeters and the 2% of vapour the vaporizer adds)
  VA <- (1 - GAS_DEAD_SPACE_FRACTION) *
    (6 + gasWithVapour(2, 2) * gasFreshGasExpansion(body) / 3)
  last <- cd[nrow(cd), ]
  expect_equal(last$PACO2, gasCO2Production(body) / (gasCO2GasCapacity(body) * VA),
               tolerance = 1e-4)
  # It gets there slowly: the muscle group's time constant is half an hour
  expect_gt(co2At(sim, 30)$PaCO2, last$PaCO2 + 0.5)
  expect_true(all(diff(cd$PaCO2) <= 1e-9))
  # 70 kg, 2 L/min of fresh gas, 6 L/min set (2026-11-29)
  expect_equal(c(co2At(sim, 5)$PaCO2, co2At(sim, 60)$PaCO2, last$PaCO2),
               c(38.815, 37.302, 36.673), tolerance = 2e-4)
  # (38.845, 37.370 and 36.755 until 2026-12-02, when the vaporizer's vapour
  # was added to the fresh gas: 2% more of it, so a little more ventilation)
  # The end-tidal is the alveolar less the alveolar dead space, and the
  # arterial is above it by about Nunn and Hill's 4.6 mmHg
  expect_equal(cd$PETCO2, 0.9 * cd$PACO2)
  expect_gt(cd$PaCO2[1] - cd$PETCO2[1], 4)
  expect_lt(cd$PaCO2[1] - cd$PETCO2[1], 5.5)
  # At 37 C the two conventions agree
  expect_equal(cd$PaCO2inVivo, cd$PaCO2)
  expect_equal(cd$pHinVivo, cd$pH)
})

test_that("hypoventilation fills the stores over hours, and apnoea raises the tension at once", {
  d <- rbind(co2Table(), data.frame(Drug = "ventilation", Time = 60, Dose = 3))
  sim <- co2Run(d, maximum = 180)
  before <- co2At(sim, 59.9)$PaCO2
  expect_gt(co2At(sim, 65)$PaCO2, before + 5)
  expect_gt(co2At(sim, 90)$PaCO2, co2At(sim, 65)$PaCO2 + 5)
  expect_gt(co2At(sim, 180)$PaCO2, co2At(sim, 90)$PaCO2 + 5)
  expect_equal(c(co2At(sim, 65)$PaCO2, co2At(sim, 90)$PaCO2, co2At(sim, 180)$PaCO2),
               c(43.795, 51.972, 60.841), tolerance = 3e-4)
  # and the pH falls with it
  expect_lt(co2At(sim, 180)$pH, co2At(sim, 59.9)$pH - 0.15)
  # Apnoea: the alveolar tension rises toward the mixed venous within a
  # minute, and then both rise together as the body makes what it cannot
  # excrete
  apnoea <- rbind(co2Table(flow = 6), data.frame(Drug = "ventilation", Time = 30, Dose = 0))
  held <- co2Run(apnoea, maximum = 40)
  a <- co2At(held, 29.9)
  b <- co2At(held, 31)
  c5 <- co2At(held, 35)
  expect_gt(b$PACO2, a$PACO2 + 5)
  expect_lt(b$PvCO2 - b$PaCO2, 0.5 * (a$PvCO2 - a$PaCO2))
  rate <- (c5$PaCO2 - b$PaCO2) / 4
  expect_gt(rate, 1)
  expect_lt(rate, 6)
})

test_that("what the other gases see is the excretion, more than the production while the stores empty", {
  sim <- co2Run(co2Table(flow = 6, vent = 10), maximum = 30)
  body <- sim$body
  VA <- (1 - GAS_DEAD_SPACE_FRACTION) * (10 + 6 * gasFreshGasExpansion(body) / 3)
  first <- gasCO2Excretion(sim$carbonDioxide[2, 1], body, VA)
  expect_gt(first, 1.5 * gasCO2Production(body))
  # and it falls toward the production
  n <- nrow(sim$carbonDioxide)
  expect_lt(gasCO2Excretion(sim$carbonDioxide[n, 1], body, VA), first)
})

test_that("cooling: the arterial as read at 37 C and in vivo, and the pH", {
  sim <- co2Run(temperature = 32)
  cd <- gasCarbonDioxide(sim)
  k <- 10^(0.019 * 5)
  expect_equal(cd$PaCO2inVivo, cd$PaCO2 / k)
  expect_equal(cd$pHinVivo - cd$pH, rep(0.0147 * 5, nrow(cd)))
  # Less is made in the cold (a Q10 of 2.0), so at the same ventilation the
  # tension is lower
  warm <- gasCarbonDioxide(co2Run())
  expect_lt(cd$PaCO2[nrow(cd)], warm$PaCO2[nrow(warm)])
  expect_equal(c(cd$PaCO2[nrow(cd)], cd$PaCO2inVivo[nrow(cd)], cd$pH[nrow(cd)]),
               c(31.823, 25.570, 7.4903), tolerance = 2e-4)
  # A step in temperature: the arterial tension as read at 37 C is continuous
  # across it, the alveolar tension in vivo steps down
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(temperature = 32))))
  stepped <- co2Run(physiologyEvents = events, maximum = 60)
  expect_equal(nrow(stepped$carbonDioxide), length(stepped$timeLine))
  cs <- gasCarbonDioxide(stepped)
  at <- which(cs$Time == 30)
  expect_length(at, 2)
  expect_equal(cs$PaCO2[at[2]], cs$PaCO2[at[1]], tolerance = 1e-10)
  expect_equal(cs$PACO2[at[2]], cs$PACO2[at[1]] / k, tolerance = 1e-10)
})

test_that("the pH is Henderson-Hasselbalch's, from the bicarbonate set", {
  expect_equal(gasPH(40), 6.1 + log10(24 / (0.0307 * 40)))
  expect_equal(round(gasPH(40), 2), 7.39)
  expect_equal(round(gasPH(40, 20), 2), 7.31)
  expect_equal(round(gasPH(40, 32), 2), 7.52)
  # The bicarbonate moves the pH and no gas
  usual <- co2Run(maximum = 30)
  more <- co2Run(maximum = 30, bicarbonate = 32)
  # (since the venous oxygen store, 2026-12-02, the pH moves the oxygen the
  # blood takes from the lungs while it is changing, and through the summed
  # uptake every gas a very little: no longer to the last digit)
  for (g in names(usual$state)) expect_equal(more$state[[g]], usual$state[[g]], tolerance = 1e-3)
  expect_identical(co2Run(maximum = 30, bicarbonate = 32, oxygenStore = FALSE)$state,
                   co2Run(maximum = 30, oxygenStore = FALSE)$state)
  expect_identical(more$carbonDioxide, usual$carbonDioxide)
  expect_equal(more$body$bicarbonate, 32)
  expect_null(usual$body$bicarbonate)
  expect_equal(gasCarbonDioxide(more)$pH - gasCarbonDioxide(usual)$pH,
               rep(log10(32 / 24), length(usual$timeLine)))
  expect_error(co2Run(bicarbonate = 40), "Invalid bicarbonate")
  # With physiology events each state carries its own, as it does the
  # metabolism: normal from time 0, the event's from its time (since
  # bicarbonate became a field of a physiology event, 2026-11-29; until then
  # the run's one value was given to every state)
  events <- physiologyEventsFrom(eventTableRows(
    Time = 10, Event = "Physiology", Settings = physiologyEventEncode(c(bicarbonate = 32))))
  stepped <- co2Run(physiologyEvents = events, maximum = 20)
  expect_equal(lapply(stepped$bodySteps$body, function(b) b$bicarbonate), list(NULL, 32))
  expect_equal(gasCarbonDioxide(stepped)$pH[1], gasPH(40, 24))
})

test_that("GasMan's mode keeps the steady value", {
  expect_true(gasCO2IsState(getGasBody(70)))
  asStated <- getGasBody(70)
  asStated$volumesAsStated <- TRUE
  expect_false(gasCO2IsState(asStated))
  expect_false(gasCO2IsState(NULL))
  expect_null(co2Run(maximum = 5, volumeConversion = FALSE)$carbonDioxide)
  expect_null(simulateGases(co2Table(), maximum = 5, circuit = "semi-closed")$carbonDioxide)
  expect_null(gasCarbonDioxide(co2Run(maximum = 5, volumeConversion = FALSE)))
})

test_that("a washout given rows at other times gives its carbon dioxide the same rows", {
  # An opioid's own times are added to the washout (gasWashoutWithTimes());
  # the carbon dioxide state was left shorter than the gases' and the time
  # until threshold stopped (CI on PR 1047)
  d <- co2Table()
  sim <- co2Run(d, maximum = 60)
  w <- gasWashout(sim, d, weight = 70)
  expect_equal(nrow(w$carbonDioxide), length(w$Time))
  more <- gasWashoutWithTimes(w, c(7.123, 33.3))$washout
  expect_equal(length(more$Time), length(w$Time) + 2)
  expect_equal(nrow(more$carbonDioxide), length(more$Time))
  at <- which(more$Time == 7.123)
  expect_gt(more$carbonDioxide[at, 1], more$carbonDioxide[at + 1, 1])
  expect_lt(more$carbonDioxide[at, 1], more$carbonDioxide[at - 1, 1])
  time <- gasRecoveryTime(more, "sevoflurane", 0.18)
  expect_true(all(is.finite(time)))
  # With physiology events too
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(cardiac = 0.5))))
  stepped <- co2Run(d, maximum = 60, physiologyEvents = events)
  ws <- gasWashout(stepped, d, weight = 70)
  expect_true(all(vapply(ws$segments, function(x) nrow(x$carbonDioxide) == length(x$Time),
                         logical(1))))
  moreS <- gasWashoutWithTimes(ws, c(7.123, 33.3))$washout
  expect_true(all(vapply(moreS$segments, function(x) nrow(x$carbonDioxide) == length(x$Time),
                         logical(1))))
  expect_true(all(is.finite(gasRecoveryTime(moreS, "sevoflurane", 0.18))))
})

# ---- From Devin's review of PR 1047 -----------------------------------------

test_that("the start never needs a negative alveolar tension", {
  # A tenth of the cardiac output with an endobronchial tube's 50% shunt: an
  # arterial 40 would need an alveolar -47 mmHg
  body <- gasBodyEndobronchial(gasBodyPhysiology(getGasBody(70), 0.1), TRUE, NULL)
  start <- gasCO2Start(body, body$Q_cardiac, 70)
  expect_equal(start[["alveolar"]], GAS_CO2_CAPILLARY_START_MIN)
  expect_true(all(start > 0))
  sys <- gasCO2System(body, 4, body$Q_cardiac, 70)
  expect_gt(sum(sys$arterial * start), 40)
  # The tissues are still in step with that arterial tension
  expect_equal(as.vector(sys$A %*% start + sys$b)[-1], rep(0, length(start) - 1),
               tolerance = 1e-10)
  # and the run's first step excretes, it does not take up
  d <- co2Table()
  sim <- co2Run(d, maximum = 5, physiology = c(cardiac = 0.1), endobronchial = TRUE)
  expect_true(all(sim$carbonDioxide >= 0))
  expect_gte(gasCarbonDioxide(sim)$PaCO2[1], 40)
  # Where 40 can be had, it is: the ordinary patient, and the tube at a
  # normal cardiac output
  usual <- getGasBody(70); usual$shunt <- 0.1
  expect_equal(sum(gasCO2System(usual, 4, 5, 70)$arterial * gasCO2Start(usual, 5, 70)), 40)
  tube <- gasBodyEndobronchial(getGasBody(70), TRUE, NULL)
  expect_equal(sum(gasCO2System(tube, 4, 5, 70)$arterial * gasCO2Start(tube, 5, 70)), 40)
})

test_that("the lungs start with alveolar gas, summing to the pressure there is", {
  sim <- co2Run(maximum = 5)
  # Oxygen and nitrogen as partial pressures, with the carbon dioxide: the
  # 99% of the dry pressure that room air's oxygen and nitrogen make up
  total <- unname(sim$state$oxygen[1, 2] + sim$state$nitrogen[1, 2]) / 100 * GAS_ALVEOLAR_TORR +
    unname(sim$carbonDioxide[1, 1])
  expect_equal(total, (AIR_FRACTION_O2 + AIR_FRACTION_N2) * GAS_ALVEOLAR_TORR, tolerance = 1e-12)
  # An alveolar oxygen of about 110 mmHg, not the inspired 149
  expect_equal(sim$state$oxygen[1, 2] / 100 * GAS_ALVEOLAR_TORR, 110.2, tolerance = 1e-3)
  # The circuit holds room air; GasMan's mode starts as it did
  expect_equal(sim$state$oxygen[1, 1], 100 * AIR_FRACTION_O2)
  asStated <- co2Run(maximum = 5, volumeConversion = FALSE)
  expect_equal(asStated$state$oxygen[1, 2], 100 * AIR_FRACTION_O2)
})

test_that("an ascent takes the gas's share of the alveolar carbon dioxide, a descent none", {
  low <- getGasBody(70)
  high <- low; high$altitude <- 5000
  stores <- gasCO2Stores(high, 70)
  share <- gasCO2GasCapacity(high) * high$V_alveolar / stores$CL
  fall <- (gasPressureRatio(high) * gasHumidityRatio(high)) /
    (gasPressureRatio(low) * gasHumidityRatio(low))
  expect_equal(gasCO2AcrossPressure(30, low, high, 70), 30 * (1 - share * (1 - fall)))
  expect_lt(gasCO2AcrossPressure(30, low, high, 70), 30)
  expect_gt(gasCO2AcrossPressure(30, low, high, 70), 30 * fall)
  expect_equal(gasCO2AcrossPressure(30, high, low, 70), 30)
  expect_equal(gasCO2AcrossPressure(30, low, low, 70), 30)
  # In a run: the alveolar tension steps down at the ascent
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(altitude = 5000))))
  sim <- co2Run(maximum = 40, physiologyEvents = events)
  at <- which(sim$timeLine == 30)
  expect_length(at, 2)
  expect_lt(sim$carbonDioxide[at[2], 1], sim$carbonDioxide[at[1], 1])
  expect_equal(sim$carbonDioxide[at[2], -1], sim$carbonDioxide[at[1], -1])
})

test_that("there is no end-tidal sample without a breath", {
  apnoea <- rbind(co2Table(flow = 6), data.frame(Drug = "ventilation", Time = 30, Dose = 0))
  sim <- co2Run(apnoea, maximum = 40)
  expect_equal(length(sim$ventilation), length(sim$timeLine))
  cd <- gasCarbonDioxide(sim)
  expect_false(anyNA(cd$PETCO2[cd$Time < 30]))
  expect_true(all(is.na(cd$PETCO2[cd$Time > 30])))
  expect_false(anyNA(cd$PACO2))
  expect_false(anyNA(cd$PaCO2))
  # The delivered ventilation: the set 6 L/min plus a third of the fresh gas
  # (with the 2% the vaporizer adds to it)
  expect_equal(sim$ventilation[2],
               6 + gasWithVapour(6, 2) * gasFreshGasExpansion(sim$body) / 3)
})

# ---- From CodeRabbit's review of PR 1047 ------------------------------------

test_that("after an ascent the alveolar gases still sum to the pressure there is", {
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(altitude = 5000))))
  sim <- co2Run(co2Table(flow = 8), maximum = 40, physiologyEvents = events)
  at <- which(sim$timeLine == 30)
  total <- function(i)
    sum(vapply(sim$state, function(m) m[i, 2], numeric(1))) / 100 * GAS_ALVEOLAR_TORR +
      sim$carbonDioxide[[i, 1]]
  low <- sim$bodySteps$body[[1]]
  high <- sim$bodySteps$body[[2]]
  fall <- (gasPressureRatio(high) * gasHumidityRatio(high)) /
    (gasPressureRatio(low) * gasHumidityRatio(low))
  # The whole alveolar gas falls by the pressure's ratio, carbon dioxide with
  # the rest, although carbon dioxide itself falls by less
  expect_equal(total(at[2]), total(at[1]) * fall, tolerance = 1e-10)
  expect_gt(sim$carbonDioxide[at[2], 1], sim$carbonDioxide[at[1], 1] * fall)
})

test_that("a step at the very end of the plot records the ventilation after it", {
  d <- rbind(co2Table(flow = 6), data.frame(Drug = "ventilation", Time = 30, Dose = 0))
  events <- physiologyEventsFrom(eventTableRows(
    Time = 30, Event = "Physiology", Settings = physiologyEventEncode(c(cardiac = 0.5))))
  sim <- co2Run(d, maximum = 30, physiologyEvents = events)
  n <- length(sim$timeLine)
  expect_equal(sim$timeLine[n], 30)
  expect_equal(sim$ventilation[n], 0)
  expect_gt(sim$ventilation[n - 1], 0)
  expect_true(is.na(gasCarbonDioxide(sim)$PETCO2[n]))
})

test_that("at any physiology step the other alveolar gases give up or take the room carbon dioxide leaves", {
  alveolar <- function(sim, i)
    sum(vapply(sim$state, function(m) m[i, 2], numeric(1))) / 100 * GAS_ALVEOLAR_TORR
  dry <- function(b) gasPressureRatio(b) * gasHumidityRatio(b)
  for (settings in list(c(temperature = 32), c(altitude = 5000, temperature = 32),
                        c(altitude = 3000), c(temperature = 28, cardiac = 0.5))) {
    events <- physiologyEventsFrom(eventTableRows(
      Time = 30, Event = "Physiology", Settings = physiologyEventEncode(settings)))
    sim <- co2Run(co2Table(flow = 8), maximum = 40, physiologyEvents = events)
    at <- which(sim$timeLine == 30)
    before <- dry(sim$bodySteps$body[[1]])
    after <- dry(sim$bodySteps$body[[2]])
    co2 <- unname(sim$carbonDioxide[at, 1])
    # Had carbon dioxide gone as the others go: out in proportion at a fall,
    # unchanged at a rise
    asTheOthers <- co2[1] * min(1, after / before)
    room <- asTheOthers - co2[2]
    if (after < before && room < 0) {
      # The others leave in proportion, and then give up carbon dioxide's
      # room: with it they sum to the proportion of what there was
      expect_equal(alveolar(sim, at[2]) + co2[2], (alveolar(sim, at[1]) + co2[1]) * after / before,
                   tolerance = 1e-10)
    } else if (after >= before) {
      # A rise: the others gain the rise and the room carbon dioxide left,
      # as far as the circuit supplies it
      gained <- alveolar(sim, at[2]) - alveolar(sim, at[1])
      expect_gt(gained, 0)
      expect_lte(gained, (GAS_ALVEOLAR_TORR * (after - before) + room) * (1 + 1e-9))
      expect_equal(gained, GAS_ALVEOLAR_TORR * (after - before) + room, tolerance = 5e-2)
    }
    expect_true(all(vapply(sim$state, function(m) all(m[at[2], ] >= 0), logical(1))))
  }
})
