# The circle's reservoir of exhaled gas (gasCircleRows(), R/advanceClosedFormGas.R).
# Steven L. Shafer, 2026-12-01: "during exhalation the fresh gas pushes
# backwards towards the ventilator.  Gas in the ventilator is therefore pushed
# out of the ventilator (and into the scavenging system).  The net effect is
# that fresh gas isn't exactly 'mixed'.  Rather, the design is that the fresh
# gas is preferentially administered to the patient."  So the fresh gas goes
# to the patient first, as in the ideal circuit, and the circle's volume holds
# the exhaled gas waiting to be rebreathed.

circleRows <- function(...) {
  x <- list(...)
  do.call(rbind, lapply(x, function(r)
    data.frame(Drug = r[[1]], Time = r[[2]], Dose = r[[3]], Units = r[[4]], stringsAsFactors = FALSE)))
}
circleRun <- function(d, ...) simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", ...)
circleAt <- function(sim, gas, column, t)
  stats::approx(sim$timeLine, sim$state[[gas]][, column], t, ties = "ordered")$y
# The amount of a gas in the patient and the circuit, L
circleAmount <- function(sim, g) {
  props <- gasPropertiesOf(sim$body)
  ltg <- gasPartitionTissueGas(props[props$gas == g, ])
  st <- sim$state[[g]]
  held <- sim$body$V_alveolar * st[, 2] + sim$body$V_brain * ltg[["brain"]] * st[, 3] +
    sim$body$V_muscle * ltg[["muscle"]] * st[, 4] + sim$body$V_fat * ltg[["fat"]] * st[, 5]
  if (!is.null(sim$reservoir)) held <- held + gasCircleVolume(sim$body) * sim$reservoir[[g]]
  held / 100
}
lowFlow <- circleRows(list("oxygen", 0, 6, "L/min"), list("sevoflurane", 0, 2, "%"),
                      list("ventilation", 0, 6, "L/min"), list("oxygen", 15, 1, "L/min"),
                      list("sevoflurane", 30, 4, "%"))

test_that("the app's circuit has the reservoir, and GasMan's mode has none", {
  d <- circleRows(list("oxygen", 0, 2, "L/min"), list("ventilation", 0, 5, "L/min"))
  expect_equal(gasCircleVolume(circleRun(d, maximum = 5)$body), GAS_CIRCLE_VOLUME)
  expect_equal(GAS_CIRCLE_VOLUME, 4)
  expect_null(circleRun(d, maximum = 5, circleVolume = 0)$reservoir)
  expect_equal(gasCircleVolume(simulateGases(d, maximum = 5, volumeConversion = FALSE)$body), 0)
  expect_equal(gasCircleVolume(simulateGases(d, maximum = 5, circuit = "semi-closed")$body), 0)
  expect_error(simulateGases(d, maximum = 5, circuit = "semi-closed", circleVolume = 4), "ideal circuit")
  expect_error(circleRun(d, maximum = 5, circleVolume = -1), "between 0 and")
  expect_error(circleRun(d, maximum = 5, circleVolume = 50), "between 0 and")
  # a body handed to the engine has none, as before
  expect_null(advanceClosedFormGas(d[, 1:3], weight = 70, maximum = 5)$reservoir)
  # every body of a run with physiology events carries it
  steps <- circleRun(d, maximum = 20, physiologyEvents = data.frame(Time = 10, temperature = 34, altitude = 0))
  expect_true(all(vapply(steps$bodySteps$body, gasCircleVolume, numeric(1)) == GAS_CIRCLE_VOLUME))
})

test_that("as the volume goes to nothing the circuit is the ideal circuit", {
  none <- circleRun(lowFlow, maximum = 60, circleVolume = 0)
  tiny <- circleRun(lowFlow, maximum = 60, circleVolume = 1e-4)
  for (g in c("sevoflurane", "oxygen", "nitrogen"))
    for (column in 1:2)
      expect_equal(circleAt(tiny, g, column, none$timeLine[-1]), none$state[[g]][-1, column],
                   tolerance = 1e-4, info = paste(g, column))
})

test_that("with no rebreathing the reservoir changes nothing the patient breathes", {
  # 12 L/min of fresh gas for 6 L/min set: all fresh gas, at any volume
  d <- circleRows(list("oxygen", 0, 12, "L/min"), list("sevoflurane", 0, 2, "%"),
                  list("ventilation", 0, 6, "L/min"))
  with <- circleRun(d, maximum = 30)
  none <- circleRun(d, maximum = 30, circleVolume = 0)
  expect_equal(with$state$sevoflurane, none$state$sevoflurane, tolerance = 1e-10)
  expect_equal(with$state$oxygen, none$state$oxygen, tolerance = 1e-10)
  # and it is flushed towards the exhaled gas all the same
  expect_gt(utils::tail(with$reservoir$sevoflurane, 1), 1.5)
  expect_lt(utils::tail(with$reservoir$nitrogen, 1), 2)
})

test_that("the fresh gas reaches the patient at once and the rebreathed gas lags", {
  with <- circleRun(lowFlow, maximum = 60)
  none <- circleRun(lowFlow, maximum = 60, circleVolume = 0)
  # the vaporizer goes from 2 to 4 per cent at 30 minutes, at 1 L/min: the
  # inspired gas steps at once in both, by the fresh gas's share of it (a
  # little less with the reservoir, where the dead space's gas is mixed into
  # the exhaled gas and not returned as it was)
  step <- function(sim) circleAt(sim, "sevoflurane", 1, 30.02) - circleAt(sim, "sevoflurane", 1, 29.98)
  expect_gt(step(with), 0.3)
  expect_lt(step(with), step(none))
  # then the ideal circuit's inspired gas runs ahead, the reservoir still
  # holding the gas exhaled before the change
  expect_gt(circleAt(none, "sevoflurane", 1, 32) - circleAt(with, "sevoflurane", 1, 32), 0.2)
  expect_gt(circleAt(none, "sevoflurane", 2, 32) - circleAt(with, "sevoflurane", 2, 32), 0.1)
  # and the two come together again
  expect_lt(abs(circleAt(none, "sevoflurane", 2, 60) - circleAt(with, "sevoflurane", 2, 60)), 0.05)
  # (the numbers the help page quotes)
  expect_equal(round(circleAt(with, "sevoflurane", 2, 31), 2), 1.72)
  expect_equal(round(circleAt(none, "sevoflurane", 2, 31), 2), 1.86)
})

test_that("the gases still fill the pressure there is, and the reservoir too", {
  for (altitude in c(0, 3000)) {
    sim <- circleRun(lowFlow, maximum = 60, altitude = altitude)
    lungs <- gasLungPressureRatio(sim$body)
    alveolar <- rowSums(vapply(sim$state, function(m) m[, 2], numeric(length(sim$timeLine)))) *
      GAS_ALVEOLAR_TORR / 100 + sim$carbonDioxide[, 1]
    # within the coupling's step error, as without the reservoir
    # (after the first minute, in which the starting room air settles)
    expect_lt(max(abs(alveolar[sim$timeLine >= 1] - GAS_ALVEOLAR_TORR * lungs)), 3)
    # the reservoir's gases, less the carbon dioxide the absorber took, sum
    # to the lungs' dry gas (99 per cent of it while air's argon is there)
    held <- Reduce(`+`, sim$reservoir) / (100 * lungs)
    expect_gt(min(held), 0.985)
    expect_lt(max(held), 1.005)
  }
})

test_that("a closed circle conserves every gas, the reservoir's included", {
  # no fresh gas at all: the patient and the circuit are one closed system
  d <- circleRows(list("oxygen", 0, 0, "L/min"), list("sevoflurane", 0, 2, "%"),
                  list("ventilation", 0, 4.6, "L/min"))
  sim <- circleRun(d, maximum = 30)
  breathing <- sim$state$oxygen[, 2] > 0
  n2 <- circleAmount(sim, "nitrogen")
  expect_equal(n2[breathing], rep(n2[1], sum(breathing)), tolerance = 1e-8)
  expect_equal(max(abs(circleAmount(sim, "sevoflurane"))), 0)
  # oxygen below the consumption carrying sevoflurane: everything delivered is
  # in the patient or the circuit while the circuit is closed
  d <- circleRows(list("oxygen", 0, 0.2, "L/min"), list("sevoflurane", 0, 2, "%"),
                  list("ventilation", 0, 4.6, "L/min"))
  sim <- circleRun(d, maximum = 60)
  delivered <- 0.2 * gasFreshGasExpansion(sim$body) * 0.02 * sim$timeLine
  held <- circleAmount(sim, "sevoflurane")
  closed <- sim$state$oxygen[, 2] > 0
  expect_true(all(held <= delivered * (1 + 1e-8) + 1e-10))
  expect_equal(held[closed], delivered[closed], tolerance = 1e-6)
})

test_that("nothing is vented that was not delivered, at any flow", {
  sim <- circleRun(lowFlow, maximum = 60)
  flow <- ifelse(sim$timeLine < 15, 6, 1) * gasFreshGasExpansion(sim$body)
  setting <- ifelse(sim$timeLine < 30, 2, 4) / 100
  delivered <- c(0, cumsum(utils::head(flow * setting, -1) * diff(sim$timeLine)))
  vented <- delivered - circleAmount(sim, "sevoflurane")
  expect_gt(min(vented), -1e-6)
  expect_gt(min(diff(vented)), -1e-6)
})

test_that("at a step in altitude the reservoir keeps its composition", {
  d <- circleRows(list("oxygen", 0, 1, "L/min"), list("air", 0, 1, "L/min"),
                  list("ventilation", 0, 5, "L/min"))
  events <- function(altitude) {
    ev <- data.frame(Time = c(0, 20))
    high <- checkPhysiologyEvent(c(altitude = altitude))
    for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- c(physiologyEventNormal()[[f]], high[[f]])
    ev
  }
  sim <- circleRun(d, maximum = 30, physiologyEvents = events(3000))
  i <- which(diff(sim$timeLine) == 0 & sim$timeLine[-1] == 20)
  expect_length(i, 1)
  before <- vapply(sim$reservoir, function(x) x[i], numeric(1))
  after <- vapply(sim$reservoir, function(x) x[i + 1], numeric(1))
  expect_equal(after / sum(after), before / sum(before), tolerance = 1e-10)
  ratio <- gasLungPressureRatio(sim$bodySteps$body[[sim$bodyRow[i + 1]]]) /
    gasLungPressureRatio(sim$bodySteps$body[[sim$bodyRow[i]]])
  expect_equal(sum(after) / sum(before), ratio, tolerance = 1e-10)
})

test_that("the Visualizer counts the agent the circuit holds", {
  sim <- circleRun(lowFlow, maximum = 60)
  run <- viewerGasRun(gasDrugEntries(sim, lowFlow, getDrugDefaultsGlobal(), maximum = 60,
                                     age = 35)$sevoflurane, 0, 60)
  expect_length(run$reservoirHeld, length(run$t))
  expect_true(all(run$reservoirHeld >= 0))
  expect_equal(utils::tail(run$reservoirHeld, 1),
               GAS_CIRCLE_VOLUME * utils::tail(sim$reservoir$sevoflurane, 1), tolerance = 1e-6)
  held <- run$amountScale * (Reduce(`+`, lapply(names(run$capacity), function(k)
    run$capacity[[k]] * run$p[[k]])) + run$reservoirHeld)
  expect_gt(min(run$delivered - held), -1e-6)
  expect_gt(min(diff(run$delivered - held)), -0.05)
  # without the reservoir the run sends none
  none <- circleRun(lowFlow, maximum = 60, circleVolume = 0)
  expect_null(viewerGasRun(gasDrugEntries(none, lowFlow, getDrugDefaultsGlobal(), maximum = 60,
                                          age = 35)$sevoflurane, 0, 60)$reservoirHeld)
})
