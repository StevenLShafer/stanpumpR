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
  expect_equal(round(circleAt(with, "sevoflurane", 2, 31), 2), 1.74)
  expect_equal(round(circleAt(none, "sevoflurane", 2, 31), 2), 1.88)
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
  # (2% of the oxygen and the vapour the vaporizer adds to it)
  delivered <- gasWithVapour(0.2, 2) * gasFreshGasExpansion(sim$body) * 0.02 * sim$timeLine
  held <- circleAmount(sim, "sevoflurane")
  closed <- sim$state$oxygen[, 2] > 0
  expect_true(all(held <= delivered * (1 + 1e-8) + 1e-10))
  expect_equal(held[closed], delivered[closed], tolerance = 1e-6)
})

test_that("nothing is vented that was not delivered, at any flow", {
  sim <- circleRun(lowFlow, maximum = 60)
  flow <- ifelse(sim$timeLine < 15, 6, 1) * gasFreshGasExpansion(sim$body)
  setting <- ifelse(sim$timeLine < 30, 2, 4) / 100
  # (the vaporizer adds its vapour to the flowmeters' flow)
  delivered <- c(0, cumsum(utils::head(gasWithVapour(flow, 100 * setting) * setting, -1) *
                             diff(sim$timeLine)))
  vented <- delivered - circleAmount(sim, "sevoflurane")
  expect_gt(min(vented), -1e-6)
  expect_gt(min(diff(vented)), -1e-6)
})

test_that("at a step in altitude the reservoir gains nothing that was not delivered", {
  d <- circleRows(list("oxygen", 0, 1, "L/min"), list("sevoflurane", 0, 2, "%"),
                  list("ventilation", 0, 5, "L/min"), list("sevoflurane", 15, 0, "%"))
  events <- function(first, second) {
    ev <- data.frame(Time = c(0, 20))
    a <- checkPhysiologyEvent(c(altitude = first)); b <- checkPhysiologyEvent(c(altitude = second))
    for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- c(a[[f]], b[[f]])
    ev
  }
  across <- function(first, second) {
    sim <- circleRun(d, maximum = 30, physiologyEvents = events(first, second))
    i <- which(diff(sim$timeLine) == 0 & sim$timeLine[-1] == 20)
    list(before = vapply(sim$reservoir, function(x) x[i], numeric(1)),
         after = vapply(sim$reservoir, function(x) x[i + 1], numeric(1)),
         ratio = gasLungPressureRatio(sim$bodySteps$body[[sim$bodyRow[i + 1]]]) /
           gasLungPressureRatio(sim$bodySteps$body[[sim$bodyRow[i]]]))
  }
  # a descent, the vaporizer off: the reservoir holds what it held (Devin's
  # review of PR 1161)
  down <- across(3000, 0)
  expect_gt(down$ratio, 1.3)
  expect_gt(down$before[["sevoflurane"]], 0.1)
  expect_equal(down$after, down$before, tolerance = 1e-12)
  # an ascent: gas leaves at its composition
  up <- across(0, 3000)
  expect_equal(up$after, up$before * up$ratio, tolerance = 1e-10)
})

# Devin's review of PR 1161: with rebreathing the agent in the reservoir comes
# back, and the washout that dropped it lost agent at the whole alveolar
# ventilation
test_that("the rebreathing washout carries the reservoir", {
  d <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0, Dose = c(1, 2, 6))
  sim <- simulateGases(d, weight = 70, age = 40, maximum = 30)
  w <- gasWashout(sim, d, weight = 70, rebreathing = TRUE)
  expect_equal(ncol(w$rate$sevoflurane), 5)
  # the washout's brain at 5 and 20 minutes after the agent is turned off at
  # 30 is the engine's with the vaporizer off and nothing else changed, the
  # uptake coupling apart (the washout has none)
  n <- length(sim$timeLine)
  brain <- function(after) sum(w$amplitude$sevoflurane[n, 3, ] * exp(-w$rate$sevoflurane[n, ] * after))
  off <- rbind(d, data.frame(Drug = "sevoflurane", Time = 30, Dose = 0))
  forward <- simulateGases(off, weight = 70, age = 40, maximum = 60)
  ref <- function(t) stats::approx(forward$timeLine, forward$state$sevoflurane[, 3], t, ties = "ordered")$y
  expect_equal(brain(5), ref(35), tolerance = 0.02)
  expect_equal(brain(20), ref(50), tolerance = 0.03)
  expect_equal(sum(w$amplitude$sevoflurane[n, 3, ]), sim$state$sevoflurane[n, 3], tolerance = 1e-8)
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

# CodeRabbit on PR 1161: a run with physiology events is washed out segment by
# segment, and each segment took the whole run's reservoir, so its first row
# read the reservoir at time 0
test_that("each physiology segment washes out from its own reservoir", {
  d <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0, Dose = c(1, 2, 6))
  normal <- data.frame(Time = 20)
  for (f in PHYSIOLOGY_EVENT_FIELDS) normal[[f]] <- physiologyEventNormal()[[f]]
  plain <- simulateGases(d, weight = 70, age = 40, maximum = 40)
  stepped <- simulateGases(d, weight = 70, age = 40, maximum = 40, physiologyEvents = normal)
  expect_false(is.null(stepped$bodyRow))
  time <- function(sim) gasRecoveryTime(gasWashout(sim, d, weight = 70, rebreathing = TRUE),
                                        "sevoflurane", 0.5)
  # the two time lines differ after the event (the steps start small again)
  late <- which(stepped$timeLine > 20)
  ref <- stats::approx(plain$timeLine, time(plain), stepped$timeLine[late])$y
  expect_equal(time(stepped)[late], ref, tolerance = 1e-3)
})

# Steven L. Shafer, 2026-12-01, of the circuit volume: "can we document how
# much accuracy we lose? I think it is trivial, but it would be worth saying
# that in the documentation".  The reservoir as 2, 8 and 32 volumes in series
# (gasCircleSeries(), helpers.R; 32 is close to a pipe) against the one
# well-mixed volume the engine carries.  The help page quotes these figures.
test_that("one well-mixed reservoir loses little against volumes in series", {
  d <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0, Dose = c(1, 2, 6))
  engine <- simulateGases(d, weight = 70, age = 40, maximum = 60)
  one <- gasCircleSeries(1, 1)
  # the reference with one volume is the engine (its uptake coupling apart)
  at <- c(2, 10, 30, 60)
  expect_equal(stats::approx(one$time, one$endTidal, at)$y,
               stats::approx(engine$timeLine, engine$state$sevoflurane[, 2], at, ties = "ordered")$y,
               tolerance = 5e-3)
  worst <- c(inspired = 0, endTidal = 0, brain = 0, late = 0)
  for (flow in c(0.5, 1, 2)) {
    one <- gasCircleSeries(1, flow)
    for (n in c(2, 8, 32)) {
      k <- gasCircleSeries(n, flow)
      late <- one$time >= 10
      worst <- pmax(worst, c(max(abs(k$inspired - one$inspired)), max(abs(k$endTidal - one$endTidal)),
                             max(abs(k$brain - one$brain)),
                             max(abs(k$endTidal - one$endTidal)[late])))
    }
  }
  # per cent of an atmosphere, of a 2 per cent setting
  expect_lt(worst[["inspired"]], 0.15)
  expect_lt(worst[["endTidal"]], 0.06)
  expect_lt(worst[["brain"]], 0.015)
  expect_lt(worst[["late"]], 0.003)
})

test_that("the reservoir's gases sum to the pressure available while nitrous oxide washes out (Gemini round 4, A-01)", {
  dt <- data.frame(Drug = c("oxygen", "nitrousOxide", "ventilation", "oxygen", "nitrousOxide"),
                   Time = c(0, 0, 0, 30, 30), Dose = c(2, 4, 4.5, 8, 0), Units = "L/min")
  s <- simulateGases(dt, weight = 70, age = 40, maximum = 60, height = 170, sex = "male")
  total <- Reduce(`+`, s$reservoir) / gasLungPressureRatio(s$body)
  after <- s$timeLine > 30
  # the gas pushed out of the alveoli passed the reservoir by, and its
  # carbon dioxide was still taken from what left: 100.42% until 2026-12-02.
  # What is left is the alveolar gas's own excess, the coupling's step error.
  expect_lt(max(total[after]), 100.2)
  expect_equal(tail(total, 1), 100, tolerance = 1e-4)
})
