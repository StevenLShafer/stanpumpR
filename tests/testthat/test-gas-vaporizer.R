# The physical vaporizer, the limit of fresh gas compensation and the
# rebreathed share (Steven L. Shafer, 2026-12-02: "Do both: the FGC limit and
# the physical vaporizer", and "Add the rebreathed fraction line"), the first
# two from ChatGPT's audit of the APSF low-flow simulator.

gasRows <- function(drug, dose, units = NULL) {
  d <- data.frame(Drug = drug, Time = 0, Dose = dose, stringsAsFactors = FALSE)
  if (!is.null(units)) d$Units <- units
  d
}

test_that("the vaporizer adds its vapour to the carrier the flowmeters meter", {
  rows <- gasSplitSettings(gasRows(c("oxygen", "air", "sevoflurane", "ventilation"), c(1, 1, 2, 4.5)))
  old <- gasSettingsAt(rows, 0)
  new <- gasSettingsAt(rows, 0, vapourAdds = TRUE)
  # the fresh gas is the flowmeters' total over the carrier's share
  expect_equal(old$Q, 2)
  expect_equal(new$Q, 2 / 0.98)
  expect_equal(new$flowmeters, 2)
  expect_equal(old$flowmeters, 2)
  # its composition is the same either way, and sums to an atmosphere less
  # air's argon
  expect_equal(new$Ffgf, old$Ffgf)
  expect_equal(new$Ffgf[["sevoflurane"]], 2)
  # the vapour delivered is the fresh gas times the setting: more than flow
  # times setting by the carrier's share
  expect_equal(new$Q * new$Ffgf[["sevoflurane"]] / 100, 2 * 0.02 / 0.98)
  # the carrier's gases arrive whole
  expect_equal(new$Q * new$Ffgf[["oxygen"]] / 100, 1 + AIR_FRACTION_O2)
  # in the lungs' litres, and with the fresh gas joining the breath
  lungs <- gasSettingsAt(rows, 0, expansion = 1.1277, inspiratory = 1 / 3, vapourAdds = TRUE)
  expect_equal(lungs$Q, 1.1277 * 2 / 0.98)
  expect_equal(lungs$flowmeters, 1.1277 * 2)
  expect_equal(lungs$MV, 4.5 + lungs$Q / 3)
  # no vapour, no change
  plain <- gasSplitSettings(gasRows(c("oxygen", "ventilation"), c(2, 4.5)))
  expect_equal(gasSettingsAt(plain, 0, vapourAdds = TRUE)$Q, 2)
  # at altitude a variable-bypass vaporizer keeps its partial pressure, a
  # larger share of the gas
  high <- gasSettingsAt(rows, 0, ratio = 0.5, vapourAdds = TRUE)
  expect_equal(high$Q, 2 / 0.96)
  # vaporizers that leave the carrier no share have no fresh gas to give
  all <- gasSplitSettings(gasRows(c("oxygen", "desflurane", "sevoflurane", "isoflurane", "ventilation"),
                                  c(2, 60, 20, 20, 4.5)))
  expect_error(gasSettingsAt(all, 0, vapourAdds = TRUE), "cannot be all vapour")
  expect_equal(gasSettingsAt(all, 0)$Q, 2)
})

test_that("the engine's bodies add the vapour, and GasMan's mode does not", {
  expect_true(gasVapourAdds(getGasBody(70)))
  asStated <- getGasBody(70); asStated$volumesAsStated <- TRUE
  expect_false(gasVapourAdds(asStated))
  expect_false(gasVapourAdds(NULL))
  d <- gasRows(c("oxygen", "desflurane", "ventilation"), c(1, 12, 4.5))
  # a higher fresh gas flow with the vapour: the ventilation delivered shows it
  with <- simulateGases(d, 70, 40, maximum = 5)
  expect_equal(max(with$ventilation), 4.5 + gasFreshGasExpansion(with$body) * (1 / 0.88) / 3)
  # GasMan's mode: the flowmeters' total, as before
  gasman <- simulateGases(d, 70, 40, maximum = 5, volumeConversion = FALSE)
  expect_equal(max(gasman$ventilation), 4.5)
  # more agent reaches a patient at low flow than flow times setting brought
  low <- gasRows(c("oxygen", "desflurane", "ventilation"), c(0.5, 12, 4.5))
  expect_gt(utils::tail(simulateGases(low, 70, 40, maximum = 20)$state$desflurane[, 2], 1),
            utils::tail(with_mocked_bindings(simulateGases(low, 70, 40, maximum = 20),
                                             gasVapourAdds = function(body) FALSE)$state$desflurane[, 2], 1))
})

test_that("the Visualizer counts the vapour delivered on the whole fresh gas", {
  d <- gasRows(c("oxygen", "sevoflurane", "ventilation"), c(2, 2, 4.5))
  sim <- simulateGases(d, 70, 40, maximum = 60)
  run <- viewerGasRun(gasDrugEntries(sim, d, maximum = 60, age = 40)$sevoflurane, 0, 60)
  n <- length(run$t)
  # 2 L/min at the flowmeters with 2% set: 2 / 0.98 L/min, 40.8 mL a minute
  expect_equal(run$delivered[n] / 60, 1000 * 2 * 0.02 / 0.98, tolerance = 1e-6)
  # the flow shown is the flowmeters'
  expect_equal(unique(run$freshFlow), 2)
  # and the rate it sends the viewer for the fresh-gas arrow and the
  # greenhouse label is the slope of the delivered total, not flow x setting
  expect_equal(unique(run$deliveryRate), 1000 * 2 * 0.02 / 0.98)
  expect_equal(diff(run$delivered) / diff(run$t / 60),
               rep(1000 * 2 * 0.02 / 0.98, n - 1), tolerance = 1e-9)
})

test_that("fresh gas compensation cannot deliver less than the fresh gas entering during inspiration", {
  fgc <- function(flow) gasSplitSettings(gasRows(c("oxygen", "ventilation"), c(flow, 4.5),
                                                 c("L/min", GAS_VENTILATION_FGC_UNITS)))
  # within the ventilator's reach: the ventilation set
  expect_equal(gasSettingsAt(fgc(6), 0, expansion = 1.1277, inspiratory = 1 / 3)$MV, 4.5)
  # past it: the fresh gas that arrives during inspiration
  expect_equal(gasSettingsAt(fgc(15), 0, expansion = 1.1277, inspiratory = 1 / 3)$MV, 15 * 1.1277 / 3)
  # the two meet where that share is the setting
  expect_equal(gasSettingsAt(fgc(4.5 * 3 / 1.1277), 0, expansion = 1.1277, inspiratory = 1 / 3)$MV, 4.5)
  # without compensation the fresh gas adds, as before
  plain <- gasSplitSettings(gasRows(c("oxygen", "ventilation"), c(15, 4.5), "L/min"))
  expect_equal(gasSettingsAt(plain, 0, expansion = 1.1277, inspiratory = 1 / 3)$MV, 4.5 + 15 * 1.1277 / 3)
  # nothing while the ventilator is off
  off <- gasSplitSettings(gasRows(c("oxygen", "ventilation"), c(15, 0), c("L/min", GAS_VENTILATION_FGC_UNITS)))
  expect_equal(gasSettingsAt(off, 0, expansion = 1.1277, inspiratory = 1 / 3)$MV, 0)
  # in the engine: 15 L/min of oxygen at 4.5 L/min (FGC), I:E 1:2
  d <- gasRows(c("oxygen", "ventilation"), c(15, 4.5), c("L/min", GAS_VENTILATION_FGC_UNITS))
  sim <- simulateGases(d, 70, 40, maximum = 5)
  expect_equal(unique(round(sim$ventilation, 6)), round(15 * gasFreshGasExpansion(sim$body) / 3, 6))
  d$Dose[1] <- 6
  expect_equal(unique(simulateGases(d, 70, 40, maximum = 5)$ventilation), 4.5)
})

test_that("the engine reports the share of the inspired gas that was already exhaled", {
  share <- function(flow, ...) {
    sim <- simulateGases(gasRows(c("oxygen", "sevoflurane", "ventilation"), c(flow, 2, 4.5)), 70, 40,
                         maximum = 30, ...)
    expect_length(sim$rebreathed, length(sim$timeLine))
    sim$rebreathed
  }
  low <- share(0.5); mid <- share(2); high <- share(10)
  expect_true(all(low >= 0 & low <= 1))
  # most of the breath at low flow, none once the fresh gas covers it
  expect_gt(min(low), 0.8)
  expect_true(all(mid < low))
  expect_equal(max(high), 0)
  # with the fresh gas, the whole breath: the rebreathed share is what the
  # fresh gas does not fill
  sim <- simulateGases(gasRows(c("oxygen", "ventilation"), c(2, 4.5)), 70, 40, maximum = 30)
  n <- length(sim$timeLine)
  Q <- 2 * gasFreshGasExpansion(sim$body)
  expect_equal(sim$rebreathed[n], 1 - Q / (sim$ventilation[n] + gasOxygenUptake(sim$body) *
                                             (1 - gasRespiratoryQuotient(sim$body))), tolerance = 0.02)
  # GasMan's semi-closed circuit has no such share
  expect_true(all(is.na(simulateGases(gasRows(c("oxygen", "ventilation"), c(2, 4.5)), 70, 40,
                                      maximum = 5, circuit = "semi-closed")$rebreathed)))
})

test_that("the Ventilation panel draws the rebreathed part and its hover says the share", {
  d <- rbind(gasRows(c("oxygen", "sevoflurane", "ventilation"), c(1, 2, 4.5)),
             data.frame(Drug = "oxygen", Time = 15, Dose = 8, stringsAsFactors = FALSE))
  sim <- simulateGases(d, 70, 40, maximum = 30)
  e <- gasDrugEntries(sim, d, maximum = 30, age = 40, bloodGases = "carbonDioxide")
  v <- e[[GAS_BLOOD_GAS_SERIES[["ventilation"]]]]
  line <- v$results[v$results$Site == VENTILATION_SITES[["rebreathed"]], ]
  expect_gt(nrow(line), 0)
  delivered <- v$ventilation$delivered
  # litres a minute, below the ventilation delivered, none after the flow rises
  expect_true(all(line$Y <= stats::approx(v$ventilation$Time, delivered, line$Time, ties = "ordered")$y + 1e-9))
  expect_gt(line$Y[which.min(abs(line$Time - 10))], 3)
  expect_equal(line$Y[which.min(abs(line$Time - 25))], 0)
  expect_match(bloodGasHover(GAS_BLOOD_GAS_SERIES[["ventilation"]], e, 10),
               "rebreathed [0-9.]+ L/min \\([0-9]+% of the inspired gas\\)")
  expect_match(bloodGasHover(GAS_BLOOD_GAS_SERIES[["ventilation"]], e, 25), "rebreathed 0 L/min \\(0%")
  # drawn, with a line type and a legend entry of its own
  p <- simulationPlot(drugs = e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                      eventDefaults = NULL, xBreaks = 0:6 * 5, xLabels = 0:6 * 5, xMaximum = 30,
                      plasmaLinetype = "blank", effectsiteLinetype = "solid")
  built <- ggplot2::ggplot_build(p$plotObject)
  sites <- unique(unlist(lapply(built$plot$layers, function(l)
    if (is.data.frame(l$data) && "Site" %in% names(l$data)) as.character(l$data$Site))))
  expect_true(VENTILATION_SITES[["rebreathed"]] %in% sites)
})

test_that("the dose-table rules count the oxygen the flowmeters meter as all arriving", {
  mk <- function(drug, dose, units)
    data.frame(Drug = c(drug, ""), Time = c(rep("0", length(drug)), ""), Dose = c(dose, ""),
               Units = c(units, ""))
  # 0.27 L/min of oxygen behind 10% desflurane is 0.27 L/min of oxygen, more
  # than the 0.26 consumed, so no air is added (it was 0.243 with the vapour
  # displacing it)
  enough <- mk(c("oxygen", "desflurane", "ventilation"), c("0.27", "10", "4.5"), c("L/min", "%", "L/min"))
  expect_false("air" %in% ensureGasAir(enough)$Drug)
  short <- mk(c("oxygen", "desflurane", "ventilation"), c("0.25", "10", "4.5"), c("L/min", "%", "L/min"))
  expect_true("air" %in% ensureGasAir(short)$Drug)
})

# ---- Devin's review of PR 1171 ----------------------------------------------
test_that("settings that are all vapour are reported before the engine refuses them", {
  all <- gasRows(c("oxygen", "sevoflurane", "isoflurane", "ventilation"), c(2, 60, 40, 4.5))
  expect_error(simulateGases(all, 70, 40, maximum = 10), "cannot be all vapour")
  # (the check said nothing, and the app dropped the gas curves with no reason)
  expect_match(gasVaporiserProblems(all), "cannot be all vapour")
  # GasMan's reading has the vapour displace the carrier, so all vapour stands
  expect_length(gasVaporiserProblems(all, vapourAdds = FALSE), 0)
  # with no carrier flowing nothing leaves the vaporizer, and nothing is refused
  none <- gasRows(c("oxygen", "sevoflurane", "isoflurane", "ventilation"), c(0, 60, 40, 4.5))
  expect_length(gasVaporiserProblems(none), 0)
  expect_false(is.null(simulateGases(none, 70, 40, maximum = 10)))
  # the carrier started later: reported at the time it starts
  later <- rbind(none, none[1, ]); later$Time[nrow(later)] <- 5; later$Dose[nrow(later)] <- 2
  expect_match(gasVaporiserProblems(later), "^At 5 min")
  # at altitude the desflurane vaporizer's 100% is all of the ambient gas
  des <- gasRows(c("oxygen", "desflurane", "ventilation"), c(2, 100, 4.5))
  expect_match(gasVaporiserProblems(des, altitude = 3000), "cannot be all vapour")
  expect_error(simulateGases(des, 70, 40, maximum = 10, altitude = 3000), "cannot be all vapour")
})

test_that("without a reservoir the rebreathed share is of the whole breath", {
  d <- gasRows(c("oxygen", "ventilation"), c(2, 4.5))
  with <- simulateGases(d, 70, 40, maximum = 30)
  none <- simulateGases(d, 70, 40, maximum = 30, circleVolume = 0)
  # the same breath, with the reservoir or without (the dead space's gas was
  # left out of the breath without one: 48 per cent for 57)
  expect_equal(utils::tail(none$rebreathed, 1), utils::tail(with$rebreathed, 1), tolerance = 1e-3)
  bl <- gasCircuitBlend(2.26, 0.7 * 5.25, 5.25, parts = TRUE)
  expect_equal(1 - gasInspiredFresh(bl, 2.26), 1 - 2.26 / 5.25, tolerance = 1e-12)
  expect_lt(1 - bl$fresh, 1 - gasInspiredFresh(bl, 2.26))
  # nothing rebreathed at a flow that covers the breath, and none inspired in apnoea
  expect_equal(gasInspiredFresh(gasCircuitBlend(6, 3.5, 5, parts = TRUE), 6), 1)
  expect_equal(gasInspiredFresh(gasCircuitBlend(0, 0, 0, parts = TRUE), 0), 1)
})

# ---- CodeRabbit's review of PR 1171 -----------------------------------------
test_that("a washout with rebreathing runs at the flow without the vaporizer turned off", {
  d <- gasRows(c("oxygen", "desflurane", "ventilation"), c(2, 18, 4.5))
  sim <- simulateGases(d, 70, 40, maximum = 30)
  w <- gasWashout(sim, d, weight = 70, rebreathing = TRUE)
  # the same washout with the oxygen alone left flowing: the vaporizer's
  # vapour, 22% of the fresh gas at 18%, went on being counted in the flow
  plain <- with_mocked_bindings(gasWashout(sim, d, weight = 70, rebreathing = TRUE),
                                gasVapourAdds = function(body) FALSE)
  expect_equal(w$rate$desflurane, plain$rate$desflurane, tolerance = 1e-12)
})

# ---- Codex's round-4 audit (2026-12-02) -------------------------------------
test_that("F-03: at a shunt of 0 the Visualizer is sent the oxygen the plot draws", {
  d <- gasRows(c("oxygen", "sevoflurane", "ventilation"), c(2, 2, 4.5))
  sim <- simulateGases(d, 70, 40, maximum = 20, height = 170, sex = "male", shunt = 0)
  e <- gasDrugEntries(sim, d, maximum = 20, age = 40)
  run <- viewerGasRun(e$sevoflurane, 0, 20)
  for (k in c("paO2", "alveolarO2", "saturation")) expect_length(run[[k]], length(run$t))
  # arterial is alveolar with no shunt, and it is the plot's own arterial oxygen
  expect_equal(run$paO2, run$alveolarO2, tolerance = 1e-6)
  ao <- gasArterialOxygen(sim)
  expect_equal(utils::tail(run$saturation, 1), utils::tail(ao$SaO2, 1), tolerance = 1e-6)
})

test_that("C-01: nitrous oxide's oxygen does not depend on the order of the rows", {
  rows <- function(order) {
    d <- data.frame(Drug = c("nitrousOxide", "nitrousOxide", "ventilation"), Time = c("10", "0", "0"),
                    Dose = c("1", "4", "4.5"), Units = "L/min", stringsAsFactors = FALSE)[order, ]
    rownames(d) <- NULL
    applyGasTableRules(d, 70)
  }
  key <- function(d) { d <- d[order(d$Drug, as.numeric(d$Time)), ]; paste(d$Drug, d$Time, d$Dose) }
  a <- rows(c(1, 2, 3)); b <- rows(c(2, 1, 3)); c3 <- rows(c(3, 1, 2))
  expect_identical(key(a), key(b))
  expect_identical(key(a), key(c3))
  # the oxygen for the flow in force at the start, from the start
  o2 <- a[a$Drug == "oxygen", ]
  expect_equal(o2$Time, "0")
  expect_equal(as.numeric(o2$Dose), 1.1)
  expect_false("air" %in% a$Drug)
})

test_that("nitrous oxide's oxygen follows the setting in force at a time, not one a later row replaced (Devin, PR 1174)", {
  row <- function(drug, time, dose) data.frame(Drug = drug, Time = time, Dose = dose,
                                               Units = "L/min", stringsAsFactors = FALSE)
  # 0.1 L/min at 0 is replaced by 0 at the same time: the first flow is 4 at 5.
  off <- ensureGasOxygen(rbind(row("nitrousOxide", "5", "4"),
                               row("nitrousOxide", "0", "0.1"),
                               row("nitrousOxide", "0", "0")))
  o2 <- off[off$Drug == "oxygen", ]
  expect_equal(o2$Time, "5")
  expect_equal(as.numeric(o2$Dose), gasFlowRound(0.21 / 0.79 * 4))
  # Replaced by another flow at the same time: that flow is the first.
  on <- ensureGasOxygen(rbind(row("nitrousOxide", "0", "0.1"),
                              row("nitrousOxide", "0", "2")))
  expect_equal(as.numeric(on$Dose[on$Drug == "oxygen"]), gasFlowRound(0.21 / 0.79 * 2))
})

test_that("nitrous oxide's oxygen counts the air flowing when it starts (Devin, PR 1174)", {
  row <- function(drug, time, dose) data.frame(Drug = drug, Time = time, Dose = dose,
                                               Units = "L/min", stringsAsFactors = FALSE)
  f <- gasStartOxygenFraction(3000)
  want <- function(air) gasFlowRound((f * (4 + air) - AIR_FRACTION_O2 * air) / (1 - f))
  oxygen <- function(DT) {
    out <- ensureGasOxygen(DT, altitude = 3000)
    as.numeric(out$Dose[out$Drug == "oxygen"])
  }
  # Air falls from 6 to 1 L/min as the nitrous oxide starts at 5.
  expect_equal(oxygen(rbind(row("air", "5", "1"), row("air", "0", "6"),
                            row("nitrousOxide", "5", "4"))), want(1))
  expect_false(isTRUE(all.equal(want(1), want(6))))
  # Air that starts only after the nitrous oxide is not counted.
  expect_equal(oxygen(rbind(row("air", "10", "6"), row("nitrousOxide", "5", "4"))), want(0))
})
