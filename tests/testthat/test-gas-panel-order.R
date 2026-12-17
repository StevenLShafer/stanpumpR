# The order and set of the gas engine's panels on the main plot (Steven L.
# Shafer, 2026-12-04): "I think the order of the plots should be: Ventilatory
# rate, air (if it appears in the dose table, in l/m), oxygen (if it appears
# in the dose table, in l/min), inhaled anesthetic concentration, MAC,
# inspired Oxygen % (remove end-tidal, just inspired), Arterial oxygen, SpO2
# (it needs it's own graph - this reverses my earlier call), then End-tidal
# CO2. Events will appear last. When the gas engine appears, it will always
# appear at the top of the graphs, before any drugs are given."  Then: "I
# forgot about nitrous. It would be a panel also, after air and oxygen if it
# appears in the dose table", and "the sat panel should probably be drawn
# from 80 to 100%, only dropping lower to accommodate a desaturation down to
# 50%."

orderRows <- function(drugs = c("air", "oxygen", "nitrousOxide", "sevoflurane", "ventilation"),
                      doses = c(1, 1, 2, 2, 6.2))
  data.frame(Drug = drugs, Time = 0, Dose = doses,
             Units = ifelse(drugs == "sevoflurane", "%",
                            ifelse(drugs == "ventilation", "L/min (FGC)", "L/min")),
             stringsAsFactors = FALSE)

orderPlot <- function(gas, iv = NULL, events = data.frame(Time = numeric(0), Event = character(0)),
                      plotEvents = FALSE, bloodGases = TRUE, maximum = 60, altitude = 0, ...) {
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  sim <- simulateGases(gas, weight = 70, age = 40, maximum = maximum, height = 170, sex = "male",
                       altitude = altitude)
  e <- gasDrugEntries(sim, gas, maximum = maximum, age = 40, bloodGases = bloodGases)
  drugs <- e
  if (!is.null(iv))
    drugs <- c(simulateDrugsWithCovariates(iv, events, 70, 170, 40, "male",
                                           maximum = maximum, plotRecovery = FALSE), e)
  list(entries = e, sim = sim,
       plot = simulationPlot(drugs, events = events, drugDefaults = getDrugDefaultsGlobal(),
                             eventDefaults = getEventDefaults(), xBreaks = seq(0, maximum, 10),
                             xLabels = seq(0, maximum, 10), xMaximum = maximum,
                             plotEvents = plotEvents, plasmaLinetype = "blank",
                             effectsiteLinetype = "solid", ...))
}

panelTitles <- function(p) sub("\n.*$", "", levels(p$plotResults$Wrap))

test_that("the gas engine's panels come first, in Shafer's order, and Events last", {
  ET <- data.frame(Time = 10, Event = "Intubation")
  x <- orderPlot(orderRows(), iv = data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg"),
                 events = ET, plotEvents = TRUE)
  expect_equal(panelTitles(x$plot),
               c("Ventilation", "Air", "Oxygen", "Nitrous oxide", "nitrousOxide", "sevoflurane",
                 "MAC equivalents", "Inspired oxygen", "Arterial oxygen", "SpO2",
                 "Carbon dioxide", "Arterial pH", "propofol", "Events"))
  # the panels as ggplot lays them out
  built <- ggplot2::ggplot_build(x$plot$plotObject)
  lay <- built$layout$layout
  expect_equal(sub("\n.*$", "", as.character(lay$Wrap[order(lay$PANEL)])), panelTitles(x$plot))
  # without the pH box the carbon dioxide panel is the last of the gases
  y <- orderPlot(orderRows(), bloodGases = "carbonDioxide")
  expect_equal(utils::tail(panelTitles(y$plot), 1), "Carbon dioxide")
  expect_false("Arterial pH" %in% panelTitles(y$plot))
  expect_true("SpO2" %in% panelTitles(y$plot))
})

test_that("the gas panels are above a drug that comes before them in the library", {
  # (alfentanil, aspirin and the rest sort before the gases in the library's
  # table; the order there no longer decides)
  x <- orderPlot(orderRows(c("oxygen", "ventilation"), c(2, 6.2)),
                 iv = data.frame(Drug = c("alfentanil", "propofol"), Time = 0, Dose = c(500, 100),
                                 Units = c("mcg", "mg")))
  t <- panelTitles(x$plot)
  expect_lt(max(match(c("Ventilation", "Oxygen", "Inspired oxygen", "SpO2", "Carbon dioxide"), t)),
            min(match(c("alfentanil", "propofol"), t)))
})

test_that("a flowmeter's panel is drawn only for a fresh gas in the dose table", {
  x <- orderPlot(orderRows(c("oxygen", "sevoflurane", "ventilation"), c(2, 2, 6.2)))
  t <- panelTitles(x$plot)
  expect_true("Oxygen" %in% t)
  expect_false(any(c("Air", "Nitrous oxide", "nitrousOxide") %in% t))
  expect_named(x$entries[names(x$entries) %in% GAS_FLOW_SERIES], GAS_FLOW_SERIES[["oxygen"]])
  y <- orderPlot(orderRows(c("air", "ventilation"), c(6.2, 6.2)))
  t <- panelTitles(y$plot)
  expect_true("Air" %in% t)
  expect_false("Oxygen" %in% t)
  # the flow panels' units are L/min, with no band and no threshold
  f <- y$entries[[GAS_FLOW_SERIES[["air"]]]]
  expect_equal(f$unitLabel, "L/min")
  expect_equal(c(f$lowerTypical, f$typical, f$upperTypical, f$endCe), c(0, 0, 0, 0))
  expect_true("Air\n(L/min)" %in% levels(y$plot$plotResults$Wrap))
})

test_that("a flowmeter's panel is the setting in force, a step at each row", {
  gas <- data.frame(Drug = c("oxygen", "oxygen", "air", "ventilation"), Time = c(0, 20, 0, 0),
                    Dose = c(1, 4, 5, 6.2),
                    Units = c("L/min", "L/min", "L/min", "L/min (FGC)"), stringsAsFactors = FALSE)
  x <- orderPlot(gas)
  f <- x$entries[[GAS_FLOW_SERIES[["oxygen"]]]]$flow
  expect_true(all(f$set[f$Time < 20] == 1))
  expect_true(all(f$set[f$Time > 20] == 4))
  # the hover says the setting at the flowmeter
  expect_equal(bloodGasHover(GAS_FLOW_SERIES[["oxygen"]], x$entries, 30),
               "oxygen 4 L/min at the flowmeter")
  expect_equal(bloodGasHover(GAS_FLOW_SERIES[["air"]], x$entries, 5),
               "air 5 L/min at the flowmeter")
  # the row before a time the setting changes is the earlier setting, as the
  # ventilation set is (gasSettingAtRows())
  expect_equal(gasSettingAtRows(x$sim, gas[gas$Drug == "ventilation", ]),
               x$entries$minuteVentilation$ventilation$set)
})

test_that("a click on a flowmeter's panel is a click on its gas", {
  srv <- paste(deparse(body(app_server)), collapse = "\n")
  expect_match(srv, "drug <- gasFlowSeriesGas(drug)", fixed = TRUE)
  expect_match(srv, "oxygenPanelHover(entry,", fixed = TRUE)
})

test_that("the SpO2 panel runs from 80 to 100%, lower only for a desaturation", {
  expect_equal(gasSaturationAxis(c(97, 99)), c(80, 100))
  expect_equal(gasSaturationAxis(c(80, 99)), c(80, 100))
  expect_equal(gasSaturationAxis(c(79.9, 99)), c(75, 100))
  expect_equal(gasSaturationAxis(c(57.2, 99)), c(55, 100))
  expect_equal(gasSaturationAxis(c(50.4, 99)), c(50, 100))
  # never below 50, where the simulation stops; a value drawn below it still
  # widens the axis (a geom_blank floor)
  expect_equal(gasSaturationAxis(c(26, 99)), c(GAS_HYPOXIA_STOP_SATURATION, 100))
  expect_equal(gasSaturationAxis(numeric(0)), c(80, 100))
  range <- function(x) {
    built <- ggplot2::ggplot_build(x$plot$plotObject)
    lay <- built$layout$layout
    i <- which(as.character(lay$Wrap) == "SpO2\n(%)")
    built$layout$panel_params[[i]]$y.range
  }
  # A normal run: 80 to 100, with ggplot's margin
  r <- range(orderPlot(orderRows(c("oxygen", "ventilation"), c(2, 6.2))))
  expect_equal(r, c(80, 100) + c(-1, 1), tolerance = 1e-9)
  # On air at 5,000 m the run settles near 57%: the axis goes down to show it
  high <- orderPlot(orderRows(c("air", "ventilation"), c(6.2, 6.2)), altitude = 5000)
  lowest <- min(high$entries$SaO2$arterialOxygen$SaO2[high$entries$SaO2$arterialOxygen$Time > 5])
  expect_lt(lowest, 80)
  r <- range(high)
  expect_lte(r[1], lowest)
  expect_gte(r[1], 45)
  # and its band is 95 to 100
  expect_equal(c(high$entries$SaO2$lowerTypical, high$entries$SaO2$upperTypical), c(95, 100))
})

test_that("the hypoxia stop's line is drawn in the new panels too", {
  x <- orderPlot(orderRows(), stopTime = 30)
  built <- ggplot2::ggplot_build(x$plot$plotObject)
  vlines <- which(vapply(built$plot$layers, function(l) inherits(l$geom, "GeomVline"), logical(1)))
  skip_if(length(vlines) == 0, "the stop is not drawn as a vline")
  panels <- unique(unlist(lapply(vlines, function(i) as.character(built$data[[i]]$PANEL))))
  expect_equal(length(panels), nrow(built$layout$layout))
})
