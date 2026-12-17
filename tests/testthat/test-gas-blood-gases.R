# The blood gases on the main plot, the bicarbonate slider and the pH-stat
# display (the eighth piece of the gas engine expansion,
# docs/gas-engine-expansion.md).  Steven L. Shafer, 2026-11-28: "Where the
# traces are drawn: on the main plot first"; 2026-11-27: "Would it be possible
# to add a slider that started at 24, but could run from 20 to 32?", and of
# pH-stat "a popup could ask 'Are you sure - alpha stat is recommended.'"

bgRows <- function(agent = 2, flow = 2, vent = 6)
  data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = 0,
             Dose = c(agent, flow, vent), stringsAsFactors = FALSE)

bgSim <- function(..., rows = bgRows())
  simulateGases(rows, weight = 70, age = 40, maximum = 60, height = 170, sex = "male", ...)

bgEvent <- function(time, ...)
  physiologyEventsFrom(eventTableRows(Time = time, Event = PHYSIOLOGY_EVENT_NAME,
                                      Settings = physiologyEventEncode(c(...))))

test_that("the blood gases are derived series, the pH added only when asked for", {
  sim <- bgSim()
  plain <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40)
  # (the arterial oxygen tension's and the saturation's panels come with the
  # oxygen panel, since 2026-12-04 the saturation too; the oxygen flowmeter's
  # panel with oxygen in the dose table)
  withOxygen <- unname(GAS_BLOOD_GAS_SERIES[c("arterialOxygen", "saturation")])
  expect_setequal(names(plain)[isBloodGasSeries(names(plain))],
                  c(withOxygen, GAS_FLOW_SERIES[["oxygen"]]))
  e <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  expect_setequal(names(e), c(names(plain), setdiff(unname(GAS_BLOOD_GAS_SERIES), withOxygen)))
  # The other entries are as they were
  expect_equal(e[names(plain)], plain)
  expect_true(all(isGasSeries(c(GAS_BLOOD_GAS_SERIES, GAS_FLOW_SERIES))))
  expect_true(all(isDerivedGasSeries(c("MAC", GAS_BLOOD_GAS_SERIES))))
  expect_false(isDerivedGasSeries("oxygen"))
  # A flowmeter's panel is drawn as a blood gas is, but a click on it is a
  # click on its gas
  expect_true(all(isBloodGasSeries(GAS_FLOW_SERIES)))
  expect_false(any(isDerivedGasSeries(GAS_FLOW_SERIES)))
  expect_equal(gasFlowSeriesGas(c(unname(GAS_FLOW_SERIES), "propofol")),
               c("air", "oxygen", "nitrousOxide", "propofol"))
  # None for a run without the carbon dioxide state (GasMan's mode)
  gm <- bgSim(volumeConversion = FALSE)
  expect_equal(names(gasDrugEntries(gm, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)),
               names(gasDrugEntries(gm, bgRows(), maximum = 60, age = 40)))
})

test_that("the series are the engine's own carbon dioxide, pH and saturation", {
  sim <- bgSim()
  e <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  co2 <- gasCarbonDioxide(sim)
  ao <- gasArterialOxygen(sim)
  line <- function(name, site) {
    r <- e[[name]]$results
    r$Y[r$Site == site]
  }
  expect_equal(line("carbonDioxide", "Plasma"), co2$PETCO2)
  expect_equal(line("carbonDioxide", "Effect Site"), co2$PaCO2)
  expect_equal(line("pH", "Plasma"), co2$pH)
  expect_equal(line("SaO2", "Plasma"), ao$SaO2)
  expect_equal(e$carbonDioxide$unitLabel, "mmHg")
  expect_equal(e$pH$unitLabel, "arterial")
  expect_equal(c(e$pH$lowerTypical, e$pH$upperTypical), c(7.35, 7.45))
  expect_equal(c(e$carbonDioxide$lowerTypical, e$carbonDioxide$upperTypical), c(35, 50))   # 34 to 50 until 2026-12-02
  # No threshold, so no time until threshold
  expect_equal(e$pH$endCe, 0)
})

test_that("with nothing breathed the end-tidal line reads 0, as a capnograph does", {
  rows <- data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = c(0, 0, 5),
                     Dose = c(2, 6, 6), stringsAsFactors = FALSE)
  sim <- simulateGases(rows, weight = 70, age = 40, maximum = 10)
  e <- gasDrugEntries(sim, rows, maximum = 10, age = 40, bloodGases = TRUE)
  r <- e$carbonDioxide$results
  endTidal <- r[r$Site == "Plasma", ]
  expect_true(all(endTidal$Y[endTidal$Time < 5] == 0))
  expect_true(all(endTidal$Y[endTidal$Time > 5] > 20))
  expect_false(anyNA(r$Y))
})

test_that("alpha-stat is the display, and pH-stat shows the blood at the patient's temperature", {
  sim <- bgSim(temperature = 32)
  co2 <- gasCarbonDioxide(sim)
  ao <- gasArterialOxygen(sim)
  alpha <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  stat <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE, phStat = TRUE)
  second <- function(e, name) {
    r <- e[[name]]$results
    r$Y[r$Site == "Effect Site"]
  }
  expect_equal(second(alpha, "carbonDioxide"), co2$PaCO2)
  expect_equal(second(stat, "carbonDioxide"), co2$PaCO2inVivo)
  expect_equal(second(alpha, "pH"), co2$pH)
  expect_equal(second(stat, "pH"), co2$pHinVivo)
  expect_equal(second(alpha, "PaO2"), ao$PaO2at37)
  expect_equal(second(stat, "PaO2"), ao$PaO2)
  # Cold blood reads a lower tension and a higher pH in vivo
  expect_true(all(second(stat, "carbonDioxide") < second(alpha, "carbonDioxide")))
  expect_true(all(second(stat, "pH") > second(alpha, "pH")))
  # The saturation is the blood's own, and the end-tidal is the lungs'
  expect_equal(alpha$SaO2$results, stat$SaO2$results)
  first <- function(e) e$carbonDioxide$results$Y[e$carbonDioxide$results$Site == "Plasma"]
  expect_equal(first(alpha), first(stat))
  # The pH panel says which
  expect_equal(alpha$pH$unitLabel, GAS_PH_UNITS[["alpha"]])
  expect_equal(stat$pH$unitLabel, GAS_PH_UNITS[["phStat"]])
  # At 37 C the box changes nothing
  warm <- bgSim()
  expect_equal(gasDrugEntries(warm, bgRows(), maximum = 60, age = 40, bloodGases = TRUE),
               gasDrugEntries(warm, bgRows(), maximum = 60, age = 40, bloodGases = TRUE,
                              phStat = TRUE))
  expect_true(gasNormothermic(warm))
  expect_false(gasNormothermic(sim))
  expect_false(gasNormothermic(bgSim(physiologyEvents = bgEvent(30, temperature = 32))))
})

test_that("the hover reads the panel in its own words", {
  sim <- bgSim(temperature = 32)
  e <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  co2 <- gasCarbonDioxide(sim)
  at <- function(y) stats::approx(co2$Time, y, 30)$y
  expect_equal(bloodGasHover("carbonDioxide", e, 30),
               sprintf("end-tidal carbon dioxide %d mmHg, arterial %d mmHg (as read at 37 °C)",
                       round(at(co2$PETCO2)), round(at(co2$PaCO2))))
  expect_equal(bloodGasHover("pH", e, 30),
               sprintf("arterial pH %.2f (as read at 37 °C)", at(co2$pH)))
  expect_match(bloodGasHover("SaO2", e, 30), "^SpO2 [0-9.]+% \\(the arterial oxygen saturation\\)$")
  stat <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE, phStat = TRUE)
  expect_match(bloodGasHover("pH", stat, 30, TRUE), "(in vivo)", fixed = TRUE)
  # At 37 C there is one reading, and nothing to say about which
  warm <- gasDrugEntries(bgSim(), bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  expect_false(grepl("(", bloodGasHover("pH", warm, 30), fixed = TRUE))
})

test_that("the plot draws the three panels, pH off zero, with their normal ranges", {
  sim <- bgSim()
  e <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  p <- simulationPlot(e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                      eventDefaults = NULL)
  wraps <- unique(as.character(p$plotResults$Wrap))
  expect_true(all(c("Carbon dioxide\n(mmHg)", "Arterial pH\n(arterial)", "SpO2\n(%)") %in%
                    wraps))
  built <- ggplot2::ggplot_build(p$plotObject)
  panels <- built$layout$layout
  range <- function(wrap) {
    i <- which(as.character(panels$Wrap) == wrap)
    built$layout$panel_params[[i]]$y.range
  }
  ph <- range("Arterial pH\n(arterial)")
  expect_gt(ph[1], 7)
  expect_lt(ph[2], 7.8)
  expect_lte(range("Carbon dioxide\n(mmHg)")[1], 0)
  expect_gte(range("SpO2\n(%)")[2], 100)
  # Not in the legend: the panel's title says what it is
  breaks <- built$plot$scales$get_scales("colour")$get_breaks()
  expect_false(any(GAS_BLOOD_GAS_SERIES %in% breaks))
  expect_true("sevoflurane" %in% breaks)
})

test_that("bicarbonate is a slider and a field of a physiology event", {
  expect_equal(bicarbonateFromInput(28), 28)
  expect_equal(bicarbonateFromInput(NULL), 24)
  expect_equal(bicarbonateFromInput("x"), 24)
  expect_equal(bicarbonateFromInput(99), 32)
  expect_equal(bicarbonateFromInput(c(24, 28)), 24)
  html <- as.character(physiologyPanel())
  expect_match(html, 'id="physiology_bicarbonate"', fixed = TRUE)
  expect_true("bicarbonate" %in% PHYSIOLOGY_EVENT_FIELDS)
  expect_equal(physiologyEventNormal()[["bicarbonate"]], 24)
  expect_equal(physiologyEventEncode(c(bicarbonate = 28)), "bicarbonate=28")
  expect_equal(physiologyEventDecode("bicarbonate=28")[["bicarbonate"]], 28)
  expect_error(checkPhysiologyEvent(c(bicarbonate = 40)), "Invalid bicarbonate")
  # One made before the field reads as 24
  expect_equal(physiologyEventDecode("temperature=32")[["bicarbonate"]], 24)
  expect_match(physiologyEventSummary(c(bicarbonate = 28)), "Bicarbonate 28 mEq/L", fixed = TRUE)
  # The pH follows it from the event's time, and no gas moves
  stepped <- bgSim(physiologyEvents = bgEvent(30, bicarbonate = 28))
  plain <- bgSim(physiologyEvents = bgEvent(30, shunt = GAS_SHUNT_ANESTHESIA))
  a <- gasCarbonDioxide(stepped)
  b <- gasCarbonDioxide(plain)
  early <- a$Time < 30
  expect_equal(a$pH[early], b$pH[early])
  late <- a$Time > 30
  expect_equal(a$pH[late] - b$pH[late], rep(log10(28 / 24), sum(late)), tolerance = 1e-9)
  # (since the venous oxygen store, 2026-12-02, the pH moves the oxygen the
  # blood takes from the lungs while it is changing, and through the summed
  # uptake every gas a very little: no longer to the last digit)
  expect_equal(stepped$state$sevoflurane, plain$state$sevoflurane, tolerance = 1e-3)
  expect_equal(a$PaCO2, b$PaCO2, tolerance = 1e-12)
  # The workbook records it
  rows <- physiologyCovariateRows(PHYSIOLOGY_DEFAULT, bicarbonate = 28)
  expect_equal(rows$Value[rows$Covariate == "Bicarbonate (mEq/L), arterial pH"], "28")
})

test_that("the options are offered with a ventilation row, and the pH-stat box asks first", {
  expect_true(relevantFields(c("oxygen", "ventilation"))[["showBloodGases"]])
  expect_false(relevantFields("propofol")[["showBloodGases"]])
  ui <- paste(deparse(body(app_ui)), collapse = "")
  expect_match(ui, 'relevantField("showBloodGases"', fixed = TRUE)
  expect_match(ui, 'id = "field_phStat"', fixed = TRUE)
  expect_true(all(c("phStatYes", "phStatNo") %in% bookmarksToExclude))
  expect_match(PH_STAT_QUESTION, "Alpha-stat is recommended", fixed = TRUE)
  shiny::testServer(app_server, {
    # (the box's first value is not a tick: a link's own was confirmed when
    # the link was made)
    session$setInputs(phStat = FALSE)
    expect_false(phStat())
    # Ticked: asked, and not yet on
    session$setInputs(phStat = TRUE)
    expect_false(phStat())
    # Yes turns it on
    session$setInputs(phStatYes = 1)
    expect_true(phStat())
    # Unticked, then ticked again: asked again
    session$setInputs(phStat = FALSE)
    expect_false(phStat())
    session$setInputs(phStat = TRUE)
    expect_false(phStat())
    expect_equal(bicarbonate(), 24)
    # staged until Apply (R/physiologyApply.R)
    session$setInputs(physiology_bicarbonate = 30)
    expect_equal(bicarbonate(), 24)
    applyPhysiologyInputs(session, physiology_bicarbonate = 30)
    expect_equal(bicarbonate(), 30)
  })
})

test_that("the blood gas lines are drawn whatever the line types, and not under normalization", {
  sim <- bgSim()
  e <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  draw <- function(...) simulationPlot(e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                                       eventDefaults = NULL, ...)
  # The app's default: the plasma line blank
  p <- draw(plasmaLinetype = "blank", effectsiteLinetype = "solid")
  r <- p$plotResults
  sites <- function(drug) sort(unique(as.character(r$Site[r$Drug == drug])))
  expect_equal(sites("carbonDioxide"), sort(unname(BLOOD_GAS_SITES[c("endTidal", "arterial")])))
  expect_equal(sites("pH"), BLOOD_GAS_SITES[["single"]])
  expect_equal(sites("SaO2"), BLOOD_GAS_SITES[["single"]])
  expect_equal(sites("oxygen flow"), BLOOD_GAS_SITES[["single"]])
  expect_equal(sites("sevoflurane"), "Effect Site")
  # ... and named in the legend
  built <- ggplot2::ggplot_build(p$plotObject)
  expect_true(all(BLOOD_GAS_SITES[c("endTidal", "arterial")] %in%
                    built$plot$scales$get_scales("linetype")$get_breaks()))
  # Both lines blank: the blood gases are still drawn
  both <- draw(plasmaLinetype = "blank", effectsiteLinetype = "blank")
  # (and oxygen's own lines, OXYGEN_SITES)
  expect_true(all(isBloodGasSeries(setdiff(unique(as.character(both$plotResults$Drug)), "oxygen"))))
  # Under normalization none is
  n <- draw(normalization = "Peak plasma")
  expect_false(any(isBloodGasSeries(as.character(n$plotResults$Drug))))
  expect_true("sevoflurane" %in% as.character(n$plotResults$Drug))
})

# Steven L. Shafer, 2026-11-29: with 2 L/min of oxygen the oxygen panel read
# about 62% and flat, "The only gas going into the system is oxygen. It should
# asymptotically approach 100%."  The engine's alveolar oxygen did; the panel
# drew only the arterial tension (the 10% shunt), the end-tidal line being the
# plasma line, blank by default.
# Since 2026-12-04 (Shafer: "inspired Oxygen % (remove end-tidal, just
# inspired), Arterial oxygen, SpO2 (it needs it's own graph - this reverses
# my earlier call)") the panel draws the inspired oxygen alone, and the
# saturation is a panel of its own.
test_that("the oxygen panel draws the inspired oxygen alone, whatever the line types", {
  DT <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0,
                   Dose = c(2, 2, 5.1), Units = c("L/min", "%", "L/min"))
  sim <- simulateGases(DT, weight = 60, maximum = 180, height = 170, age = 50, sex = "male")
  e <- gasDrugEntries(sim, DT, maximum = 180, age = 50)
  for (lines in list(c("blank", "solid"), c("solid", "dashed"), c("blank", "blank"))) {
    p <- simulationPlot(e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                        eventDefaults = NULL, plasmaLinetype = lines[1],
                        effectsiteLinetype = lines[2])
    r <- p$plotResults
    o2 <- r[r$Drug == "oxygen", ]
    expect_equal(unique(as.character(o2$Site)), OXYGEN_SITES[["inspired"]])
    expect_true(GAS_OXYGEN_PANEL_TITLE %in% sub("\n.*$", "", levels(r$Wrap)))
  }
  expect_equal(unname(OXYGEN_SITES), "FiO2")
  arterial <- r$Y[r$Drug == GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]]
  # the arterial tension on its own panel, in mmHg, directly under oxygen's,
  # and SpO2 under it
  expect_lt(utils::tail(arterial, 1), 0.70 * GAS_ALVEOLAR_TORR)
  wraps <- levels(r$Wrap)
  expect_equal(match("Arterial oxygen\n(mmHg)", wraps), match("Inspired oxygen\n(%)", wraps) + 1)
  expect_equal(match("SpO2\n(%)", wraps), match("Inspired oxygen\n(%)", wraps) + 2)
  # the inspired oxygen, as the monitor's FiO2: the fresh gas less the 2% of
  # sevoflurane, above end-tidal throughout
  inspired <- o2$Y
  endTidal <- e$oxygen$oxygenLines$EtO2
  expect_gt(utils::tail(inspired, 1), 97)
  expect_lte(utils::tail(inspired, 1), 98.01)
  expect_gt(utils::tail(inspired, 1), utils::tail(endTidal, 1))
  # the saturation, as the pulse oximeter's SpO2: the engine's SaO2
  saturation <- r$Y[r$Drug == GAS_BLOOD_GAS_SERIES[["saturation"]]]
  expect_equal(utils::tail(saturation, 1), utils::tail(e$oxygen$arterialOxygen$SaO2, 1))
  expect_gt(utils::tail(saturation, 1), 99)
  # the hover says the inspired oxygen alone
  expect_match(oxygenPanelHover(e$oxygen, 90), "^FiO2 [0-9.]+%$")
  # the other gases keep the ordinary sites
  expect_true(all(as.character(r$Site[r$Drug == "sevoflurane"]) %in% c("Plasma", "Effect Site")))
  # under normalization oxygen is drawn as it was
  n <- simulationPlot(e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                      eventDefaults = NULL, normalization = "Peak effect site")$plotResults
  expect_false(any(as.character(n$Site) %in% OXYGEN_SITES))
})

test_that("the carbon dioxide panel alone is what every gas run from the app draws", {
  # Steven L. Shafer, 2026-11-30: "When the gas engine is started, we should
  # add End tidal CO2 as well"
  sim <- bgSim()
  plain <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40)
  only <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = "carbonDioxide")
  all <- gasDrugEntries(sim, bgRows(), maximum = 60, age = 40, bloodGases = TRUE)
  expect_equal(setdiff(names(only), names(plain)),
               unname(GAS_BLOOD_GAS_SERIES[c("ventilation", "carbonDioxide")]))
  expect_equal(only$carbonDioxide, all$carbonDioxide)
  # its hover does not need the pH panel
  expect_match(bloodGasHover("carbonDioxide", only, 30), "^end-tidal carbon dioxide \\d+ mmHg, arterial \\d+ mmHg$")
  expect_match(deparse(body(app_server)), 'else "carbonDioxide"', fixed = TRUE, all = FALSE)
})

test_that("the ventilation panel draws the ventilation set and the ventilation delivered", {
  # Steven L. Shafer, 2026-11-30: "the ventilatory rate should show up in the
  # plot as well, since virtually everything else is a function of the
  # ventilatory rate"
  rows <- data.frame(Drug = c("air", "ventilation", "ventilation"), Time = c(0, 0, 30),
                     Dose = c(4.5, 4.5, 3), Units = "L/min")
  sim <- simulateGases(rows, weight = 70, age = 40, maximum = 60, height = 170, sex = "male")
  e <- gasDrugEntries(sim, rows, maximum = 60, age = 40, bloodGases = "carbonDioxide")
  v <- e$minuteVentilation$ventilation
  expect_equal(unique(v$set[v$Time < 30]), 4.5)
  expect_equal(unique(v$set[v$Time > 30]), 3)
  expect_equal(v$delivered, sim$ventilation)
  # the fresh gas adds to what is delivered
  expect_gt(v$delivered[2], 6)
  expect_match(bloodGasHover("minuteVentilation", e, 10),
               "^ventilation set 4.5 L/min, delivered 6\\.\\d+ L/min, rebreathed \\d\\.\\d L/min \\(\\d+% of the inspired gas\\)$")
  p <- simulationPlot(e, events = NULL, drugDefaults = getDrugDefaultsGlobal(),
                      eventDefaults = NULL, plasmaLinetype = "blank",
                      effectsiteLinetype = "blank")$plotResults
  expect_equal(sort(unique(as.character(p$Site[p$Drug == "minuteVentilation"]))),
               sort(unname(VENTILATION_SITES)))
  # none without the gas rows, and none in GasMan's mode
  expect_null(gasBloodGasEntries(sim, seq(0, 60, 1))$minuteVentilation)
})

# The round-3 audits (Devin D-02 and D-08, ChatGPT G-01 and G-03, Gemini
# A-01), decided by Steven L. Shafer on 2026-12-01: FiO2 and EtO2 as
# fractions of the dry gas, the end-tidal values diluted by the alveolar dead
# space, PaO2 on its own panel.
test_that("the oxygen panel reads fractions of the dry gas at any altitude", {
  rows <- function(air, oxygen) data.frame(Drug = c("air", "oxygen", "ventilation"), Time = 0,
                                           Dose = c(air, oxygen, 20), Units = "L/min")
  lines <- function(altitude, air, oxygen) {
    # a fresh gas flow high enough that nothing is rebreathed
    d <- rows(air, oxygen)
    sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 30,
                         altitude = altitude)
    gasDrugEntries(sim, d, maximum = 30, age = 35)$oxygen$oxygenLines
  }
  # air is 20.9% oxygen wherever it is breathed (it read 14.8 at 3,000 m)
  for (altitude in c(0, 3000, 7000))
    expect_equal(utils::tail(lines(altitude, 40, 0)$FiO2, 1), 100 * AIR_FRACTION_O2, tolerance = 1e-3)
  expect_equal(utils::tail(lines(5000, 0, 40)$FiO2, 1), 100, tolerance = 1e-3)
  # end-tidal: 90% alveolar with 10% of the inspired gas
  d <- rows(40, 0)
  sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 30)
  ol <- gasDrugEntries(sim, d, maximum = 30, age = 35)$oxygen$oxygenLines
  n <- nrow(ol)
  expect_equal(ol$EtO2[n], 0.9 * sim$state$oxygen[n, 2] + 0.1 * sim$state$oxygen[n, 1])
  expect_gt(ol$FiO2[n], ol$EtO2[n])
})

# Devin's review of PR 1154: the circuit's entry is fresh gas, dry at the
# ambient pressure, and rebreathed alveolar gas, humidified; one factor for
# the two read low-flow oxygen as 96.4% at 3,000 m
test_that("the rebreathed part of the inspired gas is converted on the lungs' basis", {
  d <- data.frame(Drug = c("oxygen", "ventilation"), Time = 0, Dose = c(0.5, 6), Units = "L/min")
  shown <- function(altitude) {
    sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 180,
                         altitude = altitude)
    ol <- gasDrugEntries(sim, d, maximum = 180, age = 35)$oxygen$oxygenLines
    n <- nrow(ol)
    entry <- sim$state$oxygen[n, 1]
    fresh <- sim$freshEntry$oxygen[n]
    list(FiO2 = ol$FiO2[n], entry = entry, fresh = fresh, body = sim$body,
         alveolar = gasInspiredOn(sim, "oxygen", "alveolar")[n])
  }
  high <- shown(3000)
  # most of the inspired gas is rebreathed
  expect_lt(high$fresh / high$entry, 0.2)
  expect_equal(high$FiO2, high$fresh / gasPressureRatio(high$body) +
                 (high$entry - high$fresh) / gasLungPressureRatio(high$body))
  # oxygen and nothing else, washed in for three hours: nearly all oxygen,
  # at altitude as at sea level
  # (the nitrogen leaves more slowly at altitude, and through the circle's
  # reservoir, gasCircleRows(): 97.2 at 3,000 m where sea level reads 99.2)
  expect_gt(high$FiO2, 96)
  expect_lt(high$FiO2, 100)
  expect_equal(high$FiO2, shown(0)$FiO2, tolerance = 0.03)
  # on the alveolar gas's scale only the fresh part is humidified
  expect_equal(high$alveolar, high$fresh * gasHumidityRatio(high$body) + high$entry - high$fresh)
  # at sea level and 37 C the bases are one
  sea <- shown(0)
  expect_equal(sea$alveolar, sea$entry)
})

test_that("the hovers name the lines, and apnoea has no end-tidal carbon dioxide", {
  d <- data.frame(Drug = c("oxygen", "ventilation", "ventilation"), Time = c(0, 0, 10),
                  Dose = c(6, 6, 0), Units = "L/min")
  sim <- simulateGases(d, weight = 70, height = 170, age = 35, sex = "male", maximum = 20)
  e <- gasDrugEntries(sim, d, maximum = 20, age = 35, bloodGases = "carbonDioxide")
  s <- GAS_BLOOD_GAS_SERIES
  expect_match(bloodGasHover(s[["carbonDioxide"]], e, 5), "^end-tidal carbon dioxide \\d+ mmHg, arterial")
  expect_match(bloodGasHover(s[["carbonDioxide"]], e, 15), "^no end-tidal carbon dioxide")
  expect_match(bloodGasHover(s[["arterialOxygen"]], e, 5), "^arterial oxygen \\d+ mmHg, saturation \\d+%$")
})

test_that("the ventilation set beside a row is the setting that row ran at (Gemini round 4, E-01)", {
  dt <- data.frame(Drug = c("oxygen", "ventilation", "ventilation"), Time = c(0, 0, 30),
                   Dose = c(4.5, 4.5, 8), Units = "L/min")
  s <- simulateGases(dt, weight = 70, age = 40, maximum = 60, height = 170, sex = "male")
  v <- gasDrugEntries(s, dt, maximum = 60, age = 40, bloodGases = TRUE)[["minuteVentilation"]]$ventilation
  at <- which(v$Time == 30)
  expect_equal(v$set[at], 4.5)        # the row that ends the first setting
  expect_equal(v$set[max(at) + 1], 8)
  expect_equal(v$set[1], 4.5)
  # uncompensated, the ventilation delivered is never below the setting
  expect_true(all(v$delivered >= v$set - 1e-9))
})

test_that("a ventilation change at a physiology event: each of the two rows has its own setting (Devin, PR 1176)", {
  dt <- data.frame(Drug = c("oxygen", "ventilation", "ventilation"), Time = c(0, 0, 30),
                   Dose = c(4.5, 4.5, 8), Units = "L/min")
  events <- data.frame(Time = 30, Event = "Physiology",
                       Settings = physiologyEventEncode(list(cardiac = 0.5)), stringsAsFactors = FALSE)
  s <- simulateGases(dt, weight = 70, age = 40, maximum = 60, height = 170, sex = "male",
                     physiologyEvents = events)
  v <- gasDrugEntries(s, dt, maximum = 60, age = 40, bloodGases = TRUE)[["minuteVentilation"]]$ventilation
  at <- which(v$Time == 30)
  expect_length(at, 2)
  expect_equal(v$set[at], c(4.5, 8))
  expect_true(all(v$delivered >= v$set - 1e-9))
})
