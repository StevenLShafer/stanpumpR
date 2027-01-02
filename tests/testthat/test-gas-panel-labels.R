# What an inhaled agent's panels are called, and which compartment the MAC
# panel's time until threshold is read from.
#
# Steven L. Shafer, 2027-01-02.  A colleague had asked, of the sevoflurane
# wash-in, how to look at the brain's concentration: the plot seemed to draw
# one curve, which looked like the end-tidal one.  The one curve was the
# brain's: with the default line types (plasma blank, effect site solid) an
# agent's panel draws its vessel-rich group, and nothing on the panel but a
# word in the legend said so.  Shafer: "'Sevoflurane %' isn't clear.  I looked at it and thought it
# was end-tidal.  I think it should say 'Sevoflurane %<cr>(VRG)'.  When I ask
# to show peripheral compartments, it says 'FG<cr>%' and 'MRG<cr>%'.  I think
# those should say 'Sevoflurane %<cr>(Fat)' and 'Sevoflurane %<cr>(Muscle)'."
# And, of the MAC panel, which drew the brain's line and timed the end-tidal
# one: "Switch MAC to brain."  Later that day, the panels seen on the pull
# request's preview: "change the label 'VRG' to 'VRG and Brain'."

labelRows <- function(nitrous = FALSE) {
  d <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = 0, Dose = c(6, 2, 6.2),
                  Units = c("L/min", "%", "L/min (FGC)"), stringsAsFactors = FALSE)
  if (nitrous) d <- rbind(d, data.frame(Drug = "nitrousOxide", Time = 0, Dose = 3, Units = "L/min"))
  d
}

labelEntries <- function(gas = labelRows(), physiology = NULL, washout = FALSE) {
  sim <- simulateGases(gas, weight = 70, age = 40, maximum = 30, height = 170, sex = "male",
                       physiology = physiology)
  w <- if (washout) gasWashout(sim, gas, weight = 70)
  e <- gasDrugEntries(sim, gas, maximum = 30, age = 40, washout = w)
  e[intersect(names(e), c("sevoflurane", "nitrousOxide", "MAC"))]
}

labelPlot <- function(drugs, plasma = "blank", effect = "solid", ...) {
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  simulationPlot(drugs, events = noEvents, drugDefaults = getDrugDefaultsGlobal(),
                 eventDefaults = getEventDefaults(), xBreaks = seq(0, 30, 10), xLabels = seq(0, 30, 10),
                 xMaximum = 30, plotEvents = FALSE, plasmaLinetype = plasma,
                 effectsiteLinetype = effect, ...)
}

# The strips as the plot's own labeller writes them, by facet value
stripsOf <- function(p) {
  values <- levels(p$plotResults$Wrap)
  shown <- p$plotObject$facet$params$labeller(data.frame(Wrap = values, stringsAsFactors = FALSE))
  stats::setNames(as.character(unlist(shown[[1]])), values)
}


test_that("an agent's name on a strip is a name, not the library's code", {
  expect_equal(gasPanelTitle(c("sevoflurane", "isoflurane", "desflurane", "nitrousOxide")),
               c("Sevoflurane", "Isoflurane", "Desflurane", "Nitrous oxide"))
})


test_that("the strip says which of its two lines an agent's panel draws", {
  expect_equal(gasPanelStrip("sevoflurane", "%", "Effect Site"), "Sevoflurane %\n(VRG and Brain)")
  expect_equal(gasPanelStrip("sevoflurane", "%", "Plasma"), "Sevoflurane %\n(End-tidal)")
  # both lines: each has a line of the strip, so that no line of it is longer
  # than the others' and the strips' text keeps its size
  expect_equal(gasPanelStrip("sevoflurane", "%", c("Effect Site", "Plasma")),
               "Sevoflurane %\n(End-tidal,\nVRG and Brain)")
  expect_equal(gasPanelStrip("sevoflurane", "%", c("Effect Site", "Plasma"), "Brain"),
               "Sevoflurane %\n(End-tidal,\nBrain)")
  # the normalization series and the like are neither line
  expect_equal(gasPanelStrip("nitrousOxide", "%", c("CpNormCp", "Plasma")),
               "Nitrous oxide %\n(End-tidal)")
  expect_equal(gasPanelStrip("desflurane", "%", character(0)), "Desflurane %")
  expect_equal(gasPanelStrip("isoflurane", "%", "Effect Site", "Brain"), "Isoflurane %\n(Brain)")
  expect_equal(gasCompartmentStrip("sevoflurane", "%", "Muscle"), "Sevoflurane %\n(Muscle)")
  expect_equal(gasCompartmentStrip("nitrousOxide", "%", "Fat"), "Nitrous oxide %\n(Fat)")
})


test_that("with the default line types the sevoflurane panel says it is the vessel-rich group", {
  drugs <- labelEntries()
  p <- labelPlot(drugs)
  # the facet values, which the hover and the click read, are as they were
  expect_equal(levels(p$plotResults$Wrap), c("sevoflurane\n(%)", "MAC equivalents\n(age-adjusted)"))
  expect_equal(unique(as.character(p$plotResults$Site[p$plotResults$Drug == "sevoflurane"])),
               "Effect Site")
  strips <- stripsOf(p)
  expect_equal(strips[["sevoflurane\n(%)"]], "Sevoflurane %\n(VRG and Brain)")
  # the MAC panel's strip is as it was
  expect_equal(strips[["MAC equivalents\n(age-adjusted)"]], "MAC equivalents\n(age-adjusted)")

  # the end-tidal line alone, and both
  expect_equal(stripsOf(labelPlot(drugs, plasma = "solid", effect = "blank"))[["sevoflurane\n(%)"]],
               "Sevoflurane %\n(End-tidal)")
  both <- labelPlot(drugs, plasma = "dashed", effect = "solid")
  expect_equal(stripsOf(both)[["sevoflurane\n(%)"]], "Sevoflurane %\n(End-tidal,\nVRG and Brain)")
  # no line of an agent's strip is longer than the longest of the other
  # panels', which is what sizes every strip's text (stripTextSize())
  longest <- function(strips) max(nchar(unlist(strsplit(strips, "\n", fixed = TRUE))))
  expect_lte(longest(stripsOf(both)[["sevoflurane\n(%)"]]),
             longest(stripsOf(both)[["MAC equivalents\n(age-adjusted)"]]))
})


test_that("a strip of three lines has the strips' text allow for the shorter panels", {
  # The strips share one column, as wide as the strip with the most lines, so
  # the agent's third line narrows every panel, and with the fixed aspect
  # ratio shortens it: on the preview of the first version of this label the
  # wash-in's panels were 9.5 px shorter and "MAC equivalents" lost its ends.
  expect_equal(stripExtraLinesPx(c("propofol\n(mcg/ml)", "MAC equivalents\n(age-adjusted)")), 0)
  expect_equal(stripExtraLinesPx("% MEAC"), 0)
  expect_equal(stripExtraLinesPx(character(0)), 0)
  expect_equal(stripExtraLinesPx(c("a\n(b)", "Sevoflurane %\n(End-tidal,\nVRG and Brain)")),
               STRIP_EXTRA_LINE_EM * STRIP_TEXT_MAX_SIZE)
  expect_equal(stripExtraLinesPx("a\nb\nc\nd"), 2 * STRIP_EXTRA_LINE_EM * STRIP_TEXT_MAX_SIZE)
  # at least the width such a line was measured to take, 1.08 em
  expect_gte(STRIP_EXTRA_LINE_EM, 1.08)

  drugs <- labelEntries()
  size <- function(p) p$plotObject$theme$strip.text.y$size
  one <- labelPlot(drugs, width = 584, yAxisHeight = 200)
  both <- labelPlot(drugs, plasma = "dashed", width = 584, yAxisHeight = 200)
  # the default strips, of two lines, are as they were
  expect_equal(size(one), stripTextSize(stripsOf(one), 200, 200 / 384, 584))
  # with the third line the text is smaller, by what a plot narrower by that
  # line would give the same strips
  expect_lt(size(both), size(one))
  expect_equal(size(both),
               stripTextSize(stripsOf(both), 200, 200 / 384,
                             584 - STRIP_EXTRA_LINE_EM * STRIP_TEXT_MAX_SIZE))
  # and never more than it was without the allowance
  expect_lt(size(both), stripTextSize(stripsOf(both), 200, 200 / 384, 584))
  # a plot wide enough that the strips fit at full size either way keeps it
  expect_equal(size(labelPlot(drugs, plasma = "dashed", width = 1100, yAxisHeight = 200)),
               STRIP_TEXT_MAX_SIZE)
})


test_that("an intravenous drug's strip, and a normalized gas panel's, are as they were", {
  drugs <- labelEntries()
  iv <- simulateDrugsWithCovariates(
    data.frame(Drug = "propofol", Time = 0, Dose = 140, Units = "mg"),
    data.frame(Time = numeric(0), Event = character(0)), 70, 170, 40, "male",
    maximum = 30, plotRecovery = FALSE)
  strips <- stripsOf(labelPlot(c(drugs, iv)))
  expect_equal(strips[["propofol\n(mcg/ml)"]], "propofol\n(mcg/ml)")
  expect_equal(strips[["sevoflurane\n(%)"]], "Sevoflurane %\n(VRG and Brain)")

  norm <- stripsOf(labelPlot(drugs, plasma = "solid", normalization = "Peak plasma"))
  expect_equal(unname(norm[grepl("^sevoflurane", names(norm))]), "sevoflurane\n(% Peak Cp)")
})


test_that("the muscle and fat panels name the agent and the compartment, and MRG and FG are gone", {
  drugs <- labelEntries(labelRows(nitrous = TRUE))
  p <- labelPlot(drugs, plotCompartments = TRUE)
  expect_equal(levels(p$plotResults$Wrap),
               c("nitrousOxide\n(%)", "nitrousOxide Muscle\n(%)", "nitrousOxide Fat\n(%)",
                 "sevoflurane\n(%)", "sevoflurane Muscle\n(%)", "sevoflurane Fat\n(%)",
                 "MAC equivalents\n(age-adjusted)"))
  strips <- stripsOf(p)
  expect_equal(unname(strips),
               c("Nitrous oxide %\n(VRG and Brain)", "Nitrous oxide %\n(Muscle)", "Nitrous oxide %\n(Fat)",
                 "Sevoflurane %\n(VRG and Brain)", "Sevoflurane %\n(Muscle)", "Sevoflurane %\n(Fat)",
                 "MAC equivalents\n(age-adjusted)"))
  expect_false(any(grepl("MRG|FG", c(names(strips), strips))))
  # the hover and the click still find the drug behind a compartment panel
  expect_equal(compartmentSeries("sevoflurane Muscle")$drug, "sevoflurane")
  expect_equal(compartmentSeries("nitrousOxide Fat")$compartment, "Fat")

  # an intravenous drug's compartment strips are the compartment alone, as before
  iv <- simulateDrugsWithCovariates(
    data.frame(Drug = "propofol", Time = 0, Dose = 140, Units = "mg"),
    data.frame(Time = numeric(0), Event = character(0)), 70, 170, 40, "male",
    maximum = 30, plotRecovery = FALSE)
  both <- stripsOf(labelPlot(c(drugs, iv), plasma = "solid", plotCompartments = TRUE))
  expect_equal(both[["propofol V2\n(mcg/ml)"]], "V2\n(mcg/ml)")
  expect_equal(both[["sevoflurane Fat\n(%)"]], "Sevoflurane %\n(Fat)")
})


test_that("the legend and the hover use the strip's word for the line", {
  drugs <- labelEntries()
  expect_equal(GAS_SITE_NAMES[["Effect Site"]], "VRG and Brain")
  expect_equal(drugs$sevoflurane$effectSiteName, "VRG and Brain")
  expect_equal(drugs$MAC$effectSiteName, "VRG and Brain")
  expect_equal(gasEffectSiteShown(drugs), "VRG and Brain")
  # nothing to go by: the ordinary name
  expect_equal(gasEffectSiteShown(list()), "VRG and Brain")
  expect_equal(gasEffectSiteShown(list(list(drug = "propofol"), list(effectSiteName = NA))),
               "VRG and Brain")

  p <- labelPlot(drugs, plasma = "dashed")
  legend <- gasLegendLabels(p$plotResults, gasEffectSiteShown(drugs))
  expect_equal(legend(c("Plasma", "Effect Site")), c("End-tidal", "VRG and Brain"))
  # inside a sentence the brain is not capitalized
  expect_equal(gasSiteInSentence(c("VRG and Brain", "Brain", "End-tidal")),
               c("VRG and brain", "brain", "End-tidal"))
  expect_equal(gasAgentHover(drugs$sevoflurane$results, 10, "sevoflurane", "%",
                             gasEffectSiteShown(drugs)),
               paste0("sevoflurane end-tidal: ",
                      signif(seriesAt(drugs$sevoflurane$results, "Plasma", 10), 3), " %, VRG and brain: ",
                      signif(seriesAt(drugs$sevoflurane$results, "Effect Site", 10), 3), " %"))
})


test_that("beside an intravenous drug the legend's long entry takes two lines", {
  # "Effect site (gas: VRG and brain)" on one line is the legend's widest
  # entry by nine characters, and the legend's width comes out of the panels'
  both <- gasLegendLabels(data.frame(Drug = c("sevoflurane", "propofol"), Site = "Effect Site"))
  expect_equal(both("Effect Site"), "Effect site\n(gas: VRG and brain)")
  expect_equal(both("Plasma"), "Plasma (gas: end-tidal)")
  expect_lte(max(nchar(strsplit(both("Effect Site"), "\n", fixed = TRUE)[[1]])),
             nchar(both("Plasma")))
  # the brain alone is short enough for one
  split <- gasLegendLabels(data.frame(Drug = c("sevoflurane", "propofol"), Site = "Effect Site"), "Brain")
  expect_equal(split("Effect Site"), "Effect site (gas: brain)")
  expect_equal(gasLegendBreak("Brain"), " ")
  expect_equal(gasLegendBreak("VRG and Brain"), "\n")
})


test_that("with the cardiac output off normal the line is the brain's, and says so", {
  # The vessel-rich group is then two states, the brain and heart and the rest
  # (gasTissueShares()), and the panel draws the first
  drugs <- labelEntries(physiology = c(cardiac = 0.5))
  expect_equal(drugs$sevoflurane$effectSiteName, "Brain")
  expect_equal(gasEffectSiteShown(drugs), "Brain")
  p <- labelPlot(drugs, plasma = "dashed")
  expect_equal(stripsOf(p)[["sevoflurane\n(%)"]], "Sevoflurane %\n(End-tidal,\nBrain)")
  expect_equal(stripsOf(labelPlot(drugs))[["sevoflurane\n(%)"]], "Sevoflurane %\n(Brain)")
  legend <- gasLegendLabels(p$plotResults, "Brain")
  expect_equal(legend(c("Plasma", "Effect Site")), c("End-tidal", "Brain"))
  mixed <- gasLegendLabels(data.frame(Drug = c("sevoflurane", "propofol"), Site = "Effect Site"), "Brain")
  expect_equal(mixed("Effect Site"), "Effect site (gas: brain)")
  expect_match(gasAgentHover(drugs$sevoflurane$results, 10, "sevoflurane", "%", "Brain"),
               ", brain: ")
})


test_that("the opioid interaction keeps the MAC entry's word for its line", {
  drugs <- labelEntries(physiology = c(cardiac = 0.5))
  Time <- drugs$MAC$equiSpace$Time
  opioid <- list(fentanyl = list(equiSpace = data.frame(Time = Time, Ce = 1.2, MEAC = 200)))
  out <- applyOpioidMacInteraction(drugs, opioid)
  expect_equal(out$MAC$effectSiteName, "Brain")
  expect_equal(gasEffectSiteShown(out["MAC"]), "Brain")
})


test_that("the MAC panel's time until threshold is the vessel-rich group's", {
  # The emergence scenario, with its own patient: two hours of 2 per cent
  # sevoflurane, read as the vaporizer is turned off.  The numbers are the
  # Inhaled anesthetics help page's.
  s <- helpScenarioById("emergence-sevoflurane")
  d <- s$doses[isGasDrug(s$doses$Drug), c("Time", "Drug", "Dose", "Units")]
  sim <- helpScenarioGasRun(s)
  w <- gasWashout(sim, d, weight = s$patient$weight)
  i <- max(which(w$Time < 120))
  brain <- macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD)
  endTidal <- macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD, compartment = 2)
  expect_equal(round(brain[i], 1), 14.6)
  expect_equal(round(endTidal[i], 1), 9.4)
  expect_identical(macRecoveryTimeExact(w, s$patient$age, GAS_MAC_THRESHOLD), brain)
  expect_identical(macRecoveryTimeExact(w, s$patient$age, GAS_MAC_THRESHOLD, compartment = 2), endTidal)
  # from every point of the case the brain is the later of the two
  during <- w$Time > 1 & w$Time < 120
  expect_true(all(brain[during] > endTidal[during]))

  # What the plot draws on the MAC panel is the brain's, and with one agent it
  # is the agent's own line (the agent's default threshold being a tenth of
  # its MAC at the patient's age)
  e <- gasDrugEntries(sim, d, maximum = s$options$maximum, age = s$patient$age, washout = w)
  at <- e$MAC$equiSpace$Time
  expect_equal(e$MAC$equiSpace$Recovery, seriesStepAt(w$Time, brain, at))
  expect_equal(e$MAC$equiSpace$Recovery, e$sevoflurane$equiSpace$Recovery, tolerance = 1e-6)

  # the shortcut, which leaves the coupling out, reads the same compartment
  expect_lt(abs(macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD, exact = FALSE)[i] - brain[i]), 0.5)
  expect_lt(abs(macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD, exact = FALSE, compartment = 2)[i] -
                  endTidal[i]), 0.5)

  # no other compartment's "MAC" is a statement about anesthesia
  expect_error(macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD, compartment = 4), "vessel-rich group")
  expect_error(macRecoveryTimeExact(w, s$patient$age, GAS_MAC_THRESHOLD, compartment = 1), "alveolar gas")
  expect_error(macRecoveryTime(w, s$patient$age, GAS_MAC_THRESHOLD, compartment = NA), "vessel-rich group")
})


test_that("the wash-in numbers the help page gives are the engine's", {
  # "with 2 per cent sevoflurane in 6 L/min of oxygen the end-tidal tension is
  # 1.38 per cent at two minutes and the vessel-rich group's 0.58"
  sim <- helpScenarioGasRun(helpScenarioById("sevoflurane-washin"))
  endTidal <- stats::approx(sim$timeLine, gasEndTidalShown(sim, "sevoflurane"), 2)$y
  brain <- sim$results[sim$results$Drug == "sevoflurane" & sim$results$Site == "Brain", ]
  expect_equal(round(endTidal, 2), 1.38)
  expect_equal(round(stats::approx(brain$Time, brain$Y, 2)$y, 2), 0.58)
})


test_that("in the app, the hover on an agent's panels uses the same words, and a click still finds the drug", {
  # The facet values are unchanged, so the hover and the click read the panel
  # as before; what the hover SAYS of the two lines is the strip's word.
  local_mocked_bindings(outputComments = function(...) invisible(NULL))
  gas <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation"), Time = "0",
                    Dose = c("6", "2", "6.2"), Units = c("L/min", "%", "L/min (FGC)"),
                    stringsAsFactors = FALSE)
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
      sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
      showCompartments = TRUE)
    session$env$setDoseTable(gas, timeFormat("minutes", "relative"))
    session$flushReact()
    plotted <- plotResultsOrNull()$plot
    expect_true(all(c("sevoflurane\n(%)", "sevoflurane Muscle\n(%)", "sevoflurane Fat\n(%)") %in%
                      levels(plotted$Wrap)))

    said <- xy_str(list(x = 5, y = 1, panelvar1 = "sevoflurane\n(%)"))
    expect_match(said, "sevoflurane end-tidal: [0-9.]+ %, VRG and brain: [0-9.]+ %")
    mac <- xy_str(list(x = 5, y = 1, panelvar1 = "MAC equivalents\n(age-adjusted)"))
    expect_match(mac, "MAC equivalents end-tidal: [0-9.]+, VRG and brain: [0-9.]+")
    muscle <- xy_str(list(x = 30, y = 0.1, panelvar1 = "sevoflurane Muscle\n(%)"))
    expect_match(muscle, "sevoflurane muscle: [0-9.]+ %")
    fat <- xy_str(list(x = 30, y = 0.01, panelvar1 = "sevoflurane Fat\n(%)"))
    expect_match(fat, "sevoflurane fat: [0-9.]+ %")
    expect_false(session$isClosed())
  })
})
