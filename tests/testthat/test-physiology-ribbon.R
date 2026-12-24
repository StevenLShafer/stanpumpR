# The physiology ribbon and the stepped threshold (R/physiologyRibbon.R;
# Shafer, 2026-11-24/25, Gemini's gas-engine audit of 2026-11-23, C-01)

ribbonRun <- function(physiology = NULL) {
  dt <- data.frame(Drug = "propofol", Time = c(0, 0), Dose = c(2, 100),
                   Units = c("mg/kg", "mcg/kg/min"))
  ev <- data.frame(Time = numeric(0), Event = character(0))
  simulateDrugsWithCovariates(dt, ev, 70, 170, 40, "male", maximum = 60,
                              plotRecovery = FALSE, physiology = physiology)
}
layerOf <- function(plot, geom)
  Filter(function(l) inherits(l$geom, geom), plot$plotObject$layers)

test_that("the ribbon runs from the nominal curve to the changed one, on the drawn line", {
  d <- data.frame(Drug = "x", Time = c(0, 1, 2, 3), Wrap = "x\n(u)",
                  Site = rep(c("Plasma", "Effect Site"), each = 4),
                  Y = c(0, 2, 3, 4, 0, 1, 2, 3))
  d$Time <- rep(0:3, 2)
  n <- list(x = list(results = data.frame(Time = rep(0:3, 2),
                                          Site = rep(c("Plasma", "Effect Site"), each = 4),
                                          Y = c(0, 1, 1.5, 2, 0, 0.5, 1, 1.5))))
  r <- physiologyRibbons(d, n, "x", "x\n(u)")
  # The effect-site line, drawn, carries it
  expect_equal(r$ymax, c(0, 1, 2, 3))
  expect_equal(r$ymin, c(0, 0.5, 1, 1.5))
  # The plasma line where the effect site is not drawn
  r <- physiologyRibbons(d[d$Site == "Plasma", ], n, "x", "x\n(u)")
  expect_equal(r$ymax, c(0, 2, 3, 4))
  expect_equal(r$ymin, c(0, 1, 1.5, 2))
  # A changed curve below the nominal one: the ribbon still runs between them
  low <- d
  low$Y <- low$Y / 4
  r <- physiologyRibbons(low, n, "x", "x\n(u)")
  expect_true(all(r$ymin <= r$ymax))
  expect_equal(r$ymax[2], 0.5)
  # No ribbon where the physiology changes nothing, nor without a nominal run
  same <- list(x = list(results = d))
  expect_equal(nrow(physiologyRibbons(d, same, "x", "x\n(u)")), 0)
  expect_equal(nrow(physiologyRibbons(d, NULL, "x", "x\n(u)")), 0)
  # A step at an event's repeated time is kept, the nominal curve read through it
  step <- data.frame(Drug = "x", Wrap = "x\n(u)", Site = "Effect Site",
                     Time = c(0, 1, 1, 2), Y = c(1, 1, 3, 3))
  nom <- list(x = list(results = data.frame(Time = c(0, 2), Site = "Effect Site", Y = c(1, 1))))
  r <- physiologyRibbons(step, nom, "x", "x\n(u)")
  expect_equal(r$Time, c(0, 1, 1, 2))
  expect_equal(r$ymax, c(1, 1, 3, 3))
})

test_that("a drug the physiology changes loses its band and gains the ribbon", {
  changed <- ribbonRun(c(liver = 0.3))
  nominal <- ribbonRun()
  plot <- function(nominal, ...)
    suppressMessages(simulationPlot(changed, data.frame(Time = numeric(0), Event = character(0)),
                                    getDrugDefaultsGlobal(), getEventDefaults(),
                                    xBreaks = seq(0, 60, 10), xLabels = seq(0, 60, 10),
                                    plasmaLinetype = "blank", effectsiteLinetype = "solid",
                                    typical = "Range", nominal = nominal, ...))
  p <- plot(nominal)
  ribbon <- layerOf(p, "GeomRibbon")
  expect_length(ribbon, 1)
  expect_equal(unique(ribbon[[1]]$data$Drug), "propofol")
  expect_true(all(ribbon[[1]]$data$ymax >= ribbon[[1]]$data$ymin))
  # The band (the first rectangle layer, drawn from the panel table) is gone
  bands <- Filter(function(l) "lowerTypical" %in% names(l$data), layerOf(p, "GeomRect"))
  expect_false(any(vapply(bands, function(l) "propofol" %in% l$data$Drug, TRUE)))
  # Without a nominal run: the band, no ribbon
  p0 <- plot(NULL)
  expect_length(layerOf(p0, "GeomRibbon"), 0)
  bands0 <- Filter(function(l) "lowerTypical" %in% names(l$data), layerOf(p0, "GeomRect"))
  expect_true(any(vapply(bands0, function(l) "propofol" %in% l$data$Drug, TRUE)))
  # Not under normalization
  expect_length(layerOf(plot(nominal, normalization = "Peak plasma"), "GeomRibbon"), 0)
  # On a log axis it stays above zero
  pl <- plot(nominal, logY = TRUE)
  expect_true(all(layerOf(pl, "GeomRibbon")[[1]]$data$ymin > 0))
})

test_that("a temperature event steps a potent gas's threshold line", {
  dt <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation", "sevoflurane"),
                   Time = c(0, 0, 0, 40), Dose = c(6, 2, 6, 0))
  ev <- data.frame(Time = 20, t(physiologyEventDecode("temperature=32")))
  sim <- simulateGases(dt, weight = 70, age = 40, maximum = 60, physiologyEvents = ev)
  w <- gasWashout(sim, dt[, c("Time", "Drug", "Dose")])
  entries <- gasDrugEntries(sim, dt, getDrugDefaultsGlobal(), 60, washout = w, age = 40)
  s <- entries$sevoflurane$endCeSteps
  expect_equal(s$Start, c(0, 20))
  at40 <- gasThresholdForAge("sevoflurane",
                             getDrugDefaultsGlobal()$endCe[getDrugDefaultsGlobal()$Drug == "sevoflurane"], 40)
  expect_equal(s$endCe, c(at40, gasThresholdForTemperature("sevoflurane", at40, 32)))
  expect_lt(s$endCe[2], s$endCe[1])
  # Without an event, one value
  sim0 <- simulateGases(dt, weight = 70, age = 40, maximum = 60)
  e0 <- gasDrugEntries(sim0, dt, getDrugDefaultsGlobal(), 60,
                       washout = gasWashout(sim0, dt[, c("Time", "Drug", "Dose")]), age = 40)
  expect_null(e0$sevoflurane$endCeSteps)
  # The rectangles the plot draws: one per step, inside the window
  r <- thresholdSteps(c("sevoflurane", "MAC"), c(0.18, 0.1),
                      list(sevoflurane = s), 0, 60)
  expect_equal(r$xmin, c(0, 20, 0))
  expect_equal(r$xmax, c(20, 60, 60))
  expect_equal(r$endCe, c(s$endCe, 0.1))
})

test_that("the app simulates the nominal drugs only while the physiology is off normal", {
  shiny::testServer(app_server, {
    session$setInputs(
      timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
      plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
      weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
      sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
      physiology_liver = 0, physiology_renal = 0, physiology_cardiac = 0, physiology_gi = 0,
      physiology_temperature = 37)
    dt <- doseTableInit[1, ]
    dt[1, ] <- list("propofol", "0", "2", "mg/kg")
    rownames(dt) <- NULL
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_null(nominalDrugs())
    applyPhysiologyInputs(session, physiology_liver = log10(0.3))
    session$flushReact()
    n <- nominalDrugs()
    expect_true("propofol" %in% names(n))
    # Its curve is the normal one: the same as the drawn curve at normal
    applyPhysiologyInputs(session, physiology_liver = 0)
    session$flushReact()
    normal <- drugs()$propofol$results
    site <- n$propofol$results$Site == "Effect Site"
    expect_equal(n$propofol$results$Y[site], normal$Y[normal$Site == "Effect Site"])
  })
})

test_that("a plot with no stepped threshold draws one per panel (no steps at all)", {
  r <- thresholdSteps(c("a", "b"), c(1, 2), list(), 0, 60)
  expect_equal(r$endCe, c(1, 2))
  expect_equal(r$xmax, c(60, 60))
})

test_that("the threshold steps are looked up by name, not an ordered factor's code", {
  # CodeRabbit on #940: simulationPlot() passes plotTable$Drug, an ordered
  # factor, and `[[` read its integer code
  d <- factor(c("MAC", "sevoflurane"), levels = c("MAC", "sevoflurane"), ordered = TRUE)
  s <- list(sevoflurane = data.frame(Start = c(0, 20), endCe = c(0.2, 0.15)))
  r <- thresholdSteps(d, c(0.1, 0.2), s, 0, 60)
  expect_equal(r$Drug, c("MAC", "sevoflurane", "sevoflurane"))
  expect_equal(r$endCe, c(0.1, 0.2, 0.15))
  # And through the plot: a temperature event with the time until threshold
  # shown stopped it with "subscript out of bounds"
  dt <- data.frame(Drug = c("oxygen", "sevoflurane", "ventilation", "sevoflurane"),
                   Time = c(0, 0, 0, 40), Dose = c(6, 2, 6, 0))
  ev <- data.frame(Time = 20, t(physiologyEventDecode("temperature=32")))
  sim <- simulateGases(dt, weight = 70, age = 40, maximum = 60, physiologyEvents = ev)
  entries <- gasDrugEntries(sim, dt, getDrugDefaultsGlobal(), 60,
                            washout = gasWashout(sim, dt[, c("Time", "Drug", "Dose")]), age = 40)
  p <- suppressMessages(simulationPlot(entries, data.frame(Time = numeric(0), Event = character(0)),
                                       getDrugDefaultsGlobal(), getEventDefaults(),
                                       xBreaks = seq(0, 60, 10), xLabels = seq(0, 60, 10),
                                       plasmaLinetype = "solid", effectsiteLinetype = "solid",
                                       typical = "Range", plotRecovery = TRUE))
  # The threshold layer (the band's layer carries endCe too, with lowerTypical)
  rects <- Filter(function(l) inherits(l$geom, "GeomRect") && "endCe" %in% names(l$data) &&
                    !"lowerTypical" %in% names(l$data), p$plotObject$layers)
  expect_length(rects, 1)
  sevo <- rects[[1]]$data[rects[[1]]$data$Drug == "sevoflurane", ]
  expect_equal(sevo$xmin, c(0, 20))
  expect_equal(sevo$endCe, entries$sevoflurane$endCeSteps$endCe)
})

test_that("a step both curves share draws no ribbon", {
  # CodeRabbit on #940: at a repeated time the nominal value after the step
  # was read for the row before it too
  d <- data.frame(Drug = "x", Wrap = "x\n(u)", Site = "Plasma",
                  Time = c(0, 1, 1, 2), Y = c(0, 0, 2, 1))
  expect_equal(nrow(physiologyRibbons(d, list(x = list(results = d)), "x", "x\n(u)")), 0)
  expect_equal(nominalStepMatched(d$Time, d$Y, d$Time), d$Y)
  # A step only the drawn curve has still reads the nominal curve through it
  expect_equal(nominalStepMatched(c(0, 2), c(1, 1), c(0, 1, 1, 2)), c(1, 1, 1, 1))
  # A step only the nominal curve has reads after it, as seriesStepAt() does
  expect_equal(nominalStepMatched(c(0, 1, 1, 2), c(0, 0, 2, 1), c(0, 1, 2)), c(0, 2, 1))
})

# Steven L. Shafer, 2026-11-29: "Someplace on the graph should be a legend for
# Grey (difference from nominal physiology)."
test_that("the ribbon is named in the plot's legend, and only while it is drawn", {
  changed <- ribbonRun(c(liver = 0.3))
  nominal <- ribbonRun()
  plot <- function(nominal)
    suppressMessages(simulationPlot(changed, data.frame(Time = numeric(0), Event = character(0)),
                                    getDrugDefaultsGlobal(), getEventDefaults(),
                                    xBreaks = seq(0, 60, 10), xLabels = seq(0, 60, 10),
                                    plasmaLinetype = "blank", effectsiteLinetype = "solid",
                                    typical = "Range", nominal = nominal))
  fillBreaks <- function(p)
    ggplot2::ggplot_build(p$plotObject)$plot$scales$get_scales("fill")$get_breaks()
  expect_equal(as.character(stats::na.omit(fillBreaks(plot(nominal)))), PHYSIOLOGY_RIBBON_LABEL)
  expect_length(stats::na.omit(fillBreaks(plot(NULL))), 0)
  # the ribbon is still its own grey
  built <- ggplot2::ggplot_build(plot(nominal)$plotObject)
  ribbonLayer <- which(vapply(built$plot$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1)))[1]
  expect_equal(unique(built$data[[ribbonLayer]]$fill), PHYSIOLOGY_RIBBON_FILL)
})

test_that("oxygen keeps its ribbon under its own line name", {
  # (since 2026-12-04 the panel draws the inspired oxygen alone)
  d <- data.frame(Drug = "oxygen", Wrap = "Inspired oxygen\n(%)",
                  Site = OXYGEN_SITES[["inspired"]], Time = 0:2, Y = c(60, 61, 62))
  nom <- list(oxygen = list(results = data.frame(
    Time = rep(0:2, 3), Site = rep(c("Plasma", "Effect Site", OXYGEN_SITES[["inspired"]]), each = 3),
    Y = c(90, 90, 90, 90, 90, 90, 65, 66, 67))))
  # on the inspired line, the nominal run's inspired series
  r <- physiologyRibbons(d, nom, "oxygen", "Inspired oxygen\n(%)")
  expect_equal(r$ymin, c(60, 61, 62))
  expect_equal(r$ymax, c(65, 66, 67))
})

# Shafer, 2026-12-04: at 32 C, with the Events panel ticked and no events,
# the Ventilation panel's band was drawn solid over its lines. The bands'
# alpha was an unnamed vector, read in the order of the bands drawn; the
# ribbon removed the changed drugs' bands, and a blood gas band took the
# Events panel's alpha of 1.
test_that("every band keeps its own transparency beside a ribbon and the Events panel", {
  dt <- applyGasTableRules(data.frame(Drug = c("sevoflurane", "ventilation"), Time = c(0, 0),
                                      Dose = c(2, NA), Units = c("%", "L/min (FGC)")), 60)
  g <- function(temperature) {
    s <- simulateGases(dt, weight = 60, age = 50, maximum = 60, height = 167.64, sex = "female",
                       temperature = temperature)
    gasDrugEntries(s, dt, maximum = 60, age = 50, bloodGases = "carbonDioxide")
  }
  ev <- data.frame(Time = numeric(0), Event = character(0))
  p <- suppressMessages(simulationPlot(g(32), ev, getDrugDefaultsGlobal(), getEventDefaults(),
                                       xBreaks = seq(0, 60, 10), xLabels = seq(0, 60, 10),
                                       plasmaLinetype = "blank", effectsiteLinetype = "solid",
                                       typical = "Range", nominal = g(37), plotEvents = TRUE))
  built <- ggplot2::ggplot_build(p$plotObject)
  bandLayer <- which(vapply(p$plotObject$layers, function(l)
    inherits(l$geom, "GeomRect") && "lowerTypical" %in% names(l$data), TRUE))[1]
  drugs <- as.character(p$plotObject$layers[[bandLayer]]$data$Drug)
  a <- stats::setNames(built$data[[bandLayer]]$alpha, drugs)
  expect_true(all(c("minuteVentilation", "carbonDioxide") %in% drugs))
  expect_true(all(a[drugs != PLOT_ID_EVENTS] == 0.2))
})


# The ribbon must differ from the drawn curve only in PHYSIOLOGY.  Until
# 2026-12-24 nominalDrugs() built its comparison run without the physiology
# events (drugPK(normalPhysiology = TRUE) passed physiologyEvents = NULL), so
# with any event after time 0 the drawn curve came from the event engine and
# the nominal one from the closed form; a drug the settings never touch then
# got a hairline ribbon of its own, which the panel's settings-aware note
# (physiologyMovedDrugs(), PR 1392) rightly called unchanged.
test_that("the nominal run keeps the event structure, so the ribbon is physiology alone", {
  liver <- replace(physiologyEventNormal(), "liver", 0.5)
  ET <- data.frame(
    Time = c(0, 60), Event = PHYSIOLOGY_EVENT_NAME,
    Settings = c(physiologyEventEncode(liver),
                 physiologyEventEncode(physiologyEventNormal())),
    stringsAsFactors = FALSE)
  events <- physiologyEventsAfterStart(physiologyEventsFrom(ET))
  expect_equal(nrow(events), 2L)

  # The helper keeps the times and normalizes the settings
  flat <- physiologyEventsAtNormal(events)
  expect_identical(flat$Time, events$Time)
  expect_equal(unname(flat$liver), c(1, 1))
  expect_equal(unname(events$liver), c(0.5, 1))
  for (f in PHYSIOLOGY_EVENT_FIELDS)
    expect_equal(unname(flat[[f]]), rep(unname(physiologyEventNormal()[[f]]), 2))
  # No rows, nothing to normalize
  none <- physiologyEventsFrom(NULL)
  expect_identical(physiologyEventsAtNormal(none), none)

  DT <- data.frame(Drug = c("fentanyl", "vancomycin"), Time = 0, Dose = 100,
                   Units = c("mcg", "mg"), stringsAsFactors = FALSE)
  run <- function(ev, phys) suppressMessages(simulateDrugsWithCovariates(
    dose = DT, events = ev, weight = 70, height = 170, age = 35, sex = "male",
    maximum = 180, plotRecovery = FALSE, physiology = phys))
  gap <- function(nom, drug) {
    a <- drawn[[drug]]$results; a <- a[a$Site == "Plasma" & !is.na(a$Y), c("Time", "Y")]
    n <- nom[[drug]]$results;   n <- n[n$Site == "Plasma" & !is.na(n$Y), c("Time", "Y")]
    y0 <- nominalStepMatched(n$Time, n$Y, a$Time)
    max(abs(a$Y - y0), na.rm = TRUE) / max(abs(c(a$Y, y0)), na.rm = TRUE)
  }

  drawn <- run(ET, physiologyEventInForce(physiologyEventsFrom(ET), 0)[names(PHYSIOLOGY_DEFAULT)])

  # What nominalDrugs() built before: no events at all.  The renally cleared
  # drug, whose clearance factor is exactly 1, still differed.
  before <- run(eventTableInit, PHYSIOLOGY_DEFAULT)
  expect_gt(gap(before, "vancomycin"), PHYSIOLOGY_RIBBON_TOLERANCE)
  expect_lt(gap(before, "vancomycin"), 0.01)

  # What it builds now: the same events with every setting normal.  The engine
  # path cancels, so an unmoved drug differs by nothing at all, while the
  # hepatically cleared one keeps its ribbon.
  ETflat <- ET; ETflat$Settings <- physiologyEventEncode(physiologyEventNormal())
  after <- run(ETflat, PHYSIOLOGY_DEFAULT)
  expect_equal(gap(after, "vancomycin"), 0)
  expect_gt(gap(after, "fentanyl"), 0.01)

  # And the panel agrees with the plot in both directions now
  pk <- recalculatePK(
    drugs = NULL, drugDefaults = getDrugDefaultsGlobal(), doseTable = DT,
    age = 35, weight = 70, height = 170, sex = "male",
    physiology = liver[names(PHYSIOLOGY_DEFAULT)], physiologyEvents = events)
  expect_equal(physiologyMovedDrugs(pk), "fentanyl")
})

test_that("physiologyEventPK() builds once per distinct state", {
  dd <- getDrugDefaultsGlobal()
  states <- function(liver) physiologyEventsFrom(data.frame(
    Time = c(0, 60, 120), Event = PHYSIOLOGY_EVENT_NAME,
    Settings = vapply(liver, function(v)
      physiologyEventEncode(replace(physiologyEventNormal(), "liver", v)), character(1)),
    stringsAsFactors = FALSE))
  built <- function(events) {
    n <- 0
    pk <- physiologyEventPK(function(p) {
      n <<- n + 1
      suppressMessages(getDrugPK(drug = "fentanyl", weight = 70, height = 170, age = 35,
                                 sex = "male", drugDefaults = dd, physiology = p))
    }, events)
    list(n = n, pk = pk)
  }
  # normal, 0.5, 1, 0.5: two distinct settings, "1" being normal
  a <- built(states(c(0.5, 1, 0.5)))
  expect_equal(a$n, 2)
  expect_equal(names(a$pk$PK),
               c("default", "default@physiology1", "default@physiology2",
                 "default@physiology3"))
  # The ribbon's nominal run: every state normal, so one build serves them all
  expect_equal(built(states(c(1, 1, 1)))$n, 1)
  # Sharing a build changes nothing: the merged sets are what separate builds
  # would have produced
  expect_equal(a$pk$PK[["default@physiology1"]], a$pk$PK[["default@physiology3"]])
  expect_equal(a$pk$PK[["default@physiology2"]], a$pk$PK[["default"]])
  expect_lt(a$pk$PK[["default@physiology1"]]$cl1, a$pk$PK[["default"]]$cl1)
})
