test_that("simulationPlot yields desired objects", {

  local_mocked_bindings(outputComments = function(...) {})

  doseTable <- data.frame(
    Drug = getDrugDefaultsGlobal(FALSE)$Drug[1],
    Time = 0,
    Dose = 1,
    Units = "mg"
  )

  eventTable <- data.frame(
    Time = 0,
    Event = "Event"
  )

  ## from server.R

  age <- 50
  weight <- 60
  height <- 66*2.54
  sex <- "female"

  plotMaximum <- 60
  plotRecovery <- TRUE
  plotEvents <- TRUE

  newDrugs <- recalculatePK(
    NULL,
    getDrugDefaultsGlobal(FALSE),
    doseTable,
    age, weight, height, sex
  )

  drugs <- processdoseTable(
    doseTable,
    eventTable,
    newDrugs,
    plotMaximum,
    plotRecovery
  )

  p <- simulationPlot(
    drugs = drugs,
    events = eventTable,
    drugDefaults = getDrugDefaultsGlobal(FALSE),
    eventDefaults = getEventDefaults(),
    plotEvents = plotEvents,
    plotRecovery = plotRecovery
  )

  expect_equal(names(p), c("plotObject","allResults","plotResults","plotHeight"))
})


# Hiding the plasma line must not hide a drug entirely.
#
# The default setting draws the effect site only.  A drug with no effect site
# -- a prodrug, or one whose potency has not been supplied -- has nothing in
# that series, so dropping its plasma rows too left it as an empty panel.
# Codeine, tramadol and desmetramadol all did this out of the box.

plotWith <- function(doseTable, plasmaLinetype, effectsiteLinetype = "solid") {
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  defaults <- getDrugDefaultsGlobal(FALSE)
  events <- data.frame(Time = numeric(0), Event = character(0))
  drugs <- processdoseTable(
    doseTable, events,
    recalculatePK(NULL, defaults, doseTable, 50, 70, 170, "male"),
    720, FALSE
  )
  simulationPlot(
    drugs = drugs, events = events,
    drugDefaults = defaults, eventDefaults = getEventDefaults(),
    plotEvents = FALSE, plotRecovery = FALSE,
    plasmaLinetype = plasmaLinetype, effectsiteLinetype = effectsiteLinetype
  )
}

drawnFor <- function(p, drug) {
  sum(as.character(p$plotResults$Drug) == drug & !is.na(p$plotResults$Y))
}


test_that("a drug with no effect site still draws when the plasma line is blank", {
  # tramadol has no effect site of its own and forms desmetramadol, which
  # has no potency supplied yet, so neither has an effect-site curve.
  DT <- data.frame(Drug = "tramadol", Time = 0, Dose = 100, Units = "mg PO")

  p <- plotWith(DT, plasmaLinetype = "blank")
  expect_gt(drawnFor(p, "tramadol"), 0)
  expect_gt(drawnFor(p, "desmetramadol"), 0)
  # and what is drawn is the plasma series, since there is nothing else
  tram <- p$plotResults[as.character(p$plotResults$Drug) == "tramadol", ]
  expect_true(all(as.character(tram$Site) == "Plasma"))
})


test_that("hiding the plasma line still hides it for drugs that have an effect site", {
  # The setting must keep working for everything else.
  DT <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")

  p <- plotWith(DT, plasmaLinetype = "blank")
  fent <- p$plotResults[as.character(p$plotResults$Drug) == "fentanyl", ]
  expect_gt(nrow(fent), 0)
  expect_false(any(as.character(fent$Site) == "Plasma"))
})


test_that("the two cases coexist in one plot", {
  DT <- data.frame(
    Drug  = c("tramadol", "fentanyl"),
    Time  = c(0, 0),
    Dose  = c(100, 100),
    Units = c("mg PO", "mcg")
  )
  p <- plotWith(DT, plasmaLinetype = "blank")

  # fentanyl shows effect site only, tramadol shows plasma only
  fent <- p$plotResults[as.character(p$plotResults$Drug) == "fentanyl", ]
  tram <- p$plotResults[as.character(p$plotResults$Drug) == "tramadol", ]
  expect_true(all(as.character(fent$Site) == "Effect Site"))
  expect_true(all(as.character(tram$Site) == "Plasma"))
  expect_gt(nrow(fent), 0)
  expect_gt(nrow(tram), 0)
})


test_that("blanking both lines returns an empty plot rather than erroring", {
  # The escape hatch has to keep working: asking for neither series draws
  # neither, rather than the prodrug rule forcing plasma back on.
  #
  # Nothing survives both filters, and simulationPlot answers "nothing to
  # plot" with NULL, as its own earlier zero-row guard does.  That guard runs
  # before the linetype filters and so never saw this case; until a drug
  # existed with only one of the two series, nothing exercised the path, and
  # the function errored on a zero-row assignment.  Reproducible on master.
  DT <- data.frame(Drug = "tramadol", Time = 0, Dose = 100, Units = "mg PO")
  expect_no_error(
    p <- plotWith(DT, plasmaLinetype = "blank", effectsiteLinetype = "blank")
  )
  expect_null(p)
})


test_that("blanking both lines is empty for an ordinary drug too", {
  # Not a prodrug problem: any single-drug table with both series blanked
  # reaches the same place.
  DT <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")
  expect_no_error(
    p <- plotWith(DT, plasmaLinetype = "blank", effectsiteLinetype = "blank")
  )
  expect_null(p)
})


# Time units (utils-time-display.R).  The plot is drawn in minutes whatever
# the display unit; the server passes the labels and the title in that unit,
# and the length of the simulation as xMaximum.  (Claude Code,
# 2026-10-07.)

simulatedFor <- function(doseTable, maximum, plotRecovery = FALSE) {
  local_mocked_bindings(outputComments = function(...) {})
  defaults <- getDrugDefaultsGlobal(FALSE)
  events <- data.frame(Time = numeric(0), Event = character(0))
  processdoseTable(
    doseTable, events,
    recalculatePK(NULL, defaults, doseTable, 50, 70, 170, "male"),
    maximum, plotRecovery
  )
}

plotIn <- function(drugs, ...) {
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  simulationPlot(
    drugs = drugs, events = data.frame(Time = numeric(0), Event = character(0)),
    drugDefaults = getDrugDefaultsGlobal(FALSE), eventDefaults = getEventDefaults(),
    plotEvents = FALSE, ...
  )
}


test_that("a weeks axis is labelled in weeks, its data still in minutes", {
  DT <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")
  maximum <- 52 * MINS_PER_WEEK                       # 524160 min
  xBreaks <- seq(0, maximum, by = 4 * MINS_PER_WEEK)  # every 4 weeks
  p <- plotIn(
    simulatedFor(DT, maximum),
    xBreaks = xBreaks,
    xLabels = axisTimeLabels(xBreaks, "weeks"),
    xAxisLabel = timeAxisTitle("weeks"),
    xMaximum = maximum
  )
  expect_no_warning(built <- ggplot2::ggplot_build(p$plotObject))
  expect_equal(p$plotObject$labels$x, "Time (weeks)")
  x <- built$layout$panel_params[[1]]$x
  expect_equal(x$breaks, xBreaks)
  expect_equal(x$get_labels(), as.character(seq(0, 52, by = 4)))
  expect_equal(built$layout$panel_params[[1]]$x.range, c(0, maximum))
  # The curve is in minutes and runs to the end of the plot
  expect_equal(max(p$plotResults$Time), maximum)
})


test_that("the axis runs to xMaximum when the tick step does not divide it", {
  # 365 days ticked every 30 days: the last tick is day 360, and the axis,
  # the typical band and everything held to the right-hand edge must still
  # reach day 365.
  DT <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")
  maximum <- 365 * MINS_PER_DAY                       # 525600 min
  xBreaks <- seq(0, maximum, by = 30 * MINS_PER_DAY)
  expect_equal(max(xBreaks), 360 * MINS_PER_DAY)
  drugs <- simulatedFor(DT, maximum)

  p <- plotIn(drugs, xBreaks = xBreaks, xLabels = axisTimeLabels(xBreaks, "days"),
              xAxisLabel = timeAxisTitle("days"), xMaximum = maximum, typical = "Mid")
  built <- ggplot2::ggplot_build(p$plotObject)
  expect_equal(built$layout$panel_params[[1]]$x.range, c(0, maximum))
  expect_equal(built$layout$panel_params[[1]]$x$get_labels(),
               as.character(seq(0, 360, by = 30)))
  band <- Filter(function(d) "xmax" %in% names(d), built$data)
  expect_gt(length(band), 0)
  expect_true(all(vapply(band, function(d) all(d$xmax == maximum), logical(1))))

  # Without xMaximum the last break is the end, as it always was
  p <- plotIn(drugs, xBreaks = xBreaks, xLabels = axisTimeLabels(xBreaks, "days"))
  built <- ggplot2::ggplot_build(p$plotObject)
  expect_equal(built$layout$panel_params[[1]]$x.range, c(0, 360 * MINS_PER_DAY))
})


test_that("the default axis is unchanged", {
  # Callers that pass nothing still get 0-60 minutes, ticked every 10
  DT <- data.frame(Drug = "fentanyl", Time = 0, Dose = 100, Units = "mcg")
  p <- plotIn(simulatedFor(DT, 60))
  built <- ggplot2::ggplot_build(p$plotObject)
  expect_equal(built$layout$panel_params[[1]]$x.range, c(0, 60))
  expect_equal(built$layout$panel_params[[1]]$x$breaks, seq(0, 60, by = 10))
  expect_equal(p$plotObject$labels$x, "Time (Minutes)")
})


test_that("each panel's time-until-threshold labels are in a unit that suits it", {
  # Three drugs whose times until threshold differ by orders of magnitude:
  # remifentanil recovers in minutes; enough fentanyl stays above its
  # threshold past the one-day horizon (labels in hours); enough vancomycin,
  # timed on its plasma, past the one-week horizon (labels in days).
  DT <- data.frame(Drug = c("remifentanil", "fentanyl", "vancomycin"), Time = 0,
                   Dose = c(1, 20000, 100000), Units = c("mcg/kg", "mcg", "mg"))
  drugs <- simulatedFor(DT, 60, plotRecovery = TRUE)
  expect_lt(drugs$remifentanil$max$Recovery, 2 * MINS_PER_HOUR)
  expect_equal(drugs$fentanyl$max$Recovery, MINS_PER_DAY)
  expect_equal(drugs$vancomycin$max$Recovery, MINS_PER_WEEK)

  p <- plotIn(drugs, plotRecovery = TRUE)
  expect_no_warning(built <- ggplot2::ggplot_build(p$plotObject))

  labelLayer <- Filter(function(l) inherits(l$geom, "GeomText") &&
                         "new" %in% names(l$data) &&
                         !any(grepl("Threshold", l$data$new)),
                       p$plotObject$layers)
  expect_length(labelLayer, 1)
  labels <- labelLayer[[1]]$data
  labelsOf <- function(drug) labels$new[labels$Drug == drug]
  valueOf  <- function(s) as.numeric(sub(" .*$", "", s))

  expect_true(all(grepl(" min$", labelsOf("remifentanil"))))
  expect_true(all(grepl(" h$",   labelsOf("fentanyl"))))
  expect_true(all(grepl(" d$",   labelsOf("vancomycin"))))

  # Whole numbers of the unit, the top one covering the horizon: 24 h, 7 d
  for (drug in c("remifentanil", "fentanyl", "vancomycin")) {
    v <- valueOf(labelsOf(drug))
    expect_equal(v, round(v))
  }
  expect_gte(max(valueOf(labelsOf("fentanyl"))), 24)
  expect_gte(max(valueOf(labelsOf("vancomycin"))), 7)

  # The line is drawn against those labels: vancomycin sits at the horizon,
  # 7 days, which is 7 / top of the way up to the top label's height.
  recoveryLine <- built$data[[length(built$data)]]
  vanco <- labels[labels$Drug == "vancomycin", ]
  top <- max(valueOf(vanco$new))
  panel <- match(unique(as.character(vanco$Wrap)), levels(p$plotResults$Wrap))
  y <- recoveryLine$y[as.integer(recoveryLine$PANEL) == panel]
  expect_gt(length(y), 0)
  expect_equal(unique(signif(y, 10)), signif(7 / top * max(vanco$y), 10))
})


test_that("the time until threshold does not set a concentration panel's height", {
  # The engines return the time until threshold as "Recovery" rows in minutes.
  # They used to be drawn as a dotted line on the concentration axis, so a
  # 250 mcg fentanyl bolus, whose effect site peaks near 5 ng/ml, had a panel
  # reaching 84 "ng/ml" and a flattened curve; a plasma-timed drug whose time
  # runs to days (amiodarone) was flattened entirely.  The overlay is drawn
  # from equiSpace, scaled to the panel; the raw rows stay in plotResults.
  DT <- data.frame(Drug = c("fentanyl", "vancomycin"), Time = 0,
                   Dose = c(250, 1000), Units = c("mcg", "mg"))
  drugs <- simulatedFor(DT, 1440, plotRecovery = TRUE)
  p <- plotIn(drugs, plotRecovery = TRUE, plasmaLinetype = "blank", effectsiteLinetype = "solid",
              xBreaks = seq(0, 1440, 240), xLabels = seq(0, 1440, 240))
  expect_true(any(p$plotResults$Site == "Recovery"))
  built <- ggplot2::ggplot_build(p$plotObject)
  lineSites <- unique(as.character(built$plot$layers[[1]]$data$Site))
  expect_false("Recovery" %in% lineSites)
  ranges <- vapply(built$layout$panel_params, function(pp) max(pp$y.range), numeric(1))
  ceMax  <- max(drugs$fentanyl$wide$`Effect Site`, na.rm = TRUE)
  cpMax  <- max(drugs$vancomycin$wide$Plasma)
  expect_lt(ranges[1], 1.2 * ceMax)
  expect_lt(ranges[2], 1.2 * cpMax)
})

test_that("seriesFromMinimum cuts each series at the window's start, with a point there", {
  df <- data.frame(Drug = rep(c("a", "b"), each = 4), Site = "Plasma",
                   Time = rep(c(0, 10, 20, 30), 2), Y = c(0, 10, 20, 30, 5, 5, 0, 0))
  out <- seriesFromMinimum(df, 15, by = c("Drug", "Site"))
  expect_equal(out$Time[out$Drug == "a"], c(15, 20, 30))
  expect_equal(out$Y[out$Drug == "a"], c(15, 20, 30))      # interpolated
  expect_equal(out$Y[out$Drug == "b"], c(2.5, 0, 0))
  # a step series holds the value in force
  step <- seriesFromMinimum(df, 15, by = "Drug", step = TRUE)
  expect_equal(step$Y[step$Drug == "a"], c(10, 20, 30))
  # a point at the start is kept as it is; a window from 0 changes nothing
  expect_equal(seriesFromMinimum(df, 10, by = "Drug")$Time[1:3], c(10, 20, 30))
  expect_identical(seriesFromMinimum(df, 0, by = "Drug"), df)
  # another column for Y
  rec <- data.frame(Drug = "a", Time = c(0, 10), Recovery = c(4, 8))
  expect_equal(seriesFromMinimum(rec, 5, by = "Drug", y = "Recovery")$Recovery, c(6, 8))
})

test_that("a plot from Min time draws only the window and scales to it", {
  local_mocked_bindings(outputComments = function(...) {})
  dd <- getDrugDefaultsGlobal(FALSE)
  # A large bolus early, a small one in the window: the window's panel must
  # be scaled to the small one, not to the peak before the window
  doseTable <- data.frame(Drug = "fentanyl", Time = c(0, 400), Dose = c(500, 10), Units = "mcg")
  events <- data.frame(Time = double(), Event = character())
  drugs <- processdoseTable(doseTable, events,
                            recalculatePK(NULL, dd, doseTable, 50, 70, 170, "male"),
                            480, FALSE, plotMinimum = 360)
  p <- simulationPlot(drugs = drugs, events = events, drugDefaults = dd,
                      eventDefaults = getEventDefaults(),
                      xBreaks = axisTimeBreaks(360, 480, 15), xLabels = axisTimeBreaks(360, 480, 15),
                      xMinimum = 360, xMaximum = 480, plasmaLinetype = "solid",
                      effectsiteLinetype = "solid", typical = "none")
  built <- ggplot2::ggplot_build(p$plotObject)
  lines <- built$data[[1]]
  expect_equal(min(lines$x), 360)
  expect_equal(built$layout$panel_params[[1]]$x.range, c(360, 480))
  inWindow <- p$allResults[p$allResults$Time >= 360 & p$allResults$Site %in% c("Plasma", "Effect Site"), ]
  expect_lte(max(lines$y), max(inWindow$Y) + 1e-9)
  # the whole run is still returned
  expect_equal(min(p$plotResults$Time), 0)
})


# Two layout defects seen on a plot of eighteen sedatives and opioids
# (2026-11-02): the legend, centred in the right margin of a tall plot, sat on
# the "<- Threshold" labels the time until threshold writes past each panel's
# right edge; and the 18 pt strip labels were clipped to the panel height, so
# "dexmedetomidine" and "remifentanil" lost their ends.

test_that("the legend clears the threshold labels when the time until threshold is drawn", {
  doseTable <- data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg")
  defaults <- getDrugDefaultsGlobal(FALSE)
  events <- data.frame(Time = numeric(0), Event = character(0))
  local_mocked_bindings(outputComments = function(...) {})
  drugs <- processdoseTable(doseTable, events,
    recalculatePK(NULL, defaults, doseTable, 50, 70, 170, "male"), 60, TRUE)
  plotAt <- function(recovery) simulationPlot(drugs = drugs, events = events,
    drugDefaults = defaults, eventDefaults = getEventDefaults(),
    plotRecovery = recovery)$plotObject
  spacing <- function(p) as.numeric(p$theme$legend.box.spacing)
  # ggplot's default 11 pt without the labels; past them with
  expect_equal(spacing(plotAt(FALSE)), 11)
  expect_equal(spacing(plotAt(TRUE)), 11 + THRESHOLD_LABEL_PT)
  # and the panels lose none of their height for it: the same width is taken
  # out of the width the aspect ratio is computed on (800 - 200 - 74.7 px)
  expect_equal(plotAt(FALSE)$theme$aspect.ratio, 150 / 600)
  expect_equal(plotAt(TRUE)$theme$aspect.ratio,
               150 / (600 - THRESHOLD_LABEL_PT))
})

test_that("strip text shrinks only as far as the longest name needs to fit the panel", {
  label <- function(drug) paste0(drug, "\n(ng/ml)")
  # A short name keeps the 18 pt the strips always had, even on the shortest
  # panel the Y axis height allows (renderPlot() draws at 72 dpi, so the
  # sizes in points are pixels)
  expect_equal(stripTextSize(label("propofol"), 150, 150 / 600, 800),
               STRIP_TEXT_MAX_SIZE)
  # A long one keeps it where it fits, at 1200 px wide and a Y axis height of
  # 200, and is made smaller where it does not, enough for its length to fit:
  # 800 px wide at 150 gives a panel 128 px tall
  expect_equal(stripTextSize(label("dexmedetomidine"), 200, 200 / 1000, 1200),
               STRIP_TEXT_MAX_SIZE)
  size <- stripTextSize(label("dexmedetomidine"), 150, 150 / 600, 800)
  expect_lt(size, STRIP_TEXT_MAX_SIZE)
  expect_lte(nchar("dexmedetomidine") * STRIP_CHAR_EM * size, 150 - PANEL_SPACING_PX)
  # It is the longest line of all the strips that sets the size
  expect_equal(
    stripTextSize(c(label("propofol"), label("dexmedetomidine")), 150, 150 / 600, 800),
    size)
  # Never below the floor, however narrow
  expect_equal(stripTextSize(label("dexmedetomidine"), 150, 150 / 100, 300),
               STRIP_TEXT_MIN_SIZE)
})

test_that("a name too long for its panel at the smallest strip size is broken onto more lines", {
  # 800 px wide at a Y axis height of 150: a 128 px panel holds 20 characters
  # at STRIP_TEXT_MIN_SIZE
  panelPx <- stripPanelPx(150, 150 / 600, 800)
  expect_equal(panelPx, 150 - PANEL_SPACING_PX)
  maxChars <- stripLineChars(panelPx)
  expect_equal(maxChars, 20)
  # Broken where a camel-case word starts, packed greedily; the units line and
  # names that fit are left alone
  label <- "levodopaEntacaponeIntestinalGel\n(mcg/ml)"
  wrapped <- wrapStripLabel(c(label, "propofol\n(mcg/ml)", "% MEAC"), maxChars)
  expect_equal(wrapped, c("levodopaEntacapone\nIntestinalGel\n(mcg/ml)",
                          "propofol\n(mcg/ml)", "% MEAC"))
  # and at spaces
  expect_equal(wrapStripLabel("aaaa bbbb cccc dddd eeee", 10),
               "aaaa bbbb\ncccc dddd\neeee")
  # A single word longer than the line keeps its own line, never cut
  expect_equal(wrapStripLabel("abcdefghijklmnopqrstuvwxyz", 10),
               "abcdefghijklmnopqrstuvwxyz")
  # Once broken, every line fits the panel at the size stripTextSize() gives
  size <- stripTextSize(wrapped, 150, 150 / 600, 800)
  expect_gte(size, STRIP_TEXT_MIN_SIZE)
  lines <- unlist(strsplit(wrapped, "\n", fixed = TRUE))
  expect_lte(max(nchar(lines)) * STRIP_CHAR_EM * size, panelPx)
})
# A panel that carries no drug concentration must carry no band.
#
# Every synthetic panel's row of plotTable is made by copying the FIRST drug's
# row (newplotTable <- plotTable[1, ]) and overwriting the fields that differ.
# The band is computed from `typical` further down (bands$midLow is typical
# * 0.95), so a row that keeps the copied value is given that drug's band.  On
# the Events panel the band is drawn in white and cannot be seen, but it still
# sets the panel's scale: with propofol first the panel ran from 0 to 3.15
# where it is meant to run from 0 to 1, and the four rows of event labels that
# eventLabelY() places at 0.875 down to 0.125 were squeezed into its bottom
# third, where they overlapped.  The interaction panel had it too, so a
# probability was drawn from 0 to 3 with a band at 3.
test_that("the Events and interaction panels keep their own 0 to 1 scale", {

  local_mocked_bindings(outputComments = function(...) {})

  # propofol first, so the copied row carries a band of 2.5 to 4 mcg/mL
  doseTable <- data.frame(
    Drug  = c("propofol", "remifentanil"),
    Time  = c(0, 0),
    Dose  = c(2, 1),
    Units = c("mg/kg", "mcg/kg"),
    stringsAsFactors = FALSE
  )
  eventTable <- data.frame(
    Time  = c(0, 5, 10, 15, 20),
    Event = c("Induction", "Intubation", "Incision", "Closing", "Extubation"),
    stringsAsFactors = FALSE
  )

  newDrugs <- recalculatePK(NULL, getDrugDefaultsGlobal(FALSE), doseTable,
                            35, 70, 170, "male")
  drugs <- processdoseTable(doseTable, eventTable, newDrugs, 30, FALSE)
  p <- simulationPlot(
    drugs         = drugs,
    events        = eventTable,
    drugDefaults  = getDrugDefaultsGlobal(FALSE),
    eventDefaults = getEventDefaults(),
    plotEvents    = TRUE,
    plotInteraction = TRUE
  )

  # The first drug really does carry a band well outside 0 to 1, or the test
  # would pass whether or not the row was cleared
  dd <- getDrugDefaultsGlobal(FALSE)
  expect_gt(dd$Typical[dd$Drug == "propofol"], 1)

  built <- ggplot2::ggplot_build(p$plotObject)
  panelOf <- function(wrap) {
    k <- which(as.character(built$layout$layout$Wrap) == wrap)
    expect_length(k, 1)
    built$layout$panel_params[[k]]$y.range
  }

  # 0 to 1 with ggplot's 5% expansion either way.  Before the fix both were
  # -0.1575 to 3.3075, the first drug's band of 2.85 to 3.15 expanded.
  expect_equal(panelOf(PLOT_NAME_EVENTS), c(-0.05, 1.05), tolerance = 1e-8)
  expect_equal(panelOf(PLOT_NAME_INTERACTION), c(-0.05, 1.05), tolerance = 1e-8)

  # Every row of the four event labels is inside the panel and the rows are
  # far enough apart to be read: eventLabelY() spaces them by
  # EVENT_LABEL_ROW_SPACING of a panel that is one unit tall.
  y <- eventLabelY(nrow(eventTable))
  expect_true(all(y > 0 & y < 1))
  expect_equal(min(diff(sort(unique(y)))), EVENT_LABEL_ROW_SPACING)
})
