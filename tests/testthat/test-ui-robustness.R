# The limits and guards added after the production UI review of 2026-10-31
# (an external audit replayed bookmark URLs against the app): an empty dose
# table, a schedule that expands past MAX_SCHEDULED_DOSES, a plot taller than
# MAX_PLOT_HEIGHT, the recovery labels of many panels, a bookmark longer than
# the server accepts, a Drug Library entry the plot cannot use, and the model
# guards for a 249 kg or 360 kg patient.  Drafted by Claude Code, 2026-10-31.

test_that("an empty dose table becomes one blank row, and can be drawn", {
  row <- blankDoseTableRow(doseTableBlank[0, ])
  expect_equal(nrow(row), 1L)
  expect_equal(names(row), names(doseTableBlank))
  expect_true(all(unlist(row) == ""))
  msg <- doseGridRowsMessage(row, timeFormat("minutes", "relative"), 0)
  expect_length(msg$rows, 1L)               # one row of four cells, as the grid draws it
  expect_length(msg$rows[[1]], 4L)
})

test_that("scheduledDoseCount counts the repeats without building them", {
  dt <- data.frame(
    Drug = c("acetaminophen", "gabapentin", "oxycodone", "ibuprofen", "hydrocodone", "cefazolin", "pregabalin", "morphine"),
    Time = 0, Dose = 10,
    Units = c("mg PO q4h", "mg PO q4h", "mg PO q4h", "mg PO q4h", "mg PO q4h", "mg q4h", "mg PO q4h", "mg PO tablet q4h"),
    stringsAsFactors = FALSE
  )
  weeks52 <- 52 * MINS_PER_WEEK
  n <- scheduledDoseCount(dt, weeks52)
  built <- sum(vapply(unique(dt$Drug), function(d) {
    nrow(expandScheduledDoses(dt[dt$Drug == d, ], weeks52)$scheduled)
  }, numeric(1)))
  expect_equal(n, built)
  expect_gt(n, MAX_SCHEDULED_DOSES)                       # the case that disconnected
  expect_lt(scheduledDoseCount(dt[1:3, ], weeks52), MAX_SCHEDULED_DOSES)   # the one that drew
  expect_equal(scheduledDoseCount(dt, 60), 0L)            # no repeat within an hour
  expect_equal(scheduledDoseCount(doseTableInit[1:6, ], weeks52), 0L)
  expect_equal(scheduledDoseCount(NULL, weeks52), 0L)
})

test_that("a plot taller than the graphics device draws is refused with a message", {
  dd <- getDrugDefaultsGlobal()
  dt <- data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg", stringsAsFactors = FALSE)
  pk <- recalculatePK(NULL, dd, dt, age = 40, weight = 70, height = 170, sex = "male")
  sim <- processdoseTable(dt, eventTableInit, pk, 60, FALSE)
  draw <- function(yAxisHeight, pixelRatio = 1) simulationPlot(
    drugs = sim, events = eventTableInit, drugDefaults = dd, eventDefaults = getEventDefaults(),
    xBreaks = 0:6 * 10, xLabels = 0:6 * 10, xAxisLabel = "Time (minutes)", xMinimum = 0, xMaximum = 60,
    plasmaLinetype = "blank", effectsiteLinetype = "solid", normalization = NORMALIZE_NONE,
    plotCompartments = TRUE, typical = "Range", yAxisHeight = yAxisHeight, width = 1200,
    pixelRatio = pixelRatio
  )
  expect_s3_class(draw(200)$plotObject, "ggplot")
  # the devices' own limits
  expect_true(maxPlotDevicePixels() %in% c(MAX_PLOT_DEVICE_PIXELS_RAGG, MAX_PLOT_DEVICE_PIXELS_CAIRO))
  withr::with_options(list(shiny.useragg = FALSE),
                      expect_equal(maxPlotDevicePixels(), MAX_PLOT_DEVICE_PIXELS_CAIRO))
  # propofol with its compartments is three panels: 650 px at 200
  local_mocked_bindings(maxPlotDevicePixels = function() 1000L)
  expect_s3_class(draw(200)$plotObject, "ggplot")
  expect_error(draw(200, pixelRatio = 2), "650 pixels tall, more than the 500 the graphics device can draw on a screen of pixel ratio 2")
  expect_error(draw(350), "1,100 pixels tall, more than the 1,000 the graphics device can draw")
})

test_that("the recovery labels are not limited to 100 rows", {
  dd <- getDrugDefaultsGlobal()
  drugs <- dd$Drug[dd$Category %in% c("Hypnotics and sedatives", "Opioids")]
  units <- vapply(drugs, function(d) unlist(dd$Units[dd$Drug == d])[1], character(1))
  dt <- data.frame(Drug = drugs, Time = 0, Dose = 500, Units = units, stringsAsFactors = FALSE)
  dt <- dt[grepl("^(mg|mcg)( PO)?$", dt$Units), ]
  expect_gt(nrow(dt), 20)
  pk <- recalculatePK(NULL, dd, dt, age = 40, weight = 70, height = 170, sex = "male")
  sim <- processdoseTable(dt, eventTableInit, pk, 60, TRUE)
  p <- simulationPlot(
    drugs = sim, events = eventTableInit, drugDefaults = dd, eventDefaults = getEventDefaults(),
    xBreaks = 0:6 * 10, xLabels = 0:6 * 10, xAxisLabel = "Time (minutes)", xMinimum = 0, xMaximum = 60,
    plasmaLinetype = "blank", effectsiteLinetype = "solid", normalization = NORMALIZE_NONE,
    plotRecovery = TRUE, typical = "Range", yAxisHeight = 200, width = 1200
  )
  labels <- Filter(function(l) is.data.frame(l$data) && "new" %in% names(l$data), p$plotObject$layers)
  expect_gt(max(vapply(labels, function(l) nrow(l$data), integer(1))), 100)
})

test_that("a bookmark carries only the thresholds that were edited", {
  dd <- getDrugDefaultsGlobal()
  expect_null(changedThresholds(dd))
  edited <- dd
  edited$endCe[edited$Drug == "propofol"] <- 2.5
  edited$endCe[edited$Drug == "fentanyl"] <- 0
  saved <- changedThresholds(edited)
  expect_equal(saved, c(propofol = 2.5, fentanyl = 0))
  restored <- restoreThresholds(dd, saved)$drugDefaults
  expect_equal(restored$endCe, edited$endCe)
  # an old bookmark's full column still restores
  full <- stats::setNames(edited$endCe, edited$Drug)
  expect_equal(restoreThresholds(dd, full)$drugDefaults$endCe, edited$endCe)
  # an entry that is not a finite number leaves the drug's value and the MAC default alone
  kept <- restoreThresholds(dd, c(propofol = Inf, fentanyl = NA, morphine = -1), Inf)
  expect_equal(kept$drugDefaults$endCe, dd$endCe)
  expect_equal(kept$macThreshold, GAS_MAC_THRESHOLD)
})

test_that("the Drug Library refuses a colour ggplot cannot read and units the dose table does not accept", {
  dd <- getDrugDefaultsGlobal()
  expect_length(drugLibraryProblems(dd, dd), 0)
  edited <- dd
  i <- which(edited$Drug == "propofol")
  edited$Color[i] <- "notacolor"
  edited$Units[[i]] <- c(edited$Units[[i]], "bogus")
  problems <- drugLibraryProblems(edited, dd)
  expect_length(problems, 2)
  expect_match(problems[1], "propofol: \"notacolor\"")
  expect_match(problems[2], "propofol: \"bogus\"")
  # a valid change passes
  edited <- dd
  edited$Color[i] <- "#123456"
  edited$Units[[i]] <- c("mg", "mcg/kg/min")
  expect_length(drugLibraryProblems(edited, dd), 0)
  # a list typed with spaces after the commas is offered without them, so the
  # unit the dropdown offers is the unit the dose table accepts
  expect_equal(unlist(drugUnitsExpand("mg, mcg/kg/min ,mg PO")), c("mg", "mcg/kg/min", "mg PO"))
  # an emptied list, or a blank between commas, is refused; a trailing comma is not
  for (typed in c("", "   ", "mg, ,mcg")) {
    edited <- dd
    edited$Units[[i]] <- drugUnitsExpand(typed)[[1]]
    expect_match(drugLibraryProblems(edited, dd), "at least one unit, with none left blank", all = FALSE,
                 info = deparse(typed))
  }
  # (keeping propofol's bolus and infusion units, which a Units edit may not
  # take away: Carbon's second UI audit, 2026-11-15, G7)
  edited <- dd
  edited$Units[[i]] <- drugUnitsExpand("mg, mcg/kg/min,")[[1]]
  expect_length(drugLibraryProblems(edited, dd), 0)
  expect_true(isValidColor("steelblue"))
  expect_false(isValidColor(""))
  expect_false(isValidColor(NA_character_))
  # a non-numeric Lower/Upper/Typical/MEAC entry is refused, not silently
  # erased to NA (production audit, 2026-11-01)
  edited <- dd
  edited$Lower[i] <- "bogus"
  problems <- drugLibraryProblems(edited, dd)
  expect_length(problems, 1)
  expect_match(problems, "propofol Lower: \"bogus\"")
  # a negative number is refused too
  edited <- dd
  edited$MEAC[i] <- -1
  expect_match(drugLibraryProblems(edited, dd), "propofol MEAC: \"-1\"", all = FALSE)
  # clearing a threshold to blank is a legitimate "no band" state, not refused
  edited <- dd
  edited$Upper[i] <- NA
  expect_length(drugLibraryProblems(edited, dd), 0)
  # a valid numeric edit passes
  edited <- dd
  edited$Typical[i] <- 3.1
  expect_length(drugLibraryProblems(edited, dd), 0)
})

test_that("a Drug Library threshold typed as text reaches the check through the grid", {
  # A numeric threshold column would hand back NA for "bogus", the same as a
  # cleared cell; the grid's threshold columns are text (drugLibraryGridColumns()),
  # and tableGridRead() hands every cell back as typed.
  dd <- getDrugDefaultsGlobal()
  shown <- drugLibraryGridData(dd)
  columns <- drugLibraryGridColumns(shown)
  # what the browser sends back: each row an array, null for a blank cell
  rows <- lapply(seq_len(nrow(shown)), function(r) {
    lapply(unname(as.list(shown[r, ])), function(v) if (is.na(v)) NULL else v)
  })
  read <- function(rows) tableGridRead(tableGridInputValue(rows), columns, maxRows = nrow(dd))
  i <- which(shown$Drug == "propofol")
  lower <- match("Lower", names(shown))
  untouched <- read(rows)
  expect_length(drugLibraryProblems(untouched, dd), 0)
  expect_equal(as.numeric(untouched$Lower), dd$Lower)
  expect_equal(as.numeric(untouched$MEAC), dd$MEAC)
  rows[[i]][[lower]] <- "bogus"
  edited <- read(rows)
  expect_identical(edited$Lower[i], "bogus")
  expect_match(drugLibraryProblems(edited, dd), "propofol Lower: \"bogus\"")
  # a cleared cell is still a legitimate "no band", not an error
  rows[[i]][lower] <- list(NULL)
  expect_length(drugLibraryProblems(read(rows), dd), 0)
})

test_that("the James lean body mass is held at its peak past the peak", {
  weights <- seq(40, 500, by = 10)
  capped <- vapply(weights, lbmJamesCapped, numeric(1), height = 170, sex = "male")
  expect_true(all(diff(capped) >= 0))
  expect_true(all(capped > 0))
  # unchanged below the peak (BMI 43 for a man)
  expect_equal(lbmJamesCapped(100, 170, "male"), lbmJames(100, 170, "male"))
  expect_equal(lbmJamesCapped(60, 160, "female"), lbmJames(60, 160, "female"))
  # the patients the review found: a curve, not NaN or a negative volume
  pk <- istradefylline(249, 170, 40, "male", adjustToFFM = FALSE)$PK$default
  expect_true(all(is.finite(unlist(pk[c("v1", "v2", "cl1", "cl2")]))))
  expect_true(pk$cl1 > 0)
  expect_true(all(is.finite(unlist(tolcapone(400, 170, 40, "male", adjustToFFM = FALSE)$PK$default[c("v1", "cl1")]))))
})

test_that("sugammadex keeps a positive central volume in the heaviest patient", {
  heavy <- sugammadex(360, 170, 40, "male", adjustToFFM = FALSE)$PK$default
  expect_gt(heavy$v1, 0)
  expect_true(all(is.finite(unlist(heavy[c("v1", "v2", "cl1", "cl2")]))))
  # nothing changes below the cap
  expect_equal(sugammadex(150, 170, 40, "male", adjustToFFM = FALSE)$PK$default$v1,
               4.42 * (1 - 0.00354 * (150 - 74.5)) * (150 / 70))
  # above it the linear term is held at the cap; the (W / 70) scale is not
  expect_equal(sugammadex(250, 170, 40, "male", adjustToFFM = FALSE)$PK$default$v1,
               4.42 * (1 - 0.00354 * (SUGAMMADEX_WEIGHT_CAP - 74.5)) * (250 / 70))
})

test_that("every library model gives a curve at the extremes of the Patient Profile", {
  # The sweep in test-pk-finite-guard.R stops at 250 kg and 190 cm; the review
  # reached 249 kg at 170 cm and 360 kg.
  dd <- getDrugDefaultsGlobal()
  drugs <- dd$Drug[!is.na(dd$Category) & vapply(dd$Drug, function(d) exists(d, mode = "function"), logical(1))]
  for (d in drugs) for (w in c(249, 360, 500)) for (ffm in c(TRUE, FALSE)) {
    r <- tryCatch({ getDrugPK(d, w, 170, 40, "male", adjustToFFM = ffm); "ok" },
                  error = function(e) conditionMessage(e))
    expect_identical(r, "ok", info = paste(d, w, "kg, adjustToFFM", ffm))
  }
})

test_that("a scheduled dose of 0 for a transit-chain drug simulates", {
  # Among the 200 startup drugs at their startup dose of 0, opicapone's
  # "0 mg PO qd" stopped processdoseTable() with "missing value where
  # TRUE/FALSE needed" (liftCompartments()), and the whole plot was blank.
  dd <- getDrugDefaultsGlobal()
  rows <- data.frame(Drug = "opicapone", Time = 0, Dose = 0, Units = "mg PO qd", stringsAsFactors = FALSE)
  pk <- recalculatePK(NULL, dd, rows, age = 50, weight = 60, height = 168, sex = "female")
  sim <- processdoseTable(rows, eventTableInit, pk, 60, FALSE)
  expect_gt(nrow(sim$opicapone$results), 0)
  expect_true(all(sim$opicapone$results$Y == 0 | is.na(sim$opicapone$results$Y)))
  expect_equal(oralSaturationFraction(c(0, 50), list(form = "power", Dref = 50, exponent = -0.225)), c(1, 1))
  rows$Dose <- 50
  pk <- recalculatePK(NULL, dd, rows, age = 50, weight = 60, height = 168, sex = "female")
  sim <- processdoseTable(rows, eventTableInit, pk, 60, FALSE)
  expect_true("Depot" %in% names(sim$opicapone$compartments))
})

test_that("a bookmark longer than the server accepts is not put in the address bar", {
  short <- paste0("https://example.org/app/?_inputs_&", strrep("a", 100))
  expect_equal(bookmarkForAddressBar(short), list(url = short, problem = NULL))
  long <- paste0("https://example.org/app/?_inputs_&", strrep("a", MAX_BOOKMARK_URL_CHARS))
  link <- bookmarkForAddressBar(long)
  expect_equal(link$url, "https://example.org/app/")
  expect_match(link$problem, "too many settings to be saved in the address bar")
  expect_match(link$problem, format(nchar(long), big.mark = ","), fixed = TRUE)
})

# ---- In the running app (shiny::testServer(), as test-time-units-server.R) ----

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

# The inputs a browser reports when the app opens
uiInputs <- function(...) {
  utils::modifyList(list(
    timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60", minimum = "0",
    plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
    sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE
  ), list(...))
}

test_that("removing every dose-table row leaves one blank row, not a dead session", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, uiInputs())
    startFormatFromInputs(session)
    doseTable(doseTableInit)
    session$flushReact()
    sent <- list()
    session$sendInputMessage <- function(id, message) sent[[length(sent) + 1]] <<- message
    # A grid with no rows (dose-grid.js never sends one; a forged message can)
    expect_no_error(session$setInputs(doseGrid = doseGridInputValue(list())))
    draft <- doseTableDraft()
    expect_equal(nrow(draft), 1L)
    expect_true(all(unlist(draft) == ""))
    expect_true(isTRUE(validateDoseTableInput(draft)))
    # and the grid is sent that one blank row
    rows <- Filter(function(m) !is.null(m$rows), sent)
    expect_equal(lapply(rows[[length(rows)]]$rows, as.character), list(c("", "", "", "")))
  })
})

test_that("an unreadable Procedure start is said in the plot area", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, uiInputs(timeMode = "clock", referenceTime = "99:99"))
    startFormatFromInputs(session)
    doseTable(doseTableInit)
    session$flushReact()
    expect_match(referenceTimeProblem(), "\"99:99\" is not a clock time")
    expect_match(plotMessage(), "not a clock time")
    session$setInputs(referenceTime = "08:30")
    expect_null(referenceTimeProblem())
    session$setInputs(referenceTime = "")       # waiting for the browser's clock: silent
    expect_null(referenceTimeProblem())
    session$setInputs(referenceTime = "99:99", timeMode = "relative")   # not read in elapsed time
    expect_null(referenceTimeProblem())
  })
})

test_that("a schedule past MAX_SCHEDULED_DOSES is refused before it is simulated", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, uiInputs(timeUnits = "weeks", maximum = as.character(52 * MINS_PER_WEEK)))
    startFormatFromInputs(session)
    dt <- data.frame(
      Drug = c("acetaminophen", "gabapentin", "oxycodone", "ibuprofen", "hydrocodone", "cefazolin", "pregabalin", "morphine", ""),
      Time = c(rep("0", 8), ""), Dose = c(rep("10", 8), ""),
      Units = c("mg PO q4h", "mg PO q4h", "mg PO q4h", "mg PO q4h", "mg PO q4h", "mg q4h", "mg PO q4h", "mg PO tablet q4h", ""),
      stringsAsFactors = FALSE
    )
    doseTable(dt)
    session$flushReact()
    expect_equal(plotMaximum(), 52 * MINS_PER_WEEK)
    # 17,472, not 17,464: eight schedules, each gaining the repeat that lands
    # exactly on the end of the plot (Shafer, 2026-12-13, "leave the sliver";
    # sequenceRepeats()).  The APP's own limit message, the twin of the
    # Simulation API's in test-security-hardening.R.
    expect_match(scheduleProblem(), "repeat 17,472 times")
    expect_match(plotMessage(), "scheduled doses repeat")
    expect_error(drugs(), class = "shiny.silent.error")   # nothing is simulated
    doseTable(dt[c(1:3, 9), ])                            # the three-drug case drew
    session$flushReact()
    expect_null(scheduleProblem())
  })
})

test_that("the time until threshold is computed only while it is drawn", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, uiInputs(showThreshold = TRUE))
    startFormatFromInputs(session)
    expect_true(plotRecovery())
    session$setInputs(normalization = "Peak plasma")   # the box is hidden, its value kept
    expect_false(plotRecovery())
    session$setInputs(normalization = "none")
    expect_true(plotRecovery())
  })
})

test_that("a model that fails for the patient is said in the plot area, not a blank plot", {
  # This patient once stopped vancomycin's Thomson clearance (0.93 mL/min);
  # since Carbon's third UI audit (2026-11-15, H3) the term is held at the
  # lowest creatinine clearance Thomson studied, and no library model is known
  # to fail for a legal patient, so the failure is made here.
  real <- vancomycin
  testthat::local_mocked_bindings(
    vancomycin = function(weight, height, age, sex, adjustToFFM = TRUE,
                          creatinine = NULL, pregnant = FALSE) {
      if (isTRUE(creatinine >= 15)) stop("This model is not defined for this patient")
      real(weight, height, age, sex, adjustToFFM, creatinine, pregnant)
    })
  shiny::testServer(app_server, {
    do.call(session$setInputs, uiInputs(weight = 20, age = 90, height = 150, creatinine = 15, adjustToFFM = FALSE))
    startFormatFromInputs(session)
    dt <- doseTableBlank
    dt[1, ] <- list("vancomycin", "0", "1000", "mg")
    doseTable(dt)
    session$flushReact()
    expect_match(plotMessage(), "not defined for this patient", fixed = TRUE)
    expect_match(plotMessage(), PLOT_FAILURE_PREFIX, fixed = TRUE)
    session$setInputs(creatinine = 1)
    expect_null(plotMessage())
  })
})

# Devin's stress test (2026-11-08): numericInput(value = NA) wrote value="NA",
# which a number input cannot take, and every page load logged "The specified
# value "NA" cannot be parsed" twice (serum creatinine, gestational age).
test_that("no number field is drawn with the value NA, and a blank field still reads as blank", {
  html <- as.character(htmltools::renderTags(app_ui()(list()))$html)
  expect_false(grepl('value="NA"', html, fixed = TRUE))
  expect_match(html, 'id="creatinine"', fixed = TRUE)
  expect_match(as.character(blankableNumericInput("x", "x", value = 1.2)), 'value="1.2"', fixed = TRUE)
  shiny::testServer(app_server, {
    session$setInputs(creatinine = NA, gestationalAge = NA)
    expect_true(is.na(input$creatinine))
  })
})

.sprglobals$config <- oldConfig
