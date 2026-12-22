# Time units in the running app (R/app_server.R, "Time units"): the dose
# table's format record, the conversion observer, the grid's stamp, scenarios,
# the Max time list, and the rule for TCI and inhaled agents.  Drafted by
# Claude Code, 2026-10-07, at the request of Steven L. Shafer.
#
# Driven with shiny::testServer().  session$setInputs() plays the browser,
# including its echo of the server's own updates to the selectors, which a
# recorder (recordMessages()) captures from the session.

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

# The inputs a browser reports when the app opens, as app_ui() builds them
appInputs <- function(...) {
  utils::modifyList(list(
    timeUnits = "minutes", timeMode = "clock", referenceTime = "08:00", maximum = "60",
    plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
    sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE
  ), list(...))
}

# Record what the server sends: input updates, notifications and dialogs
recordMessages <- function(session) {
  sent <- new.env()
  sent$inputs <- list()
  sent$notifications <- list()
  sent$modals <- list()
  session$sendInputMessage <- function(inputId, message) {
    sent$inputs[[length(sent$inputs) + 1]] <- list(id = inputId, message = message)
  }
  session$sendNotification <- function(type, message) {
    sent$notifications[[length(sent$notifications) + 1]] <- list(type = type, message = message)
  }
  session$sendModal <- function(type, message) {
    sent$modals[[length(sent$modals) + 1]] <- list(type = type, message = message)
  }
  sent
}

# The last value the server sent for an input, or NULL
lastSent <- function(sent, id) {
  hits <- Filter(function(m) identical(m$id, id), sent$inputs)
  if (length(hits) == 0) NULL else hits[[length(hits)]]$message
}

# The browser's echo: report every input the server has updated since
# `since`, as the browser does.  The Max and Min time sliders reach plotInfo()
# debounced (400 ms), so the echo then lets that time pass unless `elapse` is
# FALSE.
echo <- function(session, sent, since = 0, elapse = TRUE) {
  new <- sent$inputs[seq_along(sent$inputs) > since]
  values <- list()
  for (m in new) if (!is.null(m$message$value)) values[[m$id]] <- m$message$value
  if (length(values)) do.call(session$setInputs, values)
  if (elapse) session$elapse(500)
}

# The notifications shown or removed with this id (a removal's message is
# the id alone); notified() is the last of them, or NULL
notifications <- function(sent, id) {
  idOf <- function(n) if (is.list(n$message)) n$message$id else n$message
  Filter(function(n) identical(idOf(n), id), sent$notifications)
}
notified <- function(sent, id) {
  hits <- notifications(sent, id)
  if (length(hits) == 0) NULL else hits[[length(hits)]]
}
anyErrorShown <- function(sent) {
  any(vapply(sent$notifications, function(n) is.list(n$message) && identical(n$message$type, "error"),
             logical(1)))
}

# Open the app as the browser does (the UI's defaults: minutes, clock), then
# make the user's changes.  Inputs set in the same call as the first ones
# would be initial values, which the conversion observer does not see.
startApp <- function(session, ...) {
  do.call(session$setInputs, appInputs())
  startFormatFromInputs(session)
  changes <- list(...)
  if (length(changes)) do.call(session$setInputs, changes)
}

withTimes <- function(...) {
  dt <- doseTableInit
  times <- c(...)
  dt$Time[seq_along(times)] <- times
  dt
}

test_that("the Time panel's header follows the selectors", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    expect_equal(output$timeSummary, "(minutes, Actual time)")
    # the procedure start is not part of the header
    session$setInputs(referenceTime = "09:30")
    expect_equal(output$timeSummary, "(minutes, Actual time)")
    session$setInputs(timeMode = "relative")
    expect_equal(output$timeSummary, "(minutes, Elapsed time)")
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    expect_equal(output$timeSummary, "(days, Elapsed time)")
  })
})

test_that("a change of unit converts the table, keeps the minutes and starts a fresh history", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    doseTable(withTimes("90", "09:30", "1.5"))
    session$flushReact()
    before <- doseTableClean()

    session$setInputs(timeUnits = "hours")
    expect_equal(doseTable()$Time[1:3], c("1.5", "09:30", "0.025"))
    expect_equal(doseTableFormat(), timeFormat("hours", "clock"))
    expect_identical(doseTableDraft(), doseTable())
    expect_false(doseTableHistory()$can_undo)
    # The engine sees the same minutes, so nothing is re-simulated
    expect_identical(doseTableClean(), before)
    expect_match(notified(sent, "timeConverted")$message$html, "converted to hours")
    # minutes and hours share their range: 1 hour is kept, in the hours
    # slider's 15-minute steps
    toMaximum <- Filter(function(m) identical(m$id, "maximum"), sent$inputs)
    ranged <- Filter(function(m) !is.null(m$message$step), toMaximum)
    unitChange <- ranged[[length(ranged)]]$message
    expect_equal(as.numeric(unitChange$value), 60)
    expect_equal(as.numeric(unitChange$step), 15)
    expect_equal(plotInfo()$plotMaximum, 120)   # lengthened past the dose at 90
    expect_equal(plotInfo()$steps, 15)
    # ... and the slider is then moved to the length drawn (2026-11-28), from
    # which the plot ends at the same place
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 120)
    echo(session, sent)
    expect_equal(as.numeric(input$maximum), 120)
    expect_equal(plotInfo()$plotMaximum, 120)

    # and back: every string as it was
    session$setInputs(timeUnits = "minutes")
    expect_equal(doseTable()$Time[1:3], c("90", "09:30", "1.5"))
    expect_identical(doseTableClean(), before)
  })
})

test_that("unapplied edits are applied, converted, by the switch", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    doseTableHistory()$do(withTimes("120"))
    session$setInputs(timeUnits = "hours")
    expect_equal(doseTable()$Time[1], "2")
    expect_identical(doseTableDraft(), doseTable())
  })
})

test_that("clock times become elapsed times; days and weeks force elapsed", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeUnits = "hours")
    doseTable(withTimes("09:30", "2"))
    session$flushReact()
    expect_equal(doseTableFormat(), timeFormat("hours", "clock"))
    session$setInputs(timeMode = "relative")
    expect_equal(doseTable()$Time[1:2], c("1.5", "2"))
    expect_match(notified(sent, "timeConverted")$message$html, "Clock times converted to elapsed hours")

    session$setInputs(timeMode = "clock")
    session$setInputs(timeUnits = "days")
    # the browser still says clock; the server says elapsed, the only choice
    expect_equal(doseTableFormat(), timeFormat("days", "relative"))
    mode <- lastSent(sent, "timeMode")
    expect_equal(mode$value, "relative")
    expect_false(grepl("clock", paste(unlist(mode$options), collapse = " ")))
    expect_equal(doseTable()$Time[1:2], c("0.0625", "0.08333333333"))
    # Max time: 1 hour is less than the days slider's step; a day is its
    # first.  The plot waits for the browser to report it.
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), MINS_PER_DAY)
    expect_equal(as.numeric(lastSent(sent, "maximum")$step), MINS_PER_DAY)
    expect_error(plotInfo(), class = "shiny.silent.error")
    n <- length(sent$inputs)
    # The browser has reported the new Max time, but the debounced value has
    # not caught up: still waiting, rather than a simulation with the old one
    echo(session, sent, elapse = FALSE)
    expect_error(plotInfo(), class = "shiny.silent.error")
    session$elapse(500)
    expect_equal(doseTable()$Time[1:2], c("0.0625", "0.08333333333"))  # the echo converts nothing
    expect_equal(plotInfo()$plotMaximum, MINS_PER_DAY)
    expect_equal(plotInfo()$steps, MINS_PER_DAY / 4)
    # back to hours: both choices again
    session$setInputs(timeUnits = "hours")
    expect_true(grepl("clock", paste(unlist(lastSent(sent, "timeMode")$options), collapse = " ")))
  })
})

test_that("a switch that cannot read the clock times is refused and put back", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    doseTable(withTimes("09:30", "90"))
    session$flushReact()
    session$setInputs(referenceTime = "")
    session$setInputs(timeUnits = "days")
    expect_length(sent$modals, 1)
    expect_equal(doseTable()$Time[1:2], c("09:30", "90"))
    expect_equal(doseTableFormat(), timeFormat("minutes", "clock"))
    expect_equal(lastSent(sent, "timeUnits")$value, "minutes")
    expect_equal(lastSent(sent, "timeMode")$value, "clock")
    echo(session, sent)
    expect_equal(doseTableFormat(), timeFormat("minutes", "clock"))
    expect_equal(doseTable()$Time[1:2], c("09:30", "90"))
  })
})

test_that("a change that leaves every string as it was still clears the history", {
  # Times of 0 read the same in every unit, so doseTable() does not change;
  # the redo history, in the old format, must still go.
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    # The table the startup menu gives with the four old defaults ticked: times of 0
    setDoseTable(doseTableInit, doseTableFormat())
    session$flushReact()
    doseTableHistory()$do(withTimes("30"))
    doseTableHistory()$undo()
    expect_true(doseTableHistory()$can_redo)
    session$setInputs(timeUnits = "days")
    expect_equal(doseTableFormat(), timeFormat("days", "relative"))
    expect_identical(doseTable(), doseTableInit)
    expect_false(doseTableHistory()$can_redo)
    expect_false(doseTableHistory()$can_undo)
  })
})

test_that("an edit from a grid drawn before the switch is converted", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("1440"))
    session$flushReact()
    # The grid on screen was drawn for minutes ...
    stale <- withTimes("1440", "2880")
    # ... and the table is now in days
    session$setInputs(timeUnits = "days")
    expect_equal(doseTable()$Time[1], "1")
    refresh <- doseTableRefresh()
    session$setInputs(doseGrid = doseGridInputValue(
      lapply(seq_len(nrow(stale)), function(i) as.list(unname(unlist(stale[i, ])))),
      "minutes/relative"
    ))
    expect_equal(doseTableDraft()$Time[1:2], c("1", "2"))
    expect_gt(doseTableRefresh(), refresh)   # and the grid is redrawn
    # applied, the doses are at 1 and 2 days, not 1440 and 2880 days
    session$setInputs(dosetable_apply = 1)
    expect_equal(sort(doseTableClean()$Time[doseTableClean()$Drug == "propofol"]), c(1440, 2880))
  })
})

test_that("a scenario in days loads without conversion, once the browser catches up", {
  s <- helpScenario("long-one", "Long", "Opioids", "x",
                    doses = helpDoses(c("morphine", 0, 10, "mg"), c("morphine", 30240, 10, "mg")),
                    timeUnits = "days", maximum = 28 * MINS_PER_DAY)
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    session$flushReact()
    applyHelpScenario(session, s, doseTable, eventTable, timeApi)
    session$flushReact()
    expect_equal(doseTableFormat(), timeFormat("days", "relative"))
    expect_equal(doseTable()$Time[1:2], c("0", "21"))
    # the selectors still say minutes: the plot waits, silently
    expect_error(plotInfo(), class = "shiny.silent.error")
    expect_equal(lastSent(sent, "timeUnits")$value, "days")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 28 * MINS_PER_DAY)
    # the browser reports the unit before the Max time: still waiting
    session$setInputs(timeUnits = "days")
    expect_error(plotInfo(), class = "shiny.silent.error")
    session$setInputs(timeMode = "relative", maximum = maxTimeValue(28 * MINS_PER_DAY))
    expect_equal(doseTable()$Time[1:2], c("0", "21"))   # nothing converted
    # the Max time has arrived but not yet through its debounce: still
    # waiting, not a first simulation with the previous Max time
    expect_error(plotInfo(), class = "shiny.silent.error")
    session$elapse(500)
    expect_equal(plotInfo()$plotMaximum, 28 * MINS_PER_DAY)
    expect_equal(sort(doseTableClean()$Time), c(0, 30240))
  })
})

test_that("TCI rows and inhaled agents are not simulated beyond a week", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    dt <- doseTableInit[c(1, 7:12), ]
    dt[1, ] <- list("propofol", "0", "3", "Effect site target")
    doseTable(dt)
    session$flushReact()
    expect_null(timeUnitViolation())
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    session$setInputs(maximum = maxTimeValue(14 * MINS_PER_DAY))
    session$elapse(500)
    expect_match(timeUnitViolation(), "propofol effect site target")
    expect_match(timeUnitViolation(), "7 days or less")
    expect_error(drugs(), class = "shiny.silent.error")
    expect_equal(notified(sent, "timeUnitRule")$type, "show")
    expect_error(output$PlotSimulation, "7 days or less")
    # back to two days: allowed, and the TCI schedule is simulated
    session$setInputs(maximum = maxTimeValue(2 * MINS_PER_DAY))
    session$elapse(500)
    expect_null(timeUnitViolation())
    expect_equal(notified(sent, "timeUnitRule")$type, "remove")
    expect_false(is.null(drugs()[["propofol"]]$tci))
  })
})

test_that("removing the rows the week rule names clears it, for an agent from the startup menu", {
  # The gas rules add ventilation and, at its rate, air to an inhaled agent
  # from the menu (2026-11-29); while the air row is there they keep adding
  # ventilation back, so the message has to name all three.
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    chosen <- list("sevoflurane", "cefazolin")
    names(chosen) <- startupDrugInputId(c("Inhaled anesthetics", "Antibiotics"))
    do.call(session$setInputs, chosen)
    session$setInputs(startup_ok = 1)
    expect_setequal(doseTable()$Drug[nzchar(doseTable()$Drug)],
                    c("air", "sevoflurane", "cefazolin", "ventilation"))
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    session$setInputs(maximum = maxTimeValue(14 * MINS_PER_DAY))
    session$elapse(500)
    violation <- timeUnitViolation()
    for (drug in c("air", "sevoflurane", "ventilation")) expect_match(violation, drug)
    expect_no_match(violation, "cefazolin")
    # the user removes the rows named and applies
    dt <- doseTable()
    doseTableHistory()$do(dt[!dt$Drug %in% c("air", "sevoflurane", "ventilation"), ])
    session$setInputs(dosetable_apply = 1)
    expect_null(timeUnitViolation())
    # The simulation runs again; cefazolin, at the startup menu's 0, is
    # drawn flat (every drug in the table is, since 2026-11-19), and the
    # plot area no longer names the week rule
    expect_identical(names(drugs()), "cefazolin")
    expect_null(plotMessage())
  })
})

test_that("the plot is not lengthened past the unit's longest Max time", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0", "2000"))
    session$flushReact()
    expect_equal(plotInfo()$plotMaximum, MINS_PER_DAY)
    expect_equal(plotInfo()$beyond[["doses"]], 1)
    expect_match(notified(sent, "timeBeyondPlot")$message$html, "1 dose row falls after the end of the plot \\(24 hours\\)")
    # in days there is room for it
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    expect_equal(plotInfo()$plotMaximum, 2 * MINS_PER_DAY)
    expect_equal(notified(sent, "timeBeyondPlot")$type, "remove")
  })
})

test_that("the dialogs show and read times in the dose table's format", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    session$flushReact()
    # an event at a clock time is stored in minutes after the start; one that
    # cannot be read (there is no 25:00) is refused, and the table untouched
    session$setInputs(clickTimeEvent = "09:30", clickEvent = "Induction", addEventBtn = 1)
    expect_identical(eventTable()$Time, 90)
    session$setInputs(clickTimeEvent = "25:00", addEventBtn = 2)
    expect_identical(eventTable()$Time, 90)
    expect_true(anyErrorShown(sent))

    session$setInputs(timeUnits = "days")
    echo(session, sent)
    # an event entered in days is stored in minutes
    session$setInputs(clickTimeEvent = "1.5", addEventBtn = 3)
    expect_identical(eventTable()$Time, c(90, 2160))

    # edit events: a row not edited keeps its exact minutes
    eventTable(data.frame(Time = c(1440 / 7, 2160), Event = c("Induction", "Intubation")))
    showEditEventsModal()
    # shown to 0.001 minute: 205.714 minutes
    # (a plain variable of the server, read where it lives: the test's own
    # copy is the one it had when the session started)
    shown <- session$env$editEventsShown$text
    expect_equal(shown, c("0.1428569444", "1.5"))
    rows <- list(list(FALSE, shown[1], "Induction"), list(FALSE, shown[2], "Intubation"))
    asInput <- function(rows) tableGridInputValue(rows)
    session$setInputs(editEventsTableHTML = asInput(rows), editEventsOK = 1)
    expect_identical(eventTable()$Time, c(1440 / 7, 2160))
    rows[[2]][[2]] <- "3"
    showEditEventsModal()
    session$setInputs(editEventsTableHTML = asInput(rows), editEventsOK = 2)
    expect_identical(eventTable()$Time, c(1440 / 7, 4320))

    # the edit-doses dialog sorts by time, not as text
    doseTable(withTimes("10", "9", "1.5"))
    DrugTimeUnits(list(drug = "propofol"))
    TT <- data.frame(Delete = FALSE, Time = c("10", "9"), Dose = c("1", "2"), Units = c("mg", "mg"))
    # the drug the real grid is tagged with (editDosesDialogGrid())
    session$setInputs(
      editPriorDosesTable = tableGridInputValue(
        lapply(seq_len(nrow(TT)), function(i) unname(as.list(TT[i, ]))), tag = "propofol"
      ),
      editDosesOK = 1
    )
    timed <- doseTable()[nzchar(doseTable()$Drug), ]
    expect_equal(displayTimeToMinutes(timed$Time, REFERENCE_TIME_NONE, "days"),
                 sort(displayTimeToMinutes(timed$Time, REFERENCE_TIME_NONE, "days")))
  })
})

test_that("a long-term drug on a short plot offers a year", {
  local_mocked_bindings(LONG_TERM_DRUGS = "morphine")
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    dt <- doseTableInit[c(1, 7:12), ]
    dt[1, ] <- list("morphine", "0", "10", "mg")
    doseTable(dt)
    session$flushReact()
    expect_equal(notified(sent, "longTermPrompt")$type, "show")
    # once per addition, not on every change
    session$setInputs(maximum = "120")
    expect_length(notifications(sent, "longTermPrompt"), 1)
    session$setInputs(showLongTermTime = 1)
    expect_equal(lastSent(sent, "timeUnits")$value, "days")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), MINS_PER_YEAR)
    echo(session, sent)
    expect_equal(doseTableFormat(), timeFormat("days", "relative"))
    expect_equal(plotInfo()$plotMaximum, MINS_PER_YEAR)
  })
})

test_that("a plot lengthened past a week by another route takes the long-term prompt down", {
  # The prompt has no timeout; it said "this plot is 3 hours" over a 26-week
  # plot (Devin's QA of PR #1145)
  local_mocked_bindings(LONG_TERM_DRUGS = "morphine")
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    dt <- doseTableInit[c(1, 7:12), ]
    dt[1, ] <- list("morphine", "0", "10", "mg")
    doseTable(dt)
    session$flushReact()
    expect_equal(notified(sent, "longTermPrompt")$type, "show")
    timeApi$showTimeSettings("weeks", "relative", 26 * MINS_PER_WEEK)
    echo(session, sent)
    expect_equal(plotInfo()$plotMaximum, 26 * MINS_PER_WEEK)
    expect_equal(notified(sent, "longTermPrompt")$type, "remove")
  })
})

test_that("Show 365 days closes an open dialog before converting the table", {
  # The notification is drawn above any open dialog, so it can be clicked
  # while, say, the add-dose dialog shows a time in minutes; that time would
  # then be read in days.  The click must close the dialog first.
  local_mocked_bindings(LONG_TERM_DRUGS = "morphine")
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    dt <- doseTableInit[c(1, 7:12), ]
    dt[1, ] <- list("morphine", "0", "10", "mg")
    doseTable(dt)
    session$flushReact()
    before <- length(sent$modals)
    session$setInputs(showLongTermTime = 1)
    modalTypes <- vapply(sent$modals[seq_along(sent$modals) > before], `[[`, character(1), "type")
    expect_true("remove" %in% modalTypes)
  })
})

test_that("the long-term prompt is not offered again while the table is unreadable", {
  # A half-typed Procedure start makes doseTableClean() wait (req).  That is
  # not an empty table: the drug never left, so the prompt must not return.
  local_mocked_bindings(LONG_TERM_DRUGS = "morphine")
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    dt <- doseTableInit[c(1, 7:12), ]
    dt[1, ] <- list("morphine", "08:00", "10", "mg")
    doseTable(dt)
    session$flushReact()
    expect_equal(notified(sent, "longTermPrompt")$type, "show")
    for (typed in c("", "0", "09", "09:", "09:0", "09:00")) session$setInputs(referenceTime = typed)
    expect_length(notifications(sent, "longTermPrompt"), 1)

    # Removing the drug and adding it back is a new addition, and is offered
    doseTable(doseTableInit[c(1, 7:12), ])
    session$flushReact()
    doseTable(dt)
    session$flushReact()
    expect_length(notifications(sent, "longTermPrompt"), 2)
  })
})

# The Add new drug button under the plot opens the Add a dose dialog with the
# drug box empty (so a name can be typed at once), at the start of the plot,
# in the table's format
test_that("the Add new drug button opens the add-dose dialog empty at time 0", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    inTable <- unique(doseTable()$Drug[nzchar(doseTable()$Drug)])
    drug <- setdiff(drugChoices(), inTable)[1]

    session$setInputs(addNewDrug = 1)
    modal <- sent$modals[[length(sent$modals)]]
    expect_equal(modal$type, "show")
    html <- as.character(modal$message$html)
    expect_match(html, "Add a dose")
    # no drug is selected
    expect_no_match(html, '<option value="[^"]+" selected>')
    expect_match(html, 'id="addDoseTime"[^>]*value="0"')

    # without a drug the dialog refuses to add
    before <- doseTable()
    session$setInputs(addDoseDrug = "", addDoseTime = "0", addDoseAmount = "2",
                      addDoseBtn = 1)
    expect_identical(doseTable(), before)

    # with one chosen, it adds the dose as a click on the plot would
    session$setInputs(addDoseDrug = drug, addDoseTime = "0", addDoseAmount = "2",
                      addDoseUnits = unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])[1],
                      addDoseBtn = 2)
    added <- doseTable()[doseTable()$Drug == drug & doseTable()$Time == "0", ]
    expect_equal(nrow(added), 1)
    expect_equal(added$Dose, "2")

    # in clock mode the time is the procedure start
    session$setInputs(timeMode = "clock")
    echo(session, sent)
    session$setInputs(addNewDrug = 2)
    modal <- sent$modals[[length(sent$modals)]]
    expect_match(as.character(modal$message$html), 'id="addDoseTime"[^>]*value="08:00"')
  })
})

# A table with no blank row (a restored bookmark, or its blank row deleted)
# still takes the dose, and is left with a blank row for the next one
test_that("the Add a dose dialog adds to a table with no blank row", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    full <- doseTable()[nzchar(as.character(doseTable()$Drug)), ]
    rownames(full) <- NULL
    doseTable(full)
    session$flushReact()
    expect_false(any(doseTable()$Drug == ""))
    drug <- setdiff(drugChoices(), full$Drug)[1]

    session$setInputs(addNewDrug = 1)
    session$setInputs(addDoseDrug = drug, addDoseTime = "0", addDoseAmount = "2",
                      addDoseUnits = unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])[1],
                      addDoseBtn = 1)
    dt <- doseTable()
    expect_equal(nrow(dt), nrow(full) + 2)
    expect_equal(dt[seq_len(nrow(full)), ], full, ignore_attr = TRUE)
    expect_equal(dt$Drug[nrow(full) + 1], drug)
    expect_equal(dt$Dose[nrow(full) + 1], "2")
    expect_equal(dt$Drug[nrow(dt)], "")
  })
})

# A drug with TCI target units enters a concentration in the dose field when
# a target unit is chosen, so its dialogs say "Dose or Target"; the table's
# column is headed "Dose/Target" for every drug, over the data column "Dose"
test_that("the dose field is labelled Dose or Target for a drug with TCI units", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    expect_equal(doseFieldLabel("propofol"), "Dose or Target")
    expect_equal(doseFieldLabel("rocuronium"), "Dose")

    showAddDrugModal("propofol", 0)
    html <- as.character(sent$modals[[length(sent$modals)]]$message$html)
    expect_match(html, "Dose or Target")
    showAddDrugModal("rocuronium", 0)
    html <- as.character(sent$modals[[length(sent$modals)]]$message$html)
    expect_false(grepl("Dose or Target", html, fixed = TRUE))
    # changing the drug in the dialog relabels the field (a newer shiny sends
    # the label as rendered HTML, an older one as the string)
    sentLabel <- function() {
      label <- lastSent(sent, "addDoseAmount")$label
      if (is.list(label)) label <- label$html
      as.character(label)
    }
    session$setInputs(addDoseDrug = "propofol")
    expect_equal(sentLabel(), "Dose or Target")
    session$setInputs(addDoseDrug = "rocuronium")
    expect_equal(sentLabel(), "Dose")

    # the dose table's grid: the display header over the Dose column
    expect_match(as.character(doseGridInput("doseGrid")),
                 sprintf('data-dose-header="%s"', DOSE_COLUMN_HEADER), fixed = TRUE)

    # the Edit doses dialog's grid, drawn as the dialog opens (its columns
    # are the grid's data-spec)
    editHeaders <- function(drug) {
      html <- as.character(isolate(session$env$editDosesDialogGrid(drug)))
      spec <- regmatches(html, regexpr('data-spec="[^"]*"', html))
      spec <- xml2::xml_text(xml2::read_html(paste0("<p>", sub('^data-spec="(.*)"$', "\\1", spec), "</p>")))
      vapply(jsonlite::fromJSON(spec, simplifyVector = FALSE)$columns, `[[`, "", "label")
    }
    expect_equal(editHeaders("propofol"), c("Delete", "Time", "Dose or Target", "Units"))
    expect_equal(editHeaders("rocuronium"), c("Delete", "Time", "Dose", "Units"))
    # each drug's own rows, never another's (ChatGPT's fifth review, N01)
    expect_null(isolate(session$env$editDosesDialogGrid("oxygen")))
  })
})

# Audit finding F01 (October 2026): "-5" was added as 5 and "1e3" as 13.  An
# entry validateTime() or validateDose() cannot read leaves the dialog open.
test_that("the add-dose and edit-doses dialogs refuse a time or dose they cannot read", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    before <- doseTable()

    session$setInputs(addDoseDrug = "fentanyl", addDoseTime = "10", addDoseAmount = "-5",
                      addDoseUnits = "mcg", addDoseBtn = 1)
    expect_identical(doseTable(), before)
    expect_true(anyErrorShown(sent))
    session$setInputs(addDoseTime = "-10", addDoseAmount = "50", addDoseBtn = 2)
    expect_identical(doseTable(), before)
    # scientific notation is read as the number it is
    session$setInputs(addDoseTime = "1e1", addDoseAmount = "5e1", addDoseBtn = 3)
    added <- doseTable()[doseTable()$Drug == "fentanyl" & doseTable()$Time == "10", ]
    expect_equal(added$Dose, "50")

    DrugTimeUnits(list(drug = "propofol"))
    editWith <- function(TT, n) {
      session$setInputs(
        editPriorDosesTable = tableGridInputValue(
          lapply(seq_len(nrow(TT)), function(i) unname(as.list(TT[i, ]))), tag = "propofol"
        ),
        editDosesOK = n
      )
    }
    before <- doseTable()
    editWith(data.frame(Delete = FALSE, Time = c("0", "-10"), Dose = c("1", "2"), Units = "mg"), 1)
    expect_identical(doseTable(), before)
    # a cell the grid cleared because it could not read it is not taken as 0
    editWith(data.frame(Delete = FALSE, Time = c("0", "10"), Dose = c("1", ""), Units = "mg"), 2)
    expect_identical(doseTable(), before)
    # a row being deleted is not checked
    editWith(data.frame(Delete = c(FALSE, TRUE), Time = c("0", "10"), Dose = c("1e1", "-1"),
                        Units = "mg"), 3)
    expect_equal(doseTable()$Dose[doseTable()$Drug == "propofol"], "10")
  })
})

# Review of the F01 fix (October 2026): in clock mode validateTime() keeps
# "25:00", which is no time of day, and doseTableClean() dropped the row
# without a word.  Both dose dialogs refuse it, as the add-event dialog does.
# ("24:00" is read as midnight.)
test_that("the dose dialogs refuse a clock time that is no time of day", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session)
    doseTable(withTimes("08:00"))
    session$flushReact()
    before <- doseTable()

    session$setInputs(addDoseDrug = "fentanyl", addDoseTime = "25:00", addDoseAmount = "50",
                      addDoseUnits = "mcg", addDoseBtn = 1)
    expect_identical(doseTable(), before)
    expect_true(anyErrorShown(sent))
    session$setInputs(addDoseTime = "09:30", addDoseBtn = 2)
    expect_true(any(doseTable()$Drug == "fentanyl" & doseTable()$Time == "09:30"))

    DrugTimeUnits(list(drug = "propofol"))
    before <- doseTable()
    session$setInputs(
      editPriorDosesTable = tableGridInputValue(
        list(list(FALSE, "08:00", "1", "mg"), list(FALSE, "25:00", "2", "mg")), tag = "propofol"
      ),
      editDosesOK = 1
    )
    expect_identical(doseTable(), before)
  })
})

test_that("a blank or unreadable Age, Weight or Height is named in the plot area", {
  shiny::testServer(app_server, {
    startApp(session)
    expect_null(patientEntryProblem())

    # A lone "." or a blank field reaches the server as NULL (or NA)
    session$setInputs(age = NULL)
    expect_match(patientEntryProblem(), "Enter a number for Age in the Patient Profile")
    session$setInputs(age = NA, weight = NA)
    expect_match(patientEntryProblem(), "Age, Weight")

    session$setInputs(age = 50, weight = 60)
    expect_null(patientEntryProblem())
  })
})

.sprglobals$config <- oldConfig

test_that("the app opens in elapsed time", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  html <- as.character(app_ui()(NULL))
  select <- regmatches(html, regexpr('(?s)<select[^>]*id="timeMode"[^>]*>.*?</select>', html, perl = TRUE))
  expect_match(select, '<option value="relative" selected>', fixed = TRUE)
  expect_false(grepl('<option value="clock" selected>', select, fixed = TRUE))
})

# The app opens on an intravenous plot, minutes from 0 to TIME_MAXIMUM_DEFAULT,
# and the first repeating oral dose switches it, once, to days from 0 to 30
# (Shafer, 2026-11-13; R/app_server.R, repeatingOralSwitch).
startAtDefaults <- function(session) {
  do.call(session$setInputs, appInputs(timeMode = TIME_MODE_DEFAULT,
                                       maximum = as.character(TIME_MAXIMUM_DEFAULT),
                                       minimum = "0"))
  startFormatFromInputs(session)
}
morphineRows <- function(...) {
  rows <- list(...)
  dt <- doseTableInit[c(1, 7:12), ]
  for (i in seq_along(rows)) dt[i, ] <- rows[[i]]
  dt
}

test_that("the app opens on 180 minutes", {
  expect_equal(TIME_UNIT_DEFAULT, "minutes")
  expect_equal(TIME_MAXIMUM_DEFAULT, 180)
  expect_equal(snapMaximum(TIME_MAXIMUM_DEFAULT, "minutes"), 180)
  expect_equal(REPEATING_ORAL_PLOT_MINUTES, 30 * MINS_PER_DAY)
  expect_equal(snapMaximum(REPEATING_ORAL_PLOT_MINUTES, REPEATING_ORAL_TIME_UNIT), 30 * MINS_PER_DAY)
})

test_that("a repeating oral dose switches the default plot to 30 days, once", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startAtDefaults(session)
    # Intravenous first: the plot stays in minutes
    doseTable(morphineRows(list("morphine", "0", "5", "mg")))
    session$flushReact()
    expect_null(lastSent(sent, "timeUnits"))
    # A single oral dose and an intravenous schedule are not repeating oral doses
    doseTable(morphineRows(list("morphine", "0", "5", "mg"), list("morphine", "10", "10", "mg PO tablet"),
                           list("morphine", "20", "2", "mg q4h")))
    session$flushReact()
    expect_null(lastSent(sent, "timeUnits"))

    # The repeating oral dose of the same drug switches the plot
    doseTable(morphineRows(list("morphine", "0", "5", "mg"), list("morphine", "60", "10", "mg PO tablet bid")))
    session$flushReact()
    expect_equal(lastSent(sent, "timeUnits")$value, "days")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 30 * MINS_PER_DAY)
    expect_equal(notified(sent, "repeatingOralTime")$type, "show")
    echo(session, sent)
    expect_equal(doseTableFormat(), timeFormat("days", "relative"))
    expect_equal(plotInfo()$plotMaximum, 30 * MINS_PER_DAY)
    # The doses stayed where they were
    expect_equal(doseTableClean()$Time[doseTableClean()$Units == "mg PO tablet bid"], 60)

    # The user goes back to the intravenous plot: never switched again
    n <- length(sent$inputs)
    session$setInputs(timeUnits = "minutes")
    echo(session, sent, since = n)
    session$setInputs(maximum = as.character(TIME_MAXIMUM_DEFAULT))
    session$elapse(500)
    expect_equal(doseTableFormat(), timeFormat("minutes", "relative"))
    n <- length(sent$inputs)
    doseTable(morphineRows(list("morphine", "0", "5", "mg"), list("morphine", "90", "20", "mg PO tablet qd")))
    session$flushReact()
    expect_false("timeUnits" %in% vapply(sent$inputs[seq_along(sent$inputs) > n], `[[`, character(1), "id"))
    expect_length(Filter(function(m) is.list(m$message), notifications(sent, "repeatingOralTime")), 1)
  })
})

test_that("time settings the user chose are not replaced by the repeating-oral default", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startAtDefaults(session)
    session$setInputs(maximum = "360")
    session$elapse(500)
    doseTable(morphineRows(list("morphine", "0", "10", "mg PO tablet bid")))
    session$flushReact()
    expect_null(lastSent(sent, "timeUnits"))
    expect_null(notified(sent, "repeatingOralTime"))
  })
})

test_that("a daily oral rate is a repeating oral dose; an enteral infusion is not", {
  dt <- function(units, dose = "10") data.frame(Drug = "x", Time = 0, Dose = dose, Units = units)
  expect_true(hasRepeatingOralDose(dt("mg PO bid")))
  expect_true(hasRepeatingOralDose(dt("mg PO tablet qid")))
  expect_true(hasRepeatingOralDose(dt("mg SL qd")))
  expect_true(hasRepeatingOralDose(dt("mg PO qpm")))
  expect_true(hasRepeatingOralDose(dt("mg/day PO")))
  expect_false(hasRepeatingOralDose(dt("mg PO bid", "0")))   # a scheduled 0 stops a schedule
  expect_false(hasRepeatingOralDose(dt("mg PO")))
  expect_false(hasRepeatingOralDose(dt("mg/hr PO")))
  expect_false(hasRepeatingOralDose(dt("mg bid")))
  expect_false(hasRepeatingOralDose(dt("mg IM qid")))
  expect_false(hasRepeatingOralDose(dt("mg SC qwk")))
  expect_false(hasRepeatingOralDose(NULL))
})

# A plot's length survives a coarser unit and back.  Until 2026-12-17 a
# 180-minute plot became 1440 minutes by way of days and stayed there, and the
# slider carried the 1440 into the link: ChatGPT's A4 and Fable's finding 6 of
# round 1 of the Connect Cloud black-box audit, each found independently and
# both reproduced on the test copy before this was written.
test_that("a change of unit and back leaves the plot the length it had", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    session$setInputs(maximum = 180, minimum = 30)
    session$elapse(500)

    # Days: the slider's step is a whole day, so it cannot show three hours
    session$setInputs(timeUnits = "days")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), MINS_PER_DAY)
    expect_equal(as.numeric(lastSent(sent, "minimum")$value), 0)
    # and the user is told, since they did not ask for a longer plot
    expect_match(notified(sent, "timeConverted")$message$html, "Max time was raised")
    echo(session, sent)
    expect_equal(as.numeric(input$maximum), MINS_PER_DAY)

    # Back: both as they were
    session$setInputs(timeUnits = "minutes")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 180)
    expect_equal(as.numeric(lastSent(sent, "minimum")$value), 30)
    echo(session, sent)
    expect_equal(as.numeric(input$maximum), 180)
    expect_equal(plotInfo()$plotMaximum, 180)
  })
})

test_that("a Max time the user set in the coarse unit is the one that comes back", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    session$setInputs(maximum = 180)
    session$elapse(500)
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    # the user drags it to four days: that is what the session now wants
    session$setInputs(maximum = 4 * MINS_PER_DAY)
    session$elapse(500)
    session$setInputs(timeUnits = "minutes")
    # the minutes slider ends at one day, so that is as much as it can show,
    # and the other direction is said too
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), MINS_PER_DAY)
    expect_match(notified(sent, "timeConverted")$message$html, "Max time was shortened")
    expect_match(notified(sent, "timeConverted")$message$html, "comes back in a unit that shows it")
    echo(session, sent)
    # ... and the four days are still what was asked for
    session$setInputs(timeUnits = "days")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 4 * MINS_PER_DAY)
  })
})

test_that("a unit that can show the length asked for says nothing about Max time", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    session$setInputs(maximum = 180)
    session$elapse(500)
    session$setInputs(timeUnits = "hours")
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 180)
    expect_match(notified(sent, "timeConverted")$message$html, "converted to hours")
    expect_false(grepl("Max time", notified(sent, "timeConverted")$message$html))
  })
})

# Devin's review of PR 1361, both reproduced here before they were fixed: the
# server's own corrections must not be read as the user moving a slider, and a
# plot the program lengthened by itself must not become the length the session
# asked for.
test_that("a plot the unit's own margin lengthened is not taken as the length asked for", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("60"))
    session$flushReact()
    session$setInputs(maximum = 180)
    session$elapse(500)

    # Weeks: the slider shows one week, and the week-long extend margin then
    # lengthens the plot to two, which moves the slider again
    session$setInputs(timeUnits = "weeks")
    echo(session, sent)                       # the week the slider shows
    expect_equal(as.numeric(lastSent(sent, "maximum")$value), 2 * MINS_PER_WEEK)
    echo(session, sent)                       # the two weeks the margin drew
    expect_equal(as.numeric(input$maximum), 2 * MINS_PER_WEEK)

    # Back in minutes the three hours the user set are what is wanted; the
    # two weeks were the weeks axis's doing, not theirs
    session$setInputs(timeUnits = "minutes")
    echo(session, sent)
    expect_equal(as.numeric(input$maximum), 180)
  })
})

test_that("Min time pulled down by Max time stays down in a finer unit", {
  shiny::testServer(app_server, {
    sent <- recordMessages(session)
    startApp(session, timeMode = "relative")
    doseTable(withTimes("0"))
    session$flushReact()
    session$setInputs(timeUnits = "days")
    echo(session, sent)
    session$setInputs(maximum = 4 * MINS_PER_DAY)
    session$elapse(500)
    session$setInputs(minimum = 2 * MINS_PER_DAY)
    session$elapse(500)
    expect_equal(as.numeric(input$minimum), 2 * MINS_PER_DAY)

    # Lowering Max time to one day pulls Min time down to 0: the window must
    # keep a length, and that 0 is now where the session wants to start
    session$setInputs(maximum = MINS_PER_DAY)
    echo(session, sent)
    expect_equal(as.numeric(input$minimum), 0)

    # Hours can show two days, so without this the old Min time came back and
    # hid all but the last fifteen minutes of the plot
    session$setInputs(timeUnits = "hours")
    echo(session, sent)
    expect_equal(as.numeric(input$minimum), 0)
  })
})
