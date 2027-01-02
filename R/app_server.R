####################################################
# stanpumpR                                        #
# Copyright 2019-2026 Steven L. Shafer, MD,        #
# and contributors. MIT License: see LICENSE.md.   #
####################################################

app_server <- function(input, output, session) {
  config <- .sprglobals$config

  # Always one number, DEBUG_LEVEL_OFF to DEBUG_LEVEL_VERBOSE (debugLevel()):
  # every outputComments() and profileCode() compares it, and ?debug=abc or
  # ?debug=, read as NA, made the first of those comparisons an error that
  # ended the session as it started (keyboard review of 2026-11-02).
  session$userData$debug <- reactiveVal({
    query <- parseQueryString(isolate(session$clientData$url_search))
    debugLevel(query[["debug"]], debugLevel(config$debug))
  })
  observeEvent(input$debug_level, ignoreInit = TRUE, {
    session$userData$debug(debugLevel(input$debug_level, isolate(session$userData$debug())))
    # Rewrite the address bar with the new level (withDebugQuery())
    session$doBookmark()
  })

  # Write out logs to the log section
  observeEvent(session$userData$debug(), {
    shinyjs::toggle("debug_area", condition = (session$userData$debug() > DEBUG_LEVEL_OFF))
    updateSelectInput(session, "debug_level", selected = session$userData$debug())
  })
  commentsLog <- reactiveVal("")
  output$logContent <- renderText({
    commentsLog()
  })
  # Register the comments log with this user's session, to use outside the server
  session$userData$commentsLog <- commentsLog
  # The first line of the log names the build (stanpumpRBuild())
  outputComments(stanpumpRBuild()$label)

  # The warning before the host hangs up on an idle connection
  # (R/session-restore.R).  The page counts the time since it last sent
  # anything and offers to keep the case open; an idle limit of 0 (a host
  # that does not close idle connections) sends nothing, and no band appears.
  local({
    keepAlive <- keepAliveSettings(config)
    if (keepAlive$idle > 0) session$sendCustomMessage("stanpumpR-keepalive", keepAlive)
  })
  # The notice before a deployment (R/session-restore.R).  The page polls the
  # address for itself, so that a commit to master can warn every live session
  # without redeploying the program that would have to carry the warning.
  local({
    notice <- deployNoticeUrl(config)
    if (!is.null(notice))
      session$sendCustomMessage("stanpumpR-deploy-notice",
                                list(url = notice,
                                     poll = DEPLOY_NOTICE_POLL_MS,
                                     tail = DEPLOY_NOTICE_TAIL_MS,
                                     ahead = DEPLOY_NOTICE_AHEAD_MS,
                                     noteMax = DEPLOY_NOTICE_NOTE_MAX))
  })
  # Keeping the case open is traffic and nothing more: the value restarts the
  # host's idle clock by being sent at all.
  observeEvent(input$keepAlive, ignoreInit = TRUE, {
    outputComments("Keep this case open")
  })

  profileRecords <- reactiveVal(data.frame(name = character(0), ms = numeric(0), time = character(0)))

  profileCode <- function(expr, name, threshold = NULL) {
    if (isolate(session$userData$debug()) == DEBUG_LEVEL_OFF) {
      return(force(expr))
    }
    if (is.null(threshold)) {
      threshold <- isolate(input$profiler_threshold)
    }
    # The Debug section's box may be empty (NA) or hold anything typed: 0
    # then, every call recorded.  An NA here stopped every profiled observer,
    # the bookmarking one included, so emptying the box ended the session at
    # the next change (keyboard review of 2026-11-02).
    threshold <- asScalarNumeric(threshold)
    if (!is_valid_number(threshold)) threshold <- 0
    start_time <- proc.time()[["elapsed"]]
    value <- force(expr)
    end_time <- proc.time()[["elapsed"]]
    elapsed_time <- (end_time - start_time) * 1000
    if (elapsed_time > threshold) {
      new_row <- data.frame(name = name, ms = round(elapsed_time, 3), time = format(Sys.time(), "%H:%M:%S"))
      isolate(profileRecords(rbind(profileRecords(), new_row)))
    }
    value
  }

  output$profiling <- renderText({
    outputComments("In output$profiling", level = DEBUG_LEVEL_VERBOSE)
    records <- profileRecords()
    if (nrow(records) == 0) {
      return("No profiling records yet.")
    }
    paste(
      # %s: ms is round(, 3), and %d stops on a fraction
      sprintf("[%s] %s (%s ms)", records$time, records$name, format(records$ms, trim = TRUE)),
      collapse = "\n"
    )
  })

  #############################################################################
  #                           Initialization                                  #
  #############################################################################

  outputComments(getInstalledPackagesInfo())

  outputComments(
    "**********************************************************************\n",
    "*                       Initializing                                 *\n",
    "**********************************************************************",
    sep = ""
  )

  # The plot; NULL while there is nothing to draw; or the error that stopped the
  # simulation or the plot.  Shiny's own "nothing to show yet" (req()) is
  # swallowed, as it always was, but any other error -- a model parameter that
  # is not usable at an extreme weight, a dose table the validation refuses, a
  # plot too tall to draw -- is handed to renderPlot() below, which says so in
  # the plot area.  Until 2026-10-31 every error was swallowed and the plot
  # simply went blank, with nothing to say why.
  main_plot <- reactive({
    outputComments("In main_plot", level = DEBUG_LEVEL_VERBOSE)
    tryCatch({
      if (is.null(doseTableClean()) || is.null(drugs()) || is.null(plotObjectReactive())) {
        NULL
      } else {
        plotObjectReactive()
      }
    }, error = function(err) {
      if (inherits(err, "shiny.silent.error")) NULL else err
    })
  })

  # The message for the plot area when main_plot() is an error, else NULL
  plotFailure <- function(plot) {
    if (!inherits(plot, "error")) return(NULL)
    outputComments("No plot:", conditionMessage(plot))
    paste0(PLOT_FAILURE_PREFIX, conditionMessage(plot))
  }

  # renderPlot() asks for the height before it draws, so an error in the
  # simulation surfaced here, as red text in the plot area, although main_plot()
  # deliberately shows nothing for it.  Treat it the same way.
  plotHeightOrNothing <- function() {
    height <- tryCatch(plotHeight(), error = function(err) {
      if (!inherits(err, "shiny.silent.error")) {
        outputComments("No plot:", conditionMessage(err))
      }
      NULL
    })
    req(height)
  }

  # What the plot area says instead of a plot, or NULL: the time-units rule, an
  # unreadable patient field or procedure start, or the error that stopped the
  # simulation.  In that order, since the earlier ones explain the later.
  plotMessage <- reactive({
    violation <- timeUnitViolation()
    if (!is.null(violation)) return(violation)
    schedule <- scheduleProblem()
    if (!is.null(schedule)) return(schedule)
    gasRows <- gasRowsProblem()
    if (!is.null(gasRows)) return(gasRows)
    problem <- patientEntryProblem()
    if (!is.null(problem)) return(problem)
    start <- referenceTimeProblem()
    if (!is.null(start)) return(start)
    nothing <- nothingToDraw()
    if (!is.null(nothing)) return(nothing)
    hypoxia <- tryCatch(hypoxiaNothingShown(), error = function(e) NULL)
    if (!is.null(hypoxia)) return(hypoxia)
    plotFailure(main_plot())
  })

  # What the plot area says while it has nothing to draw: the dose table holds
  # no drug (tableDrugs(), R/drug-pipeline.R; every drug in it is drawn, at 0
  # too, since 2026-11-19) and no inhaled agent or carrier gas set above 0
  # (reportableGases()), so an empty table is not a blank plot area.  NULL while the
  # table cannot be read yet, or not at all, which main_plot() then says.
  nothingToDraw <- reactive({
    DT <- tryCatch(doseTableClean(), error = function(e) e)
    if (inherits(DT, "error")) return(NULL)
    if (!is.null(DT)) {
      gas <- isGasDrug(DT$Drug)
      if (length(tableDrugs(DT[!gas, , drop = FALSE])) > 0) return(NULL)
      if (length(reportableGases(DT[gas, , drop = FALSE])) > 0) return(NULL)
      if (gasVentilated(DT[gas, , drop = FALSE])) return(NULL)
    }
    NOTHING_TO_DRAW_MESSAGE
  })

  # Why nothing can be simulated, or NULL: what plotMessage() says before it
  # draws, and the error validating either table would raise.  For the
  # observers that simulate for themselves (Suggest Dosing, Export),
  # which ask it before they start: in an observer a req() ends the work in
  # silence, and an error ends the session (adversarial UI review, 2026-11,
  # findings 7, 8, 10 and 11).
  simulationBlocked <- function() {
    tryCatch({
      problem <- timeUnitViolation()
      if (is.null(problem)) problem <- scheduleProblem()
      if (is.null(problem)) problem <- gasRowsProblem()
      if (is.null(problem)) problem <- patientEntryProblem()
      if (is.null(problem)) problem <- referenceTimeProblem()
      if (is.null(problem)) {
        doseTableClean()
        eventTableClean()
      }
      problem
    },
    shiny.silent.error = function(e) NULL,
    error = function(e) conditionMessage(e))
  }

  output$PlotSimulation <- renderPlot({
    outputComments("In output$PlotSimulation", level = DEBUG_LEVEL_VERBOSE)
    # Said here, in the plot area, because main_plot() swallows errors and the
    # plot would otherwise just stay as it was.
    message <- plotMessage()
    validate(need(is.null(message), message))
    req(main_plot(), cancelOutput = TRUE)
    main_plot()
  }, height = function() {
    # renderPlot() measures before it draws, and with a message there is no
    # plot to measure: a fixed height lets the message above through.
    if (!is.null(plotMessage())) 150 else plotHeightOrNothing()
  })

  # Make drugs and events local to session
  outputComments("Setting Drug and Event Defaults")
  drugDefaults <- reactiveVal(getDrugDefaultsGlobal())

  # Threshold for the MAC series' "time until threshold".  MAC is not a drug and
  # has no row in drugDefaults, so it is kept here; it is edited in the Drug
  # Thresholds dialog with the rest.
  macThreshold <- reactiveVal(GAS_MAC_THRESHOLD)
  eventDefaults <- reactiveVal(getEventDefaults())
  # Alphabetical, for the drug pickers; never index drugDefaults() with it
  drugList <- sortDrugNames(getDrugDefaultsGlobal()$Drug)

  # The drugs offered when a drug is chosen (the dose-table autocomplete and
  # the Add a dose dialog): every drug when the illicit-drug opt-in is on, the
  # non-illicit drugs when it is off (R/illicit-drugs.R).  Alphabetical.
  drugChoices <- reactive(
    sortDrugNames(visibleDrugNames(isTRUE(input$showIllicitDrugs), drugDefaults()))
  )

  # Empty until the drugs are chosen in the startup menu, or a bookmark
  # restores its own (see Startup, below)
  doseTable <- reactiveVal(doseTableBlank)

  emailSendCount <- reactiveVal(0)

  eventTable <- reactiveVal(eventTableInit)

  #############################################################################
  #                              Time units                                   #
  #############################################################################
  # See R/utils-time.R.  The time unit (input$timeUnits) and the time display
  # (input$timeMode) decide how times are shown and typed; the engine works in
  # minutes whatever they are.  The dose table holds its times as typed, so
  # the format they were typed in is kept beside it, in doseTableFormat().
  # doseTable() and its draft are always in that format, and everything that
  # reads or writes their Time strings -- doseTableClean(), the grid, and the
  # add-dose, edit-doses, add-event, edit-events and Suggest Dosing dialogs --
  # goes by it, never by the selectors.  What is drawn (the axis, the hover,
  # the recovery labels) goes by the selectors.  When the selectors change, one
  # observer rewrites the table into the new format, and plotInfo() waits,
  # silently, while the two disagree: nothing is ever simulated from a table
  # read in the wrong unit.

  # The chosen time unit; minutes until the control reports, and for anything
  # that is not a unit.
  timeUnit <- reactive(validTimeUnit(input$timeUnits))

  # The format the selectors ask for.  Days and weeks are always elapsed.
  selectorFormat <- reactive({
    timeFormat(timeUnit(), if (is.null(input$timeMode)) TIME_MODE_DEFAULT else input$timeMode)
  })

  # Starts as the selectors start: minutes and elapsed time, as the UI opens, or
  # a restored bookmark's settings.  The session starts with an empty table
  # (doseTableBlank), the startup menu's Start writes times that are all "0",
  # the same in every format, and onRestored() converts a restored table itself.
  # (Starting from the UI's defaults instead would leave the plot waiting for
  # good whenever a session starts with other settings and nothing converts
  # the table: a browser reconnecting in days, say, since the conversion
  # observer ignores the initial inputs.)
  doseTableFormat <- reactiveVal(isolate(selectorFormat()))

  # The procedure start that times in `format` are read against.  The box is
  # read only in clock mode, so typing in it does not disturb elapsed times.
  referenceFor <- function(format) {
    if (isClockFormat(format)) procedureStart() else REFERENCE_TIME_NONE
  }
  # The Procedure start box, as one string: a link or a forged input could
  # send a vector or a null there, which took the plot down (Carbon's third
  # UI audit, 2026-11-15, M5)
  procedureStart <- function() asScalarString(input$referenceTime)
  # Has the browser's clock, which fills an empty Procedure start, arrived?
  clockArrived <- reactiveVal(FALSE)

  # As referenceFor(), but waiting while a clock-mode procedure start cannot
  # be read (it is empty until the browser's clock arrives, and may be half
  # typed), rather than reading every clock time as missing.
  reqReference <- function(format) {
    reference <- referenceFor(format)
    if (isClockFormat(format)) req(isValidReferenceTime(reference))
    reference
  }

  # Replace the dose table and its format together.  The draft and its undo
  # history are reset here, not left to the doseTable() observer: when dt is
  # identical() to doseTable() that reactiveVal does not invalidate, and the
  # draft would keep strings in the old format.  $do() then $clear(): $clear()
  # alone keeps the current draft.
  setDoseTable <- function(dt, format) {
    doseTable(dt)
    doseTableFormat(format)
    doseTableHistory()$do(dt)$clear()
  }

  # Which unit the Max time and Min time sliders and the Time Display choices
  # were last set up for.  Plain variables, not reactive values: they record
  # what the browser was told.  The initial inputs (a restored bookmark's too)
  # are in place before the server function runs, and the UI built them for
  # that unit.
  sliderUnit <- isolate(timeUnit())
  modeChoicesUnit <- isolate(timeUnit())
  # The Max time and Min time the session last asked for, in minutes, before
  # the shown unit's slider rounded them (timeSliderValues()).  A slider of
  # whole days cannot show a three-hour plot, so a change of unit rounds what
  # is SHOWN and leaves these as they are, and a change of unit and back
  # leaves the plot the length it had.
  sliderWanted <- list(maximum = asScalarNumeric(isolate(input$maximum)),
                       minimum = asScalarNumeric(isolate(input$minimum)))
  # What the server last sent each of those two sliders and has not yet heard
  # back, so that the browser's echo of its own value is never read as the
  # user moving the slider.  NA once the echo has arrived -- one send, one
  # echo -- so that a user dragging back to a value the server once set is
  # still the user.
  sliderSent <- list(maximum = NA_real_, minimum = NA_real_)
  # Send one of them a value, recording it as the server's own.  Only a value
  # the browser does not already hold is recorded: an update that changes
  # nothing is not echoed, and a record left waiting for an echo that never
  # comes would swallow the user's next move to that value.
  setSlider <- function(id, value, ...) {
    if (!isTRUE(value == asScalarNumeric(isolate(input[[id]])))) sliderSent[[id]] <<- value
    updateSliderInput(session, id, value = value, ...)
  }
  # While a slider is dragged, the browser reports a new input$maximum (or
  # input$minimum) every ~250ms, and each one used to invalidate plotInfo()
  # and the whole simulate-and-plot chain below it.  On a heavy dose table
  # (many scheduled drugs near MAX_SCHEDULED_DOSES) a drag through several
  # still-simulatable lengths could queue enough full resimulations, on this
  # single-threaded R process, to disconnect the session -- reproduced
  # intermittently dragging Max time down on a guarded q4h plot (production
  # audit, 2026-11-01).  plotInfo() reads these debounced values, so only the
  # value a slider settles on triggers real work.
  maximumDebounced <- debounce(reactive(input$maximum), 400)
  minimumDebounced <- debounce(reactive(input$minimum), 400)

  # TRUE from when syncTimeSliders() sends the sliders new values until the
  # browser reports them and the debounced values above have caught up: were
  # it cleared on the raw echo, plotInfo() would simulate a scenario or
  # bookmark once with the previous Max time before the debounce delivered
  # the new one.
  sliderPending <- reactiveVal(FALSE)
  observeEvent(list(maximumDebounced(), minimumDebounced()), ignoreInit = TRUE, {
    sliderPending(FALSE)
  })

  # Give the Max time and Min time sliders the unit's range and step
  # (timeSliderRange()), with their values snapped to it.  Without `maximum`
  # or `minimum` the value the session last asked for is kept, snapped.  The
  # values are minutes in every unit, so a change of unit leaves them meaning
  # what they meant; only the step, and so the snapping, changes.
  syncTimeSliders <- function(unit, maximum = NULL, minimum = NULL) {
    if (identical(unit, sliderUnit) && is.null(maximum) && is.null(minimum)) return(invisible())
    # Without a value: the one the session last asked for, not the one the
    # shown unit rounded it to, so that passing through a coarse unit does not
    # overwrite it (sliderWanted, above).  Before the browser has reported a
    # slider there is nothing remembered, and what it shows stands.
    if (is.null(maximum)) maximum <- sliderWanted$maximum
    if (is.null(minimum)) minimum <- sliderWanted$minimum
    if (!is_valid_number(maximum)) maximum <- isolate(input$maximum)
    if (!is_valid_number(minimum)) minimum <- isolate(input$minimum)
    sliderWanted <<- list(maximum = asScalarNumeric(maximum), minimum = asScalarNumeric(minimum))
    shown <- timeSliderValues(sliderWanted, unit)
    maximum <- shown$maximum
    minimum <- shown$minimum
    # New values make the plot wait until the browser reports them, rather
    # than simulate first with the old ones (plotInfo())
    # One number each, whatever the browser or a link sent: a vector made the
    # && below an error, which ended the session at a change of time unit
    # and stopped a bookmark's restore half way (Carbon's third UI audit,
    # 2026-11-15, C2)
    shownMaximum <- asScalarNumeric(isolate(input$maximum))
    shownMinimum <- asScalarNumeric(isolate(input$minimum))
    if (is.na(shownMinimum)) shownMinimum <- 0
    if (!isTRUE(maximum == shownMaximum && minimum == shownMinimum)) sliderPending(TRUE)
    r <- timeSliderRange(unit)
    setSlider("maximum", maximum, min = r$step, max = r$max, step = r$step)
    setSlider("minimum", minimum, min = r$min, max = r$max, step = r$step)
    sliderUnit <<- unit
    invisible()
  }

  # A slider the user moved is a new Max or Min time; the browser echoing one
  # the server sent is not.  Which is which is READ OFF what was sent
  # (sliderSent), never guessed from the value: the server's own corrections
  # record what they meant where they make them, and a plot the program
  # lengthened by itself must not become the length the session asked for
  # (both of Devin's findings on PR 1361).  A value nobody sent is the user's,
  # and so is one a scenario or a restored link set through its own
  # updateSliderInput(), which is what those want.
  observeEvent(list(input$maximum, input$minimum), ignoreInit = TRUE, priority = 20, {
    for (id in c("maximum", "minimum")) {
      shown <- asScalarNumeric(input[[id]])
      if (!is_valid_number(shown)) next
      if (isTRUE(shown == sliderSent[[id]])) {
        sliderSent[[id]] <<- NA_real_
      } else {
        sliderWanted[[id]] <<- shown
      }
    }
  })

  # The window must have a length: Min time is kept a step below Max time.
  # Dragging Max time down to Min time pulls Min time down with it; dragging
  # Min time up to Max time pushes Max time up, or, at the end of the
  # slider, stops a step short.
  observeEvent(input$maximum, ignoreInit = TRUE, {
    maximum <- asScalarNumeric(input$maximum)
    minimum <- asScalarNumeric(input$minimum)
    if (!is_valid_number(maximum) || !is_valid_number(minimum) || minimum < maximum) return()
    # Where the window starts is now this, not what it was before the pull
    pulled <- snapMinimum(minimum, maximum, timeUnit())
    sliderWanted$minimum <<- pulled
    setSlider("minimum", pulled)
  })
  observeEvent(input$minimum, ignoreInit = TRUE, {
    maximum <- asScalarNumeric(input$maximum)
    minimum <- asScalarNumeric(input$minimum)
    if (!is_valid_number(maximum) || !is_valid_number(minimum) || minimum < maximum) return()
    r <- timeSliderRange(timeUnit())
    if (minimum + r$step <= r$max) {
      pushed <- snapMaximum(minimum + r$step, timeUnit())
      sliderWanted$maximum <<- pushed
      setSlider("maximum", pushed)
    } else {
      stopped <- r$max - r$step
      sliderWanted$minimum <<- stopped
      setSlider("minimum", stopped)
    }
  })

  syncTimeModeChoices <- function(unit, selected) {
    updateSelectizeInput(session, "timeMode", choices = timeModeChoices(unit), selected = selected)
    modeChoicesUnit <<- unit
    invisible()
  }

  # The repeating-oral switch of the time settings (see its observer, below)
  repeatingOralSwitch <- new.env(parent = emptyenv())
  repeatingOralSwitch$settled <- FALSE

  # What the server uses to change the time settings itself: loading a
  # scenario, restoring a bookmark, the long-term drug prompt, the
  # repeating-oral switch.  Setting the
  # selectors this way and writing the table with setDoseTable() in the format
  # they will report means their echo finds nothing to convert.
  timeApi <- list(
    setDoseTable = setDoseTable,
    showTimeSettings = function(unit, mode, maximum, minimum = 0) {
      # Time settings chosen for the session (a scenario, a restored link,
      # the long-term prompt) are never replaced by the repeating-oral default
      repeatingOralSwitch$settled <- TRUE
      format <- timeFormat(unit, mode)
      updateSelectInput(session, "timeUnits", selected = format[["unit"]])
      syncTimeModeChoices(format[["unit"]], format[["mode"]])
      syncTimeSliders(format[["unit"]], maximum = maximum, minimum = minimum)
    }
  )

  # The selectors changed: rewrite the dose table into the new format.
  # priority = 10 runs this before the bookmarking observer, so a bookmark
  # never pairs the new selectors with the old table.  The switch applies any
  # unapplied edits in the dose table, as it always has.
  observeEvent(list(input$timeUnits, input$timeMode), ignoreInit = TRUE, priority = 10, {
    target <- selectorFormat()
    unit <- target[["unit"]]
    # Days and weeks have no clock mode: the Time Display is set to elapsed,
    # the only choice it then offers.  Back in minutes or hours it offers both.
    if (!identical(input$timeMode, target[["mode"]]) ||
        (unit %in% CLOCK_TIME_UNITS) != (modeChoicesUnit %in% CLOCK_TIME_UNITS)) {
      syncTimeModeChoices(unit, target[["mode"]])
    }

    from <- doseTableFormat()
    if (identical(from, target)) {
      # The echo of a change the server made (a scenario, a restored bookmark,
      # the long-term prompt, a refused switch): the table is already in it.
      syncTimeSliders(unit)
      return()
    }

    draft <- doseTableDraft()
    res <- rebaseDoseTimes(draft, from, target, procedureStart())
    if (!res$ok) {
      # Clock times cannot be converted without the procedure start.  Put the
      # selectors back; the table is untouched.
      showModal(modalDialog(
        title = "Set a valid procedure start first",
        "The dose table has clock times (HH:MM), which are read from the Procedure start.",
        "Enter the procedure start as HH:MM, then change the time settings again.",
        easyClose = TRUE
      ))
      updateSelectInput(session, "timeUnits", selected = from[["unit"]])
      syncTimeModeChoices(from[["unit"]], from[["mode"]])
      return()
    }

    setDoseTable(res$table, target)
    syncTimeSliders(unit)
    note <- if (unit != from[["unit"]]) {
      # A unit's slider cannot show every length: one of whole days cannot
      # show three hours, and one of minutes does not reach four days.  Say
      # which way the plot drawn had to move, since the user did not ask for
      # it, and that the length they set is still what the session wants.
      shownMaximum <- timeSliderValues(sliderWanted, unit)$maximum
      moved <- if (is_valid_number(sliderWanted$maximum) && is_valid_number(shownMaximum)) {
        if (shownMaximum > sliderWanted$maximum) {
          paste0(" Max time was raised: the ", unit, " slider does not show a plot that short.")
        } else if (shownMaximum < sliderWanted$maximum) {
          paste0(" Max time was shortened: the ", unit, " slider does not reach a plot that long.")
        }
      }
      paste0("Dose times converted to ", unit, ".", moved,
             if (!is.null(moved)) " The length you set comes back in a unit that shows it.")
    } else if (!identicalTable(res$table, draft)) {
      if (isClockFormat(target)) {
        paste0("Elapsed times converted to ", unit, " after the procedure start.")
      } else {
        paste0("Clock times converted to elapsed ", unit, ".")
      }
    }
    if (!is.null(note)) showNotification(note, id = "timeConverted", type = "message")
  })

  # The Time panel's header reads its settings out while it is collapsed:
  # "(minutes, Actual time)", "(days, Elapsed time)".  It follows the
  # selectors, as the axis does.
  output$timeSummary <- renderText({
    timeSettingsText(selectorFormat())
  })

  # The Doses card header says what the times in the table are:
  # "(times in days)", "(HH:MM or minutes)"
  output$doseTimeUnits <- renderText({
    format <- doseTableFormat()
    if (isClockFormat(format)) {
      paste0("(", timeEntryUnitText(format), ")")
    } else {
      paste0("(times in ", timeEntryUnitText(format), ")")
    }
  })

  # The Help tab: see R/help-server.R.  Loading a teaching scenario from the
  # help writes doseTable() and eventTable() directly, as a URL restore does,
  # and sets the time settings through timeApi.
  # The Bayesian Updating panel (R/bayesian-server.R): the measured
  # The audit's button that ends the session on purpose (R/self-test.R).
  # Registered only where the deployment's self_test is on, so a forged
  # input$selfTestFail -- every input from a browser being untrusted -- can
  # end nothing anywhere else.
  selfTestServer(input, config, session)

  # The units used outside the United States (R/internationalUnits.R; Graph
  # Options).  A display option like the pH-stat one: it reaches the plot, the
  # hovers, the gas panels, the fields that ask for a laboratory value, the
  # measured concentrations and the Visualizer, and nothing any engine
  # computes.  Defined here, before the Bayesian panel and the help, because a
  # ?scenario= link loads its scenario (and its measurements) while this
  # function is still running, and the panel then asks what units to show.
  #
  # Three things follow the box, and they move at different times:
  #   unitsOutsideUS() is the box itself, which the plot and the hovers follow;
  #   unitsShown() is the unit the server-held measured concentrations are in,
  #     and that a number written into a field is written in;
  #   unitsTracker$units(id) is the unit of the number a field holds NOW,
  #     which lags the box by the browser's round trip after a conversion.
  # They part only for a moment: when the box is ticked, and when a link made
  # with it ticked is restored (onRestored() below), where on Posit Connect
  # Cloud the box arrives after the page was built and its fields already
  # hold the link's numbers in the link's unit.
  unitsOutsideUS <- reactive(internationalUnits(input[[INTERNATIONAL_UNITS_INPUT]]))
  # On a host that builds the page from the link (shinyapps.io) the box is
  # already ticked here, and the patient's numbers with it in its unit
  unitsShown <- reactiveVal(isolate(unitsOutsideUS()))
  session$userData$unitsShown <- function() unitsShown()
  UNITS_PATIENT_IDS <- names(INTERNATIONAL_PATIENT_FIELDS)
  unitsTracker <- internationalFieldTracker(
    input, c(UNITS_PATIENT_IDS, "physiology_haemoglobin"),
    # the hemoglobin slider is never in a link: it starts in the page's g/dL
    initial = c(rep(isolate(unitsShown()), length(UNITS_PATIENT_IDS)), FALSE))
  session$userData$unitsTracker <- unitsTracker
  # Relabel the Patient Profile's laboratory fields for `si`.  `convert`:
  # their numbers are converted too (a tick of the box); otherwise they are
  # taken to be in `si` already (a link's own numbers).  The hemoglobin
  # slider's number is always converted: no link carries it.
  unitsApplyToFields <- function(si, convert) {
    for (id in UNITS_PATIENT_IDS) {
      f <- INTERNATIONAL_PATIENT_FIELDS[[id]]
      if (convert) {
        internationalConvertField(session, unitsTracker, id, f$quantity, si, f$label,
                                  range = c(f$min, f$max, f$step), siStep = f$siStep)
      } else {
        g <- internationalPatientField(id, si)
        updateNumericInput(session, id, label = g$label, min = g$min, max = g$max, step = g$step)
        unitsTracker$settle(id, si)
      }
    }
    internationalConvertField(session, unitsTracker, "physiology_haemoglobin", "haemoglobin", si,
                              "Haemoglobin", slider = TRUE,
                              range = c(HAEMOGLOBIN_MIN, HAEMOGLOBIN_MAX, HAEMOGLOBIN_STEP),
                              siStep = 5)
    updateSliderInput(session, "physiology_bicarbonate",
                      label = labLabel("Bicarbonate", "bicarbonate", si))
  }
  # A link's units: its numbers are in them (onRestored(), below).  Where the
  # page was built from the link the box is ticked at the start and this has
  # already been done; on a host that pushes the link's inputs after building
  # the page (Posit Connect Cloud) it has not, and the box's arrival would be
  # read as a fresh tick that converted the link's numbers a second time.
  unitsRestore <- function(linkUnits) {
    if (identical(isTRUE(linkUnits), isolate(unitsShown()))) return(invisible())
    unitsShown(isTRUE(linkUnits))
    unitsApplyToFields(isTRUE(linkUnits), convert = FALSE)
    invisible()
  }
  if (isolate(unitsShown())) unitsApplyToFields(TRUE, convert = FALSE)

  # concentrations and the two variabilities.  Created before the help, whose
  # scenarios can carry measurements, because a ?scenario= link loads its
  # scenario while this function is still running (below).  Its arguments are
  # functions, read only once the session runs, so nothing they name needs to
  # exist yet.
  bayes <- bayesianServer(
    input, output, session,
    doseTableClean = function() doseTableClean(),
    doseTableFormat = function() doseTableFormat(),
    drugDefaults = function() drugDefaults(),
    result = function() bayesUpdate(),
    # the unit the table's numbers are in, which a tick of the box converts
    international = function() unitsShown()
  )

  # The I:E ratio (R/gasProperties.R): the fresh gas's inspiratory share adds
  # to the delivered ventilation.  One setting for the whole run and not a
  # field of an event: the panel stages it and Apply applies it.
  ieRatio <- reactiveVal(GAS_IE_DEFAULT)
  # The Physiology panel's controls set by the program (a link, a scenario,
  # Reset to normal; R/physiologyApply.R).  Ticking the endobronchial box
  # moves the shunt slider (the observer below, with the physiology), but not
  # when the box was moved here, whose settings carry their own shunt.
  tubeShown <- NULL
  notePhysiologyShown <- function(settings) {
    tube <- checkPhysiologyEvent(settings)[["endobronchial"]] == 1
    if (!identical(tube, endobronchialFromInput(isolate(input$endobronchialIntubation))))
      tubeShown <<- tube
  }
  # (the settings last put on the panel, which a change of the time typed
  # beside Apply replaces only while the controls still show them)
  physiologyShown <- NULL
  showPhysiologyControls <- function(settings, ie = NULL) {
    notePhysiologyShown(settings)
    physiologyShown <<- settings
    physiologyControlsShow(session, settings, ie)
  }

  # A scenario is a new patient, whose measured concentrations are not the
  # last one's: they are cleared and the variabilities reset, and then the
  # scenario's own, if it has any, are put in.
  helpApi <- helpServer(input, output, session, doseTable, eventTable, drugDefaults,
                        timeApi = timeApi,
                        # A scenario starts from the default MAC threshold
                        # too: an edited one stayed, and a scenario showing
                        # the time until threshold drew another threshold's
                        # curves (Carbon's second repository audit,
                        # 2026-11-19, A2-F17)
                        onLoad = function(s = NULL) {
                          bayes$clear()
                          macThreshold(GAS_MAC_THRESHOLD)
                          # The I:E ratio applied goes back to the default,
                          # which applyHelpScenario() puts on the panel with
                          # the physiology in force at time 0
                          # (R/physiologyApply.R)
                          ieRatio(GAS_IE_DEFAULT)
                          if (!is.null(s))
                            notePhysiologyShown(physiologyEventInForce(
                              physiologyEventsFrom(helpScenarioEventTable(s)), 0))
                        },
                        restoreMeasurements = bayes$restore)

  # Single Paper Review, a tab of its own that shares nothing with the
  # simulator (R/paper-review-app.R).
  paperReviewModuleServer()
  helpPage <- helpApi$page

  ###########
  # Startup #
  ###########

  # A fresh session opens on the drug menu (R/startup-drugs.R).  A bookmark
  # carries its own dose table, which onRestored() puts in, so it skips the
  # menu unless that table is empty.  Shown now, as the session starts, rather
  # than in reply to the browser.
  #
  # A ?scenario= or ?help= link (R/deep-links.R) opens on the scenario or the
  # page instead of the menu.  A bookmark's own dose table wins over
  # ?scenario=.  The link is acted on below, once the dose table's history
  # exists; here it only decides whether the menu opens.
  restoreValues <- session$restoreContext$values
  deepLink <- deepLinkFromQuery(isolate(session$clientData$url_search),
                                isolate(drugDefaults()))
  if (isBookmarkRestore(restoreValues)) deepLink$scenario <- NULL
  startupMenuOpen <- opensOnStartupMenu(restoreValues) && !deepLinkOpens(deepLink)
  if (startupMenuOpen) {
    showModal(startupDrugModal(startupDrugChoices(isolate(drugDefaults()))))
  }
  for (problem in deepLink$problems) {
    outputComments("Link:", problem)
    # held until closed: at 10 s it was gone before anyone read it behind
    # the startup menu (Devin's round-6 audit, L-6)
    showNotification(problem, type = "warning", duration = NULL)
  }

  # app.js asks for the welcome on a first visit, or when a week has passed
  # since the last.  With the menu open it goes at the top of the menu; a
  # modal replacing the menu would leave nothing to choose the drugs with.
  startupWelcome <- reactiveVal(FALSE)
  output$startup_welcome <- renderUI({
    req(startupWelcome())
    startupWelcomeUI()
  })
  observeEvent(input$show_intro_modal, {
    if (startupMenuOpen) {
      startupWelcome(TRUE)
    } else if (!deepLinkOpens(deepLink)) {
      # Someone sent to a scenario or a page by a link is not greeted with
      # the welcome on top of it
      showIntroModal()
    }
  }, once = TRUE)

  startWithChosenDrugs <- function() {
    if (!startupMenuOpen) return(FALSE)
    startupMenuOpen <<- FALSE
    removeModal()
    chosen <- startupChosenDrugs(input)
    outputComments("Starting with:", paste(chosen, collapse = ", "))
    # Its times are all "0", the same in every format: written in the
    # format the table already has.
    setDoseTable(startupDoseTable(chosen, drugDefaults()), doseTableFormat())
    TRUE
  }
  observeEvent(input$startup_ok, {
    startWithChosenDrugs()
  })
  observeEvent(input$startup_tour, {
    if (startWithChosenDrugs()) {
      helpPage("quick-start")
      bslib::nav_select("mainNav", "Help", session = session)
    }
  })

  outputComments("Setup Complete")

  # Get reference time from client
  # The reference time is passed from app.js on event shiny:sessioninitialized
  # Read safely: input$referenceTime != '' on a value that was not one
  # string, and getReferenceTime() on a client_time that was not, ended the
  # session (Carbon's UI audit, 2026-11-14, F6E)
  observeEvent(input$client_time, {
    clockArrived(TRUE)
    if (nzchar(procedureStart())) {
      return()
    }
    outputComments("In observeEvent(input$client_time,...", level = DEBUG_LEVEL_VERBOSE)
    time <- asScalarString(input$client_time)
    outputComments("Reference time from client:", time)
    start <- getReferenceTime(time)
    outputComments("Calculated reference time:", start)
    updateNumericInput(session, "referenceTime", value = start)
  }, ignoreNULL = TRUE, once = TRUE)

  # EVERYTHING IN stanpumpR IS ELAPSED TIME FROM 0 (Steven L. Shafer,
  # 2026-12-14): "never, ever, ever should the program think that doses,
  # events, or physiological changes as happening at fixed time."  A wall
  # clock is a way of SHOWING those times where a start is given.
  #
  # So a change of the Procedure start moves NOTHING.  The events are kept in
  # minutes after the start, which is elapsed time already, so they are left
  # alone; the dose table keeps its times as typed, so a clock string there
  # would be re-read against the new start and the dose would move, and it is
  # rewritten to show the new start's wall clock for the same elapsed time
  # (rebaseDoseTimesForStart()).  Moving the start and moving it back leaves
  # every row as it was.
  #
  # This reverses the anchoring of 2026-12-12 and removes with it
  # eventTimesForStart() and anyClockDoseTimes(), which existed to keep the
  # events in step with doses that kept their wall clock.  The findings that
  # machinery was built from and argued over -- the events moving 12 to 13
  # hours (round-1 F-02), Skip next dose writing a bare offset into a table of
  # clock times (round-2 chatgpt 2), a clock dose and an offset dose swapping
  # order (round-2 R2-02), and the draft-versus-committed hole CodeRabbit
  # found on PR 1269 -- cannot arise when every time is an offset.
  lastProcedureStart <- NULL
  # Set while the observer below writes a rebased table into doseTable(), so
  # that the observer which makes a new table the draft knows this one is a
  # re-rendering and not an Apply (Devin on PR 1329).
  rebasingStart <- FALSE
  observeEvent(input$referenceTime, {
    start <- procedureStart()
    if (!isValidReferenceTime(start)) return()
    old <- lastProcedureStart
    lastProcedureStart <<- start
    if (is.null(old) || identical(old, start)) return()
    format <- doseTableFormat()
    if (!isClockFormat(format)) return()
    rebase <- function(dt) {
      if (is.null(dt) || !is.data.frame(dt) || nrow(dt) == 0) return(dt)
      dt$Time <- rebaseDoseTimesForStart(dt$Time, old, start, format)
      dt
    }
    committed <- doseTable()
    draft <- doseTableDraft()
    newCommitted <- rebase(committed)
    newDraft <- rebase(draft)
    # The committed table is what the plot and a copied link read
    # (doseTableClean()), so it is rebased whether or not the grid holds
    # unapplied edits: leaving it alone left its clock strings to be read
    # against the NEW start, which moved every applied dose -- the very thing
    # this rule forbids -- while the draft stayed put (Devin on PR 1329).
    if (!identicalTable(newCommitted, committed)) {
      # The gas rules remember the exact ventilation row they wrote, its Time
      # string included (gasVentilationRow()); re-rendering that string would
      # otherwise lose the match, and the row would stop following the
      # patient's weight (Devin on PR 1329).
      if (!is.null(gasRulesWrote) && !is.null(gasRulesWrote$time)) {
        wrote <- gasRulesWrote
        wrote$time <- rebaseDoseTimesForStart(wrote$time, old, start, format)
        gasRulesWrote <<- wrote
      }
      rebasingStart <<- TRUE
      doseTable(newCommitted)
    }
    if (!identicalTable(newDraft, draft)) {
      doseTableHistory()$do(newDraft)
      doseTableRefresh(doseTableRefresh() + 1)
    }
    # As with a change of unit, the history does not survive a change of the
    # time base, and it is cleared for EVERY real change of start in clock
    # format, not only one that rewrote the current draft: an undone clock
    # time sitting in the redo stack would come back meaning something else
    # (Devin on PR 1329).
    doseTableHistory()$clear()
  }, ignoreNULL = TRUE)

  # "8:00" is tidied to "08:00" in the box, and nothing else is
  # (procedureStartTidied(), which says why).  It was done in the plot's own
  # reactive until 2026-12-12, where it wrote into the box on every redraw
  # and so wrote into it while the user was still typing: all three round-2
  # auditors of the soak found a clock time typed at ordinary speed settling
  # on the wrong minute.  A plot has no business writing into an input, so
  # it is an observer of the input itself, and the rule is idempotent, so the
  # write it makes does not answer itself.
  observeEvent(input$referenceTime, {
    if (!isClockFormat(selectorFormat())) return()
    tidy <- procedureStartTidied(procedureStart())
    if (is.null(tidy)) return()
    updateTextInput(session, "referenceTime", value = tidy)
  }, ignoreNULL = TRUE)

  # The procedure start for what is drawn (the axis and hover labels), which
  # follow the selectors: REFERENCE_TIME_NONE when times are elapsed, and in
  # clock mode a readable "HH:MM" (it waits until there is one).
  referenceTime <- reactive({
    reqReference(selectorFormat())
  })

  # The last panel clicked (imgDrugTime()), NULL before any click
  DrugTimeUnits <- reactiveVal(NULL)
  # Its drug, or NULL: what the Edit doses dialog's buttons are about (they
  # need no time)
  clickedDrug <- function() {
    x <- DrugTimeUnits()
    drug <- if (is.list(x)) asScalarString(x$drug) else ""
    if (nzchar(drug)) drug else NULL
  }

  ##########################################################
  # Code to save state in url and then restore from url

  url <- reactiveVal("")

  # Nothing of a reviewed paper goes into the URL (its model names, the
  # patient and doses simulated): Single Paper Review's inputs are all
  # excluded (paperReviewModuleServer()).  Set before every doBookmark(),
  # which reads the exclusions before it calls onBookmark().
  excludeFromBookmark <- function(names)
    setBookmarkExclude(c(bookmarksToExclude,
                         # what the Physiology panel stages until Apply
                         # (R/physiologyApply.R): a link carries the events
                         PHYSIOLOGY_CONTROL_INPUTS,
                         grep(paste0("^", PAPER_REVIEW_MODULE_ID, "-"), names, value = TRUE)))

  # Every time an input changes, and every time a table onBookmark() saves
  # changes, after the observers that change them: the link was made from
  # the input alone, at the default priority, so it ran before Apply's
  # observer (priority -1) stored the draft and kept the table from before
  # Apply until another input changed, in the address bar and in the link
  # the Export panel emails (Gemini's production audit, 2026-11-08, finding 3).
  observe({
    profileCode({
      excludeFromBookmark(names(reactiveValuesToList(input)))
      doseTable(); doseTableFormat(); eventTable(); macThreshold(); drugDefaults()
      bayes$rows()
      session$doBookmark()
    }, name = "doBookmark observer")
  }, priority = -10)

  # This gets called before bookmarking to prepare values that need to be saved
  onBookmark(function(state) {
    profileCode({
      state$values$DT <- doseTable()
      # The format DT's Time strings are in ("days/relative"); see doseTableFormat()
      state$values$doseTableFormat <- timeFormatString(doseTableFormat())
      state$values$ET <- eventTable()
      # Edited thresholds travel with the URL, so a restored session reports
      # the same times until threshold.  endCe is saved as stored (the gases'
      # at the reference age), keyed by drug, so a changed drug list does not
      # misalign it.
      state$values$macThreshold <- macThreshold()
      # The Shunt fraction slider is the shunt under anesthesia too (R/
      # endobronchial.R, 2026-11-28): a link without this was made when the
      # slider acted only with the tube and sat hidden at 50%
      state$values$shuntRule <- SHUNT_BOOKMARK_RULE
      # The I:E ratio applied, one setting for the run: the panel's control
      # stages it and is not in the link (R/physiologyApply.R)
      state$values$ieRatio <- ieRatio()
      state$values$endCe <- changedThresholds(drugDefaults())
      # And the Drug Library's changes, which the dose table's units, targets
      # and measured levels are in: a link without them reopened a drug moved
      # to ng in mcg, its converted target 1000 times too high (Carbon's
      # third UI audit, 2026-11-15, C4).  Only the changed rows.
      state$values$drugLibrary <- changedDrugLibrary(drugDefaults())
      # The Bayesian update's measured concentrations, in minutes (complete
      # rows only); saved only when there are some, to keep links short.
      stored <- bayes$rows()
      measured <- bayesRowsToObservations(stored$rows, stored$format, procedureStart())
      # in each drug's own unit, whatever the panel shows: a link carries one
      # meaning for its numbers, which the restore turns into the units then
      # shown (bayes$restore(); R/internationalUnits.R)
      if (nrow(measured) > 0)
        measured$Concentration <- concentrationEntered(measured$Concentration, measured$Drug,
                                                       drugDefaults(), isolate(unitsShown()))
      if (nrow(measured) > 0) state$values$bayes <- measured
      excludeFromBookmark(isolate(names(input)))
    }, name = "onBookmark()")
  })

  # This gets called after bookmarking is completed
  onBookmarked(function(url) {
    profileCode({
      # A bookmark longer than the server accepts cannot be reopened, so the
      # address bar is left at the plain app address rather than at a link
      # that fails, and the user is told (bookmarkForAddressBar()).
      link <- bookmarkForAddressBar(url)
      url <- link$url
      if (!is.null(link$problem)) {
        showNotification(link$problem, id = "bookmarkTooLong", type = "warning", duration = 10)
      }
      # The browser keeps the case too, so that a session the server's idle
      # timeout cuts off can be brought back whichever reload the user
      # reaches for (R/session-restore.R).  The address alone is not enough:
      # stanpumpR.io shows the app in a frame, so the address the case is
      # written into is the frame's, not the one the browser reloads.
      # isolate() as the debug level below: the observer that bookmarks
      # already depends on the dose table, and this must add no dependency
      # of its own
      session$sendCustomMessage("stanpumpR-save-case",
                                savedCase(url, link$problem, isolate(doseTable())))
      # The address bar keeps ?debug= across reloads; url(), which is
      # emailed with a slide, does not carry it.
      updateQueryString(withDebugQuery(url, isolate(session$userData$debug()), config$debug))
      url(url)
    }, name = "onBookmarked()")
  })

  onRestored(function(state) {
    # The page holds its offer of a kept case until it hears whether the
    # address it was opened with carried one of its own (R/session-restore.R).
    # It cannot tell from the address: the bookmark observer below reports the
    # blank table BEFORE the doses are restored, so its first word is "empty"
    # even for a link that is restoring a case, and the offer went up over a
    # session that was restoring correctly (Devin's review of PR 1252).  This
    # is that word, sent for any link with a DT in it, a malformed one
    # included, so that the offer is never left waiting for ever.
    session$sendCustomMessage("stanpumpR-restored",
                              list(case = restoredCase(state$values)))
    # Shiny calls this for any query string; ?debug=1 alone has no dose table,
    # and restoring its absence would leave the dose table unusable (and turn
    # off adjustToFFM, below, as if for an old bookmark).
    if (!isBookmarkRestore(state$values)) return()
    # A restored link brings its own time settings: the repeating-oral switch
    # is not applied to them
    repeatingOralSwitch$settled <- TRUE
    profileCode({
      outputComments(
        "***************************************************************************\n",
        "*                       Restoring Session from URL                        *\n",
        "***************************************************************************",
        sep = ""
      )
      # The link's own settings, sent to the controls where the page build
      # did not restore them -- which is every control on a host that does
      # not give the page build the query string (restoredInputValues(),
      # R/bookmark-restore.R, which says why and what it refuses).  Nothing
      # is sent where the page build did restore them, so on shinyapps.io
      # this sends nothing and changes nothing.  The time settings are set
      # together below, their sliders' range following the unit.
      # The units the link was made in (R/internationalUnits.R), recorded
      # before anything below writes a field or the measured concentrations:
      # the link's numbers are in them.  On a host that builds the page from
      # the link the box is already ticked and this finds nothing to do; on
      # one that does not (Posit Connect Cloud) the box arrives with the
      # pushed inputs, after the page was built in the US units, and without
      # this its change was read as a fresh tick that converted the link's
      # numbers a second time.
      unitsRestore(internationalFromInput(state$input))
      pushed <- restoredInputValues(state$input, function(name) isolate(input[[name]]))
      multiple <- names(bookmarkMultipleInputs())
      for (name in names(pushed)) {
        if (name %in% multiple) {
          # a checkbox group is set by its selection, not by one value
          updateCheckboxGroupInput(session, name, selected = pushed[[name]])
        } else {
          session$sendInputMessage(name, list(value = pushed[[name]]))
        }
      }
      if (length(pushed) > 0) {
        outputComments("inputs the page build did not restore:",
                       paste(names(pushed), collapse = " "))
      }

      # The table is written in the format it was saved in; a bookmark made
      # before time units existed was in minutes, clock or elapsed as its Time
      # Display was.  The selectors were restored by the UI (app_ui(), which
      # also picks a unit for an old bookmark from its Max time), so the table
      # is converted to what they show.  The conversion observer does not run
      # for restored inputs, so it is done here.
      saved <- parseTimeFormat(state$values$doseTableFormat)
      # A bookmark that saved neither carries the clock time it always fell
      # back to: it was made while the app opened in clock time, so it is not
      # read with today's TIME_MODE_DEFAULT
      if (is.null(saved)) {
        saved <- timeFormat(TIME_UNIT_DEFAULT, asScalarString(state$input$timeMode, "clock"))
      }
      # The link's Drug Library first, since its units are the dose table's
      # and its targets are in its concentration units (restoredDrugLibrary(),
      # held to the dialog's own rules)
      restoredLibrary <- restoredDrugLibrary(state$values$drugLibrary)
      if (!identical(restoredLibrary$table, drugDefaults())) drugDefaults(restoredLibrary$table)
      if (length(restoredLibrary$problems) > 0) {
        showNotification(paste(restoredLibrary$problems, collapse = " "), id = "bookmarkLibrary",
                         type = "warning", duration = 15)
      }
      # Always there: a link without a dose table returned above.  Read as
      # untrusted input: a link is text anyone can write (R/bookmark-restore.R).
      restoredDT <- restoredDoseTable(state$values$DT, drugDefaults())
      DT <- restoredDT$table
      # A drug whose library row the link could not apply keeps the units in
      # force, and the link's numbers for it, written in its own units, are
      # converted into them (restoredLinkFactors()): a target, a threshold, a
      # measured level (Carbon's fourth UI audit, 2026-11-15, C2)
      linkFactors <- restoredLinkFactors(restoredLibrary$linkUnits, drugDefaults())
      if (length(linkFactors) > 0) {
        converted <- doseTableRescaleTargets(DT, linkFactors)
        if (is.null(converted)) {
          # A target past the ceiling in the units in force is left out
          drop <- as.character(DT$Drug) %in% names(linkFactors) & isTciUnit(DT$Units)
          DT <- DT[!drop, , drop = FALSE]
          showNotification("A target of the link's could not be converted to the units in force, and was left out.",
                           id = "bookmarkTargets", type = "warning", duration = 15)
        } else {
          DT <- converted
        }
      }
      if (length(restoredDT$notes) > 0) {
        showNotification(paste(restoredDT$notes, collapse = " "), id = "bookmarkRenamed",
                         type = "warning", duration = 20)
      }
      restoredET <- restoredEventTable(state$values$ET, getEventDefaults(), eventTableInit)
      if (restoredDT$changed || restoredET$changed) {
        showNotification(paste("The link's dose or event table had entries that could not be read.",
                               "They were left out; check the tables."),
                         id = "bookmarkUnreadable", type = "warning", duration = 10)
      }
      # The format the table is written INTO, and the start its clock times
      # are read against: the link's own, which on a host whose page build
      # restored the inputs is what the controls already show, and on one
      # that did not is still only in the link.  Reading the controls there
      # would have rebased a case saved in clock time against whatever the
      # Procedure start happened to hold -- the browser's clock -- moving
      # every dose by the difference.
      restoredMaximum <- asScalarNumeric(state$input$maximum)
      restoredMinimum <- asScalarNumeric(state$input$minimum)
      if (is.na(restoredMinimum)) restoredMinimum <- 0
      # The unit the link opens in, resolved by the one function app_ui()
      # resolves it with (bookmarkTimeUnit()): its own where that is one of
      # the units, and otherwise the one its Max time implies.  The page
      # build does that for the controls, but on a host that gives the page
      # build no query string it does not happen at all, and a week-long
      # bookmark with no unit -- or with one that cannot be read -- opened in
      # minutes and had its Max time snapped to the one day that slider can
      # show, hiding every dose after it (Devin's and CodeRabbit's reviews of
      # PR 1287).  One function so the two cannot drift again.
      target <- timeFormat(
        bookmarkTimeUnit(state$input$timeUnits, restoredMaximum),
        asScalarString(state$input$timeMode, selectorFormat()[["mode"]]))
      linkStart <- asScalarString(state$input$referenceTime, procedureStart())
      res <- rebaseDoseTimes(DT, saved, target, linkStart)
      if (res$ok) {
        setDoseTable(res$table, target)
        # The selectors do not show the link's format, so the page build did
        # not restore them: all four settings are set together, the sliders'
        # range and step following the unit.
        heldMaximum <- asScalarNumeric(isolate(input$maximum))
        heldMinimum <- asScalarNumeric(isolate(input$minimum))
        if (!identical(target, selectorFormat())) {
          timeApi$showTimeSettings(target[["unit"]], target[["mode"]],
                                   restoredMaximum, restoredMinimum)
        } else if (!is.na(restoredMaximum) &&
                   (!isTRUE(restoredMaximum == heldMaximum) ||
                    !isTRUE(restoredMinimum == heldMinimum))) {
          # The selectors restored and the sliders did not
          syncTimeSliders(target[["unit"]], maximum = restoredMaximum, minimum = restoredMinimum)
        } else if (!isTRUE(restoredMaximum == snapMaximum(restoredMaximum, target[["unit"]]))) {
          # A Max time the unit's slider cannot show (an old bookmark's 16
          # weeks in days, 100 minutes from before the slider in hours): put
          # it on the slider's steps.
          syncTimeSliders(target[["unit"]], maximum = restoredMaximum, minimum = restoredMinimum)
        }
      } else {
        # Clock times and no readable procedure start: keep the table as
        # saved, and show the selectors that match it.
        setDoseTable(DT, saved)
        timeApi$showTimeSettings(saved[["unit"]], saved[["mode"]], restoredMaximum, restoredMinimum)
        showNotification("The dose table's clock times need a procedure start (HH:MM).",
                         type = "warning", duration = 10)
      }
      outputComments("doseTable:")
      outputComments(DT)
      ET <- restoredET$table
      # A link from before Apply (2026-12-04) drew its Physiology panel's
      # settings from time 0 when it had no physiology event: they are read
      # as an event at time 0, so it draws what it drew (R/physiologyApply.R)
      linkPhysiology <- physiologyLinkEvent(state$input, state$values, ET)
      if (!is.null(linkPhysiology)) {
        made <- physiologyEventRecord(ET, 0, linkPhysiology)
        if (!is.null(made$table)) ET <- made$table
      }
      eventTable(ET)
      # The I:E ratio applied: the link's own, or, in a link from before
      # Apply, its control's, which acted on the whole run
      ieRatio(tryCatch(ieRatioFromInput(
        if (!is.null(state$values$ieRatio)) state$values$ieRatio else state$input$physiology_ie),
        error = function(e) GAS_IE_DEFAULT))
      # The panel shows the physiology in force at time 0, and nothing staged
      showPhysiologyControls(physiologyEventInForce(physiologyEventsFrom(ET), 0), ieRatio())
      # The link's events are in minutes after the link's own start: a later
      # edit moves them from there.  The LINK's start, not the box's, which
      # holds it only where the page build restored it -- elsewhere the box
      # catches up a moment later, and recording what it held until then
      # would make the observer read that catching-up as the user moving the
      # start, and shift every event by the difference.
      if (isValidReferenceTime(linkStart)) lastProcedureStart <<- linkStart
      outputComments("eventTable:")
      outputComments(ET)
      # Thresholds, when the bookmark has them; bookmarks made before they
      # were saved keep the defaults.
      linkEndCe <- state$values$endCe
      if (length(linkFactors) > 0 && length(linkEndCe) > 0 && !is.null(names(linkEndCe))) {
        moved <- names(linkEndCe) %in% names(linkFactors)
        value <- linkNumbers(linkEndCe)
        value[moved] <- value[moved] * linkFactors[names(linkEndCe)[moved]]
        linkEndCe <- stats::setNames(value, names(linkEndCe))
      }
      restored <- restoreThresholds(drugDefaults(), linkEndCe,
                                    state$values$macThreshold)
      drugDefaults(restored$drugDefaults)
      macThreshold(restored$macThreshold)
      outputComments("macThreshold:", restored$macThreshold)
      # Bookmarks made before the fat-free-mass switch existed were simulated
      # on total body weight; restore them that way so their output is unchanged.
      if (is.null(state$input$adjustToFFM)) {
        updateCheckboxInput(session, "adjustToFFM", value = FALSE)
      }
      # A link made while one between-patient variability served clearance
      # and volume (until 2026-12-13): its value is the volume's too
      # (bayesVolumeFromLink(), R/bayesian-server.R)
      linkVolumeVariability <- bayesVolumeFromLink(state$input)
      if (!is.null(linkVolumeVariability)) {
        updateSliderInput(session, "bayesVolumeVariability", value = linkVolumeVariability)
      }
      # The Bayesian update's measured concentrations, read as untrusted
      # input like the tables, into the table in the format now shown
      restoredBayes <- restoredBayesObservations(state$values$bayes, drugDefaults()$Drug,
                                                    drugDefaults())
      if (length(linkFactors) > 0 && nrow(restoredBayes$table) > 0) {
        # keyed by the name the level was SAVED under, never the renamed one: a
        # retired drug's level is renamed above, and its factor is stored under
        # the old name (CodeRabbit on PR #1477)
        savedDrug <- restoredBayes$savedDrug
        if (is.null(savedDrug)) savedDrug <- restoredBayes$table$Drug
        moved <- savedDrug %in% names(linkFactors)
        restoredBayes$table$Concentration[moved] <- restoredBayes$table$Concentration[moved] *
          linkFactors[savedDrug[moved]]
      }
      if (restoredBayes$changed) {
        showNotification("The link's measured concentrations had entries that could not be read. They were left out.",
                         id = "bookmarkBayesUnreadable", type = "warning", duration = 10)
      }
      # against the LINK's Procedure start, not the box's, for the reason
      # the dose table is rebased against it above
      if (nrow(restoredBayes$table) > 0) {
        bayes$restore(restoredBayes$table, reference = linkStart)
      }
      # A restored dose table with an illicit drug in it turns the opt-in on, so
      # the drug is not hidden from the table it is part of (R/illicit-drugs.R).
      if (any(isIllicitDrug(DT$Drug, drugDefaults()))) {
        updateCheckboxInput(session, "showIllicitDrugs", value = TRUE)
      }
    }, name = "onRestored()")
  })


  ######################
  ## Dose Table Loop  ##
  ######################

  # Holds the current state of the table as the user edits it without applying
  # it, to allow the user to make many successive edits quickly and undo/redo edits
  doseTableHistory <- undomanager::undomanager(type = "data.frame")$reactive()

  doseTableDraft <- reactive(doseTableHistory()$value)

  # What the browser tests (tests/playwright) read back from the server: the
  # draft, the committed table and its format.  exportTestValues() does
  # nothing unless the app runs with options(shiny.testmode = TRUE).
  exportTestValues(
    doseTableDraft = doseTableDraft(),
    doseTable = doseTable(),
    doseTableFormat = timeFormatString(doseTableFormat()),
    canUndo = doseTableHistory()$can_undo,
    canRedo = doseTableHistory()$can_redo,
    # what the dialogs' grids write (tests/playwright/table-grid.test.js)
    eventTable = eventTable(),
    endCe = as.list(stats::setNames(drugDefaults()$endCe, drugDefaults()$Drug)),
    colors = as.list(stats::setNames(drugDefaults()$Color, drugDefaults()$Drug))
  )

  # Open on what a ?scenario= or ?help= link asks for (R/deep-links.R).  Done
  # here rather than at Startup because setDoseTable() writes the history
  # above.  A ?help= link alone leaves the simulator behind the help empty,
  # as the session started; a bookmark keeps its own table (onRestored()).
  if (!startupMenuOpen && !is.null(deepLink$scenario) && !isBookmarkRestore(restoreValues)) {
    isolate({
      outputComments("Opening on scenario", deepLink$scenario$id, "from the URL")
      helpApi$loadScenario(deepLink$scenario)
    })
  }
  if (!is.null(deepLink$help)) {
    outputComments("Opening on help page", deepLink$help, "from the URL")
    helpPage(deepLink$help)
    bslib::nav_select("mainNav", "Help", session = session)
  }

  # Bumped to force the dose table to re-render when applyGasTableRules()
  # puts back exactly what the draft already held (e.g. the user deleted the
  # ventilation row): the reactiveVal would not invalidate on an identical value,
  # and the table on screen would then disagree with the draft.
  doseTableRefresh <- reactiveVal(0)

  # Weight for the default ventilation.  Must not block or error if the weight
  # box is momentarily empty, so fall back to 70 kg.
  gasVentilationWeight <- function() {
    tryCatch(isolate(weight()), error = function(e) 70)
  }
  # ... and the patient's body, whose oxygen consumption the default and the
  # least ventilation and the oxygen the rules supply follow (getGasBody();
  # Richard Epstein's review, 2026-12-07).  NULL, the weight alone, when the
  # patient cannot be read.
  gasRulePatient <- function() list(height(), age(), sex(), adjustToFFM())
  gasVentilationBody <- function() {
    tryCatch(isolate(getGasBody(weight(), height = height(), age = age(), sex = sex(),
                                adjustToFFM = adjustToFFM())),
             error = function(e) NULL)
  }
  # The gas rules on a table, or the table as it is while the patient cannot
  # be read: with a field blank they would fall back to the weight alone, and
  # a floor raised on it stays once the field is filled again, the rules only
  # raising a rate (Devin's and CodeRabbit's reviews of PR 1214); the profile
  # observer below applies them once the patient can be read
  #
  # The ventilation ROW the rules last wrote, so that the row they wrote
  # themselves follows a change of patient rather than only ever being raised
  # (gasVentilationRow(); Shafer, 2026-12-13, asked whether it should be
  # recomputed when the weight changes: "Yes").  NULL until they have written
  # one here, so a row carried in by a link or typed before this session is
  # never rewritten: nothing says it was theirs.
  #
  # `gasRules()` itself is free of side effects.  It reports what it wrote
  # through `record`, and ONLY a caller that goes on to store the table it
  # returns remembers that (gasRulesStored()).  A diagnostic that calls the
  # rules and throws the table away must not advance the record: doing so let
  # a mere validity check consume a patient change, so that applying a draft
  # afterwards kept the old rate (Devin's and CodeRabbit's findings on PR
  # 1307).  A write to the DRAFT does not record either: the draft may be
  # discarded, and the rules run again against the committed table on Apply.
  gasRulesWrote <- NULL
  gasRules <- function(dt, record = NULL) {
    body <- gasVentilationBody()
    if (is.null(body)) return(dt)
    applyGasTableRules(dt, gasVentilationWeight(), gasRuleAltitude(), gasRuleReference(),
                       body = body, written = gasRulesWrote, record = record)
  }
  # Run the rules and remember what they wrote, for a caller that stores the
  # table.  `store` is given the fixed table and answers whether it kept it: a
  # table refused for want of room leaves the record where it was.
  gasRulesStored <- function(dt, store) {
    record <- new.env(parent = emptyenv())
    fixed <- gasRules(dt, record)
    if (isTRUE(store(fixed))) gasRulesWrote <<- record$wrote
    invisible(fixed)
  }

  # Altitude for the gas rules (ensureGasAir() adds oxygen with the air at
  # altitude): that in force at time 0, the physiology event's at time 0 or
  # sea level (physiology is always events, R/physiologyApply.R).  Never an
  # error: sea level then.
  # How the gas rules read the table's times (gasTimeValue()): the format
  # the table was typed in and, in clock time, the Procedure start, so that
  # they order the rows as doseTableClean() does
  gasRuleReference <- function() {
    tryCatch(isolate({
      format <- doseTableFormat()
      list(reference = referenceFor(format), unit = format[["unit"]])
    }), error = function(e) NULL)
  }
  # The Procedure start once it has stopped changing: the rules are applied
  # again when it moves (below), and not at each start read on the way while
  # one is typed, which could each add a row
  gasRuleStart <- debounce(reactive(tryCatch(procedureStart(), error = function(e) NULL)), 1000)

  gasRuleAltitude <- function() {
    tryCatch(isolate({
      physiologyEventInForce(physiologyEventsFrom(eventTable()), 0)[["altitude"]]
    }), error = function(e) ALTITUDE_DEFAULT)
  }

  showDoseTableFull <- function() {
    showNotification(sprintf("The dose table holds at most %d doses. Delete some doses first.",
                             MAX_DOSE_ROWS - 1L), type = "error", duration = 10)
  }

  # A table a dialog's button built (Add a dose, Skip next dose, Stop, Edit
  # doses, Suggest Dosing), written to doseTable(): the gas rules applied
  # first, as the doseTable() observer below would, so that the rows they add
  # are counted, then held to the row limit (doseTableWithinLimit()).
  # FALSE, said and nothing written, when the doses would be more than the
  # table holds; the caller then leaves its dialog open.  Each wrote its table
  # unchecked, and one row past the limit cost the dose grid, the plot and
  # the undo history (Carbon's UI audit, 2026-11-14, F3).
  commitDoseTable <- function(dt) {
    # The dialogs (Add, Skip next dose, Stop, Edit doses, Suggest Dosing)
    # build on the committed table, and a write to it resets the draft: edits
    # typed into the grid and not yet applied were lost without a word, with
    # their undo history (Carbon's second repository audit, 2026-11-19,
    # A2-F18).  So nothing is written while the draft differs; the caller
    # keeps its dialog open where it can.
    if (!identicalTable(doseTableDraft(), doseTable())) {
      showNotification(DOSE_TABLE_UNAPPLIED_MESSAGE, type = "warning", duration = 10)
      return(FALSE)
    }
    kept <- FALSE
    gasRulesStored(dt, function(fixed) {
      fixed <- doseTableWithinLimit(fixed)
      if (is.null(fixed)) return(FALSE)
      doseTable(fixed)
      kept <<- TRUE
      TRUE
    })
    if (!kept) {
      showDoseTableFull()
      return(FALSE)
    }
    TRUE
  }

  # A table that holds an inhaled agent without the oxygen and ventilation
  # rows it needs, which the gas rules could not add for want of room (a
  # link's full table, below): nothing is simulated, where the gas engine read
  # the missing ventilation as 0 (CodeRabbit on PR #730)
  gasRowsProblem <- reactive({
    dt <- doseTable()
    # the rules read the altitude and the weight, isolated: read here so that
    # this is asked again when either changes and the table cannot take the
    # rows they add (CodeRabbit on PR 1147)
    tryCatch(physiologyEventsAll(), error = function(e) NULL)
    tryCatch(weight(), error = function(e) NULL)
    tryCatch(gasRulePatient(), error = function(e) NULL)
    # ... and the Procedure start, which in clock time orders the rows
    # (Devin's review of PR 1167)
    gasRuleStart()
    if (is.null(dt) || !any(isGasDrug(dt$Drug))) return(NULL)
    fixed <- gasRules(dt)
    if (identicalTable(fixed, dt)) return(NULL)
    # ... and only where the rules' table CANNOT be stored, which is what this
    # message is about.  Any other difference is one of theirs still to be
    # written: the patient observer defers while the grid holds unapplied
    # edits, and since the ventilation row follows the patient every change of
    # weight leaves such a difference, which read as a full table and stopped
    # the simulation until the edits were applied or undone (CodeRabbit on PR
    # 1307, the half of its finding that outlived the record fix).
    if (!is.null(doseTableWithinLimit(fixed))) return(NULL)
    sprintf(paste("An inhaled agent needs its oxygen and ventilation rows, and the dose table,",
                  "which holds at most %d doses, has no room for them. Delete some doses."),
            MAX_DOSE_ROWS - 1L)
  })

  observeEvent(doseTable(), {
    # Every route into doseTable() -- Apply Changes, the add-dose dialog,
    # Suggest Dosing, restoring a bookmark -- passes through here, so this is
    # where the gas rules (see applyGasTableRules()) are enforced.  Fixing the
    # table sets doseTable() again, which brings this observer straight back.
    record <- new.env(parent = emptyenv())
    fixed <- gasRules(doseTable(), record)
    if (!identicalTable(fixed, doseTable())) {
      # The dialogs' tables arrive with the rules applied and within the row
      # limit (commitDoseTable()); a link's table (restoredDoseTable() keeps
      # MAX_DOSE_ROWS - 1 rows) may have no room for the rows they add, and
      # is then kept as it came rather than stored past the limit, which
      # would cost the grid and the plot.
      fixed <- doseTableWithinLimit(fixed)
      if (!is.null(fixed)) {
        gasRulesWrote <<- record$wrote
        doseTable(fixed)
        return()
      }
      showNotification(sprintf(paste(
        "The dose table holds at most %d doses, which leaves no room for the oxygen or",
        "ventilation row an inhaled agent needs. Delete some doses."), MAX_DOSE_ROWS - 1L),
        type = "warning", duration = NULL)
    }
    # A newly applied or restored table becomes the draft and starts a fresh
    # history: there are no earlier drafts to step back to.  A rewrite that
    # only re-renders the times for a new Procedure start is not a new table,
    # and the draft it would discard is what the user has typed and not
    # applied (Devin on PR 1329), so that one says so and the draft stands.
    if (isTRUE(rebasingStart)) {
      rebasingStart <<- FALSE
    } else {
      doseTableHistory()$do(doseTable())$clear()
    }
  })

  # The gas rules read the altitude at the start (gasRuleAltitude()): when
  # it changes, they are applied again, so that oxygen joins the air as the
  # altitude is raised.  Not while the grid holds unapplied edits, which a
  # write to doseTable() would discard; the rules then run when they are
  # applied.
  # The same when the weight changes, which the minimum ventilation and the
  # oxygen consumed follow (Devin and CodeRabbit on PR 1142).
  observeEvent(list(tryCatch(physiologyEventsAll(), error = function(e) NULL),
                    tryCatch(weight(), error = function(e) NULL),
                    # ... and the height, age, sex and fat-free-mass switch,
                    # which the oxygen consumption follows (getGasBody())
                    tryCatch(gasRulePatient(), error = function(e) NULL),
                    # ... and the Procedure start, which in clock time decides
                    # which rows come before the ventilation's (Devin's review
                    # of PR 1167: moved from 23:58 to 00:00, oxygen at 23:59
                    # is no longer flowing when a ventilation at 00:01 starts)
                    gasRuleStart(),
                    # ... and when unapplied grid edits are undone, so rules
                    # put off for them run then (CodeRabbit on PR 1147)
                    tryCatch(identicalTable(doseTableDraft(), doseTable()),
                             error = function(e) NULL)), {
    dt <- doseTable()
    if (is.null(dt) || !identicalTable(doseTableDraft(), dt)) return()
    # Only once the patient can be read: with a field blank the rules would
    # fall back to the weight alone, and a floor raised on it stays after the
    # field is filled again, the rules only raising a rate (Devin's review of
    # PR 1214)
    if (is.null(gasVentilationBody())) return()
    gasRulesStored(dt, function(fixed) {
      if (identicalTable(fixed, dt)) return(TRUE)   # nothing to write, record stands
      within <- doseTableWithinLimit(fixed)
      if (is.null(within)) return(FALSE)            # no room: the record stands too
      said <- gasRulesChangeText(dt, within)
      doseTable(within)
      if (!is.null(said)) showNotification(said, type = "message", duration = 15)
      TRUE
    })
  }, ignoreInit = TRUE)

  observe({
    shinyjs::toggleState(
      "dosetable_apply",
      condition = !identicalTable(doseTableDraft(), doseTable())
    )
  })

  observe({
    shinyjs::toggleState("dosetable_undo", condition = doseTableHistory()$can_undo)
    shinyjs::toggleState("dosetable_redo", condition = doseTableHistory()$can_redo)
  })

  # After the grid's own observer (priority 0): a cell committed as the focus
  # left it for the button arrives with the click, and is in the draft that
  # is applied
  observeEvent(input$dosetable_apply, {
    shinyjs::disable("dosetable_apply")
    doseTable(doseTableDraft())
  }, priority = -1)

  observeEvent(input$dosetable_undo, {
    doseTableHistory()$undo()
  })

  observeEvent(input$dosetable_redo, {
    doseTableHistory()$redo()
  })

  # An edited dose table from the grid, made in the time format `stamp`,
  # stored as the new draft: what either grid sends goes through here
  # (R/dose-grid.R).  Returns TRUE if the draft changed.
  storeGridEdit <- function(data, stamp, stampReference = NULL) {
    # An edit made in a grid drawn before a change of time unit or display
    # arrives in the old format: in minutes, say, when the table is now in
    # days.  Stored as it came, Apply would move every dose 1440-fold, so it
    # is converted; and the grid is redrawn, in the current format.
    format <- doseTableFormat()
    if (!is.null(stamp) && !identical(stamp, format)) {
      doseTableRefresh(doseTableRefresh() + 1)
      res <- rebaseDoseTimes(data, stamp, format, procedureStart())
      if (!res$ok) return(FALSE)
      data <- res$table
    }
    # An edit drawn under an earlier Procedure start: its clock strings mean
    # what they meant then, so they are re-rendered against the start in force
    # before anything is stored.  The format stamp alone did not catch this --
    # the unit and mode had not changed -- so an edit committed in the moment
    # between a change of start and the rebased draft arriving put the old
    # strings back, and Apply moved those doses (CodeRabbit on PR 1329).
    # Towards the last READABLE start, not the box's current contents: with
    # the Procedure start cleared, rebasing towards it was skipped and the
    # stale string was stored, and setting the start back to the value
    # lastProcedureStart already held left the observer nothing to do, so the
    # dose kept a time that meant something else (CodeRabbit on PR 1329).
    # The render end uses the same value, so both ends of the stamp agree.
    start <- lastProcedureStart
    if (isClockFormat(format) && !is.null(stampReference) &&
        isValidReferenceTime(stampReference) && isValidReferenceTime(start) &&
        !identical(stampReference, start)) {
      data$Time <- rebaseDoseTimesForStart(data$Time, stampReference, start, format)
      doseTableRefresh(doseTableRefresh() + 1)
    }

    # make sure that table has changed before updating doseTable reactive
    if (identicalTable(doseTableDraft(), data)) return(FALSE)
    # add empty row at the bottom if needed: not once the table holds its
    # MAX_DOSE_ROWS - 1 doses, the grid's own rule, which offers none there
    # (a dose typed in it was cut; Gemini's production audit, 2026-11-08,
    # finding 7), and never past MAX_DOSE_ROWS - 1 rows in all, blank ones
    # included, which is what restoredDoseTable() keeps (CodeRabbit, PR #691)
    if (nrow(data) == 0 ||
        (nzchar(utils::tail(data, 1)$Drug) && nrow(data) < MAX_DOSE_ROWS - 1L)) {
      data[nrow(data) + 1, ] <- ""
    }

    # As soon as a gas is entered, apply the gas rules: oxygen alongside
    # nitrous oxide, flows rounded to 0.1 L/min, and a ventilation row.
    withVentilation <- gasRules(data)
    if (!identicalTable(withVentilation, data)) {
      # The rows the gas rules add must fit too: nitrous oxide typed into
      # the last rows took the draft past the limit, and the grid showed only
      # an error (Carbon's UI audit, 2026-11-14, F3).  Refused, the grid is
      # sent the draft again.
      data <- doseTableWithinLimit(withVentilation)
      if (is.null(data)) {
        showDoseTableFull()
        return(FALSE)
      }
      doseTableRefresh(doseTableRefresh() + 1)
    }

    doseTableHistory()$do(data)
    TRUE
  }

  # The dose grid (R/dose-grid.R, inst/www/dose-grid.js).  It sends the whole table once per committed edit, with the
  # number of edits it has sent (seq) and its time format; it is sent the
  # draft whenever the draft changes, with the seq of the last edit read
  # (ack), and ignores a draft sent before its latest edit was read.  A
  # draft that equals what it holds is not redrawn.
  {
    doseGridAck <- 0

    observe({
      session$sendInputMessage("doseGrid", doseGridDrugsMessage(drugDefaults(), drugChoices()))
    })

    observe({
      doseTableRefresh()
      draft <- doseTableDraft()
      format <- doseTableFormat()
      req(draft)
      # As the old grid's renderer did, a draft that fails the
      # table's own checks is not drawn: the grid says why instead.  (An
      # error raised here would end the session.)
      problem <- tryCatch({ validateDoseTableInput(draft); "" }, error = function(e) conditionMessage(e))
      if (nzchar(problem)) {
        session$sendInputMessage("doseGrid", list(error = problem))
        return()
      }
      outputComments("Sending the draft to the dose grid", level = DEBUG_LEVEL_VERBOSE)
      # The start the rows are RENDERED against, which is the last readable
      # one -- not the box's current contents.  Emptying the Procedure start
      # left the grid showing clock strings with a stamp that named no start,
      # so an edit committed after the start was set again carried no
      # reference, skipped the re-rendering, and Apply read the old string
      # against the new start (CodeRabbit on PR 1329).
      msg <- doseGridRowsMessage(draft, format, doseGridAck, lastProcedureStart)
      msg$error <- ""
      session$sendInputMessage("doseGrid", msg)
    })

    # Ctrl+Z / Ctrl+Y in the grid (dose-grid.js): the Undo and Redo buttons'
    # work, read safely (an error here would end the session)
    observeEvent(input$doseGrid_history, {
      value <- input$doseGrid_history
      action <- if (is.list(value)) doseGridCell(value$action) else ""
      history <- doseTableHistory()
      if (identical(action, "undo") && isTRUE(history$can_undo)) history$undo()
      if (identical(action, "redo") && isTRUE(history$can_redo)) history$redo()
    })

    observeEvent(input$doseGrid, {
      profileCode({
        value <- doseGridValue(input$doseGrid)
        if (is.null(value)) return()
        # Only ever rises: the draft sent back answers the latest edit read
        doseGridAck <<- max(doseGridAck, value$seq)
        accepted <- doseGridAccepted(value$table, drugDefaults())
        if (accepted$changed) {
          showNotification(
            "Part of the dose table could not be read and was left blank. Check the table.",
            type = "warning", duration = 8
          )
        }
        if (value$truncated) {
          showNotification(
            sprintf("The dose table holds at most %d doses; the rows past them were not added.",
                    MAX_DOSE_ROWS - 1L),
            type = "warning", duration = 8
          )
        }
        value$table <- accepted$table
        if (nrow(value$table) == 0) {
          doseTableRefresh(doseTableRefresh() + 1)
          doseTableHistory()$do(blankDoseTableRow(doseTableDraft()))
          return()
        }
        # A draft left unchanged (an edit refused, or one that converts to
        # the draft already held) is sent again, so the grid shows it.
        if (!storeGridEdit(value$table, value$format, value$reference)) doseTableRefresh(doseTableRefresh() + 1)
      }, name = "input$doseGrid observer")
    })
  }

  # Each one number, or nothing yet (req()): a vector sent for Age reached
  # assumedCreatinine()'s if() through the creatinine placeholder's observer
  # and ended the session (Carbon's UI audit, 2026-11-14, F6E).  An entry
  # that is not one number is said in the plot area (patientEntryProblem()).
  scalarInput <- function(x) {
    x <- asScalarNumeric(x)
    req(is.finite(x))
    x
  }
  weightUnit <- reactive(scalarInput(input$weightUnit))
  heightUnit <- reactive(scalarInput(input$heightUnit))
  ageUnit <- reactive(scalarInput(input$ageUnit))
  weight <- reactive(scalarInput(input$weight) * weightUnit())
  height <- reactive(scalarInput(input$height) * heightUnit())
  age <- reactive(scalarInput(input$age) * ageUnit())
  sex <- reactive({
    req(input$sex)
    if (length(input$sex) != 1L || !input$sex %in% SEX_VALUES) {
      stop(safeError("Invalid sex value."))
    }
    input$sex
  })

  # The derived body size line under Sex (BSA and BMI), blank while weight
  # or height is not a valid entry.
  output$bodySize <- renderUI({
    w <- asScalarNumeric(input$weight) * asScalarNumeric(input$weightUnit)
    h <- asScalarNumeric(input$height) * asScalarNumeric(input$heightUnit)
    HTML(bodySizeSummary(w, h))
  })

  # The Opioid tolerance field: each opioid's MEAC times its factor
  # (OPIOID_TOLERANCE_FACTORS).  "none" until the field reports, and for
  # bookmarks made before it existed.
  opioidTolerance <- reactive({
    x <- input$opioidTolerance
    if (is.null(x) || !x %in% OPIOID_TOLERANCE_VALUES) OPIOID_TOLERANCE_DEFAULT else x
  })

  # PROTOTYPE sliders (Shafer, 2026-11-20): the continuous Opioid sensitivity
  # (a theta offset on the receptor panels) and the Buprenorphine onset/offset
  # (a biophase tPeak multiplier).  Sanitised to their ranges, defaulting when
  # the control has not reported or a link forged a value.
  opioidSensitivity <- reactive({
    x <- suppressWarnings(as.numeric(input[[OPIOID_SENSITIVITY_INPUT]]))
    if (length(x) != 1 || is.na(x)) OPIOID_SENSITIVITY_DEFAULT
    else max(OPIOID_SENSITIVITY_MIN, min(OPIOID_SENSITIVITY_MAX, x))
  })
  buprenorphineOffset <- reactive({
    x <- suppressWarnings(as.numeric(input[[BUPRENORPHINE_OFFSET_INPUT]]))
    if (length(x) != 1 || is.na(x) || x <= 0) BUPRENORPHINE_OFFSET_DEFAULT
    else max(BUPRENORPHINE_OFFSET_MIN, min(BUPRENORPHINE_OFFSET_MAX, x))
  })

  adjustToFFM <- reactive({
    # TRUE until the checkbox reports, so the first simulation uses the default.
    if (is.null(input$adjustToFFM)) TRUE else isTRUE(input$adjustToFFM)
  })

  # The Minto / Schnider switch (R/alternativeModels.R): run the Schnider
  # propofol and Minto remifentanil models beside the library's own, as
  # companion entries of the drug list.  FALSE until the box reports, and for
  # bookmarks made before it existed.
  mintoSchnider <- reactive(isTRUE(input$mintoSchnider))
  # The Hamberg box (R/alternativeModels.R): run Hamberg's warfarin genotype
  # model beside the library's (Xue), a second INR line.  FALSE until the box
  # reports, and for bookmarks made before it existed.
  hamberg <- reactive(isTRUE(input$hamberg))
  # The antiseizure drug interactions (R/antiseizureInteractions.R)
  antiseizureInteractions <- reactive(isTRUE(input[[ASM_INTERACTIONS_INPUT]]))
  # The companion groups the user has turned on, as group keys for
  # recalculatePK() and the problem notices.
  companionGroupsOn <- reactive(c(
    if (mintoSchnider()) "mintoSchnider",
    if (hamberg()) "hamberg"
  ))

  # The companion groups actually drawn, as opposed to merely switched on: a
  # group counts only when a companion entry for one of its drugs was built (the
  # box is on, a group drug is dosed, and the model is defined for the patient).
  # The export reports this, so a ticked-but-disabled box -- left checked after
  # its drug was removed -- does not claim a line that is not on the plot.
  companionGroupsShown <- reactive({
    entries <- tryCatch(Filter(isAlternativeModelEntry, drugs()),
                        error = function(e) list())
    unique(vapply(entries, function(e) {
      # A companion that names its own group (the antiseizure interactions'
      # "no interactions" line) is not one of the alternative models.
      if (!is.null(e$companionGroup)) e$companionGroup else companionModelGroup(e$companionOf)
    }, character(1)))
  })

  # The companion entries of a drug in the current simulation (none unless
  # the switch is on and the drug has an alternative model)
  companionsOf <- function(drug) {
    Filter(function(entry) identical(entry$companionOf, drug), drugs())
  }

  # Each companion box is usable only while a drug in its group is in the dose
  # table; ticked while it is not, it simply has nothing to add.
  observe({
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    for (group in names(COMPANION_MODEL_GROUPS)) {
      shinyjs::toggleState(
        COMPANION_MODEL_GROUPS[[group]]$input,
        condition = !is.null(DT) && any(DT$Drug %in% companionGroupDrugs(group))
      )
    }
  })

  # The antiseizure interactions box is usable while the dose table holds an
  # interaction the model applies (a dosed victim with a dosed perpetrator, or
  # carbamazepine, which induces itself).
  observe({
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    shinyjs::toggleState(
      ASM_INTERACTIONS_INPUT,
      condition = !is.null(DT) &&
        nrow(activeAntiseizureInteractions(unique(DT$Drug))) > 0
    )
  })

  # Show only the Patient Profile fields and Graph Options controls that apply
  # to a drug in the dose table, committed or still being edited
  # (relevantFields() in R/patient-fields.R).  A hidden control keeps its
  # value, which does nothing while no drug reads it.
  observe({
    draft <- tryCatch(doseTableDraft(), error = function(e) NULL)
    # A combination product's components read the fields
    # (R/combination-products.R).
    inTable <- combinationExpandDrugNames(c(doseTable()$Drug, draft$Drug))
    # The drugs drawn, given a dose above 0, for the options that add a panel
    # of something plotted (the Interaction plot, Tolerance and tachyphylaxis),
    # and the metabolites they form, which are drawn too (drugs() holds the
    # drawn entries, drawnDrugEntries(): codeine's morphine)
    formed <- tryCatch(names(drugs()), error = function(e) character(0))
    plotted <- c(combinationExpandDrugNames(c(positiveDoseDrugs(doseTable()),
                                              positiveDoseDrugs(draft))),
                 formed)
    shown <- relevantFields(inTable, drugDefaults(), plotted = plotted)
    for (field in setdiff(names(shown), c("plotMEAC", "plotInteraction")))
      shinyjs::toggle(id = paste0("field_", field), condition = shown[[field]])
    # The two optional Additional plots, inside their checkbox group
    choice <- function(value) sprintf("#addedPlots .checkbox:has(input[value='%s'])", value)
    shinyjs::toggle(selector = choice(PLOT_ID_MEAC), condition = shown[["plotMEAC"]])
    shinyjs::toggle(selector = choice(PLOT_ID_INTERACTION), condition = shown[["plotInteraction"]])
  })

  # The Serum creatinine field is optional, and a blank box says nothing about
  # what a blank MEANS: each renal model substitutes the normal creatinine for
  # the patient's age and sex (assumedCreatinine(), R/renalFunction.R).  The
  # placeholder shows that value in grey while the field is empty, and follows
  # age and sex, so the assumption is visible without hovering for the tip.
  # It is only a hint: it vanishes as soon as anything is typed, and the
  # engine still receives NULL for an empty field.
  observe({
    a <- tryCatch(age(), error = function(e) NULL)
    x <- tryCatch(sex(), error = function(e) NULL)
    req(a, x)
    shinyjs::runjs(sprintf(
      "var e = document.getElementById('creatinine'); if (e) e.placeholder = '%s';",
      creatininePlaceholder(a, x, unitsShown())))
  })

  # Vaporisers that together exceed 100% are a fresh gas that cannot exist.
  # The engine refuses them (gasSettingsAt()), which drugs() logs and
  # swallows, so the gas curves would simply vanish: say why instead.
  observe({
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    problems <- if (is.null(DT)) character(0) else gasVaporiserProblems(DT, altitude())
    if (length(problems) == 0) {
      removeNotification("gasVaporisers")
    } else {
      showNotification(paste(problems, collapse = " "), id = "gasVaporisers",
                       type = "warning", duration = NULL)
    }
  })

  # An alternative model whose covariate terms give a negative volume or
  # clearance for this patient (a small child on Schnider's model, say) is
  # not drawn; say so rather than leave the second line silently missing.
  observe({
    problems <- character(0)
    DT <- tryCatch(doseTableIV(), error = function(e) NULL)
    groups <- companionGroupsOn()
    if (length(groups) > 0 && !is.null(DT)) {
      patient <- tryCatch(list(weight(), height(), age(), sex(), pregnant()), error = function(e) NULL)
      if (!is.null(patient)) {
        # Only the drugs whose group is turned on; a drug in a switched-off
        # group is not drawn, so its model is not in question.
        # and only the drugs drawn, every drug in the table
        drugsOn <- tableDrugs(DT)
        drugsOn <- drugsOn[companionModelGroup(drugsOn) %in% groups]
        cyp2c9 <- genotypes()$cyp2c9
        vkorc1 <- genotypes()$vkorc1
        problems <- alternativeModelProblems(drugsOn, patient[[1]], patient[[2]], patient[[3]], patient[[4]],
                                             pregnant = patient[[5]], cyp2c9 = cyp2c9, vkorc1 = vkorc1)
      }
    }
    if (length(problems) == 0) {
      removeNotification("alternativeModels")
    } else {
      showNotification(paste(problems, collapse = " "), id = "alternativeModels",
                       type = "warning", duration = NULL)
    }
  })

  osmolality <- reactive({
    # The default until the control reports, and for bookmarks made before it
    # existed (Shiny restores only the inputs a bookmark saved); one number,
    # whatever a forged input sent
    if (is.null(input$osmolality)) OSMOLALITY_DEFAULT else asScalarNumeric(input$osmolality)
  })

  # The genotypes, each one of its control's own choices: NULL on the first
  # pass, before the control has reported in, and anything at all from a link
  # or a forged input ("Invalid cyp2d6" took the plot down and made a click on
  # it end the session, and an empty value broke the emailed workbook:
  # Carbon's third UI audit, 2026-11-15, C1 and M5)
  genotypes <- reactive(list(
    cyp2d6 = choiceOf(input$cyp2d6, CYP2D6_VALUES, CYP2D6_DEFAULT),
    cyp2c19 = choiceOf(input$cyp2c19, CYP2C19_VALUES, CYP2C19_DEFAULT),
    cyp2c9 = choiceOf(input$cyp2c9, CYP2C9_VALUES, CYP2C9_DEFAULT),
    vkorc1 = choiceOf(input$vkorc1, VKORC1_VALUES, VKORC1_DEFAULT),
    cyp4f2 = choiceOf(input$cyp4f2, CYP4F2_VALUES, CYP4F2_DEFAULT),
    cyp2b6 = choiceOf(input$cyp2b6, CYP2B6_VALUES, CYP2B6_DEFAULT)
  ))

  # The Pregnant control reports "TRUE" or "FALSE" (NULL before it reports,
  # and in a bookmark made before it was live).  The flag is on only while
  # the control says so AND the patient is a woman of child-bearing age, the
  # rule that shows the control (R/pregnancy.R): a control hidden by a change
  # of age or sex keeps its last value, which must not keep the flag on.
  pregnant <- reactive({
    isTRUE(as.logical(input$pregnant)) && pregnancyPossible(age(), sex())
  })

  # The Pulmonary hypertension control reports "TRUE" or "FALSE" (NULL before
  # it reports, and in a bookmark made before it existed); anything else is
  # read as no.  Only the models of a drug with a separate PAH population
  # read it (R/pulmonaryHypertension.R).  A hidden control keeps its value,
  # as every hidden control does, and changes nothing while no drug reads it.
  pulmonaryHypertension <- reactive({
    isTRUE(as.logical(asScalarString(input$pulmonaryHypertension)))
  })

  # The Heart failure control, read the same way and with the same guarantees:
  # "TRUE" or "FALSE", NULL before it reports and in a bookmark made before it
  # existed, and anything else read as no.  Only the models that fitted heart
  # failure read it (R/heartFailure.R).
  heartFailure <- reactive({
    isTRUE(as.logical(asScalarString(input$heartFailure)))
  })

  # The Infection control: one of its own choices, its default before it
  # reports and in a bookmark made before it existed, and its default for
  # anything else a link or a forged input sends (a bookmark is untrusted
  # input).  Only the models with an infection term read it (R/infection.R).
  infection <- reactive(choiceOf(input$infection, INFECTION_VALUES, INFECTION_DEFAULT))

  # The Race and Hispanic or Latino controls, read the same way: one of their
  # own choices, else "not entered", each model's own reference group.  Only
  # the models with a race or ethnicity term read them (R/race.R).
  race <- reactive(choiceOf(input$race, RACE_VALUES, RACE_DEFAULT))
  ethnicity <- reactive(choiceOf(input$ethnicity, ETHNICITY_VALUES, ETHNICITY_DEFAULT))

  # NULL when the field is blank: the renal models then assume a normal value.
  creatinine <- reactive({
    x <- input$creatinine
    # NaN is not blank: it is passed on, and the covariate check rejects it.
    if (is.null(x) || length(x) != 1 || (is.na(x) && !is.nan(x))) return(NULL)
    # Typed in micromol/L where the field was labelled that way, and every
    # model reads mg/dL (R/internationalUnits.R)
    labEntered(x, "creatinine", unitsTracker$units("creatinine"))
  })

  # NULL when the field is blank: the neonatal models then assume a term birth.
  gestationalAge <- reactive({
    x <- input$gestationalAge
    if (is.null(x) || length(x) != 1 || (is.na(x) && !is.nan(x))) NULL else x
  })

  # NULL when the field is blank: the albumin models then hold their own
  # reference value.
  albumin <- reactive({
    x <- input$albumin
    if (is.null(x) || length(x) != 1 || (is.na(x) && !is.nan(x))) return(NULL)
    # Typed in g/L where the field was labelled that way; the models read g/dL
    labEntered(x, "albumin", unitsTracker$units("albumin"))
  })

  # Likewise the AST: blank, and the AST models hold their reference.
  ast <- reactive({
    x <- input$ast
    if (is.null(x) || length(x) != 1 || (is.na(x) && !is.nan(x))) NULL else x
  })

  # And the clotting-factor baselines, one field per factor: blank, and the
  # concentrate's model takes its source population's (R/factorBaselines.R).
  factorBaselines <- reactive(factorBaselinesFromInput(input, unitsTracker$units("fibrinogenBaseline")))

  # The message for the plot area when Age, Weight or Height is not a number.
  # A blank field, or an unfinished entry such as a lone ".", reaches the
  # server as NULL or NA, and req() in age() etc. then stops everything
  # silently: the plot went blank with no word of why.  (An out-of-range
  # number is reported by checkNumericCovariates() in testCovariates().)
  patientEntryProblem <- reactive({
    fields <- c(age = "Age", weight = "Weight", height = "Height")
    unreadable <- vapply(names(fields), function(id) {
      x <- input[[id]]
      !is.numeric(x) || length(x) != 1 || is.na(x)
    }, logical(1))
    if (!any(unreadable)) return(NULL)
    paste0(
      "Enter a number for ", paste(fields[unreadable], collapse = ", "),
      " in the Patient Profile to see the simulation."
    )
  })

  # A Procedure start that cannot be read while times are clock times.
  # reqReference() waits for a readable one, so without this the plot would
  # simply stay blank, with "99:99" left in the box.  Blank is a problem only
  # once the browser's clock has arrived, which fills it: emptied after that,
  # the plot stayed blank and said nothing (Carbon's third UI audit,
  # 2026-11-15, M2).
  referenceTimeProblem <- reactive({
    if (!isClockFormat(selectorFormat())) return(NULL)
    reference <- procedureStart()
    if (isValidReferenceTime(reference)) return(NULL)
    if (!nzchar(trimws(reference))) {
      if (!clockArrived()) return(NULL)
      return("Enter the Procedure start as HH:MM, such as 08:30, to see the simulation in clock time.")
    }
    paste0("The Procedure start \"", reference, "\" is not a clock time. ",
           "Enter it as HH:MM, such as 08:30.")
  })

  testCovariates <- reactive({
    profileCode({
      outputComments("In testCovariates", level = DEBUG_LEVEL_VERBOSE)
      req(weight(), height(), age(), sex())
      errorFxn <- function(msg) showModal(modalDialog(title = NULL, msg))
      checkNumericCovariates(age(), weight(), height(), errorFxn,
                             osmolality = osmolality(),
                             creatinine = creatinine(),
                             gestationalAge = gestationalAge(),
                             albumin = albumin(),
                             ast = ast(),
                             factorBaselines = factorBaselines(),
                             # So a bound is reported in the unit the box
                             # is showing (covariateRangeMessage())
                             ageUnit = ageUnit(),
                             weightUnit = weightUnit(),
                             heightUnit = heightUnit())
    }, name = "testCovariates() reactive")
  })

  # The inhaled gases are simulated by a separate engine and must be kept out of
  # the intravenous path: recalculatePK() would call eval(call("air", ...)) and
  # fail, because the gases have no drugs_*.R covariate function, and simCpCe()
  # converts every dose to a mass, which a gas tension is not.
  doseTableIV <- reactive({
    DT <- doseTableClean()
    if (is.null(DT)) return(NULL)
    DT <- DT[!isGasDrug(DT$Drug), , drop = FALSE]
    # A combination product (Coartem) is simulated as its components, each
    # its own drug (R/combination-products.R); the committed table keeps it.
    DT <- expandCombinationProducts(DT)
    if (nrow(DT) == 0) NULL else DT
  })

  # Every gas is simulated in ONE call, because they share the breathing circuit
  # and the alveolar ventilation: total fresh gas flow is the sum of the air,
  # oxygen and nitrous oxide rows, so changing any one of them changes every gas
  # trajectory.  There is deliberately no per-gas change detection.
  # The gas engine at the session's patient and physiology, to a time
  gasRunTo <- function(DT, maximum) {
    simulateGases(
      DT,
      weight  = weight(),
      physiology = physiology(),
      temperature = bodyTemperature(),
      altitude = altitude(),
      endobronchial = endobronchial(),
      haemoglobin = haemoglobin(),
      shunt = shunt(),
      ieRatio = ieRatio(),
      metabolism = metabolism(),
      respiratoryQuotient = respiratoryQuotient(),
      bicarbonate = bicarbonate(),
      # the dead space at the start: an event at 0 alone is not among
      # physiologyEvents() (physiologyEventsAfterStart()), and a later
      # event's return to 30% is that event's own (simulateGases(); Devin on
      # PR 1224)
      deadSpace = deadSpace(),
      physiologyEvents = physiologyEvents(),
      age     = age(),
      maximum = maximum,
      # The compartments scaled by body composition (getGasBody())
      height  = height(),
      sex     = sex(),
      adjustToFFM = adjustToFFM()
    )
  }
  # ... to the end of the plot
  gasRunFull <- reactive({
    req(testCovariates(), is.null(timeUnitViolation()), is.null(gasRowsProblem()))
    DT <- doseTableClean()
    if (is.null(DT)) return(NULL)
    gasRunTo(DT, plotMaximum())
  })

  # Unsustainable hypoxia (Steven L. Shafer, 2026-12-01; GAS_HYPOXIA_STOP_SATURATION
  # in R/constants.R): the time the arterial oxygen saturation first reaches
  # 50%, or NULL.  Nothing is simulated past it, gas or drug: every
  # simulation runs to simulationMaximum(), while the axis keeps the plot's
  # own length, so the curves end where the simulation stopped.  NULL too
  # while the gas engine cannot run (which the plot area then says).
  hypoxiaStop <- reactive({
    sim <- tryCatch(gasRunFull(), error = function(e) NULL)
    stop <- gasHypoxiaStop(sim)
    if (is.null(stop) || !is.finite(stop)) return(NULL)
    stop
  })
  simulationMaximum <- reactive({
    stop <- hypoxiaStop()
    if (is.null(stop)) plotMaximum() else min(plotMaximum(), stop)
  })
  # A time as the plot shows time, for the notices above the plot: a clock
  # time in clock mode (Devin's review of PR 1126), else elapsed in the
  # plot's unit; NULL at time 0
  noticeTime <- function(time) {
    if (time <= 0) return(NULL)
    format <- timeFormat(timeUnit(), if (is.null(input$timeMode)) TIME_MODE_DEFAULT else input$timeMode)
    start <- tryCatch(procedureStart(), error = function(e) "")
    if (isClockFormat(format) && isValidReferenceTime(start) && round(time) < MINS_PER_DAY)
      return(deltaToClockTime(start, time))
    paste(signif(time / TIME_UNITS[[timeUnit()]], 3), timeUnit())
  }
  # What the app says of it, the time as the plot shows time
  hypoxiaNotice <- reactive({
    stop <- hypoxiaStop()
    if (is.null(stop)) return(NULL)
    hypoxiaStopMessage(noticeTime(stop))
  })
  # Oxygen delivery below consumption (Steven L. Shafer, 2026-12-04): the
  # first time the venous blood's oxygen is exhausted, said as a warning of
  # its own and not as arterial desaturation (gasOxygenDeliveryShortfall()).
  # It stops nothing.  Only before the hypoxia stop, past which nothing is
  # simulated.
  oxygenDeliveryNotice <- reactive({
    sim <- tryCatch(gasRunFull(), error = function(e) NULL)
    short <- gasOxygenDeliveryShortfall(sim)
    if (is.null(short) || !is.finite(short)) return(NULL)
    stop <- hypoxiaStop()
    if (!is.null(stop) && short >= stop && short > 0) return(NULL)
    oxygenDeliveryMessage(noticeTime(short))
  })
  # The MAC-awake warning (macAwakeRisk(); Shafer, 2026-12-07): only before
  # the hypoxia stop
  macAwakeNotice <- reactive({
    mac <- tryCatch(drugs()[["MAC"]], error = function(e) NULL)
    i <- macAwakeRiskRow(mac)
    if (is.null(i)) return(NULL)
    t <- mac$macAwake$Time[[i]]
    stop <- hypoxiaStop()
    if (!is.null(stop) && t >= stop) return(NULL)
    macAwakeMessage(noticeTime(t), mac$macAwake$unadjusted[[i]])
  })
  # The stop is at or before the start of the window drawn, so there is
  # nothing to draw or to play: the plot area says so (plotMessage())
  hypoxiaNothingShown <- reactive({
    stop <- hypoxiaStop()
    if (is.null(stop)) return(NULL)
    minimum <- tryCatch(plotMinimum(), error = function(e) 0)
    if (stop <= max(minimum, 0)) hypoxiaNotice() else NULL
  })

  gases <- reactive({
    profileCode({
      outputComments("In gases", level = DEBUG_LEVEL_VERBOSE)
      req(testCovariates(), is.null(timeUnitViolation()), is.null(gasRowsProblem()))
      DT <- doseTableClean()
      if (is.null(DT)) return(list())
      # To the end of the plot, or to the hypoxia stop (hypoxiaStop())
      stop <- hypoxiaStop()
      sim <- if (is.null(stop)) gasRunFull() else gasRunTo(DT, stop)
      gasRows <- DT[isGasDrug(DT$Drug), , drop = FALSE]

      # "Time until threshold" for the gases is only worked out when it is
      # being shown: it is an eigen-decomposition per gas and a root-find per
      # plotted point, which is cheap but not free.
      washout <- NULL
      if (isTRUE(plotRecovery()) && !is.null(sim)) {
        washout <- gasWashout(
          sim,
          # with the units: the ventilation's say whether the fresh gas is
          # compensated for (gasSplitSettings(); Devin on PR 1147)
          data.frame(Time = as.numeric(gasRows$Time), Drug = gasRows$Drug,
                     Dose = as.numeric(gasRows$Dose), Units = as.character(gasRows$Units)),
          weight = weight()
        ) |> profileCode("gasWashout() in gases()")
      }

      gasDrugEntries(
        sim,
        gasRows,
        drugDefaults(),
        simulationMaximum(),
        washout = washout,
        age     = age(),
        macThreshold = macThreshold(),
        bloodGases = if (isTRUE(input$showBloodGases)) TRUE else "carbonDioxide",
        phStat = phStat(),
        international = unitsOutsideUS()
      )
    }, name = "gases() reactive")
  })

  # The intravenous drugs as last simulated, so that processdoseTable() only
  # re-simulates the drugs whose inputs changed.  A plain variable, not a
  # reactive value: reading it must not make drugs() depend on itself.
  ivSimulationCache <- NULL

  # The PK of each drug in a dose table (times in minutes), at the session's
  # patient and options.  drugs() reads it for the dose table; Suggest Dosing
  # reads it for a drug the table does not hold yet, which it once wrote into
  # the table as a placeholder row -- and a write to doseTable() discards the
  # unapplied edits and the undo history, so a suggestion that then failed
  # lost them (CodeRabbit on #674, fixed 2026-11-04).
  # Physiology (R/physiology.R, R/physiologyEvents.R, R/physiologyApply.R).
  # Physiology is always events (Shafer, 2026-12-04): the Physiology panel's
  # controls only stage a change, and Apply records it as a physiology event
  # at the time typed beside it.  Nothing reads the controls but Apply and
  # Apply's own state.  With no event the physiology is normal; an event at
  # time 0 is the physiology from the start, which is handed to the engines as
  # the sliders were (physiologyStart()), and the events go to the event
  # machinery only when one is after time 0 (physiologyEvents()).
  physiologyEventsAll <- reactive(physiologyEventsFrom(eventTableClean()))
  physiologyStart <- reactive(physiologyEventInForce(physiologyEventsAll(), 0))
  physiologyEvents <- reactive(physiologyEventsAfterStart(physiologyEventsAll()))

  # The settings in force from time 0, as multiples of normal function and
  # the body temperature (getDrugPK()'s physiology)
  physiology <- reactive(physiologyStart()[names(PHYSIOLOGY_DEFAULT)])
  # Body temperature, C: the inhaled agents' solubility and MAC
  bodyTemperature <- reactive(physiologyStart()[["temperature"]])
  # Altitude, metres (R/altitude.R): the barometric pressure the inhaled
  # anesthetics are given at
  altitude <- reactive(physiologyStart()[["altitude"]])
  # Endobronchial intubation (R/endobronchial.R): one lung ventilated
  endobronchial <- reactive(physiologyStart()[["endobronchial"]] == 1)
  # Haemoglobin, g/dL (R/arterialOxygen.R): the arterial oxygen through the
  # shunt
  haemoglobin <- reactive(physiologyStart()[["haemoglobin"]])
  # Metabolism and the respiratory quotient (R/gasProperties.R): oxygen
  # consumption and carbon dioxide production
  metabolism <- reactive(physiologyStart()[["metabolism"]])
  respiratoryQuotient <- reactive(physiologyStart()[["respiratoryQuotient"]])
  # Plasma bicarbonate (R/gasCarbonDioxide.R): the arterial pH
  bicarbonate <- reactive(physiologyStart()[["bicarbonate"]])
  # The dead space, a fraction of each breath (gasDeadSpace())
  deadSpace <- reactive(physiologyStart()[["deadSpace"]])
  # The shunt, a fraction of cardiac output (R/endobronchial.R)
  shunt <- reactive(physiologyStart()[["shunt"]])
  # The I:E ratio applied, ieRatio(), is defined before helpServer(), whose
  # scenario sets it (a ?scenario= link loads while app_server() runs)

  # The pH-stat display (R/gasDrugEntries.R; Shafer, 2026-11-27): the
  # arterial carbon dioxide, pH and oxygen tension shown at the patient's
  # temperature rather than as read at 37 C.  It changes only what is shown.
  # Ticking the box asks first ("Are you sure - alpha stat is recommended"),
  # and only a yes turns it on; a link's own tick was confirmed when it was
  # made (ignoreInit).
  phStatAsked <- reactiveVal(FALSE)

  # The Patient Profile's laboratory fields follow the box: the label, the
  # limits, the step AND the number already typed, so that TICKING THE BOX DOES
  # NOT CHANGE THE PATIENT -- a creatinine of 1 mg/dL becomes 88 micromol/L,
  # which is the same patient, where leaving the number as it was would have
  # made it a creatinine of 1 micromol/L.  The blank field stays blank, and the
  # models read the app's own unit either way (creatinine(), albumin(),
  # factorBaselines(), all through labEntered() and the tracker).
  #
  # It converts from the unit the numbers ARE in (unitsShown(), and the
  # tracker for a field), never from "the other unit": a link made with the
  # box ticked arrives on Posit Connect Cloud as a change of the box whose
  # numbers are already in its unit, which onRestored() records first, so
  # this then finds nothing to convert.
  observeEvent(unitsOutsideUS(), {
    si <- unitsOutsideUS()
    was <- isolate(unitsShown())
    unitsApplyToFields(si, convert = TRUE)
    if (identical(si, was)) return()
    # The measured concentrations are typed in the units the panel asks for,
    # so they are converted as a Drug Library unit switch converts them
    # (bayes$rescale(); Carbon's second UI audit, 2026-11-15, F6): a level
    # typed as 8 mg/L of carbamazepine becomes 34 micromol/L, the same level.
    library <- drugDefaults()
    factorIn <- function(units) vapply(as.character(library$Drug), function(d)
      internationalConcentration(
        as.character(library$Concentration.Units[library$Drug == d])[1], d, units)$factor,
      numeric(1))
    factors <- factorIn(si) / factorIn(was)
    factors <- factors[is.finite(factors) & factors > 0 & factors != 1]
    if (length(factors) > 0) {
      if (bayes$canRescale(factors)) bayes$rescale(factors)
      else showNotification(
        paste("The measured concentrations were left as they were: in these units one of",
              "them would be past what the table can hold."), type = "warning")
    }
    unitsShown(si)
  }, ignoreInit = TRUE)

  phStat <- reactive(isTRUE(input$phStat) && !phStatAsked())
  observeEvent(input$phStat, {
    if (!isTRUE(input$phStat)) { phStatAsked(FALSE); return() }
    phStatAsked(TRUE)
    showModal(modalDialog(
      title = "pH-stat display",
      tags$p(PH_STAT_QUESTION),
      tags$p(class = "text-muted",
             "With pH-stat the arterial carbon dioxide, pH and oxygen tension",
             "are shown corrected to the patient's temperature. Nothing the",
             "simulation computes changes."),
      footer = tagList(actionButton("phStatNo", "No"), actionButton("phStatYes", "Yes")),
      easyClose = FALSE
    ))
  }, ignoreInit = TRUE)
  observeEvent(input$phStatYes, { phStatAsked(FALSE); removeModal() })
  observeEvent(input$phStatNo, {
    updateCheckboxInput(session, "phStat", value = FALSE)
    removeModal()
  })
  # Shown only while the blood gases are drawn and the temperature is off
  # 37 C in a physiology event (Shafer, 2026-11-28); a hidden box keeps its
  # value, and at 37 C the two displays are the same
  observe({
    # (an error in an observer ends the session, and an event table being
    # edited may not be readable yet)
    cold <- tryCatch({
      events <- physiologyEventsAll()
      any(events$temperature != PHYSIOLOGY_TEMPERATURE_DEFAULT)
    }, error = function(e) {
      if (inherits(e, "shiny.silent.error")) stop(e)
      FALSE
    })
    # the carbon dioxide panel is drawn with every ventilated run
    ventilated <- tryCatch("ventilation" %in% doseTable()$Drug, error = function(e) FALSE)
    shinyjs::toggle(id = "field_phStat", condition = isTRUE(ventilated) && cold)
  })

  # Ticking the endobronchial box moves the shunt slider to 50% and unticking
  # it back to 10% (Shafer, 2026-11-28), on the panel: what is staged.  Not
  # when the box was moved by physiologyControlsShow() (a link, a scenario,
  # Reset), whose settings carry their own shunt.
  # (tubeShown and showPhysiologyControls() are defined before helpServer())
  observeEvent(input$endobronchialIntubation, {
    tube <- endobronchialFromInput(input$endobronchialIntubation)
    if (!is.null(tubeShown)) {
      shown <- tubeShown
      tubeShown <<- NULL
      if (identical(tube, shown)) return()
    }
    updateSliderInput(session, "physiology_shunt", value = 100 * gasShuntDefault(tube))
  }, ignoreInit = TRUE, priority = 10)

  # Reset to normal stages normal physiology and the default I:E ratio; it
  # takes effect on Apply
  observeEvent(input$physiologyReset, {
    # The pH-stat display is unticked too: hidden at 37 C, it stayed ticked,
    # and the next cooling showed pH-stat without the question
    # (PH_STAT_QUESTION; Gemini's round-6 UI audit, P-01).  Unticking asks
    # nothing (the input$phStat observer).
    updateCheckboxInput(session, "phStat", value = FALSE)
    showPhysiologyControls(physiologyEventNormal(), GAS_IE_DEFAULT)
    # ignoreInit: a link made before the click was kept out of bookmarks
    # (bookmarksToExclude) still carries it, and restores it as the input's
    # first value, which must not reset the physiology the link saved
    # (CodeRabbit, PR 1036)
  }, ignoreInit = TRUE)

  # A link or a scenario that sets the physiology away from normal shows the
  # sliders, which otherwise wait behind physiologyIntro() (Shafer,
  # 2026-11-17): a changed slider is never hidden.  Read from the events, in
  # force at any time.
  # (an error in an observer ends the session: an event table that cannot be
  # read shows nothing)
  physiologyEventsRead <- reactive(tryCatch(physiologyEventsAll(), error = function(e) {
    if (inherits(e, "shiny.silent.error")) stop(e)
    physiologyEventsFrom(NULL)
  }))
  observeEvent(list(physiologyEventsRead(), ieRatio()), {
    states <- physiologyEventStates(physiologyEventsRead())
    # The ventilated patient's controls are not behind the statement, so a
    # change to one of them opens the section without dismissing it: only
    # the multiples and the temperature reveal what the button reveals
    # (Devin's review of PR 1095)
    normal <- physiologyEventNormal()
    gated <- any(vapply(states, function(x)
      !physiologyIsNormal(x[names(PHYSIOLOGY_DEFAULT)]), TRUE))
    ventilated <- ieRatio() != GAS_IE_DEFAULT ||
      any(vapply(states, function(x) !physiologyEventSame(x, normal), TRUE))
    if (gated || ventilated)
      session$sendCustomMessage("physiology_show", list(reveal = gated))
  })

  output$physiologyNote <- renderUI({
    # The drugs whose model chosen for this patient the sliders cannot scale
    entries <- tryCatch(bayesUpdate()$drugs, error = function(e) NULL)
    skipped <- names(Filter(function(e) isTRUE(e$slidersSkipped), entries))
    # The drugs the event engine holds at normal physiology throughout: a
    # metabolite among them is drawn as what a parent held at normal formed,
    # so its curve does not move and the metabolite line must not claim it
    # does (physiologyMetaboliteRows()).  Read from these entries, which
    # recalculatePK() has already set it on, rather than from drugs(), so the
    # note takes no new dependency on the simulation.
    held <- names(Filter(function(e) !is.null(e$physiologyStepsSkipped), entries))
    # The drugs the settings in force actually move, read off the factors
    # applyPhysiology() recorded on each entry (physiologyMovedDrugs()); NULL
    # before the drugs are built, which leaves the note on row availability
    # for that first render, as it always was.
    moved <- physiologyMovedDrugs(entries)
    physiologyNote(physiology(), combinationExpandDrugNames(doseTableClean()$Drug),
                   temperature = bodyTemperature(), skipped = skipped,
                   metaboliteHeld = held, moved = moved,
                   altitude = altitude(), endobronchial = endobronchial(),
                   gasSettings = shunt() != gasShuntDefault(endobronchial()) ||
                     haemoglobin() != ARTERIAL_OXYGEN_HAEMOGLOBIN ||
                     metabolism() != GAS_METABOLISM_DEFAULT ||
                     respiratoryQuotient() != GAS_RESPIRATORY_QUOTIENT ||
                     deadSpace() != GAS_DEAD_SPACE_FRACTION ||
                     # the I:E ratio moves the ventilation delivered, so every
                     # agent; the bicarbonate moves the blood gases alone
                     # (Gemini's round-4 audit, D-01)
                     ieRatio() != GAS_IE_DEFAULT)
  })

  # The panel's staged settings, read from the inputs
  physiologyPanelSettings <- function()
    physiologyPanelSettingsFrom(input, international = unitsTracker$units("physiology_haemoglobin"))

  # The time typed beside Apply, in minutes; NA when it cannot be read.  An
  # empty box is not a time: validateTime() reads "" as 0, the dose grid's
  # rule for a blank cell (Gemini's round-5 audit, E-02)
  physiologyApplyTime <- function() {
    format <- doseTableFormat()
    typed <- asScalarString(input$physiologyTime)
    time <- if (is.null(typed) || is.na(typed) || !nzchar(trimws(typed))) NA else
      displayTimeToMinutes(validateEntry(typed, validateTime),
                           referenceFor(format), format[["unit"]])
    if (length(time) != 1 || is.na(time) || !is.finite(time) || time < 0) NA_real_ else time
  }

  # The time typed beside Apply: once it has stopped changing, the panel
  # shows the physiology in force then, unless its controls were moved since
  # the program last set them.  Apply records every control, so a panel left
  # at time 0's settings, Apply at 25 minutes after an event at 20 undid the
  # event (the stanpumpR side of Gemini's GasEngineR audit, G3-02)
  physiologyTimeTyped <- debounce(reactive(input$physiologyTime), 600)
  observeEvent(physiologyTimeTyped(), ignoreInit = TRUE, {
    time <- physiologyApplyTime()
    if (is.na(time)) return()
    staged <- tryCatch(physiologyPanelSettings(), error = function(e) NULL)
    shownBefore <- if (is.null(physiologyShown)) physiologyEventNormal() else physiologyShown
    if (is.null(staged) || !physiologyEventSame(staged, shownBefore)) return()
    inForce <- physiologyEventInForce(physiologyEventsAll(), time)
    if (!physiologyEventSame(inForce, staged)) showPhysiologyControls(inForce)
  })

  # The time field's label follows the dose table's format, as a dialog's does
  observeEvent(doseTableFormat(), {
    updateTextInput(session, "physiologyTime", label = timeEntryLabel(doseTableFormat()))
  })

  # Apply is enabled while the staged settings differ from those in force at
  # the time typed (the last event at or before it, else normal; at time 0
  # when the time cannot be read, so that a click says why), or the staged
  # I:E ratio from the one applied
  observe({
    changed <- tryCatch({
      time <- physiologyApplyTime()
      inForce <- physiologyEventInForce(physiologyEventsAll(), if (is.na(time)) 0 else time)
      !physiologyEventSame(physiologyPanelSettings(), inForce) ||
        ieRatioFromInput(input$physiology_ie) != ieRatio()
    }, error = function(e) {
      if (inherits(e, "shiny.silent.error")) stop(e)
      FALSE
    })
    shinyjs::toggleState("physiologyApply", condition = isTRUE(changed))
  })

  observeEvent(input$physiologyApply, {
    time <- physiologyApplyTime()
    if (is.na(time)) {
      showNotification(paste0("That time could not be read: enter it as ",
                              timeEntryUnitText(doseTableFormat()), "."), type = "error")
      return()
    }
    settings <- tryCatch(physiologyPanelSettings(), error = function(e) NULL)
    if (is.null(settings)) {
      showNotification("The physiology panel's settings could not be read.", type = "error")
      return()
    }
    staged <- ieRatioFromInput(input$physiology_ie)
    record <- !physiologyEventSame(settings, physiologyEventInForce(physiologyEventsRead(), time))
    if (record) {
      made <- physiologyEventRecord(eventTable(), time, settings)
      if (!is.null(made$problem)) {
        showNotification(made$problem, type = "error")
        return()
      }
    }
    if (staged != ieRatio()) ieRatio(staged)
    if (!record) return()
    physiologyShown <<- settings
    eventTable(made$table)
    # Show the Events panel, where the event is drawn and its hover reads its
    # settings: it is drawn only while "Events" is ticked under Additional
    # plots, and an event that appeared nowhere looked like a failure
    # (Shafer, 2026-11-19)
    if (!PLOT_ID_EVENTS %in% input$addedPlots)
      updateCheckboxGroupInput(session, "addedPlots",
                               selected = union(input$addedPlots, PLOT_ID_EVENTS))
  })

  # Every event deleted: the Events panel, ticked for them (above), goes
  # too; it stayed drawn empty (Shafer, 2026-12-04). It can be ticked again
  # under Additional plots to add an event by clicking it. Only the user's
  # own deletions untick it: an observer of the event table also fired on
  # a scenario's load and sent the earlier selection back over the
  # scenario's own (Devin's review of PR 1192)
  eventsDeleted <- function(table) {
    if (nrow(table) == 0 && PLOT_ID_EVENTS %in% input$addedPlots)
      updateCheckboxGroupInput(session, "addedPlots",
                               selected = setdiff(input$addedPlots, PLOT_ID_EVENTS))
  }

  output$physiologyEventsNote <- renderUI({
    events <- physiologyEventsAll()
    if (nrow(events) == 0) return(NULL)
    # The drugs in the plot that do not follow them (physiologyEventsBlocked())
    # (drugs(), which carries what the simulation found too: a rate into the
    # tissue depot keeps a dose table at normal physiology, simCpCe())
    entries <- tryCatch(drugs(), error = function(e) NULL)
    held <- names(Filter(function(e) is.null(e$companionOf) && !isTRUE(e$isGas) &&
                           (!is.null(e$physiologyStepsSkipped) ||
                              !is.null(e$physiologyEventsIgnored) ||
                              (!is.null(e[["physiologyEvents"]]) && !is.null(e$interactionEvents))),
                         entries))
    tagList(
      tags$p(class = "small text-muted mt-2",
             sprintf(paste("%d physiology event%s in the event table: physiology is",
                           "normal until the first and steps to each event's settings",
                           "at its time. Apply records the settings above as the",
                           "event at the time typed, replacing one already there;",
                           "edit or delete events with the other events",
                           "(double-click the Events panel)."),
                     nrow(events), if (nrow(events) == 1) "" else "s")),
      if (length(held) > 0)
        tags$p(class = "small text-muted",
               "Not changed by the events (normal physiology throughout): ",
               paste(held, collapse = ", "), ".")
    )
  })

  # `normalPhysiology`: build at normal physiology, whatever the sliders say
  # (the Bayesian update's fit, bayesUpdate()).  `normalEvents`: keep the
  # physiology events' TIMES and normalize their settings
  # (physiologyEventsAtNormal()), for the physiology ribbon's nominal run,
  # which must differ from the drawn one only in physiology and not in the
  # engine that advances it.  The FIT does not take it: it is made at normal
  # physiology with the events applied to the individual afterwards (Shafer,
  # 2026-11-16), and running it through the event engine would move every
  # fitted estimate for a case that has events.
  drugPK <- function(doseTable, individual = NULL, normalPhysiology = FALSE,
                     normalEvents = FALSE) {
    noIV <- !is.data.frame(doseTable) || nrow(doseTable) == 0
    recalculatePK(
        NULL,
        drugDefaults(),
        doseTable,
        age = age(),
        weight = weight(),
        height = height(),
        sex = sex(),
        # NULL on the first pass, before the control has reported in; and
        # one of the control's own choices, which a link or a forged input
        # replaced with anything ("Invalid cyp2d6" took the plot down and
        # made a click on it end the session: Carbon's third UI audit,
        # 2026-11-15, C1)
        cyp2d6 = genotypes()$cyp2d6,
        cyp2c19 = genotypes()$cyp2c19,
        cyp2c9 = genotypes()$cyp2c9,
        vkorc1 = genotypes()$vkorc1,
        cyp4f2 = genotypes()$cyp4f2,
        cyp2b6 = genotypes()$cyp2b6,
        osmolality = osmolality(),
        creatinine = creatinine(),
        gestationalAge = gestationalAge(),
        albumin = albumin(),
        ast = ast(),
        factorBaselines = factorBaselines(),
        pregnant = pregnant(),
        pulmonaryHypertension = pulmonaryHypertension(),
        heartFailure = heartFailure(),
        infection = infection(),
        race = race(),
        ethnicity = ethnicity(),
        adjustToFFM = adjustToFFM(),
        opioidTolerance = opioidTolerance(),
        buprenorphineOffset = buprenorphineOffset(),
        alternativeModels = companionGroupsOn(),
        antiseizureInteractions = antiseizureInteractions(),
        individual = individual,
        # Not read without an intravenous drug: a gas-only table's PK must
        # not be invalidated by an Apply, which the gases follow on their own
        # (Shafer, 2026-12-04: one Apply, one redraw)
        physiology = if (normalPhysiology || noIV) NULL else physiology(),
        physiologyEvents = if (noIV) NULL
          else if (normalEvents) physiologyEventsAtNormal(physiologyEvents())
          else if (normalPhysiology) NULL
          else physiologyEvents()
      )
  }

  # The fits of the last update, reused for any drug whose inputs have not
  # changed (bayesianUpdateDrugs()).  A plain variable, as ivSimulationCache.
  bayesFitCache <- NULL

  # The drugs' PK, with any drug that has measured concentrations updated to
  # the individual (the maximum a posteriori estimate of its clearance and
  # volume, R/bayesian.R) and the model's own kept beside it as
  # "<drug> (population)".  Without measurements, the drugs' PK as it was.
  bayesUpdate <- reactive({
    profileCode({
      # No intravenous drug, no PK: read first, so that a gas-only table's
      # intravenous path is not invalidated by what it does not use (an
      # Apply in the Physiology panel, an event; Shafer, 2026-12-04: one
      # Apply, one redraw).  drugs() asks the same req() itself.
      if (is.null(doseTableIV())) return(list(drugs = NULL, fits = list(), problems = character(0)))
      req(testCovariates(), doseTableClean(), is.null(timeUnitViolation()), is.null(scheduleProblem()))
      DT <- doseTableIV()
      observations <- bayes$observations()
      # The PK of every drug in the table, each drawn whatever its doses
      # (tableDrugs(), R/drug-pipeline.R; Shafer, 2026-11-19)
      priors <- drugPK(DT) |> profileCode("recalculatePK() in bayesUpdate()")
      if (nrow(observations) == 0) return(list(drugs = priors, fits = list(), problems = character(0)))
      # The fit is made at normal physiology and the sliders are applied to
      # the individual afterwards (Shafer, 2026-11-16; bayesianAtPhysiology())
      # (and with physiology events, normal throughout, the events applied
      # to the individual afterwards as the sliders are)
      normal <- physiologyIsNormal(physiology()) && nrow(physiologyEvents()) == 0
      fitPriors <- if (normal) priors else drugPK(DT, normalPhysiology = TRUE)
      # A search longer than a few seconds is covered by the page's Working
      # cover (app.js), which replaced a spinner of its own here
      result <- bayesianUpdateDrugs(
        fitPriors, DT, eventTableClean(), observations,
        pkVariability = bayes$pkVariability(),
        volumeVariability = bayes$volumeVariability(),
        residualVariability = bayes$residualVariability(),
        rebuild = function(drug, individual) {
          drugPK(DT[DT$Drug == drug, , drop = FALSE], individual = individual,
                 normalPhysiology = TRUE)[[drug]]
        },
        antiseizureInteractions = antiseizureInteractions(),
        fits = bayesFitCache,
        # A level after the end of the plot is set aside, so the fit never
        # simulates further than the plot does, whose limits are kept above;
        # nor past the hypoxia stop, where nothing is simulated (Devin's
        # review of PR 1126)
        maximum = simulationMaximum()
      )
      # The failures too, so that a fit that ran out of time is not tried
      # again until its inputs change (bayesianUpdateDrugs())
      bayesFitCache <<- result$cache
      if (!normal) {
        # The individuals at normal physiology, in TWO sets, because the two
        # callers want different things of them.
        #
        # `normalDrugs` is the fit's own, built without the physiology events,
        # and Suggest a schedule reads it (scheduleDrugs()).  The schedule
        # ignores physiology altogether (Shafer, 2026-12-15: "Schedule ignores
        # sliders", "That applies to all functions"), so it must not see the
        # events at all -- not even their TIMES.  Handing it the ribbon's
        # entries made the event engine's segment boundaries fall inside its
        # simulation, so adding an event moved its predicted concentrations
        # although every setting was normal (Devin's review of PR 1392).
        result$normalDrugs <- result$drugs
        # `ribbonDrugs` is for the physiology ribbon (nominalDrugs()), which
        # wants the opposite: the fit's own drugs will not do, because they
        # take the closed form where the drawn run takes the event engine, and
        # the ribbon would show that difference as if the settings had caused
        # it.  Rebuilt through the same event structure at normal settings
        # (drugPK(normalEvents = TRUE)), which physiologyEventPK() builds once
        # because every state is identical.  With the sliders alone there are
        # no events to keep, so `normalDrugs` serves the ribbon too and
        # nothing is rebuilt.
        if (nrow(physiologyEvents()) > 0)
          result$ribbonDrugs <- bayesianAtPhysiology(
            result$drugs,
            drugPK(DT, normalPhysiology = TRUE, normalEvents = TRUE),
            function(drug, individual) {
              drugPK(DT[DT$Drug == drug, , drop = FALSE], individual = individual,
                     normalPhysiology = TRUE, normalEvents = TRUE)[[drug]]
            })
        result$drugs <- bayesianAtPhysiology(result$drugs, priors, function(drug, individual) {
          drugPK(DT[DT$Drug == drug, , drop = FALSE], individual = individual)[[drug]]
        })
      }
      result
    }, name = "bayesUpdate() reactive")
  })

  # The measured concentrations the plot draws: those of the drugs it draws
  bayesPoints <- reactive({
    observations <- bayes$observations()
    DT <- tryCatch(doseTableIV(), error = function(e) NULL)
    if (is.null(DT)) return(NULL)
    observations[observations$Drug %in% DT$Drug, , drop = FALSE]
  })

  drugs <- reactive({
    profileCode({
      outputComments("In drugs", level = DEBUG_LEVEL_VERBOSE)
      # Nothing is simulated while the time-units rule is broken: the plot
      # area says why (output$PlotSimulation).
      req(testCovariates(), doseTableClean(), is.null(timeUnitViolation()), is.null(scheduleProblem()))

      # The PK, updated from any measured concentrations (bayesUpdate()), of
      # the drugs drawn: every drug in the table, at 0 too, and the
      # metabolites they form, with their rows (R/drug-pipeline.R)
      DT <- doseTableIV()
      newDrugs <- drawnDrugEntries(bayesUpdate()$drugs, tableDrugs(DT))
      if (!is.null(DT)) DT <- DT[DT$Drug %in% names(newDrugs), , drop = FALSE]

      newDrugs <- processdoseTable(
        DT,
        eventTableClean(),
        newDrugs,
        simulationMaximum(),
        plotRecovery(),
        cache = ivSimulationCache,
        plotMinimum = plotMinimum(),
        antiseizureInteractions = antiseizureInteractions()
      ) |> profileCode("processdoseTable() in drugs()")
      ivSimulationCache <<- newDrugs

      # The inhaled gases are simulated as one group and appended as their own
      # entries, so that simulationPlot() treats them like any other series and
      # a dose table containing only inhaled agents still plots.  A failure in
      # the gas engine is logged and leaves the intravenous drugs plotting;
      # Shiny's own "stop, nothing to show yet" signal is let through.
      gasEntries <- tryCatch(gases(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        outputComments("Gas engine failed:", conditionMessage(e))
        list()
      })

      # Optionally let the opioids lower MAC.  Done here rather than in gases()
      # because it needs the opioids' effect-site concentrations, and this is
      # the first place both are in hand; it also keeps the gas simulation from
      # re-running when only the tick box or an opioid dose changes.
      if (isTRUE(input$opioidMacInteraction)) {
        gasEntries <- applyOpioidMacInteraction(
          gasEntries, newDrugs,
          hypnotic = macAwakeHypnoticGiven(doseTableClean(), simulationMaximum()))
      }

      c(newDrugs, gasEntries)
    }, name = "drugs() reactive")
  })

  # The patient a schedule is suggested for: the one the measured levels
  # found (with none, the model's patient for these covariates), at normal
  # physiology.  The Physiology panel is a what-if on the plot's prediction
  # and does not reach monitoring: the fit ignores it (bayesUpdate()), and
  # so does the schedule.  Steven L. Shafer, 2026-12-15: "the physiology do
  # not influence TDM. The measured levels reflect the patients physiology. A
  # physician can twiddle the sliders to see how physiology affects the
  # prediction. However, the prior is the PK model only adjusted for patient
  # covariates", then "physiology sliders", and, asked whether Suggest a
  # schedule should ignore them too, "Schedule ignores sliders"; "That
  # applies to all functions, not just renal clearance".
  physiologyOffNormal <- function()
    !(physiologyIsNormal(physiology()) && nrow(physiologyEvents()) == 0)
  scheduleDrugs <- function() {
    update <- bayesUpdate()
    if (!is.null(update$normalDrugs)) return(update$normalDrugs)
    if (!physiologyOffNormal()) return(update$drugs)
    drugPK(doseTableIV(), normalPhysiology = TRUE)
  }

  # Suggest a schedule, from the Bayesian Updating panel (R/tdm-schedule.R,
  # R/tdm-schedule-server.R; docs/tdm-dose-schedule.md): each read when the
  # dialog acts, never here
  tdmScheduleServer(input, output, session, list(
    doseTable = function() doseTable(),
    doseTableDraft = function() doseTableDraft(),
    commitDoseTable = function(dt) commitDoseTable(dt),
    doseTableFormat = function() doseTableFormat(),
    referenceFor = function(format) referenceFor(format),
    doseTableIV = function() doseTableIV(),
    eventTableClean = function() eventTableClean(),
    scheduleDrugs = function() scheduleDrugs(),
    physiologyOffNormal = function() physiologyOffNormal(),
    observations = function() bayes$observations(),
    drugDefaults = function() drugDefaults(),
    simulationBlocked = function() simulationBlocked(),
    plotMaximum = function() plotMaximum(),
    antiseizureInteractions = function() antiseizureInteractions(),
    hypoxiaStop = function() hypoxiaStop(),
    international = function() unitsOutsideUS()
  ))

  # The drugs at nominal (normal) physiology, for the physiology ribbon
  # (R/physiologyRibbon.R; Shafer, 2026-11-25): simulated only while the
  # physiology is off normal, by the sliders or by events, and NULL
  # otherwise.  The intravenous drugs are rebuilt at normal physiology (a
  # measured drug's individual as fitted, which is at normal physiology,
  # bayesUpdate()), the gases simulated with every panel setting normal.
  # The companion models are not: the ribbon is the drug's own.  A failure
  # here costs the ribbon, never the plot.
  nominalSimulationCache <- NULL
  nominalDrugs <- reactive({
    profileCode({
      ivChanged <- !physiologyIsNormal(physiology()) || nrow(physiologyEvents()) > 0
      gasChanged <- ivChanged || altitude() != ALTITUDE_DEFAULT || isTRUE(endobronchial()) ||
        shunt() != GAS_SHUNT_ANESTHESIA ||
        # which the arterial oxygen follows at any shunt (Devin, PR 1022)
        haemoglobin() != ARTERIAL_OXYGEN_HAEMOGLOBIN || ieRatio() != GAS_IE_DEFAULT ||
        metabolism() != GAS_METABOLISM_DEFAULT ||
        respiratoryQuotient() != GAS_RESPIRATORY_QUOTIENT ||
        bicarbonate() != GAS_BICARBONATE_DEFAULT ||
        deadSpace() != GAS_DEAD_SPACE_FRACTION
      if (!gasChanged) return(NULL)
      tryCatch({
        DT <- doseTableIV()
        out <- list()
        if (ivChanged && !is.null(DT) && nrow(DT) > 0) {
          bu <- bayesUpdate()
          # The ribbon's own set where the events made one (bayesUpdate());
          # `normalDrugs` is the fit's, which the schedule reads and which is
          # right here only when there are no events to keep
          entries <- if (!is.null(bu[["ribbonDrugs"]])) bu[["ribbonDrugs"]]
            else if (!is.null(bu$normalDrugs)) bu$normalDrugs
            else drugPK(DT, normalPhysiology = TRUE, normalEvents = TRUE)
          entries <- Filter(function(e) !isAlternativeModelEntry(e), entries)
          entries <- drawnDrugEntries(entries, tableDrugs(DT))
          DTn <- DT[DT$Drug %in% names(entries), , drop = FALSE]
          out <- processdoseTable(DTn, eventTableClean(), entries, simulationMaximum(), FALSE,
                                  cache = nominalSimulationCache,
                                  plotMinimum = plotMinimum(),
                                  antiseizureInteractions = antiseizureInteractions())
          nominalSimulationCache <<- out
          out <- Filter(function(e) !isAlternativeModelEntry(e), out)
        }
        DTg <- doseTableClean()
        if (!is.null(DTg) && any(isGasDrug(DTg$Drug)) && is.null(gasRowsProblem())) {
          sim <- simulateGases(DTg, weight = weight(), age = age(), maximum = simulationMaximum(),
                               height = height(), sex = sex(), adjustToFFM = adjustToFFM())
          # A reference patient who does not survive the settings is no
          # reference: on 0.18 L/min of oxygen a patient at 28 C lives, the
          # same one at 37 C is below 50% saturation within minutes, and the
          # ribbon was drawn against that run to the end of the plot
          # (Gemini's round-4 audit, B-01).  No gas ribbon then.
          if (!is.null(gasHypoxiaStop(sim))) return(out)
          gasEntries <- gasDrugEntries(sim, DTg[isGasDrug(DTg$Drug), , drop = FALSE],
                                       drugDefaults(), simulationMaximum(), age = age(),
                                       macThreshold = macThreshold(),
                                       bloodGases = if (isTRUE(input$showBloodGases)) TRUE else "carbonDioxide",
                                       phStat = phStat(), international = unitsOutsideUS())
          if (isTRUE(input$opioidMacInteraction))
            gasEntries <- applyOpioidMacInteraction(
              gasEntries, if (length(out)) out else drugs(),
              # as drugs() does, so the nominal run draws the MAC-awake
              # lines under the same rule (Devin's audit for Charles Minto)
              hypnotic = macAwakeHypnoticGiven(DTg, simulationMaximum()))
          out <- c(out, gasEntries)
        }
        out
      }, error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        outputComments("Nominal-physiology simulation failed:", conditionMessage(e))
        NULL
      })
    }, name = "nominalDrugs() reactive")
  })

  ###########################
  ## Main Observation Loop ##
  ###########################

  doseTableClean <- reactive({
    profileCode({
      outputComments("In doseTableClean", level = DEBUG_LEVEL_VERBOSE)
      validateDoseTableInput(doseTable(), drugDefaults())
      DT <- cleanDoseTable(doseTable())
      # Read in the format the table was typed in, never the selectors, which
      # run ahead of the table while it is being converted.
      format <- doseTableFormat()
      DT$Time <- displayTimeToMinutes(DT$Time, reqReference(format), format[["unit"]])
      DT <- DT[
        DT$Drug  != "" &
          DT$Units != "" &
          !is.na(DT$Dose) &
          !is.na(DT$Time), ]
      if (nrow(DT) == 0) {
        DT <- NULL
      } else {
        DT <- DT[order(DT$Drug, DT$Time), ]
      }

      DT
    }, name = "doseTableClean() reactive")
  })

  eventTableClean <- reactive({
    profileCode({
      outputComments("In eventTableClean", level = DEBUG_LEVEL_VERBOSE)
      validateEventTableInput(eventTable(), eventDefaults())
      ET <- eventTable()
      # Event times are stored in minutes whatever the time settings; the
      # dialogs convert them.  (Not through as.character(), which keeps only
      # 15 significant digits.)
      if (!is.numeric(ET$Time)) ET$Time <- as.numeric(as.character(ET$Time))
      ET
    }, name = "eventTableClean() reactive")
  })


  plotInfo <- reactive({
    profileCode({
      req(doseTableClean())
      # While the selectors and the dose table's format disagree the table is
      # being converted (or a scenario or bookmark is being put in place):
      # wait for the browser and the conversion to catch up.
      req(identical(doseTableFormat(), selectorFormat()))

      requestedMaximum <- suppressWarnings(as.numeric(maximumDebounced()))
      # Not checked against a list of lengths any more, the slider being
      # continuous, but still bounded: from the shortest step to the longest
      # length any unit offers
      if (!is_valid_number(requestedMaximum, min(TIME_SLIDER_STEPS), max(MAX_TIME_VALUES))) {
        stop(safeError("Invalid maximum simulation time."))
      }
      unit <- timeUnit()
      slider <- timeSliderRange(unit)
      # A Max time past this unit's slider: the browser has not yet caught up
      # with a change of unit (syncTimeSliders()).
      req(requestedMaximum <= slider$max)
      # Min time, where the axis starts.  Everything is still simulated from
      # 0; only the window drawn, and the resolution inside it
      # (simulationTimeGrid()), move.  A Min time at or past Max time is a
      # moment before the observers above pull them apart.
      plotMinimum <- suppressWarnings(as.numeric(minimumDebounced()))
      if (!is_valid_number(plotMinimum, 0)) plotMinimum <- 0
      req(plotMinimum < requestedMaximum)
      # The server has just set the sliders (a change of unit, a scenario, a
      # restored bookmark): wait for the browser to report the new values.
      req(!sliderPending())
      maxTimes <- MAX_TIMES[[unit]]

      plotMaximum <- requestedMaximum
      steps <- axisTimeStep(plotMinimum, plotMaximum, unit)
      maxTime <- max(as.numeric(doseTableClean()$Time),
                     as.numeric(eventTableClean()$Time),
                     na.rm = TRUE)

      # Lengthen the plot when the last dose or event comes within a margin of
      # its end (lengthenedPlot() in R/utils-time.R)
      lengthened <- lengthenedPlot(requestedMaximum, maxTime, unit, plotMinimum, slider$max)
      if (!is.null(lengthened)) {
        plotMaximum <- lengthened$plotMaximum
        steps <- lengthened$steps
      }

      # Doses and events the plot cannot reach (see the observer below).
      # A dose AT the end is given and drawn, so it is not one of them
      # (simCpCe(); Shafer, 2026-12-13); an event at the end still is, the
      # engine's segments starting from it having no time left to run.
      counts <- plotTimeCounts(doseTableClean()$Time, eventTableClean()$Time, plotMaximum)
      beyond <- counts$beyond
      # Given at the last instant drawn: real, and on an extravascular route
      # invisible, nothing having been absorbed yet -- so it is said rather
      # than left to look like a dose that did nothing.
      atEnd <- counts$atEnd
      list(plotMinimum = plotMinimum, plotMaximum = plotMaximum, steps = steps, beyond = beyond,
           atEnd = atEnd, requestedMaximum = requestedMaximum)
    }, name = "plotInfo() reactive")
  })

  plotMaximum <- reactive(plotInfo()$plotMaximum)
  # Where the axis starts: Min time, 0 unless the slider is moved
  plotMinimum <- reactive(plotInfo()$plotMinimum)
  # Tick spacing, in minutes, for the current time unit
  steps       <- reactive(plotInfo()$steps)

  # A plot lengthened past the Max time asked for moves the slider to the
  # length drawn (Steven L. Shafer, 2026-11-28: "I would move the slider...
  # There is some dissonance for the user if the slider shows 5 while the max
  # time shows 150"; Devin's QA of PR 1029 took it for a defect).  The new
  # value is the lengthened end, on the slider's step and within its range
  # (snapMaximum()), which is at or past the last dose or event plus the
  # margin, so plotInfo() does not lengthen the plot again from it; where the
  # plot stopped at the unit's longest length the slider stops there too, and
  # the next pass ends at the same place.  Only for the Max time the plot was
  # computed from and the slider still shows: while a slider is being dragged
  # the two differ, and the drag is the user's.  The plot stays as drawn while
  # the browser reports the slider's new value, which then gives the same end.  `maximumLengthened` records
  # the move, so that what follows the default settings (the repeating oral
  # switch below) still sees them as the default.
  maximumLengthened <- new.env()
  observe({
    info <- tryCatch(plotInfo(), error = function(e) NULL)
    if (is.null(info)) return()  # waiting: leave things as they are
    shown <- asScalarNumeric(isolate(input$maximum))
    if (!is_valid_number(shown) || !isTRUE(shown == info$requestedMaximum)) return()
    unit <- isolate(timeUnit())
    target <- lengthenedMaximum(info$plotMaximum, shown, unit)
    if (is.null(target)) return()
    maximumLengthened$from <- if (isTRUE(maximumLengthened$to == shown)) maximumLengthened$from else shown
    maximumLengthened$to <- target
    # Not through syncTimeSliders(): that makes plotInfo() wait for the
    # browser's report, and the plot, already drawn to this length, would
    # blank until it came.  Through setSlider() so that the echo is known for
    # the program's own: the plot is lengthened by the unit's margin, which
    # differs by unit, and a plot lengthened in weeks is not a Max time the
    # user asked for (Devin's review of PR 1361)
    setSlider("maximum", target)
  })
  # Any other Max time is the user's (or a scenario's, a link's): the record
  # of the move is dropped, so that coming back to the number the app once
  # set is a choice, not the default lengthened (Devin's review of PR 1036)
  observeEvent(input$maximum, ignoreInit = TRUE, {
    maximum <- asScalarNumeric(input$maximum)
    if (!isTRUE(maximumLengthened$to == maximum)) {
      maximumLengthened$from <- NULL
      maximumLengthened$to <- NULL
    }
  })
  # The Max time the user or the defaults set: the slider's, or what it was
  # before the plot's lengthening moved it
  chosenMaximum <- function() {
    maximum <- suppressWarnings(as.numeric(isolate(input$maximum)))
    if (isTRUE(maximumLengthened$to == maximum)) maximumLengthened$from else maximum
  }

  # The length of a plot in words, as the Max time list says it ("14 days"),
  # or, for a plot lengthened past the last dose, as a duration
  plotLengthLabel <- function(maximum) {
    label <- maxTimeLabel(maximum, timeUnit())
    if (is.na(label)) formatMinutes(maximum) else label
  }

  observe({
    info <- tryCatch(plotInfo(), error = function(e) NULL)
    if (is.null(info)) return()  # waiting: leave things as they are
    beyond <- info$beyond
    if (sum(beyond) == 0) {
      removeNotification("timeBeyondPlot")
      return()
    }
    what <- c(if (beyond[["doses"]] > 0) pluralNoun(beyond[["doses"]], "dose row"),
              if (beyond[["events"]] > 0) pluralNoun(beyond[["events"]], "event"))
    showNotification(
      paste0(paste(what, collapse = " and "), if (sum(beyond) == 1) " falls" else " fall",
             " after the end of the plot (", plotLengthLabel(info$plotMaximum),
             "). Choose a longer Max time or a larger time unit."),
      id = "timeBeyondPlot", type = "warning", duration = NULL
    )
  })

  # A dose given at the very end of the plot is simulated, and the value
  # drawn at that instant is the one after it.  For a bolus that is a rise
  # at the right-hand edge; for an oral dose nothing visible happens at all,
  # the absorption falling outside the window.  Said either way, so that
  # neither looks like a dose the program ignored.
  observe({
    info <- tryCatch(plotInfo(), error = function(e) NULL)
    # ... but not while the simulation stops BEFORE the plot's end: every
    # simulation then runs only to simulationMaximum(), so the row at the
    # plot's end is not simulated at all and saying it is given would
    # contradict the hypoxia notice, which already says everything stopped
    # (CodeRabbit on PR 1305)
    stopped <- tryCatch({
      s <- hypoxiaStop()
      is.numeric(s) && length(s) == 1 && is.finite(s) && s < plotMaximum()
    }, error = function(e) FALSE)
    if (is.null(info) || !isTRUE(info$atEnd > 0) || isTRUE(stopped)) {
      removeNotification("doseAtPlotEnd")
      return()
    }
    showNotification(
      paste0(pluralNoun(info$atEnd, "dose row"), if (info$atEnd == 1) " is" else " are",
             " given at the end of the plot (", plotLengthLabel(info$plotMaximum),
             "), so nothing after it is drawn."),
      id = "doseAtPlotEnd", type = "message", duration = NULL
    )
  })

  # Part of the time-units rules: TCI target rows and the inhaled agents are
  # simulated only on plots of a week or less (ACUTE_MAX_PLOT_MINUTES).  Over
  # weeks the TCI controller would write tens of thousands of rate changes, and
  # the gas engine's uptake coupling is frozen over steps of maximum/601.
  # NULL when the rule is kept, else the message to show; the plot is then
  # replaced by the message and nothing is simulated.
  timeUnitViolation <- reactive({
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    if (is.null(DT)) return(NULL)
    acute <- DT$Units %in% tciUnits | isGasDrug(DT$Drug)
    if (!any(acute)) return(NULL)
    maximum <- tryCatch(plotMaximum(), error = function(e) NULL)
    if (is.null(maximum) || maximum <= ACUTE_MAX_PLOT_MINUTES) return(NULL)
    rows <- ifelse(DT$Units[acute] %in% tciUnits,
                   paste(DT$Drug[acute], tolower(DT$Units[acute])),
                   DT$Drug[acute])
    # A gas row with its flow left blank (the oxygen the startup menu adds
    # with an inhaled agent) is not in the cleaned table, but while it is in
    # the dose table the gas rules keep adding ventilation back: name it too,
    # so that removing the rows named clears the rule.
    allDrugs <- as.character(doseTable()$Drug)
    rows <- c(rows, allDrugs[isGasDrug(allDrugs)])
    paste0(
      "Target-controlled infusions and inhaled agents are simulated only on plots of ",
      "7 days or less, and this plot is ", plotLengthLabel(maximum), " (",
      paste(unique(rows), collapse = ", "),
      "). Remove those rows or choose a Max time of 7 days or less."
    )
  })

  # The repeats a scheduled dose expands to are each simulated, so a frequent
  # schedule over a long plot is refused before it is simulated; see
  # MAX_SCHEDULED_DOSES.  Said in the plot area (plotMessage()), like the rule
  # above, and drugs() waits while it stands.
  scheduleProblem <- reactive({
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    if (is.null(DT)) return(NULL)
    maximum <- tryCatch(plotMaximum(), error = function(e) NULL)
    if (is.null(maximum)) return(NULL)
    # Counted as simulated: a combination product's schedule repeats once
    # for each of its components (R/combination-products.R).
    n <- scheduledDoseCount(expandCombinationProducts(DT), maximum)
    if (n <= MAX_SCHEDULED_DOSES) return(NULL)
    paste0(
      "The scheduled doses repeat ", format(n, big.mark = ","), " times over this plot, more than the ",
      format(MAX_SCHEDULED_DOSES, big.mark = ","), " the app can simulate. Shorten the Max time, ",
      "choose a less frequent schedule, or simulate fewer scheduled drugs."
    )
  })

  observe({
    violation <- timeUnitViolation()
    if (is.null(violation)) {
      removeNotification("timeUnitRule")
    } else {
      showNotification(violation, id = "timeUnitRule", type = "warning", duration = NULL)
    }
  })

  # The time settings open as an intravenous plot, minutes from 0 to
  # TIME_MAXIMUM_DEFAULT (app_ui()).  The first time a repeating oral dose is
  # prescribed (hasRepeatingOralDose(): a scheduled PO or SL dose, or a daily
  # oral rate) while they are still exactly that, they switch to
  # REPEATING_ORAL_TIME_UNIT from 0 to REPEATING_ORAL_PLOT_MINUTES, once per
  # session (Shafer, 2026-11-13).  A drug given both ways starts on the
  # intravenous plot and moves only when the repeating oral dose appears.
  # Never again after that, nor once a scenario, a restored link or the
  # long-term prompt has set the time (showTimeSettings()), nor over settings
  # the user has changed: these are defaults, not rules.  An environment, not
  # a reactiveVal, so that settling it invalidates nothing; created with
  # timeApi, which settles it.
  observe({
    if (repeatingOralSwitch$settled) return()
    DT <- tryCatch(doseTableClean(), error = function(e) NULL)
    if (!hasRepeatingOralDose(DT)) return()
    minimum <- suppressWarnings(as.numeric(isolate(input$minimum)))
    atDefault <- identical(isolate(timeUnit()), TIME_UNIT_DEFAULT) &&
      identical(isolate(input$timeMode), TIME_MODE_DEFAULT) &&
      # (the slider's own value, or the one it had before a lengthened plot
      # moved it: chosenMaximum())
      isTRUE(chosenMaximum() == TIME_MAXIMUM_DEFAULT) &&
      (length(minimum) == 0 || isTRUE(minimum == 0))
    if (!atDefault) {
      # The user chose the time settings; the default no longer applies
      repeatingOralSwitch$settled <- TRUE
      return()
    }
    # As for Show 365 days below: a dialog showing times in minutes would be
    # read in days once the table is converted, so close it first
    removeModal()
    timeApi$showTimeSettings(REPEATING_ORAL_TIME_UNIT, "relative", REPEATING_ORAL_PLOT_MINUTES)
    showNotification(
      paste0("A repeating oral dose was prescribed, so the time units are now days, from 0 to ",
             REPEATING_ORAL_PLOT_MINUTES / MINS_PER_DAY,
             " days. Change them in the Time panel; this happens only once."),
      id = "repeatingOralTime", type = "message", duration = 10
    )
  })

  # A drug that acts over weeks to months (LONG_TERM_DRUGS) added to a plot
  # shorter than a week: offer, once per addition, to show a year.  Not done
  # automatically: the user may have meant a short plot.  The button goes
  # through timeApi$showTimeSettings(), the path a scenario takes, and the
  # conversion observer then converts the dose table.
  longTermSeen <- character(0)  # plain variable: the long-term drugs already handled
  observe({
    # FALSE, not NULL, while the table cannot be read (req() waiting on a
    # half-typed Procedure start, or a validation error): NULL is a table with
    # no rows, and reading the two alike would empty longTermSeen and offer the
    # prompt again for a drug that never left the table.
    DT <- tryCatch(doseTableClean(), error = function(e) FALSE)
    if (isFALSE(DT)) return()
    present <- intersect(LONG_TERM_DRUGS, DT$Drug)
    longTermSeen <<- intersect(longTermSeen, present)  # a drug removed may be added again
    added <- setdiff(present, longTermSeen)
    if (length(added) == 0) return()
    maximum <- tryCatch(plotMaximum(), error = function(e) NULL)
    if (is.null(maximum)) return()  # waiting; this runs again when it is known
    longTermSeen <<- c(longTermSeen, added)
    if (maximum >= MINS_PER_WEEK) return()
    showNotification(
      paste0(paste(added, collapse = " and "), if (length(added) == 1) " acts" else " act",
             " over weeks to months; this plot is ", plotLengthLabel(maximum), "."),
      action = actionLink("showLongTermTime", "Show 365 days"),
      id = "longTermPrompt", type = "message", duration = NULL
    )
  })

  # The prompt has no timeout, so it is taken down once the plot is a week or
  # longer by any route (Max time, the Time panel, a scenario); it said "this
  # plot is 3 hours" over a 26-week plot (Devin's QA of PR #1145).
  observe({
    maximum <- tryCatch(plotMaximum(), error = function(e) NULL)
    if (!is.null(maximum) && maximum >= MINS_PER_WEEK) removeNotification("longTermPrompt")
  })

  observeEvent(input$showLongTermTime, {
    # The notification sits above any open dialog (Shiny's notification panel
    # is drawn over Bootstrap's modals), so this can be clicked while the
    # add-dose, add-event, edit or Suggest Dosing dialog is open.  Each of those
    # reads what was typed in the format of the dose table when it is
    # submitted, so a time typed as 30 minutes would be stored as 30 days once
    # the table had been converted.  Close the dialog first.
    removeModal()
    removeNotification("longTermPrompt")
    timeApi$showTimeSettings("days", "relative", LONG_TERM_PLOT_MINUTES)
  })


  # Off under normalization, where the box is hidden (app_ui()) but keeps its
  # value: the time until threshold is not drawn then, and computing it for
  # every drug of a long plot is the costliest step of the simulation.
  plotRecovery <- reactive({
    isTRUE(input$showThreshold) && identical(input$normalization, NORMALIZE_NONE)
  })

  # The % MEAC overlay (R/meacOverlay.R) and the time until threshold share
  # the panels' right-hand edge, so ticking either unticks the other.  Until
  # the untick arrives the threshold wins, as simulationPlot() also enforces.
  plotMEACOverlay <- reactive({
    isTRUE(input$showMEAC) && !isTRUE(input$showThreshold) &&
      identical(input$normalization, NORMALIZE_NONE)
  })
  observeEvent(input$showThreshold, {
    if (isTRUE(input$showThreshold) && isTRUE(input$showMEAC))
      updateCheckboxInput(session, "showMEAC", value = FALSE)
  })
  observeEvent(input$showMEAC, {
    if (isTRUE(input$showMEAC) && isTRUE(input$showThreshold))
      updateCheckboxInput(session, "showThreshold", value = FALSE)
  })

  # The plot's own controls, held to their choices (choiceOf()): a link or a
  # forged input carried a vector or an unknown value into setLinetypes() and
  # simulationPlot() (Carbon's third UI audit, 2026-11-15, C1)
  normalizationInput <- reactive(choiceOf(input$normalization, PLOT_NORMALIZATIONS, NORMALIZE_NONE))

  # Whether a tolerance or tachyphylaxis panel is drawn (R/pdAdaptation.R):
  # the option ticked, no normalization (simulationPlot() drops the panels
  # under it), and a drawn drug with a model.  Log Y is hidden (app_ui(),
  # through output.adaptationDrawn) and turned off only then, so a tick left
  # behind by a normalization or a removed drug does not take it away.
  adaptationDrawn <- reactive({
    isTRUE(input$showAdaptation) &&
      identical(normalizationInput(), NORMALIZE_NONE) &&
      length(pdAdaptationDrugs(names(drugs()), drugDefaults = drugDefaults())) > 0
  })
  output$adaptationDrawn <- reactive(adaptationDrawn())
  outputOptions(output, "adaptationDrawn", suspendWhenHidden = FALSE)
  # Whether a % effect panel is drawn (R/pdEffect.R), on the same terms
  effectDrawn <- reactive({
    isTRUE(input$showEffect) &&
      identical(normalizationInput(), NORMALIZE_NONE) &&
      length(pdEffectDrugs(names(drugs()))) > 0
  })
  output$effectDrawn <- reactive(effectDrawn())
  outputOptions(output, "effectDrawn", suspendWhenHidden = FALSE)

  # The probability of target attainment (R/targetAttainment.R; Steven L.
  # Shafer, 2026-12-17: "show the probability of target attainment and prompt
  # for redoses").  The drugs it can be computed for: those given a dose above
  # 0 whose published between-patient variability has been read in its source
  # and whose structure takes per-parameter multipliers
  # (targetAttainmentProblem()).  A drug the antiseizure interactions change is
  # left out while they are on: a sample would have to carry every interacting
  # drug with it, so the panel would disagree with the curve above it.  No drug
  # with a read variability is such a victim today; the gate is here so that one
  # added later cannot be drawn wrongly in silence.
  targetAttainmentDrugs <- reactive({
    entries <- tryCatch(drugs(), error = function(e) NULL)
    if (is.null(entries) || length(entries) == 0) return(character(0))
    # A combination product's components are what drugs() draws and what has a
    # threshold and a variability row, while the dose table holds the PRODUCT,
    # so the names are expanded before the intersection below, as the
    # relevantFields() observer above does.  Without it a drug given only as a
    # product (ampicillin, given as Unasyn) is drawn, has its published
    # variability read and its MIC line, and still never gets a panel.
    given <- combinationExpandDrugNames(
      positiveDoseDrugs(tryCatch(doseTableClean(), error = function(e) NULL)))
    victims <- if (isTRUE(antiseizureInteractions())) asmInteractionVictims() else character(0)
    candidates <- intersect(names(entries), given)
    candidates <- setdiff(candidates, victims)
    candidates[vapply(candidates, function(d)
      is.null(targetAttainmentProblem(d, entries[[d]])), logical(1))]
  })

  # Whether the panels are drawn: the option ticked, no normalization
  # (simulationPlot() drops them under it) and a drug that can be computed, as
  # the tolerance and % effect panels are decided
  targetAttainmentDrawn <- reactive({
    isTRUE(input$showTargetAttainment) &&
      identical(normalizationInput(), NORMALIZE_NONE) &&
      length(targetAttainmentDrugs()) > 0
  })
  output$targetAttainmentDrawn <- reactive(targetAttainmentDrawn())
  outputOptions(output, "targetAttainmentDrawn", suspendWhenHidden = FALSE)

  # The runs of the last draw, reused for any drug whose inputs have not
  # changed.  A plain variable, as bayesFitCache and ivSimulationCache are.
  # THIS CACHE IS NOT OPTIONAL: one run is TARGET_ATTAINMENT_SAMPLES
  # simulations, about 3 s for cefazolin on this path here (6 s until
  # 2026-12-28 and 21 s until 2026-12-27; R/targetAttainment.R, WHAT IT
  # COSTS), and each drug drawn pays its own, so without it every redraw -- a
  # line type, the Log Y box, a hover -- would pay for it again.
  targetAttainmentCache <- list()

  targetAttainmentRuns <- reactive({
    if (!targetAttainmentDrawn()) return(list())
    profileCode({
      eligible <- targetAttainmentDrugs()
      entries <- drugs()
      # The COMPONENTS' rows, not the product's: `eligible` names the drug that
      # carries the model and the threshold (ampicillin), while the committed
      # table names the product (Unasyn), so DTsub below would select no row at
      # all and the panel would read 0% for a drug that was given.  A table
      # with no product comes back unchanged, so nothing else moves.
      DT <- expandCombinationProducts(doseTableClean())
      ET <- eventTableClean()
      maximum <- simulationMaximum()
      minimum <- max(0, min(plotMinimum(), maximum))
      # One sample's concentration, through the app's own PK path, so that the
      # panel is computed from the drug the plot draws rather than from a model
      # re-derived beside it (the `simulate` hook, see R/targetAttainment.R).
      # The same shape as the Bayesian fit's predict(): drugPK() for the
      # candidate, processdoseTable() for its curve, read at the output times.
      # A function of its own, not a closure written inside the loop below,
      # so that every value it reads is forced as an argument rather than
      # captured from a variable the loop goes on changing.
      #
      # Every one of `times` is a point of the sample's own time line
      # (withOutputTimes()), so match() finds each: the instant before a dose
      # is the engine's own pre-dose point and comes back as the value before
      # the dose, and the dose's own time as the value after it
      # (test-target-attainment-server.R holds this path to a script's at
      # every time).  approx() is only for a time the line does not hold.
      sampler <- function(drug, DTsub, times) {
        force(drug); force(DTsub); force(times)
        function(multipliers) {
          candidate <- drugPK(
            DTsub,
            individual = stats::setNames(
              list(list(clearance = 1, volume = 1, parameters = multipliers)), drug))
          if (is.null(candidate[[drug]])) return(rep(NA_real_, length(times)))
          out <- withOutputTimes(times, processdoseTable(
            DTsub, ET, candidate, maximum, FALSE))
          wide <- out[[drug]]$wide
          if (is.null(wide) || nrow(wide) == 0) return(rep(NA_real_, length(times)))
          at <- match(times, wide$Time)
          values <- wide$Plasma[at]
          if (anyNA(at))
            values[is.na(at)] <- stats::approx(wide$Time, wide$Plasma,
                                               times[is.na(at)])$y
          values
        }
      }
      runs <- list()
      for (drug in eligible) {
        entry <- entries[[drug]]
        target <- targetAttainmentTarget(entry)
        if (is.null(target)) next
        DTsub <- DT[DT$Drug == drug, , drop = FALSE]
        # The times the panel and the prompt read: even steps across the
        # window, and each of THIS drug's doses at its own time and the instant
        # before it (targetAttainmentTimes()).  A dose's own time is read after
        # the dose, so without the instant before it the share a redose ends
        # is at none of the even steps, and a shortfall that begins within a
        # step of a redose was neither drawn nor prompted.  From this drug's
        # rows alone, which simulationKey() below already holds with the
        # window, so the times change only when the key already does: a dose
        # of ANOTHER drug moves neither, and this drug's run is still reused.
        times <- targetAttainmentTimes(DTsub, maximum, minimum,
                                       TARGET_ATTAINMENT_PANEL_TIMES)
        key <- list(key = simulationKey(entry, DTsub, ET, maximum, FALSE, minimum),
                    target = target, times = times, n = TARGET_ATTAINMENT_SAMPLES,
                    omega = pkVariabilityOmega(drug))
        if (!is.null(targetAttainmentCache[[drug]]) &&
            identical(targetAttainmentCache[[drug]]$key, key)) {
          runs[[drug]] <- targetAttainmentCache[[drug]]$pta
          next
        }
        pta <- tryCatch(
          targetAttainment(dose = DTsub, events = ET, weight = weight(),
                           height = height(), age = age(), sex = sex(),
                           maximum = maximum, drug = drug, target = target,
                           times = times, simulate = sampler(drug, DTsub, times)),
          error = function(e) NULL)
        if (is.null(pta)) next
        targetAttainmentCache[[drug]] <<- list(key = key, pta = pta)
        runs[[drug]] <- pta
      }
      # Only the drugs still drawn, so the cache cannot grow without bound
      targetAttainmentCache <<-
        targetAttainmentCache[intersect(names(targetAttainmentCache), eligible)]
      runs
    }, name = "targetAttainmentRuns() reactive")
  })

  # The redose prompt: the first time a drug's share falls below
  # TARGET_ATTAINMENT_PROBABILITY after reaching it, said above the plot.
  # Only before a hypoxia stop, past which nothing is simulated.
  targetAttainmentNotice <- reactive({
    runs <- tryCatch(targetAttainmentRuns(), error = function(e) NULL)
    if (length(runs) == 0) return(NULL)
    stop <- tryCatch(hypoxiaStop(), error = function(e) NULL)
    entries <- tryCatch(drugs(), error = function(e) list())
    out <- character(0)
    for (drug in names(runs)) {
      when <- targetAttainmentShortfall(runs[[drug]])
      if (!is.finite(when)) next
      if (!is.null(stop) && when >= stop) next
      rounded <- targetAttainmentRoundedTime(when)
      out <- c(out, targetAttainmentMessage(
        drug, noticeTime(rounded), attr(runs[[drug]], "target"),
        plottedUnitText(entries[[drug]]$Concentration.Units, drug)))
    }
    if (length(out) == 0) NULL else out
  })

  typicalInput <- reactive(choiceOf(input$typical, PLOT_TYPICAL_CHOICES, "Range"))
  linetypes <- reactive({
    setLinetypes(normalizationInput(),
                 choiceOf(input$plasmaLinetype, PLOT_LINE_TYPES, "blank"),
                 choiceOf(input$effectsiteLinetype, PLOT_LINE_TYPES, "solid"))
  })

  # Both line types blank draws no curve (BLANK_LINES_MESSAGE): said as a
  # notice above the plot, not in the plot area, because with a gas in the
  # table the gas panels still draw and only the drug panels are empty.
  blankLinesNotice <- reactive({
    lines <- tryCatch(linetypes(), error = function(e) NULL)
    if (is.null(lines)) return(NULL)
    if (!identical(lines$plasmaLinetype, "blank") ||
        !identical(lines$effectsiteLinetype, "blank")) {
      return(NULL)
    }
    BLANK_LINES_MESSAGE
  })

  # The width the plot is drawn at: what the page last measured while the plot
  # was on screen.  The page sends the width of the plot's section as
  # input$plotWidth (inst/www/app.js), and a section that is not shown, the
  # Simulator's while the Help tab or Single Paper Review is open, measures 0.
  # Read as a width, that 0 was "Invalid plot width.": coming back from Help
  # showed "The simulation could not be drawn. Invalid plot width." until the
  # real width arrived and the whole plot had been built and drawn again
  # (Devin's browser QA of pull request 1478, 2026-12-28; reproduced on master
  # with one propofol scenario).  A 0 now changes nothing here, and the same
  # width sent again on the way back is no change either, so nothing is
  # rebuilt.  The page no longer sends the 0, but a browser may hold app.js as
  # it was (it is loaded with no version in its address), which is why the
  # rule is kept here as well.  READ THE PLOT'S WIDTH AS plotWidth(), NEVER
  # input$plotWidth.
  plotWidth <- reactiveVal(NULL)
  observe({
    width <- input$plotWidth
    if (plotWidthHidden(width)) return()
    plotWidth(width)
  }, priority = 10)

  simulationPlotRetval <- reactive({
    req(plotWidth())
    if (!is_valid_number(plotWidth(), MIN_PLOT_WIDTH, MAX_PLOT_WIDTH)) {
      stop(safeError("Invalid plot width."))
    }
    if (!is_valid_number(input$yaxisHeight, MIN_YAXIS_HEIGHT, MAX_YAXIS_HEIGHT)) {
      stop(safeError("Invalid plot height."))
    }
    profileCode({
      outputComments("In simulationPlotRetval", level = DEBUG_LEVEL_VERBOSE)
      req(doseTableClean(), testCovariates(),
          length(input$plasmaLinetype) > 0, length(input$effectsiteLinetype) > 0)

      DT <- doseTableClean()
      ET <- eventTableClean()

      # The breaks are minutes, like the data; only the labels and the title
      # are in the display unit, or clock time (utils-time-display.R).  The
      # axis runs from plotMinimum() to plotMaximum() even when the tick step
      # divides neither.
      xBreaks <- axisTimeBreaks(plotMinimum(), plotMaximum(), steps())
      xLabels <- axisTimeLabels(xBreaks, timeUnit(), referenceTime())
      xAxisLabel <- timeAxisTitle(timeUnit(), referenceTime())

      plotMEAC              <- PLOT_ID_MEAC        %in% input$addedPlots
      plotInteraction        <- PLOT_ID_INTERACTION %in% input$addedPlots
      plotCost               <- "Cost"                %in% input$addedPlots
      plotEvents             <- PLOT_ID_EVENTS      %in% input$addedPlots
      # Buprenorphine / opioid-receptor interaction panels (R/opioidReceptorInteraction.R)
      opioidReceptor <- if (isTRUE(input[[OPIOID_RECEPTOR_INPUT]]))
        opioidReceptorSeries(drugs(), input$opioidTolerance,
                             sensitivity = opioidSensitivity()) else NULL
      normalization          <- normalizationInput()
      typical                <- typicalInput()
      # Tolerance and tachyphylaxis panels (R/pdAdaptation.R)
      plotAdaptation         <- adaptationDrawn()
      # % effect panels (R/pdEffect.R)
      plotEffect             <- effectDrawn()
      # The probability of target attainment (R/targetAttainment.R): already
      # computed and cached, one data frame per drug
      attainment             <- targetAttainmentRuns()
      logY                   <- isTRUE(input$logY)
      if (plotRecovery() || plotMEACOverlay() || plotEvents || plotInteraction ||
          plotAdaptation || plotEffect || length(attainment) > 0 ||
          !is.null(opioidReceptor)) logY <- FALSE

      plasmaLinetype <- linetypes()$plasmaLinetype
      effectsiteLinetype <- linetypes()$effectsiteLinetype

      simulationPlot(
        drugs = drugs(),
        events = ET,
        drugDefaults = drugDefaults(),
        eventDefaults = eventDefaults(),
        xBreaks = xBreaks,
        xLabels = xLabels,
        xAxisLabel = xAxisLabel,
        xMinimum = plotMinimum(),
        xMaximum = plotMaximum(),
        plasmaLinetype = plasmaLinetype,
        effectsiteLinetype = effectsiteLinetype,
        normalization = normalization,
        plotMEAC = plotMEAC,
        plotInteraction = plotInteraction,
        opioidReceptor = opioidReceptor,
        plotCost = plotCost,
        plotEvents = plotEvents,
        plotRecovery = plotRecovery(),
        plotMEACOverlay = plotMEACOverlay(),
        plotCompartments = isTRUE(input$showCompartments),
        plotAdaptation = plotAdaptation,
        plotEffect = plotEffect,
        targetAttainment = attainment,
        typical = typical,
        logY = logY,
        yAxisHeight = input$yaxisHeight,
        width = plotWidth(),
        # renderPlot() draws at the screen's pixel ratio, which is what the
        # graphics device's limit is measured against (maxPlotDevicePixels())
        pixelRatio = if (is.null(session$clientData$pixelratio)) 1 else session$clientData$pixelratio,
        # The Bayesian update's measured concentrations, as points
        observations = bayesPoints(),
        # The drugs at normal physiology, for the physiology ribbon
        nominal = nominalDrugs(),
        # Where the simulation stopped for unsustainable hypoxia
        stopTime = hypoxiaStop(),
        # The units used outside the United States (Graph Options)
        international = unitsOutsideUS()
      )
    }, name = "simulationPlotRetval() reactive")
  })

  plotObjectReactive <- reactive({
    simulationPlotRetval()$plotObject
  })

  allResultsReactive <- reactive({
    simulationPlotRetval()$allResults
  })

  plotResultsReactive <- reactive({
    simulationPlotRetval()$plotResults
  })

  # Both, or NULL while the simulation or the plot cannot be drawn
  plotResultsOrNull <- function() {
    tryCatch(list(all = allResultsReactive(), plot = plotResultsReactive()),
             error = function(err) NULL)
  }

  plotHeight <- reactive({
    simulationPlotRetval()$plotHeight
  })

  # Export -----------------------------
  # The Export panel offers the email's three files for download, one at a
  # time -- the PowerPoint deck, the spreadsheet and the plot as an image --
  # and still emails all three (R/sendSlide.R writes each).  Both ask
  # exportProblem() first and read the simulation through exportValues().

  # Why there is no plot to export, or NULL: the simulation cannot run, there
  # is no dose, or the plot failed or is not drawn yet.  Said, where before
  # the email observer stopped in silence (a req()), reported the server's
  # generic failure, or ended the session (validateDoseTableInput();
  # adversarial UI review, 2026-11, findings 7 and 11).  `verb` is what the
  # message says cannot be done ("send", "export").
  exportProblem <- function(verb = "export") {
    error <- simulationBlocked()
    # Nor with no drug in the table (tableDrugs(), R/drug-pipeline.R)
    if (is.null(error) && !is.null(nothingToDraw())) {
      error <- paste0("There is no plot to ", verb, ": add a drug to the dose table first.")
    }
    if (is.null(error)) {
      # main_plot() is NULL, not an error, when it is still waiting
      plot <- main_plot()
      # Stopped for hypoxia before the window drawn: the screen shows the
      # notice and no plot, so there is none to export (CodeRabbit on PR 1126)
      error <- tryCatch(hypoxiaNothingShown(), error = function(e) NULL)
      if (is.null(error)) error <- plotFailure(plot)
      if (is.null(error) && is.null(plot)) error <- paste0("There is no plot to ", verb, " yet.")
    }
    error
  }

  # What the workbook and the email say about the simulation: the patient,
  # the doses, the options that change what was simulated, and the time
  # units.  Nothing in it is text the sender typed: the email's comment,
  # which was, is gone (2026-12-30; generateBodyText() in R/sendSlide.R).
  # `url` is the session's own link, which no download writes; the email
  # replaces it with one the server builds (emailLink(), R/email-link.R).
  exportValues <- function() {
    list(
      DT = doseTableClean(),
      url = url(),
      ageUnit = ageUnit(),
      weightUnit = weightUnit(),
      heightUnit = heightUnit(),
      age = age(),
      weight = weight(),
      height = height(),
      sex = sex(),
      pregnant = pregnant(),
      pulmonaryHypertension = pulmonaryHypertension(),
      heartFailure = heartFailure(),
      infection = infection(),
      race = race(),
      ethnicity = ethnicity(),
      adjustToFFM = adjustToFFM(),
      osmolality = osmolality(),
      creatinine = creatinine(),
      gestationalAge = gestationalAge(),
      albumin = albumin(),
      ast = ast(),
      factorBaselines = factorBaselines(),
      cyp2d6 = genotypes()$cyp2d6,
      cyp2c19 = genotypes()$cyp2c19,
      cyp2c9 = genotypes()$cyp2c9,
      vkorc1 = genotypes()$vkorc1,
      cyp4f2 = genotypes()$cyp4f2,
      cyp2b6 = genotypes()$cyp2b6,
      # The physiology the simulation was run at (R/physiology.R): that in
      # force from time 0, and the events when one is later
      # (R/physiologyApply.R)
      physiology = physiology(),
      temperature = bodyTemperature(),
      altitude = altitude(),
      endobronchial = endobronchial(),
      haemoglobin = haemoglobin(),
      shunt = shunt(),
      ieRatio = ieRatio(),
      metabolism = metabolism(),
      respiratoryQuotient = respiratoryQuotient(),
      bicarbonate = bicarbonate(),
      deadSpace = deadSpace(),
      physiologyEvents = physiologyEvents(),
      # Whether each companion model was actually drawn, not just its box
      # ticked (companionGroupsShown()).
      mintoSchnider = "mintoSchnider" %in% companionGroupsShown(),
      hamberg = "hamberg" %in% companionGroupsShown(),
      # Whether an antiseizure interaction actually changed a drug
      antiseizureInteractions = ASM_INTERACTIONS_INPUT %in% companionGroupsShown(),
      # The workbook's times stay in minutes; these add the display unit
      # beside them and say what the plot showed (sendSlide.R).
      timeUnit = timeUnit(),
      maximum = plotMaximum()
    )
  }

  # A download of one file.  `write(file)` writes it.  A download cannot be
  # refused before it starts, so when there is nothing to export the alert
  # says why and the download fails (the browser lists it as failed); a
  # failure while writing is said the same way, its detail going only to the
  # server's log, as the email's does.  An error in a download ends only that
  # request, never the session.  No page spinner: the request keeps the
  # session busy, so a long one gets the Working cover (inst/www/app.js),
  # which replaced the page spinners.
  exportDownload <- function(extension, write) {
    downloadHandler(
      filename = function() exportFileName(extension),
      content = function(file) {
        problem <- exportProblem()
        if (!is.null(problem)) {
          shinyalert::shinyalert("Nothing to export", problem, type = "error", closeOnClickOutside = TRUE)
          stop(problem, call. = FALSE)
        }
        written <- tryCatch(
          {
            write(file)
            TRUE
          },
          error = function(e) {
            base::message("stanpumpR Export (", extension, ") failed: ", conditionMessage(e))
            outputComments("Export failed; the detail is in the server log")
            FALSE
          }
        )
        if (!written) {
          shinyalert::shinyalert("Export failed", EXPORT_FAILURE_MESSAGE, type = "error", closeOnClickOutside = TRUE)
          stop(EXPORT_FAILURE_MESSAGE, call. = FALSE)
        }
      }
    )
  }

  output$exportPowerPoint <- exportDownload("pptx", function(file) {
    writeSlideDeck(plotObjectReactive(), file)
  })

  output$exportSpreadsheet <- exportDownload("xlsx", function(file) {
    writeWorkbook(exportValues(), allResultsReactive(), plotResultsReactive(), drugs(), file)
  })

  output$exportImage <- exportDownload("png", function(file) {
    writePlotImage(plotObjectReactive(), file, height = plotHeight(), width = plotWidth())
  })

  # Email: the three files, with a link that reopens the simulation.
  #
  # The form is an address and a button.  Until 2026-12-30 it also had a
  # comment box, with a box to tick saying the comment held no protected
  # health information, and whatever was typed there was sent in the body of
  # the email.  Richard Epstein pointed out what the tick could not stop:
  # somebody who meant harm could type a patient's identity, tick the box,
  # send it, and forward stanpumpR's own email to the patient, whose
  # complaint would be about stanpumpR and the university it names.  Steven
  # L. Shafer, that day: "It's not worth this risk, which I never
  # considered.  Let's remove the 'text' field from the email dialog."  So
  # there is no comment: nothing reads input$emailComments or
  # input$commentSafe, and both names stay in bookmarksToExclude, so one a
  # page forges is neither sent nor carried in the link the email holds.
  # The attestation's own machinery went with them.  Do not add a free-text
  # field to this form.
  observe({
    shinyjs::toggleState("sendSlide", condition = isEmailValid(input$recipient))
  })

  observeEvent(
    input$sendSlide,
    {
      outputComments("input$sendSlide",input$sendSlide)

      error <- NULL
      # The form is not drawn where mail is unavailable, but a forged
      # input$sendSlide does not need the form, and with email_enabled FALSE
      # the credentials are still present for sendSlide() to use
      if (!emailAvailable(config)) {
        error <- EMAIL_UNAVAILABLE_MESSAGE
      } else if (!isEmailValid(input$recipient)) {
        error <- "Please enter a valid recipient email address."
      } else if (emailSendCount() >= EMAIL_SESSION_LIMIT) {
        error <- "This session has reached its email limit."
      } else if (!is.null(emailRateProblem(input$recipient))) {
        # Shared by every session of this worker (R/email-limits.R)
        error <- emailRateProblem(input$recipient)
      } else {
        error <- exportProblem("send")
      }
      if (!is.null(error)) {
        shinyalert::shinyalert("Error",error, type = "error", closeOnClickOutside = TRUE)
        return()
      }

      values <- exportValues()
      # The email's link is not the session's bookmark, whose address and
      # inputs are the browser's own report: it is the address this
      # deployment is configured at, with the parts of the bookmark the
      # server has checked (emailLink(), R/email-link.R)
      values$url <- emailLink(values$url, emailLinkBase(config), pageControls(),
                              drugDefaults(), getEventDefaults())

      recordEmailSend(input$recipient)
      shinycssloaders::showPageSpinner(background = "#FFFFFFEE", caption = "Sending email...")
      # The spinner always comes down, and a failure is said, not a
      # disconnection.  sendSlide() catches its own errors; the reactives
      # read for its arguments do not.
      emailRetval <- tryCatch(
        sendSlide(
          values = values,
          recipient = input$recipient,
          plotObject = plotObjectReactive(),
          allResults = allResultsReactive(),
          plotResults = plotResultsReactive(),
          height = plotHeight(),
          width = plotWidth(),
          slide = as.numeric(input$sendSlide),
          drugs = drugs(),
          email_username = config$email_username,
          email_password = config$email_password
        ) |> profileCode("sendSlide()"),
        error = function(e) {
          outputComments("sendSlide() arguments failed:", conditionMessage(e))
          # Nothing reached the mail server, so the send is not counted
          # (forgetEmailSend(), as sendSlide() does for its own failures)
          try(forgetEmailSend(input$recipient), silent = TRUE)
          EMAIL_FAILURE_MESSAGE
        },
        finally = shinycssloaders::hidePageSpinner()
      )

      if (isTRUE(emailRetval)) {
        emailSendCount(emailSendCount() + 1)
        shinyalert::shinyalert("Email sent", type = "success", closeOnClickOutside = TRUE)
      } else {
        shinyalert::shinyalert("Error sending email", emailRetval, type = "error", closeOnClickOutside = TRUE)
      }
    }
  )


  # Hover control ############################################################
  # The simulation stopped for unsustainable hypoxia: said above the plot
  output$hypoxiaNotice <- renderUI({
    notice <- tryCatch(hypoxiaNotice(), error = function(e) NULL)
    delivery <- tryCatch(oxygenDeliveryNotice(), error = function(e) NULL)
    # (said in the plot area instead when nothing is drawn)
    if (!is.null(tryCatch(hypoxiaNothingShown(), error = function(e) NULL))) return(NULL)
    awake <- tryCatch(macAwakeNotice(), error = function(e) NULL)
    # An adult model's clearance scaled to a child under 5 by size alone
    # (R/pediatricScaling.R; Shafer, 2026-12-08)
    child <- tryCatch(pediatricScalingMessage(
                        pediatricScalingDrugs(bayesUpdate()$drugs, doseTableClean())),
                      error = function(e) NULL)
    blankLines <- tryCatch(blankLinesNotice(), error = function(e) NULL)
    # The redose prompt (R/targetAttainment.R; Shafer, 2026-12-17), one line
    # per drug that stops holding its threshold
    redose <- tryCatch(targetAttainmentNotice(), error = function(e) NULL)
    if (is.null(notice) && is.null(delivery) && is.null(awake) && is.null(child) &&
        is.null(blankLines) && is.null(redose))
      return(NULL)
    tagList(
      if (!is.null(blankLines))
        div(class = "alert alert-info m-2 p-2", role = "alert",
            id = "blankLinesNotice", blankLines),
      if (!is.null(redose))
        div(class = "alert alert-info m-2 p-2", role = "alert",
            id = "targetAttainmentNotice",
            lapply(redose, function(line) div(line))),
      if (!is.null(child))
        div(class = "alert alert-warning m-2 p-2", role = "alert",
            id = "pediatricScalingNotice", child),
      if (!is.null(awake))
        div(class = "alert alert-warning m-2 p-2", role = "alert", id = "macAwakeNotice", awake),
      if (!is.null(notice)) div(class = "alert alert-danger m-2 p-2", role = "alert", notice),
      # Oxygen delivery below consumption: a warning of its own, which stops
      # nothing (oxygenDeliveryNotice())
      if (!is.null(delivery))
        div(class = "alert alert-warning m-2 p-2", role = "alert", id = "oxygenDeliveryNotice",
            delivery)
    )
  })

  output$hover_info <- renderUI({
    hover <- input$plot_hover
    text <- xy_str(hover) |> profileCode("xy_str() in input$plot_hover")
    req(text)
    div(
      id = "hover_info_box",
      tagList(
        lapply(strsplit(text, ",")[[1]], function(part) {
          tagList(htmltools::htmlEscape(part), tags$br())
        })
      )
    )
  })

  output$drug_references <- renderUI({
    # A simulation that stopped is said in the plot area (plotMessage());
    # here it printed the bare error where the references go (Carbon's UI
    # audit, 2026-11-14, F6F)
    failed <- FALSE
    simulatedDrugs <- tryCatch(drugs(), shiny.silent.error = function(err) NULL,
                               error = function(err) { failed <<- TRUE; NULL })
    if (failed) {
      return(span("The references are listed once the simulation can be drawn.", class = "text-muted"))
    }
    if (length(simulatedDrugs) == 0) {
      return(span("No drugs in the current simulation.", class = "text-muted"))
    }
    items <- lapply(names(simulatedDrugs), function(drug) {
      entry <- simulatedDrugs[[drug]]
      # Opens the drug's page in the Help tab (handled in app.js); a companion
      # entry (the Schnider, Minto or Hamberg model) opens the page about its
      # group of models.
      page <- if (isAlternativeModelEntry(entry)) companionHelpPage(entry) else paste0("drugs/", drug)
      tagList(
        citationItemHTML(drug, entry$reference, entry$Color),
        tags$a(href = "#", class = "small ms-1", `data-help-page` = page,
               "About this model")
      )
    })
    tags$ul(class = "mb-0", lapply(items, tags$li))
  })

  # Display Time, CE, or total opioid
  #
  # e$x is in minutes (data coordinates), whatever the axis labels say.  Every
  # time shown goes through formatPlotTime(), so it reads in the display unit
  # ("3.47 weeks"), or as HH:MM in clock mode -- the MEAC and interaction
  # panels used to say "minutes" even then.  See utils-time-display.R.
  xy_str <- function(e) {
    # as sent, for the Events panel, which reads the pointer's height and the
    # panel's width from it (untrusted: asScalarNumeric(), eventLabelShare())
    sent <- e
    e <- plotEvent(e)
    if (is.null(e)) return()
    outputComments("In xy_str")
    outputComments("e$panelvar1 = ", e$panelvar1)

    yaxis <- gsub("\n"," ", e$panelvar1)
    hoverTime <- function(minutes) formatPlotTime(minutes, timeUnit(), referenceTime())

    # Nothing to read while the plot itself failed: the plot area says why
    # (main_plot()), and the error, read here, ended the session at a click
    # and printed itself under the pointer (Carbon's third UI audit,
    # 2026-11-15, C1)
    plotResults <- plotResultsOrNull()$plot
    if (is.null(plotResults)) return()
    # Nothing was simulated past the hypoxia stop: the last values before it
    # were read out under the pointer anywhere to its right (Gemini's round-4
    # audit, B-02).  Not on the Events panel, whose hover reads the event's
    # own record and not the simulation (Devin's review of PR 1176).
    stopped <- tryCatch(hypoxiaStop(), error = function(err) NULL)
    if (yaxis != PLOT_NAME_EVENTS && !is.null(stopped) && is.numeric(e$x) &&
        isTRUE(e$x > stopped)) return()
    if (yaxis == PLOT_NAME_MEAC)
    {
      TO <- plotResults$Drug == "total opioid"
      if (sum(TO) == 0)
      {
        TO <- plotResults$Wrap == PLOT_NAME_MEAC
        outputComments("Elements found in search of plotResults$Wrap", sum(TO))
      }
      if (sum(TO) < 2) return(NULL)
      return(
        paste0("Time: ", hoverTime(e$x), ", ", plotResults$Drug[TO][1], ": ",
               signif(panelSeriesAt(plotResults[TO, ], e$x), 2), " ", PLOT_NAME_MEAC)
      )
    }
    if (yaxis == PLOT_NAME_INTERACTION)
    {
      TO <- plotResults$Drug == PLOT_NAME_INTERACTION
      if (sum(TO) < 2) return(NULL)
      return(
        paste0("Time: ", hoverTime(e$x), ", P (response): ",
               signif(panelSeriesAt(plotResults[TO, ], e$x), 2))
      )
    }

    if (yaxis == PLOT_NAME_EVENTS)
    {
      # A Physiology event under the pointer shows what it recorded
      # (Shafer, 2026-11-19: the label is "Physiology"; a hover tip reveals
      # the sliders, the elevation and the intubation)
      # anywhere on its label, which runs to the right of its time, where
      # only the label's first few pixels answered (2026-12-03)
      pixelRatio <- session$clientData$pixelratio
      tip <- physiologyEventHover(eventTableClean(), e$x, plotMaximum() - plotMinimum(),
                                  gas = any(isGasDrug(doseTableClean()$Drug)),
                                  y = asScalarNumeric(sent[["y"]]),
                                  label = eventLabelShare(
                                    sent, if (is.null(pixelRatio)) 1 else pixelRatio),
                                  minimum = plotMinimum())
      if (!is.null(tip)) return(paste(vapply(tip$events, function(ev)
        paste0("Physiology at ", hoverTime(ev$time), ": ", ev$text), ""), collapse = ","))
      return("Click to enter events, Double click to edit events")
    }

    # The panel title is "<name>\n(<units>)".  The series behind it is looked
    # up through plotResults rather than by splitting the title on spaces,
    # because a title may itself contain one ("MAC equivalents").
    drug <- as.character(plotResults$Drug[as.character(plotResults$Wrap) == e$panelvar1])[1]
    if (is.na(drug)) return(NULL)
    # A panel is read through the library's own drug.  A companion drawn in it
    # (the Schnider or Minto model; R/alternativeModels.R) is reported after
    # it, by the model's name.
    drug <- alternativeModelParent(drug)
    outputComments("Drug identified in xy_str() is", drug)

    # A compartment panel (R/compartments.R): the concentration in V2 or V3,
    # the tension in the muscle or fat group, or the amount in the depot.
    compartment <- compartmentSeries(drug)
    if (!is.na(compartment$drug))
    {
      cm <- drugs()[[compartment$drug]]$compartments
      column <- cm[[compartment$compartment]]
      if (is.null(column) || length(column) < 2) return(NULL)
      units <- sub("^.*\\((.*)\\)\\s*$", "\\1", yaxis)
      shown <- compartmentPanelLabel(paste(drug))
      # V2 and V3 are in the drug's own unit, converted as the panel was; a
      # depot's amount is not a concentration and is not
      # (internationalHoverFactor())
      factor <- if (identical(normalizationInput(), NORMALIZE_NONE))
        internationalHoverFactor(drugs()[[compartment$drug]]$Concentration.Units,
                                 compartment$drug, units, unitsOutsideUS())
      else 1
      return(paste0("Time: ", hoverTime(e$x), ", ", compartment$drug, " ", shown, ": ",
                    signif(stats::approx(cm$Time, column, e$x, rule = 2)$y * factor, 3), " ", units))
    }

    # An osmolar gap panel (R/osmolarGap.R): the predicted gap, and the two
    # things it is made of, this patient's own gap and the mannitol.
    gapDrug <- osmolarGapSeriesDrug(drug)
    if (!is.na(gapDrug))
    {
      rows <- plotResults[as.character(plotResults$Drug) == drug, ]
      if (nrow(rows) < 2) return(NULL)
      gap <- panelSeriesAt(rows, e$x)
      own <- osmolarGapBaselineOf(drugs()[[gapDrug]])
      units <- sub("^.*\\((.*)\\)\\s*$", "\\1", yaxis)
      return(paste0("Time: ", hoverTime(e$x), ", ", gapDrug, " ", OSMOLAR_GAP_PANEL, ": ",
                    signif(gap, 3), " ", units, " (this patient's own gap ", signif(own, 3),
                    " + ", gapDrug, " ", signif(max(gap - own, 0) / OSMOLAR_GAP_PER_MMOL, 3),
                    " mmol/L)"))
    }

    # A tolerance or tachyphylaxis panel (R/pdAdaptation.R): the share of the
    # naive potency (or effect) left, and, as wind chill is reported, what the
    # concentration works like.
    adapted <- pdAdaptationSeriesDrug(drug, drugDefaults())
    if (!is.na(adapted))
    {
      rows <- plotResults[as.character(plotResults$Wrap) == e$panelvar1, ]
      if (nrow(rows) < 2) return(NULL)
      left <- panelSeriesAt(rows, e$x)
      entry <- drugs()[[adapted]]
      ce <- if (is.null(entry)) NA else hoverConcentration(entry$results, e$x)
      # in the units the drug's own panel shows (concentrationFactor())
      ceShown <- if (is.list(ce))
        ce$value * concentrationFactor(adapted, drugDefaults(), unitsOutsideUS()) else NA
      worksLike <- if (is.list(ce) && is.finite(ceShown))
        paste0(", ", ce$label, " ", signif(ceShown, 3), " works like ",
               signif(ceShown * left / 100, 3))
      return(paste0("Time: ", hoverTime(e$x), ", ", drug, ": ",
                    signif(left, 3),
                    pdAdaptationUnits(pdAdaptationRow(adapted, drugDefaults = drugDefaults())),
                    worksLike))
    }

    # A % effect panel (R/pdEffect.R): the effect, and the concentration
    # driving it (for an endpoint with an effect site of its own, that one).
    effectRow <- pdEffectSeriesRow(drug)
    if (!is.null(effectRow))
    {
      rows <- plotResults[as.character(plotResults$Wrap) == e$panelvar1, ]
      if (nrow(rows) < 2) return(NULL)
      effect <- panelSeriesAt(rows, e$x)
      entry <- drugs()[[effectRow$Drug]]
      driving <- if (is.null(entry)) NULL else pdEffectSeries(entry, effectRow)
      # in the drug's own unit, or outside the United States in the unit its
      # panel shows (internationalConcentration())
      shownConc <- if (isTRUE(unitsOutsideUS()))
        internationalConcentration(entry$Concentration.Units, effectRow$Drug, TRUE)
      else list(label = paste0(entry$Concentration.Units, "/mL"), factor = 1)
      conc <- if (!is.null(driving) && nrow(driving) >= 2)
        paste0(", driven by ", signif(stats::approx(driving$Time, driving$C, e$x,
                                                    rule = 2, ties = mean)$y /
                                        mcgPerMlScale(entry$Concentration.Units) *
                                        shownConc$factor, 3),
               " ", shownConc$label)
      return(paste0("Time: ", hoverTime(e$x), ", ", drug, ": ", signif(effect, 3), " ",
                    PD_EFFECT_UNITS, conc))
    }

    # A target attainment panel (R/targetAttainment.R): the share above the
    # threshold, the threshold it is above, and the middle 90% of the sampled
    # patients' concentrations at that moment, so the spread behind the share
    # is in view.
    attained <- targetAttainmentSeriesDrug(drug, names(targetAttainmentRuns()))
    if (!is.na(attained))
    {
      pta <- targetAttainmentRuns()[[attained]]
      if (is.null(pta) || nrow(pta) < 2) return(NULL)
      entry <- drugs()[[attained]]
      at <- function(column)
        stats::approx(pta$Time, pta[[column]], e$x, rule = 2, ties = mean)$y
      # in the drug's own unit, or outside the United States in the unit its
      # own panel shows (internationalConcentration())
      shown <- if (isTRUE(unitsOutsideUS()))
        internationalConcentration(entry$Concentration.Units, attained, TRUE)
      else list(label = plottedUnitText(entry$Concentration.Units, attained), factor = 1)
      return(paste0(
        "Time: ", hoverTime(e$x), ", ", attained, ": ",
        signif(100 * at("probability"), 3), "% at or above ",
        signif(attr(pta, "target") * shown$factor, 3), " ", shown$label,
        ", middle 90% ", signif(at("p05") * shown$factor, 3), " to ",
        signif(at("p95") * shown$factor, 3)))
    }

    # A TCI rate panel: report the pump rate in force at that moment, and the
    # companion pump's after it.
    if (grepl(" TCI$", drug))
    {
      drug <- sub(" TCI$", "", drug)
      if (is.null(drugs()[[drug]]$tci$rates)) return(NULL)
      pumpAt <- function(entry, name) {
        rates <- entry$tci$rates
        if (is.null(rates)) return(NULL)
        # Before the pump starts it delivers nothing: max(c(), 1) read the
        # first row there, the loading dose (Carbon's third UI audit,
        # 2026-11-15, M6)
        started <- which(rates$Time <= e$x)
        if (length(started) == 0) return(paste0(name, ": not started"))
        j <- started[length(started)]
        if (rates$Bolus[j]) {
          b <- entry$tci$boluses
          k <- which(b$Time == rates$Time[j])[1]
          return(paste0(name, " loading dose: ", signif(b$Amount[k], 3), " ", b$Units[k]))
        }
        paste0(name, " rate: ", signif(rates$Rate[j], 3), " ", rates$Units[j])
      }
      parts <- c(
        pumpAt(drugs()[[drug]], paste(drug, "TCI")),
        unlist(lapply(companionsOf(drug), function(entry) pumpAt(entry, entry$modelLabel)))
      )
      return(paste0("Time: ", hoverTime(e$x), ", ", paste(parts, collapse = ", ")))
    }

    # if the panel's drug was just removed, drugs()[[drug]] will be NULL until
    # the plot re-renders
    if (!drug %in% names(drugs())) return(NULL)
    entry <- drugs()[[drug]]

    # Read at the hovered time itself, interpolated in the drug's full series
    # rather than snapped to the nearest of 100 equispaced points, and as Cp
    # for a drug with no effect site (hoverConcentration()).
    # The blood gases (gasBloodGasEntries()), in their own words
    if (isBloodGasSeries(drug) && identical(normalizationInput(), NORMALIZE_NONE))
      return(paste0("Time: ", hoverTime(e$x), ", ",
                    bloodGasHover(drug, drugs(), e$x, phStat(), unitsOutsideUS())))
    # The oxygen panel's own line, as a monitor names it (oxygenPanelHover())
    if (identical(drug, "oxygen") && !is.null(entry$oxygenLines) &&
        identical(normalizationInput(), NORMALIZE_NONE))
      return(paste0("Time: ", hoverTime(e$x), ", ", oxygenPanelHover(entry, e$x)))
    x <- c(sub("\\s*\\(.*$", "", yaxis),                 # the name as shown
           sub("^.*\\((.*)\\)\\s*$", "\\1", yaxis))      # the units, unbracketed
    normalization <- normalizationInput()
    # The series is in the drug's own unit and the title in the unit shown,
    # which outside the United States may be molar: the number is converted
    # as the panel was (internationalHoverFactor()).  Not under
    # normalization, whose per cent no conversion touches.
    shownFactor <- if (identical(normalization, NORMALIZE_NONE))
      internationalHoverFactor(entry$Concentration.Units, drug, x[2], unitsOutsideUS())
    else 1
    # An inhaled agent's and the MAC panel's two lines are the end-tidal and
    # the vessel-rich group (VRG), not a plasma and an effect site (Richard Epstein,
    # 2026-12-09: "I don't think people will be able to relate to those
    # concentrations"); gasDrugEntries() maps them onto those sites
    # The time until threshold is still added below (Devin on PR 1253).
    # Two significant figures, and four where the panel is a serum osmolality,
    # which two would round to the nearest 10 mOsm/kg
    # (hoverConcentrationDigits())
    digits <- hoverConcentrationDigits(entry, normalization)
    if ((isGasDrug(drug) || identical(drug, "MAC")) && identical(normalization, NORMALIZE_NONE)) {
      returnText <- paste0("Time: ", hoverTime(e$x), ", ",
                           gasAgentHover(entry$results, e$x, x[1], if (identical(drug, "MAC")) "" else x[2],
                                         gasEffectSiteShown(drugs())))
    } else {
      conc <- hoverConcentration(entry$results, e$x, normalization)
      returnText <- paste0("Time: ", hoverTime(e$x), ", ", x[1], " ", conc$label, ": ",
                           signif(conc$value * shownFactor, digits), " ", x[2])
    }
    # The same reading from each companion model drawn in this panel, in the
    # panel's units
    for (companion in companionsOf(drug))
    {
      concC <- hoverConcentration(companion$results, e$x, normalization)
      returnText <- paste0(returnText, ", ", companion$modelLabel, " ", concC$label, ": ",
                           signif(concC$value * shownFactor, digits), " ", x[2])
    }
    # Not under normalization, which hides the line (simulationPlot()).
    if (plotRecovery() && identical(normalization, NORMALIZE_NONE))
    {
      # Missing means a dose has been given that has not begun to be absorbed,
      # and is said in words.  A time is written in the unit of this panel's
      # recovery labels, and as "more than ..." where the engine's search
      # stopped at its horizon (formatRecovery()).
      returnText <- paste0(
        returnText, ", Time until threshold: ",
        formatRecovery(
          hoverRecovery(entry, e$x),
          maxRecovery = entry$max$Recovery,
          horizon = recoveryHorizonFor(entry, plotMaximum())
        )
      )
    }
    # The opioid's own % MEAC, the value the overlay draws (R/meacOverlay.R)
    if (plotMEACOverlay())
    {
      pct <- meacPercentAt(entry, e$x)
      if (!is.null(pct))
        returnText <- paste0(returnText, ", ", signif(pct, 3), "% MEAC")
    }
    return(returnText)
  }

  # Click and Double Click Control ##########################################################
  # get date and time from image

  # Response to single click
  observeEvent(
    input$plot_click,
    {
      profileCode({
        outputComments("in click()")
        x <- imgDrugTime(input$plot_click) |> profileCode("imgDrugTime() in input$plot_click")
        outputComments("in click(), returning from imgDrugTime()")
        if (!isPlotTarget(x)) return()
        DrugTimeUnits(x)

        # The MAC panel is a derived series, not a drug: no dose to add.  Nor
        # are the blood gases (gasBloodGasEntries()).
        if (isDerivedGasSeries(x$drug)) return()

        if (x$drug %in% c(PLOT_ID_MEAC, PLOT_ID_INTERACTION)) {
          showRemoveAddedPlotModal(x$drug)
        } else if (x$drug == PLOT_ID_EVENTS) {
          showAddEventModal(x$time)
        } else {
          showAddDrugModal(x$drug, x$time)
        }
      }, name = "input$plot_click observer")
    })

  # Response to double click
  observeEvent(
    input$plot_dblclick,
    {
      profileCode({
        outputComments("in double click routine")
        x <- imgDrugTime(input$plot_dblclick)
        if (!isPlotTarget(x)) return()
        DrugTimeUnits(x)

        if (x$drug %in% c(PLOT_ID_MEAC, PLOT_ID_INTERACTION) || isDerivedGasSeries(x$drug))
        {
          return()
        } else if (x$drug == PLOT_ID_EVENTS)
        {
          showEditEventsModal()
        } else if (!x$drug %in% doseTable()$Drug) {
          # A panel with no rows of its own to edit: oxygen, drawn whenever
          # any gas is given, with only air in the table.  Its edit dialog
          # had no grid, and Apply ended the session (adversarial UI review,
          # 2026-11, finding 6).  Offered as a single click is, to add one.
          showAddDrugModal(x$drug, x$time)
        } else {
          showEditDrugModal(x$drug)
        }
      }, name = "input$plot_dblclick observer")
    })

  # Get the time, drug, and units from the image mouse event
  imgDrugTime <- function(e)
  {
    outputComments("in imgDrugTime()")
    e <- plotEvent(e)
    if (is.null(e)) return(NULL)
    results <- plotResultsOrNull()
    if (is.null(results)) return(NULL)
    allResults <- results$all
    plotResults <- results$plot
    plottedDrugs <- unique(allResults$Drug)
    plottedAll   <- unique(as.character(plotResults$Drug))
    outputComments("plottedDrugs", plottedDrugs)
    outputComments("plottedAll", plottedAll)

    # The time clicked, in MINUTES (the plot's x data are minutes whatever
    # the time unit; the dialogs format it).  Read from the click itself
    # rather than snapped to the 100-point display grid, which is 3.7 days
    # coarse on a 52-week plot.  Kept on the plot, and rounded: to 0.1 minute
    # in minutes, as always, otherwise to a quarter of the unit.
    unit <- doseTableFormat()[["unit"]]
    time <- min(max(as.numeric(e$x), plotMinimum()), plotMaximum())
    time <- if (unit == "minutes") {
      round(time, 1)
    } else {
      round(time / TIME_UNITS[[unit]] * 4) / 4 * TIME_UNITS[[unit]]
    }

    # Get Drug
    yaxis <- gsub("\n", " ", e$panelvar1)
    if (yaxis == PLOT_NAME_MEAC) {
      drug <- PLOT_ID_MEAC
    } else if (yaxis == PLOT_NAME_INTERACTION) {
      drug <- PLOT_ID_INTERACTION
    } else if (yaxis == PLOT_NAME_EVENTS) {
      drug <- PLOT_ID_EVENTS
    } else {
      # Looked up through the panel title rather than its first word, since a
      # title may contain a space ("MAC equivalents").
      drug <- as.character(plotResults$Drug[as.character(plotResults$Wrap) == e$panelvar1])[1]
      if (is.na(drug)) drug <- unlist(strsplit(yaxis, " "))[1]
      # A click on a drug's TCI rate panel is a click on that drug, and a
      # click on a companion's line (R/alternativeModels.R) on its parent.
      drug <- sub(" TCI$", "", drug)
      # And a click on a flowmeter's panel on its gas (gasFlowEntries())
      drug <- gasFlowSeriesGas(drug)
      # And a click on one of its compartment panels (R/compartments.R)
      compartment <- compartmentSeries(drug)
      if (!is.na(compartment$drug)) drug <- compartment$drug
      # And on its tolerance or tachyphylaxis panel (R/pdAdaptation.R)
      adapted <- pdAdaptationSeriesDrug(drug, drugDefaults())
      if (!is.na(adapted)) drug <- adapted
      # And on its % effect panel (R/pdEffect.R)
      effected <- pdEffectSeriesDrug(drug)
      if (!is.na(effected)) drug <- effected
      # And on its target attainment panel (R/targetAttainment.R), which is
      # where a clinician reading a redose prompt reaches for the dose dialog
      attained <- targetAttainmentSeriesDrug(drug, names(targetAttainmentRuns()))
      if (!is.na(attained)) drug <- attained
      # And on its osmolar gap panel (R/osmolarGap.R)
      gapOf <- osmolarGapSeriesDrug(drug)
      if (!is.na(gapOf)) drug <- gapOf
      drug <- alternativeModelParent(drug)
      # And a click on a metabolite that is only ever formed (no dose units)
      # on the drug that forms it
      drug <- formedMetaboliteParent(drug, drugs(), drugDefaults())
      # And a click on a component of a combination product (artemether,
      # lumefantrine, or dihydroartemisinin through artemether) on the
      # product the dose table holds (R/combination-products.R)
      drug <- combinationProductOf(drug, doseTable())
    }
    outputComments("drug from panelvar1", drug)

    # Get Units
    if (drug %in% c(PLOT_ID_EVENTS, PLOT_ID_MEAC, PLOT_ID_INTERACTION))
    {
      units <- c("","")
    } else {
      i <- match(drug, drugDefaults()$Drug)
      units <- c(drugDefaults()$Bolus.Units[i], drugDefaults()$Infusion.Units[i])
    }
    outputComments("Exiting imgDrugTime()")
    return(
      list(
        drug = drug,
        time = time,
        units = units
      )
    )
  }

  showRemoveAddedPlotModal <- function(plot) {
    showModal(
      modalDialog(
        title = paste("Remove", plot, "plot?"),
        paste("Do you want to remove the", plot, "plot?"),
        br(), br(),
        actionButton(paste0("confirmRemove", plot), "Remove", class = "btn-primary"),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        footer = NULL,
        easyClose = TRUE,
        size = "s"
      )
    )
  }

  observeEvent(input$confirmRemoveMEAC, {
    removeModal()
    updateCheckboxGroupInput(session, "addedPlots",
      selected = setdiff(input$addedPlots, PLOT_ID_MEAC)
    )
  })

  observeEvent(input$confirmRemoveInteraction, {
    removeModal()
    updateCheckboxGroupInput(session, "addedPlots",
      selected = setdiff(input$addedPlots, PLOT_ID_INTERACTION)
    )
  })

  #################################### Single Click Response ##################################


  # The label of a dose field: "Dose or Target" for a drug that offers TCI
  # target units (tciUnits), since the number is then a concentration when a
  # target unit is chosen; "Dose" otherwise.
  doseFieldLabel <- function(drug) {
    units <- unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])
    if (any(isTciUnit(units))) "Dose or Target" else "Dose"
  }

  # `time` is in minutes (imgDrugTime()); the dialog shows it, and the dose
  # table stores what is typed, in the dose table's format.  `drug` is ""
  # for the Add new drug button: the drug box then opens empty, so typing
  # the first letters of a name finds it (a preselected drug would have to
  # be deleted first).
  showAddDrugModal <- function(drug, time) {
    skipTarget(list(drug = drug, time = time))
    thisDrug     <- which(drug == drugDefaults()$Drug)
    initialUnits <- unlist(drugDefaults()$Units[thisDrug])
    selectedUnit <- drugDefaults()$Default.Units[thisDrug]
    format <- doseTableFormat()

    showModal(
      modalDialog(
        `data-submit-btn` = "addDoseBtn",
        title = "Add a dose",
        selectizeInput(
          inputId = "addDoseDrug",
          label = "Drug",
          # The visible drugs, honouring the illicit-drug opt-in; the clicked
          # drug is always included (it is already in the table).  "" first,
          # so that an empty box can be selected.
          choices = c("", union(drug[nzchar(drug)], drugChoices())),
          selected = drug,
          options = list(placeholder = "Type a drug name")
        ),
        textInput(
          inputId = "addDoseTime",
          label = timeEntryLabel(format),
          value = minutesToEntryTime(time, format, procedureStart())
        ),
        textInput(
          inputId = "addDoseAmount",
          label = doseFieldLabel(drug),
          placeholder = "Enter dose"
        ) |> modalFocus(),
        selectInput(
          inputId = "addDoseUnits",
          label = "Units",
          choices = initialUnits,
          selected = selectedUnit
        ),
        actionButton("addDoseBtn", "Add", class = "btn-primary"),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        uiOutput("skipNextDoseUI"),
        uiOutput("stopAdministrationUI"),
        footer = NULL,
        easyClose = TRUE,
        size = "s"
      )
    )
  }

  # The Add new drug button under the plot: the same dialog as a click on
  # the plot, with the drug box empty (Steven L. Shafer, 2026-10-28: a
  # suggested drug defeated typing a name), at the start of the plot.
  observeEvent(input$addNewDrug, {
    profileCode({
      showAddDrugModal("", 0)
    }, name = "input$addNewDrug observer")
  })

  observeEvent(input$addDoseDrug, {
    # One drug of the library: the selector sends no other, but a forged
    # vector reached skipTarget() and ended the session at Skip next dose or
    # Stop (Carbon's second UI audit, 2026-11-15, F4)
    drug <- asScalarString(input$addDoseDrug)
    req(drug %in% drugDefaults()$Drug)
    target <- isolate(skipTarget())
    if (!is.null(target)) skipTarget(list(drug = drug, time = target$time))
    thisDrug     <- which(drug == drugDefaults()$Drug)
    units        <- unlist(drugDefaults()$Units[thisDrug])
    selectedUnit <- drugDefaults()$Default.Units[thisDrug]
    updateSelectInput(session, "addDoseUnits", choices = units, selected = selectedUnit)
    updateTextInput(session, "addDoseAmount", label = doseFieldLabel(drug))
  })

  # validateTime() for a dose time, but "" also for a time that names no time
  # in the dose table's format: a clock time such as 25:00 (lubridate reads
  # 24:30 as 00:30), or any clock time while the procedure start cannot be
  # read.  doseTableClean() would drop such a row without a word, so the dose
  # dialogs refuse it, as the add-event dialog does.
  validateDoseTime <- function(x) {
    out <- validateEntry(x, validateTime)
    if (!nzchar(out)) return(out)
    format <- doseTableFormat()
    minutes <- displayTimeToMinutes(out, referenceFor(format), format[["unit"]])
    if (is.na(minutes)) "" else out
  }

  observeEvent(input$addDoseBtn, {
    profileCode({
      addDoseTime <- validateDoseTime(input$addDoseTime)
      addDoseAmount <- validateEntry(input$addDoseAmount, validateDose)
      # A time or dose that could not be read ("", see R/validate-input.R and
      # validateDoseTime()) leaves the dialog open to be corrected, as the
      # add-event dialog does, rather than adding a row the simulation would
      # ignore.
      if (!nzchar(addDoseTime)) {
        showNotification(paste0("That time could not be read: enter it as ",
                                timeEntryUnitText(doseTableFormat()), "."), type = "error")
        return()
      }
      if (!nzchar(addDoseAmount)) {
        showNotification(paste("That dose could not be read: enter it as a number from 0 to",
                               "1,000,000,000, such as 2.5."), type = "error")
        return()
      }
      drug <- asScalarString(input$addDoseDrug)
      if (!drug %in% drugDefaults()$Drug) {
        showNotification("Choose a drug.", type = "error")
        return()
      }
      # The units list follows the drug a moment later (the addDoseDrug
      # observer); Enter pressed in between sends no units, or the last
      # drug's, and dt$Units[idx] <- NULL stopped this observer and the
      # session (keyboard review of 2026-11-02, reproduced in testServer()).
      drugUnits <- unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])
      if (length(input$addDoseUnits) != 1 || !input$addDoseUnits %in% drugUnits) {
        showNotification("Choose the units.", type = "error")
        return()
      }
      dt <- doseTable()
      # The dose goes into the first blank row; a table with none (a
      # restored bookmark, or its blank row deleted) gets one, as
      # stopAdministration() does, or the dose would be silently dropped.
      blank <- which(as.character(dt$Drug) == "")
      if (length(blank) == 0) {
        dt <- rbind(dt, doseTableNewRow)
        blank <- nrow(dt)
      }
      idx <- blank[1]
      dt$Drug[idx]  <- drug
      dt$Time[idx]  <- addDoseTime
      dt$Dose[idx]  <- addDoseAmount
      dt$Units[idx] <- input$addDoseUnits
      if (dt$Drug[nrow(dt)] != "" ) {
        dt <- rbind(dt, doseTableNewRow)
      }

      # With the table full the dialog stays open, and nothing is written
      if (commitDoseTable(dt)) removeModal()
    }, name = "input$addDoseBtn observer")
  })

  # "Skip next dose" (R/scheduled.R, skipNextScheduledDose()): offered in both
  # dose dialogs while the clicked drug has a scheduled dose, on any route, at
  # or after
  # the time clicked.  skipTarget() is the drug and time the dialog is about;
  # the Add a dose dialog's drug selector moves it to another drug.
  skipTarget <- reactiveVal(NULL)

  skipNextDose <- function(target = skipTarget()) {
    if (is.null(target) || !nzchar(asScalarString(target$drug))) return(NULL)
    format <- doseTableFormat()
    skipNextScheduledDose(
      doseTable(), target$drug, target$time, plotMaximum(), format,
      referenceFor(format)
    )
  }

  output$skipNextDoseUI <- renderUI({
    skip <- tryCatch(skipNextDose(), error = function(e) NULL)
    if (is.null(skip)) return(NULL)
    format <- doseTableFormat()
    tags$div(
      class = "mt-3",
      actionButton(
        "skipNextDoseBtn",
        paste0("Skip next dose (", minutesToEntryTime(skip$time, format, referenceFor(format)), ")"),
        class = "btn-outline-secondary w-100"
      ),
      tags$p(
        class = "small text-muted mt-1 mb-0",
        "A missed or vomited dose: the schedule then carries on as before."
      )
    )
  })

  observeEvent(input$skipNextDoseBtn, {
    profileCode({
      target <- skipTarget()
      skip <- skipNextDose(target)
      if (is.null(skip)) {
        removeModal()
        return()
      }
      dt <- skip$table
      if (dt$Drug[nrow(dt)] != "") dt <- rbind(dt, doseTableNewRow)
      # The skip writes two rows; with no room the dialog stays open
      if (!commitDoseTable(dt)) return()
      removeModal()
      format <- doseTableFormat()
      at <- function(m) minutesToEntryTime(m, format, referenceFor(format))
      showNotification(paste0(
        "Skipped the ", target$drug, " dose at ", at(skip$time), ". ",
        if (is.na(skip$resumes)) "The next dose in the table follows at its own time." else
          paste0("The schedule (", skip$dose, " ", skip$units, ") resumes at ", at(skip$resumes), ".")
      ), type = "message")
    }, name = "input$skipNextDoseBtn observer")
  })

  # "Stop" (R/stop-administration.R): offered in both dose dialogs while the
  # clicked drug has an infusion, a TCI target, a repeating dose or an inhaled
  # agent's setting running at the time clicked.  It writes the 0 row the
  # dose table's own rules read as a stop, at that time.
  stopTarget <- function(target = skipTarget()) {
    if (is.null(target) || !nzchar(asScalarString(target$drug))) return(NULL)
    format <- doseTableFormat()
    stopAdministration(doseTable(), target$drug, target$time, plotMaximum(), format,
                       referenceFor(format))
  }

  output$stopAdministrationUI <- renderUI({
    ended <- tryCatch(stopTarget(), error = function(e) NULL)
    if (is.null(ended)) return(NULL)
    format <- doseTableFormat()
    target <- skipTarget()
    tags$div(
      class = "mt-3",
      actionButton(
        "stopAdministrationBtn",
        paste0("Stop ", target$drug, " at ", minutesToEntryTime(target$time, format, referenceFor(format))),
        icon = icon("stop"),
        class = "btn-outline-danger w-100"
      ),
      tags$p(
        class = "small text-muted mt-1 mb-0",
        paste0("Ends ", stoppedText(ended$stopped$label), ", by adding a dose of 0 to the dose table.")
      )
    )
  })

  observeEvent(input$stopAdministrationBtn, {
    profileCode({
      target <- skipTarget()
      ended <- stopTarget(target)
      if (is.null(ended)) {
        removeModal()
        return()
      }
      # With no room for the stop's rows the dialog stays open
      if (!commitDoseTable(ended$table)) return()
      removeModal()
      format <- doseTableFormat()
      showNotification(paste0(
        "Stopped ", stoppedText(ended$stopped$label), " of ", target$drug, " at ",
        minutesToEntryTime(target$time, format, referenceFor(format)), "."
      ), type = "message")
    }, name = "input$stopAdministrationBtn observer")
  })

  # The Visualizer (R/viewerRun.R, inst/www/viewer-launch.js,
  # inst/www/stanpumpR-viewer.html; source tools/viewer): the Edit doses
  # dialog's button opens the popup at once in the browser (a window opened
  # later, when the server answers, would be stopped by popup blockers) and
  # closes the dialog, so the app is free while the visualizer plays. The run
  # is the plot's own: the drug's concentrations from drugs(), from the
  # plot's Min time to its Max time, re-solved with the plot's PK only where
  # its points are too far apart to animate (viewerPlotEntry()). A snapshot
  # of the committed dose table at the click.
  viewerAvailable <- function(drug) {
    drug <- viewerDrawnDrug(drug)
    isTRUE(tryCatch(is.null(viewerProblem(isolate(drugs())[[drug]])), error = function(e) FALSE))
  }

  # The drugs the Visualizer can draw: every plotted drug's panel but a
  # companion model's, for which viewerProblem() is NULL -- the inhaled
  # anesthetics among them (2026-11-09), but not oxygen or the summed MAC.
  viewerDrugs <- function(plotted) {
    keep <- vapply(names(plotted), function(d) {
      e <- plotted[[d]]
      is.null(e$companionOf) &&
        isTRUE(tryCatch(is.null(viewerProblem(e)), error = function(err) FALSE))
    }, logical(1))
    names(plotted)[keep]
  }

  # Build one drug's run and send it to the pop-up the browser has opened.
  # token: the click's, echoed so the browser can drop an earlier click's answer.
  launchViewer <- function(drug, token) {
      # Told in the app and in the viewer's window, which would otherwise
      # wait for a run that is not coming.
      fail <- function(message) {
        showNotification(paste("Visualizer:", message), type = "error")
        session$sendCustomMessage("stanpumpR-viewer-error", list(token = token, message = message))
      }
      blocked <- simulationBlocked()
      if (!is.null(blocked)) return(fail(blocked))
      hypoxia <- hypoxiaNothingShown()
      if (!is.null(hypoxia)) return(fail(hypoxia))
      # The Visualizer draws the plot, which is the applied dose table: with
      # edits in the dose grid not yet applied it opens without them, and
      # says so here, without stopping it (Gemini's round-6 UI audit, V-07)
      if (!identicalTable(doseTableDraft(), doseTable()))
        showNotification(VIEWER_UNAPPLIED_MESSAGE, type = "warning", duration = 10)
      run <- tryCatch({
        plotted <- drugs()
        defaults <- drugDefaults()
        category <- defaults$Category[match(drug, defaults$Drug)]
        if (isGasDrug(drug)) {
          # An inhaled anesthetic: the gas engine's own states for the plot.
          viewerGasRun(plotted[[drug]], plotMinimum(), simulationMaximum(), category = category,
                       physiology = physiology(), international = unitsOutsideUS())
        } else {
          plotted <- plotted[!isGasDrug(names(plotted))]
          entry <- viewerPlotEntry(drug, plotted[[drug]], doseTableIV(), eventTableClean(), plotted,
                                   plotMinimum(), simulationMaximum(), antiseizureInteractions())
          viewerRun(entry, plotMinimum(), simulationMaximum(), category = category,
                    physiology = physiology(), physiologyEvents = physiologyEvents(),
                    international = unitsOutsideUS())
        }
      }, error = function(e) {
        fail(if (inherits(e, "shiny.silent.error")) "the plot is not ready yet; try again." else conditionMessage(e))
        NULL
      })
      if (!is.null(run)) session$sendCustomMessage("stanpumpR-viewer-run", list(token = token, run = run))
  }

  observeEvent(input$openViewer, {
    profileCode({
      # The dialog is the dose table's drug; the Visualizer draws what is
      # plotted, a one-component product's component (Devin's review of PR
      # #1041: Zosyn's dialog lost the button piperacillin's panel had)
      drug <- viewerDrawnDrug(skipTarget()$drug)
      token <- as.character(input$openViewer)
      removeModal()
      launchViewer(drug, token)
    }, name = "input$openViewer observer")
  })

  # The plot's own Visualizer button (beside Add new drug; Devin's stress
  # test, 2026-11-08, on Shafer's decision): one drawable drug opens it at
  # once, several drop up a list. The browser sends the drug with the token,
  # which is untrusted like every input, so it must be one name of a drug the
  # Visualizer can draw now.
  output$viewerButtonUI <- renderUI({
    drawable <- tryCatch(viewerDrugs(drugs()), error = function(e) character(0))
    viewerPlotButton(drawable)
  })
  observeEvent(input$openViewerDrug, {
    profileCode({
      v <- input$openViewerDrug
      if (!is.list(v)) return()
      token <- doseGridCell(v$token)
      drug <- doseGridCell(v$drug)
      if (!nzchar(token)) return()
      if (!drug %in% tryCatch(viewerDrugs(drugs()), error = function(e) character(0))) {
        message <- "that drug cannot be drawn now."
        showNotification(paste("Visualizer:", message), type = "error")
        session$sendCustomMessage("stanpumpR-viewer-error", list(token = token, message = message))
        return()
      }
      launchViewer(drug, token)
    }, name = "input$openViewerDrug observer")
  })

  # The browser blocked the visualizer's window (inst/www/viewer-launch.js).
  observeEvent(input$viewerBlocked, {
    showNotification("Visualizer: the browser blocked the window. Allow pop-ups for this site and click again.",
                     type = "warning", duration = 10)
  })

  showEditDrugModal <- function(drug) {
    skipTarget(list(drug = drug, time = DrugTimeUnits()$time))
    showModal(
      modalDialog(
        title = paste("Edit", drug, "doses"),
        # The column must stay headed "Time" (the grid's hooks find it by
        # name), so the unit is said above it
        tags$p(class = "small text-muted mb-1", timeEntryLabel(doseTableFormat())),
        isolate(editDosesDialogGrid(drug)),
        actionButton("editDosesOK", "Apply", class = "btn-primary"),
        actionButton("deleteAllDosesBtn", "Delete All Doses", class = "btn-outline-danger"),
        # The Visualizer (R/viewerRun.R): only for a drug it can draw.
        # Not an actionButton: inst/www/viewer-launch.js opens the pop-up and
        # only then reports input$openViewer, so a blocked pop-up leaves this
        # dialog open and asks nothing of the server.
        if (viewerAvailable(drug)) tags$button(
          id = "openViewer", type = "button", class = "btn btn-default btn-outline-primary",
          icon("cube"), "Visualizer"
        ),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        uiOutput("skipNextDoseUI"),
        uiOutput("stopAdministrationUI"),
        footer = NULL,
        easyClose = TRUE,
        # "m", not "s": the grid's Units column needs the room for a unit
        # with a frequency ("mg PO liquid qid")
        size = "m"
      )
    )
  }

  observeEvent(input$deleteAllDosesBtn, {
    drug <- clickedDrug()
    if (is.null(drug)) {
      removeModal()
      return()
    }
    # Nothing is deleted while the dose grid holds unapplied edits: the write
    # would reset the draft and lose them with their undo history.  Said
    # here, before the confirmation, and the Edit doses dialog stays open
    # (Gemini's round-6 UI audit, U-01).
    if (!identicalTable(doseTableDraft(), doseTable())) {
      showNotification(DOSE_TABLE_UNAPPLIED_MESSAGE, type = "warning", duration = 10)
      return()
    }
    removeModal()
    if (drugHasNonZeroDoses(doseTable(), drug)) {
      showModal(
        modalDialog(
          title = paste("Delete", drug, "doses?"),
          "Are you sure you want to delete all doses for",
          tags$strong(drug, .noWS = "after"), "?",
          br(), br(),
          actionButton("confirmDeleteAllDoses", "Yes", class = "btn-primary"),
          tags$button(
            type = "button",
            class = "btn float-right",
            `data-bs-dismiss` = "modal",
            "Cancel"
          ),
          footer = NULL,
          easyClose = TRUE,
          size = "m"
        )
      )
    } else {
      deleteDrugDoses(drug)
    }
  })

  observeEvent(input$confirmDeleteAllDoses, {
    drug <- clickedDrug()
    # The confirmation stays open when the write is refused (the grid was
    # edited while it was up), so the refusal is seen beside what it refused
    if (is.null(drug) || deleteDrugDoses(drug)) removeModal()
  })

  # The Edit doses dialog's grid, drawn into the dialog as it opens (as Edit
  # events' is), or NULL for a drug with no rows.  It was a renderUI output
  # shared by every drug's dialog, and the browser showed the output's last
  # value, the previous drug's rows, under the new drug's title until the
  # server's new one arrived (ChatGPT's fifth review, N01; Apply was already
  # safe, the grid's tag naming the drug it was drawn for).
  editDosesDialogGrid <- function(drug) {
    dt <- doseTable()
    rows <- dt[dt$Drug %in% drug, ]
    if (!length(drug) || !nzchar(drug) || nrow(rows) == 0) return(NULL)
    possibleUnits <- unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])
    rows$Delete <- FALSE
    # The drug the grid was drawn for is its tag, returned with every edit,
    # so that Apply cannot write one drug's rows as another's from a grid
    # left over from an earlier dialog (editDosesOK)
    tableGridInput("editPriorDosesTable", editDosesGridColumns(possibleUnits, doseFieldLabel(drug)),
                   rows[, c("Delete", "Time", "Dose", "Units")], tag = drug, height = 260,
                   label = paste(drug, "doses"))
  }

  observeEvent(
    input$editDosesOK,
    {
      profileCode({
        drug <- clickedDrug()
        if (is.null(drug)) return()
        # Only a grid drawn for this drug: none is drawn for a drug with no
        # rows, and the input then still holds the last dialog's grid, which
        # Apply wrote as this drug's doses or, with none, stopped on NULL
        # and ended the session (adversarial UI review, 2026-11, finding 6).
        req(input$editPriorDosesTable)
        if (!identical(tableGridTag(input$editPriorDosesTable), drug)) return()
        TT <- tableGridRead(input$editPriorDosesTable, editDosesGridColumns(character(0)))
        req(TT)
        # No grid sends more rows than it holds, and the drug's rows and
        # everyone else's must fit the dose table together: stored past
        # MAX_DOSE_ROWS the table could not be used and the plot was lost,
        # with the dialog already closed (ChatGPT's fourth review, F02).
        others <- doseTable()
        others <- sum(nzchar(as.character(others$Drug)) & !others$Drug %in% drug, na.rm = TRUE)
        if (tableGridTruncated(TT) || sum(!TT$Delete) + others > MAX_DOSE_ROWS - 1L) {
          showNotification(sprintf("The dose table holds at most %d doses.", MAX_DOSE_ROWS - 1L),
                           type = "error")
          return()
        }
        # Every dose kept needs a time and a dose that can be read.  A blank
        # counts as unreadable here: the grid clears an entry it cannot read
        # (inst/www/grid-funs.js), and validateTime() and validateDose() below
        # would make the blank 0.  So does a time that names no time in the
        # table's format (validateDoseTime()).  The dialog stays open to be
        # corrected.
        kept <- TT[!TT$Delete, , drop = FALSE]
        unreadable <- function(x, validate) {
          vapply(x, function(v) isBlankEntry(v) || !nzchar(validate(v)), logical(1))
        }
        if (any(unreadable(kept$Time, validateDoseTime)) || any(unreadable(kept$Dose, validateDose))) {
          showNotification(paste0("Every dose needs a time, entered as ",
                                  timeEntryUnitText(doseTableFormat()),
                                  ", and a dose, entered as a number from 0 to 1,000,000,000."),
                           type = "error")
          return()
        }
        # And a unit the drug offers.  The dropdown takes Delete, which left
        # the unit blank: the simulation then ignored the drug without a
        # word, and Suggest Dosing for it ended the session (finding 4).
        drugUnits <- unlist(drugDefaults()$Units[drugDefaults()$Drug == drug])
        if (!all(kept$Units %in% drugUnits)) {
          showNotification(paste0("Every dose needs a unit: ",
                                  paste(drugUnits, collapse = ", "), "."), type = "error")
          return()
        }
        outputComments("In ObserveEvent for editDosesOK")
        TT$Drug <- drug
        outputComments("TT:")
        outputComments(TT)
        outputComments("doseTable:")
        outputComments(doseTable())
        dt <- blankMissingCells(doseTable())
        dt <- rbind(
          TT[!TT$Delete,c("Drug","Time","Dose","Units")],
          dt[!dt$Drug %in% drug, ]
        )

        for (i in seq_len(nrow(dt)))
        {
          if (nzchar(dt$Drug[i]))
          {
            dt$Time[i] <- validateTime(dt$Time[i])
            dt$Dose[i] <- validateDose(dt$Dose[i]) # should work for target too
          }
        }

        # Sort by time, by drug, but put blanks at the bottom.  By the time
        # each string stands for, in the dose table's format: sorted as text,
        # "10" came before "9", and "1.5" days before "10" hours.
        outputComments(toString(unique(dt$Time)))
        format <- doseTableFormat()
        minutes <- displayTimeToMinutes(dt$Time, referenceFor(format), format[["unit"]])
        dt <- dt[order(is.na(minutes), minutes, dt$Drug), ]
        # The blank rows sort last; past MAX_DOSE_ROWS there is no room for them
        dt <- dt[seq_len(min(nrow(dt), MAX_DOSE_ROWS)), , drop = FALSE]

        outputComments("doseTable after update:")
        outputComments(dt)
        # The check above counts the doses; this counts the rows the gas
        # rules add as well.  The dialog closes only when the table was
        # written: closed first, a refusal (unapplied edits in the dose grid,
        # a full table) lost what was typed in it (Gemini's round-6 UI audit,
        # U-01).
        if (commitDoseTable(dt)) removeModal()
      }, name = "input$editDosesOK observer")
    })

  # `time` is in minutes (imgDrugTime()), shown in the dose table's format;
  # events are stored in minutes.
  showAddEventModal <- function(time) {
    format <- doseTableFormat()
    showModal(
      modalDialog(
        `data-submit-btn` = "addEventBtn",
        title = paste("Enter a new event"),
        textInput(
          inputId = "clickTimeEvent",
          label = timeEntryLabel(format),
          value = minutesToEntryTime(time, format, procedureStart())
        ) |> modalFocus(),
        selectInput(
          inputId = "clickEvent",
          label = "Event",
          # A Physiology event records the panel's settings, so it is made
          # there (Apply, R/physiologyApply.R), not here
          choices = setdiff(eventDefaults()$Event, PHYSIOLOGY_EVENT_NAME)
        ),
        actionButton("addEventBtn", "Add", class = "btn-primary"),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        footer = NULL,
        easyClose = TRUE,
        size = "s"
      )
    )
  }

  observeEvent(
    input$addEventBtn,
    {
      profileCode({
        # Read as the dose table's times are.  A time that cannot be read (a
        # clock time of 24:00 or more, or with no readable procedure start)
        # leaves the dialog open: stored as NA it would stop every plot.
        format <- doseTableFormat()
        clickTime <- displayTimeToMinutes(validateEntry(input$clickTimeEvent, validateTime),
                                          referenceFor(format), format[["unit"]])
        if (is.na(clickTime)) {
          showNotification(paste0("That time could not be read: enter it as ",
                                  timeEntryUnitText(format), "."), type = "error")
          return()
        }

        # One event from the list, and room for it.  An empty or vector value
        # stopped data.frame() below and ended the session, and an event not
        # in the list, or a 101st, made the plot an error, taking with it the
        # Events panel, the only way back to the dialog that deletes events
        # (Carbon's UI audit, 2026-11-14, F3 and F6C).  The dialog stays open.
        clickEvent <- input$clickEvent
        if (!is.character(clickEvent) || length(clickEvent) != 1 ||
            !isTRUE(clickEvent %in% eventDefaults()$Event) ||
            identical(clickEvent, PHYSIOLOGY_EVENT_NAME)) {
          showNotification("Choose an event from the list.", type = "error")
          return()
        }
        ET <- eventTable()
        if (nrow(ET) >= MAX_EVENT_ROWS) {
          showNotification(sprintf("The event table holds at most %d events.", MAX_EVENT_ROWS),
                           type = "error")
          return()
        }
        ET <- eventTableRows(c(ET$Time, clickTime), c(as.character(ET$Event), clickEvent),
                             c(eventTableSettings(ET), ""))
        ET <- ET[order(ET$Time,ET$Event),]
        eventTable(ET)
        removeModal()
      }, name = "input$addEventBtn observer")
    })

  # The times as the edit-events dialog showed them, and the minutes behind
  # them (editedTimesToMinutes()).  A plain variable: set when the dialog opens.
  editEventsShown <- NULL

  showEditEventsModal <- function()
  {
    tempTable <- eventTable()
    hasEvents <- nrow(tempTable) > 0
    format <- doseTableFormat()

    if (hasEvents) {
      tempTable <- eventTableRows(tempTable$Time, tempTable$Event, eventTableSettings(tempTable))
      # Shown as text in the dose table's format (events are stored in
      # minutes).  A numeric column would also be rounded to four digits on
      # its way back from the browser.
      minutes <- tempTable$Time
      if (!is.numeric(minutes)) minutes <- as.numeric(as.character(minutes))
      tempTable$Time <- minutesToEntryTime(minutes, format, procedureStart())
      editEventsShown <<- list(text = tempTable$Time, minutes = minutes)
      tempTable$Delete <- FALSE
      eventsGrid <- tableGridInput("editEventsTableHTML", editEventsGridColumns(eventDefaults()$Event),
                                   tempTable[, c("Delete", "Time", "Event", "Settings")],
                                   maxRows = MAX_EVENT_ROWS, height = 260, label = "Events")
    }

    showModal(
      modalDialog(
        title = "Edit Events",
        if (hasEvents)
          tagList(
            tags$p(class = "small text-muted mb-1", timeEntryLabel(format)),
            eventsGrid
          )
        else
          tags$p("There are no events yet."),
        if (hasEvents) actionButton("editEventsOK", "Apply", class = "btn-primary"),
        if (hasEvents) actionButton("deleteAllEventsBtn", "Delete All Events", class = "btn-outline-danger"),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        footer = NULL,
        easyClose = TRUE,
        size = "m"
      )
    )
  }

  observeEvent(input$deleteAllEventsBtn, {
    removeModal()
    if (nrow(eventTable()) > 0) {
      showModal(
        modalDialog(
          title = "Delete all events?",
          "Are you sure you want to delete all events?",
          br(), br(),
          actionButton("confirmDeleteAllEvents", "Yes", class = "btn-primary"),
          tags$button(
            type = "button",
            class = "btn float-right",
            `data-bs-dismiss` = "modal",
            "Cancel"
          ),
          footer = NULL,
          easyClose = TRUE,
          size = "m"
        )
      )
    } else {
      eventTable(eventTableInit)
      eventsDeleted(eventTableInit)
    }
  })

  observeEvent(input$confirmDeleteAllEvents, {
    removeModal()
    eventTable(eventTableInit)
    eventsDeleted(eventTableInit)
  })

  observeEvent(
    input$editEventsOK,
    {
      profileCode({
        req(input$editEventsTableHTML)
        ET <- tableGridRead(input$editEventsTableHTML, editEventsGridColumns(character(0)),
                            maxRows = MAX_EVENT_ROWS)
        req(ET)
        # The grid holds MAX_EVENT_ROWS events at most: a table cut to fit was
        # never one the grid sent, and stored whole it replaced the plot with
        # the row-limit error after the dialog had closed (fourth review, F04).
        if (tableGridTruncated(ET)) {
          showNotification(sprintf("The event table holds at most %d events.", MAX_EVENT_ROWS),
                           type = "error")
          return()
        }
        format <- doseTableFormat()
        shown <- editEventsShown
        minutes <- editedTimesToMinutes(ET$Time, shown$text, shown$minutes,
                                        format, referenceFor(format))
        keep <- !tickedRows(ET$Delete)
        if (any(is.na(minutes[keep]))) {
          # The dialog stays open to be corrected
          showNotification(paste0("Every event needs a time, entered as ",
                                  timeEntryUnitText(format), "."), type = "error")
          return()
        }
        # And an event from the list.  The dropdown takes Delete, which
        # stored a blank event: the plot then said "unknown event" and could
        # not be drawn, with the Events panel, the way back to this dialog,
        # gone with it (adversarial UI review, 2026-11, finding 8).
        if (!all(as.character(ET$Event[keep]) %in% eventDefaults()$Event)) {
          showNotification("Every event needs an event chosen from the list.", type = "error")
          return()
        }
        # A Physiology row keeps the settings it was created with (the
        # read-only column; untrusted, as everything the browser sends); a
        # row turned into one, or added as one, has none to keep
        events <- as.character(ET$Event[keep])
        settings <- ifelse(events == PHYSIOLOGY_EVENT_NAME, ET$Settings[keep], "")
        edited <- eventTableRows(minutes[keep], events, settings)
        problem <- physiologyEventsProblem(edited)
        if (!is.null(problem)) {
          showNotification(problem, type = "error")
          return()
        }
        removeModal()
        ET <- edited
        ET <- ET[order(ET$Time,ET$Event),]
        eventTable(ET)
        eventsDeleted(ET)
      }, name = "input$editEventsOK observer")
    })

  # Through commitDoseTable(), as every dialog's write is: written directly,
  # Delete All Doses reset the draft, losing the dose grid's unapplied edits
  # and the undo history without a word (Gemini's round-6 UI audit, U-01).
  # TRUE when the table was written.
  deleteDrugDoses <- function(drug) {
    dt <- doseTable()
    dt <- dt[!dt$Drug %in% drug, ]
    isTRUE(commitDoseTable(dt))
  }

  # Target Drug Dosing (TCI Like) ###########################################
  # Event to trigger calculation to set doses for a target

  observeEvent(
    input$setTarget,
    {
      profileCode({
        # Suggest Dosing is an induction and maintenance tool: its infusion
        # times are whole minutes, and its fit is over the plot's equispaced
        # points.  It is offered on the minute and hour plots only.
        format <- doseTableFormat()
        if (!format[["unit"]] %in% CLOCK_TIME_UNITS) {
          showNotification("Suggest Dosing is available when the Time units are minutes or hours.",
                           type = "warning")
          return()
        }
        targetTable <-  data.frame(
          Time = rep("",6),
          Target = rep("", 6)
        )
        # Rows can be inserted and removed (Shift+F10, the context-menu key
        # or a right click), up to MAX_TARGET_ROWS
        targetGrid <- tableGridInput("targetTableHTML", targetGridColumns(), targetTable,
                                     rowMenu = TRUE, maxRows = MAX_TARGET_ROWS, height = 260,
                                     label = "Targets")
        showModal(
          modalDialog(
            `data-submit-btn` = "targetOK",
            title = paste("Enter Target Effect Site Concentrations"),
            div(
              class = "fw-bold text-danger",
              "Enter time and target concentration below. A target may fall: the regimen turns the rate down, waits for the concentration to come down with it, and then holds the lower target, which it does less tightly than a rising one. Doses are found with non-linear regression, which takes a moment to calculate. The suggestion will be good, but better algorithms likely exist."
            ),
            selectInput(
              inputId = "targetDrug",
              label = "Drug",
              # Only the drugs it can target: an effect site, and intravenous
              # bolus and infusion units; alphabetical, as the other pickers
              choices = sortDrugNames(suggestDrugChoices(drugDefaults()))
            ),
            tags$p(class = "small text-muted mb-1", timeEntryLabel(format)),
            # The unit the targets are typed in, which follows the drug
            # chosen: the plot's own unit for it (R/internationalUnits.R)
            uiOutput("targetUnitNote"),
            targetGrid,
            textInput(
              inputId = "targetEndTime",
              label = paste("End", timeEntryLabel(format)),
              value = ""
            ),
            conditionalPanel(
              condition = "input.targetEndTime != ''",
              actionButton(
                inputId = "targetOK",
                label = "OK",
                style = "
              color: #fff;
              background-color: #337ab7;
              border-color: #2e6da4;
              float: left;
              margin: 0px 5px 5px 5px;
           "
              )
            ),
            tags$button(
              type = "button",
              class = "btn btn-warning float-right",
              style = "margin: 0px 5px 5px 5px;",
              `data-bs-dismiss` = "modal",
              "Cancel"
            ),
            footer = NULL,
            easyClose = TRUE,
            size="s"
          )
        )
      }, name = "input$setTarget observer")
    })

  # The unit Suggest Dosing's targets are typed in: the unit the plot shows
  # for the drug chosen, which is a molar unit for a drug in
  # inst/extdata/internationalUnits.csv while the box for the units used
  # outside the United States is ticked.  Until 2026-12-16 the column carried
  # no unit and was read in the drug's own whatever the plot showed.
  output$targetUnitNote <- renderUI({
    drug <- doseGridCell(input$targetDrug)
    if (!nzchar(drug) || !drug %in% drugDefaults()$Drug) return(NULL)
    tags$p(class = "small text-muted mb-1",
           paste0("Targets in ", concentrationUnitText(drug, drugDefaults(), unitsShown()), "."))
  })

  # Evaluate target concentration
  observeEvent(
    input$targetOK,
    {
      profileCode({
        # One value each, whatever the browser sent: the End time box and the
        # drug list send one string, but a forged pair of End times made the
        # test below an if() of length 2, which ended the session (ChatGPT's
        # production audit, 2026-11-08, F02).  doseGridCell() makes anything
        # that is not one value blank.
        endText <- doseGridCell(input$targetEndTime)
        targetDrug <- doseGridCell(input$targetDrug)
        if (!targetDrug %in% suggestDrugChoices(drugDefaults())) {
          showNotification("Choose a drug from the list.", type = "error")
          return()
        }
        # Tested before validateTime(), which turns a blank into "0"
        if (!nzchar(trimws(endText)))
        {
          outputComments("No endtime")
          return()
        }
        # Not before the grid has reported in (a click on OK while it draws)
        req(input$targetTableHTML)
        targetTable <- tableGridRead(input$targetTableHTML, targetGridColumns(), maxRows = MAX_TARGET_ROWS)
        req(targetTable)
        # A table cut to MAX_TARGET_ROWS was never one the grid sent (Gemini's
        # production audit, 2026-11-08, finding 6)
        if (tableGridTruncated(targetTable)) {
          showNotification(sprintf("The target table holds at most %d targets.", MAX_TARGET_ROWS),
                           type = "error")
          return()
        }
        # What is wrong with the table is said, and the dialog stays open:
        # raised here, the error ended the session (adversarial UI review,
        # 2026-11, findings 1 and 2: a time with no target, an inserted row).
        problem <- targetTableProblem(targetTable)
        if (!is.null(problem)) {
          showNotification(problem, type = "error")
          return()
        }
        # The targets were typed in the unit the dialog named, the plot's own
        # for the drug (output$targetUnitNote), and suggest() reads the
        # drug's own unit: a molar target is converted back here.
        targetTable$Target <- suggestTargetsEntered(targetTable$Target, targetDrug,
                                                    drugDefaults(), unitsShown())
        # Nothing can be suggested while the simulation cannot run: the plot
        # area says why.  Found after the spinner, drugs()'s req() ended the
        # observer silently and left the page behind "Calculating doses..."
        # for good (finding 10).
        blocked <- simulationBlocked()
        # The patient's ranges, which drugs() asks of testCovariates() and a
        # drug not yet in the table, whose PK is built here by drugPK(),
        # would otherwise skip (CodeRabbit on #681): a weight above
        # MAX_WEIGHT is a number, so simulationBlocked() passes it.
        if (is.null(blocked)) {
          covariateProblem <- NULL
          ok <- checkNumericCovariates(age(), weight(), height(),
                                       function(msg) covariateProblem <<- msg,
                                       osmolality = osmolality(),
                                       creatinine = creatinine(),
                                       gestationalAge = gestationalAge(),
                                       albumin = albumin(),
                                       ast = ast(),
                                       factorBaselines = factorBaselines(),
                                       # The units the boxes are showing, as
                                       # the Patient Profile's own check
                                       # reports in: this said "between 20
                                       # and 250 cm" to someone typing
                                       # inches (Devin and CodeRabbit on PR
                                       # 1304)
                                       ageUnit = ageUnit(),
                                       weightUnit = weightUnit(),
                                       heightUnit = heightUnit())
          if (!isTRUE(ok)) blocked <- if (is.null(covariateProblem)) "the Patient Profile is out of range." else covariateProblem
        }
        if (!is.null(blocked)) {
          showNotification(paste("Suggest Dosing cannot run:", blocked), type = "error", duration = 10)
          return()
        }

        # The times are typed in the dose table's format.  suggest() is given
        # them as minutes, and its suggested doses are written back in that
        # format.
        format <- doseTableFormat()
        reference <- referenceFor(format)
        toMinutes <- function(x) {
          displayTimeToMinutes(validateTime(x), reference, format[["unit"]])
        }
        endTime <- toMinutes(endText)
        targetTimes <- as.character(targetTable$Time)
        typed <- !is.na(targetTimes) & nzchar(trimws(targetTimes))
        targetMinutes <- vapply(targetTimes[typed], toMinutes, numeric(1))
        if (is.na(endTime) || anyNA(targetMinutes)) {
          # The dialog stays open to be corrected
          showNotification(paste0("A time could not be read: enter times as ",
                                  timeEntryUnitText(format), "."), type = "error")
          return()
        }
        targetTimes[typed] <- minutesToDisplayTime(targetMinutes, "minutes")
        targetTable$Time <- targetTimes

        # Nothing suggested can be written while the dose grid holds
        # unapplied edits (commitDoseTable()), so that is said before the
        # regression runs, and the dialog stays open with its targets: it
        # closed first, and a refusal at the end lost them (Gemini's round-6
        # UI audit, U-01).  Every refusal below leaves it open too.
        if (!identicalTable(doseTableDraft(), doseTable())) {
          showNotification(DOSE_TABLE_UNAPPLIED_MESSAGE, type = "warning", duration = 10)
          return()
        }
        # suggest() reads only the drug's PK set and simulates its own
        # regimens.  A drug the simulation does not yet carry has its PK built
        # here, from a 0 dose, rather than written into the dose table as a
        # placeholder row: that write reset the draft, so a suggestion that
        # failed lost the user's unapplied edits and the undo history
        # (drugPK()).  Asked of the rows the simulation reads: a row whose
        # Units were cleared is ignored by it, and suggest() stopped with
        # "unknown drug" (finding 4).  In the drug's own bolus unit, not "mg":
        # vasopressin is dosed in units, and a mass unit stopped simCpCe()
        # (finding 3).  Nothing is written to doseTable() unless the regimen
        # is written.
        # A drug in the table whose doses are all 0 is not drawn, and so not
        # in drugs() either (drawnDrugEntries(), R/drug-pipeline.R): its PK
        # is built here too, which, with no dose above 0 to fit, is the
        # model's, as drugs() would have carried it.
        inTable <- targetDrug %in% cleanDoseTable(doseTable())$Drug
        suggestDrugs <- function() {
          if (inTable) {
            drawn <- drugs()
            if (targetDrug %in% names(drawn)) return(drawn)
          }
          bolusUnit <- drugDefaults()$Bolus.Units[match(targetDrug, drugDefaults()$Drug)]
          drugPK(data.frame(Drug = targetDrug, Time = 0, Dose = 0, Units = bolusUnit,
                            stringsAsFactors = FALSE))
        }

        # Any error from here is said: an error ended the session, and a req()
        # left the spinner it then had up for good (the page's Working cover,
        # app.js, now covers a long calculation).
        testTable <- tryCatch(
          suggest(targetDrug,
                  targetTable,
                  endTime,
                  suggestDrugs(),
                  drugList,
                  eventTable(),
                  REFERENCE_TIME_NONE),
          shiny.silent.error = function(e) structure(list(), class = "suggestFailed",
            message = "the simulation cannot run; the plot area says why."),
          error = function(e) structure(list(), class = "suggestFailed",
            message = conditionMessage(e))
        )
        if (inherits(testTable, "suggestFailed")) {
          showNotification(paste("Suggest Dosing failed:", attr(testTable, "message")),
                           type = "error", duration = 10)
          return()
        }

        if (is.null(testTable)) {
          # No target fell between the start and the end time (issue #270):
          # say so rather than close the dialog with nothing done.
          showNotification(SUGGEST_NO_TARGETS_MESSAGE, type = "warning", duration = 10)
          return()
        }

        outputComments("Setting doseTable")
        # Numeric minutes from suggest(), into the table's format: numbers of
        # the unit, which clock mode reads as offsets from the start, as these
        # rows always were (a clock time would round a dose at 2.5 minutes to
        # the minute).  rbind() would otherwise turn them into strings with
        # as.character(), which writes 1e5 as "1e+05".
        testTable$Time <- minutesToDisplayTime(testTable$Time, format[["unit"]])
        dt <- doseTable()
        dt <- dt[!dt$Drug %in% targetDrug, ]

        dt <- rbind(
          testTable[,c("Drug","Time","Dose","Units")],
          dt
        )
        # A regimen the dose table cannot hold is not written.  A target of
        # 1e8 mcg/mL suggested a dose above MAX_DOSE_VALUE, which replaced the
        # dose grid and the plot with "Dose must be finite..." -- and writing
        # the table clears the undo history, so nothing was left to edit or
        # undo (keyboard review of 2026-11-02).
        refused <- tryCatch({ validateDoseTableInput(dt, drugDefaults()); NULL },
                            error = function(e) conditionMessage(e))
        if (!is.null(refused)) {
          showNotification(paste("Suggest Dosing found doses the dose table cannot hold:", refused,
                                 "Choose lower targets."), type = "error", duration = 10)
          return()
        }
        if (commitDoseTable(dt)) removeModal()
      }, name = "input$targetOK observer")
    })

  editDrugsTrigger <- makeReactiveTrigger()
  observeEvent(input$editDrugs, {
    editDrugsTrigger$trigger()
    showModal(
      modalDialog(
        title = paste("Edit Drug Defaults"),
        div(
          class = "fw-bold text-danger",
          "This is primarily intended for stanpumpR collaborators. If you believe some drug defaults are incorrect, please contact",
          tags$a("steven.shafer@stanford.edu", href = "mailto:steven.shafer@stanford.edu"),
          ". Also, you can easily break your session by entering crazy things. If so, just reload your session."
        ),
        br(),
        shinycssloaders::withSpinner(uiOutput("editDrugsUI")),
        br(),
        actionButton("drugEditsOK", "Apply", class = "btn-primary"),
        tags$button(
          type = "button",
          class = "btn float-right",
          `data-bs-dismiss` = "modal",
          "Cancel"
        ),
        footer = NULL,
        easyClose = TRUE,
        size="l"
      )
    )
  })

  output$editDrugsUI <- renderUI({
    profileCode({
      editDrugsTrigger$depend()
      x <- drugLibraryGridData(drugDefaults())
      tableGridInput("editDrugsHTML", drugLibraryGridColumns(x), x, height = 350, label = "Drug Library")
    }, name = "output$editDrugsUI")
  })

  # Evaluate target concentration
  observeEvent(input$drugEditsOK, {
    profileCode({
      current      <- drugDefaults()
      req(input$editDrugsHTML)
      newDrugDefaults <- tableGridRead(input$editDrugsHTML, drugLibraryGridColumns(drugLibraryGridData(current)),
                                       maxRows = nrow(current))
      req(newDrugDefaults)
      if (tableGridTruncated(newDrugDefaults)) {
        showNotification("The Drug Library cannot add drugs.", type = "error", duration = 10)
        return()
      }
      # An entry the plot or the dose table cannot use is refused, and the
      # dialog stays open to be corrected (drugLibraryProblems()).
      problems <- drugLibraryProblems(newDrugDefaults, current,
                                      inUse = rbind(dosedUnits(doseTable()), dosedUnits(doseTableDraft())))
      if (length(problems) > 0) {
        showNotification(paste(problems, collapse = " "), type = "error", duration = 10)
        return()
      }
      edited <- newDrugDefaults
      newDrugDefaults <- drugLibraryTable(edited, current)
      # A drug moved between mcg and ng keeps its range, MEAC and threshold,
      # converted (drugLibraryRescaleThresholds()), and its TCI targets and
      # measured concentrations, concentrations in its units too (Carbon's
      # second UI audit, 2026-11-15, G6).  Each must still be one the tables
      # can hold, and a dose table with edits not yet applied is applied or
      # undone first: converted only in the committed table, a target typed
      # in the draft was left in the old units, and the committed table's
      # write erased the draft and its undo history (Carbon's third UI
      # audit, 2026-11-15, C4).  Refused, the dialog stays open.
      rescaled <- drugLibraryRescaleThresholds(newDrugDefaults, edited, current)
      newDrugDefaults <- rescaled$table
      if (length(rescaled$drugs) > 0) {
        refuse <- function(why) {
          showNotification(paste("The concentration units were not changed:", why),
                           type = "error", duration = 10)
        }
        dtNow <- doseTable()
        if (!identicalTable(doseTableDraft(), dtNow)) {
          refuse("the dose table has changes not yet applied. Apply or undo them first.")
          return()
        }
        dtRescaled <- doseTableRescaleTargets(dtNow, rescaled$factors)
        if (is.null(dtRescaled)) {
          refuse(paste("a TCI target of", paste(rescaled$drugs, collapse = ", "),
                       "would be above 1,000,000,000 in the new units."))
          return()
        }
        # The measured levels are held in the units shown, which for a
        # molar drug do not move with the library's (internationalLevelFactors())
        levelFactors <- internationalLevelFactors(rescaled$factors, current, newDrugDefaults,
                                                  isolate(unitsShown()))
        if (!bayes$canRescale(levelFactors)) {
          refuse(paste("a measured concentration of", paste(rescaled$drugs, collapse = ", "),
                       "would be above 1,000,000,000 in the new units."))
          return()
        }
        # A measured value whose drug is not chosen yet cannot be converted,
        # and would be read in the new units once it is (Carbon's fourth UI
        # audit, 2026-11-15, C1)
        if (bayes$hasValueWithoutDrug()) {
          refuse("a measured concentration has no drug chosen yet. Choose its drug or clear it first.")
          return()
        }
        # Nor may a converted range, MEAC or threshold pass the ceiling: a
        # saved link then could not apply the library, and its targets were
        # read in the other units (the same audit, C2)
        moved <- newDrugDefaults$Drug %in% rescaled$drugs
        numbers <- as.matrix(newDrugDefaults[moved, intersect(c(DRUG_LIBRARY_NUMERIC_COLUMNS, "endCe"),
                                                              names(newDrugDefaults)), drop = FALSE])
        if (any(is.finite(numbers) & numbers > MAX_DOSE_VALUE)) {
          refuse(paste("a range, MEAC or threshold of", paste(rescaled$drugs, collapse = ", "),
                       "would be above 1,000,000,000 in the new units."))
          return()
        }
        # The range in its final units: one bound typed in the new units and
        # the other converted can cross (1-2 mcg/mL to ng/mL with Upper
        # typed as 500 gave 1000-500; CodeRabbit on PR #730)
        lowerFinal <- suppressWarnings(as.numeric(newDrugDefaults$Lower[moved]))
        upperFinal <- suppressWarnings(as.numeric(newDrugDefaults$Upper[moved]))
        crossed <- is.finite(lowerFinal) & is.finite(upperFinal) & lowerFinal > upperFinal
        if (any(crossed)) {
          refuse(paste0("Lower must not be above Upper in the new units (",
                        paste(newDrugDefaults$Drug[moved][crossed], collapse = ", "), ")."))
          return()
        }
        # The converted targets are written first, and nothing else changes
        # if they cannot be: a full table whose inhaled agent lacks a row
        # refused them, and the library and the levels moved to the new
        # units without them (CodeRabbit on PR #730)
        if (!identical(dtRescaled, dtNow) && !isTRUE(commitDoseTable(dtRescaled))) {
          refuse("its converted TCI targets could not be written to the dose table.")
          return()
        }
      }
      removeModal()
      if (length(rescaled$drugs) > 0) {
        showNotification(paste0(
          "The range, MEAC, threshold, TCI targets and measured concentrations of ",
          paste(rescaled$drugs, collapse = ", "),
          " were converted to the new concentration units."), type = "message", duration = 10)
        bayes$rescale(levelFactors)
      }
      # A change of units also ends the dose table's undo and redo history:
      # an entry undone before the change and redone after it came back in
      # the old units (a target of 3000 ng/mL as 3000 mcg/mL) or with a unit
      # the edit had removed (Carbon's fourth UI audit, 2026-11-15, C1)
      unitColumns <- c("Concentration.Units", "Units", "Bolus.Units", "Infusion.Units", "Default.Units")
      if (!identical(newDrugDefaults[unitColumns], current[unitColumns]))
        doseTableHistory()$do(doseTableDraft())$clear()

      drugDefaults(newDrugDefaults)
    }, name = "input$drugEditsOK observer")
  })

  drugThresholdsTrigger <- makeReactiveTrigger()

  observeEvent(input$editThresholds, {
    drugThresholdsTrigger$trigger()
    # identical() and isTRUE(): either value, not as a browser sends it,
    # stopped this observer and ended the session (Carbon's UI audit,
    # 2026-11-14, F6E)
    showModal(drugThresholdsModal(
      showBox = identical(input$normalization, NORMALIZE_NONE),
      showThreshold = isTRUE(input$showThreshold),
      international = isolate(unitsShown())
    ))
  })

  output$editThresholdsUI <- renderUI({
    drugThresholdsTrigger$depend()
    # Shown at the patient's age for the volatile agents, and with a row for
    # MAC; see thresholdTableForDisplay().  isolate(): opening the dialog is
    # what refreshes it, not a change of age behind it.
    x <- thresholdTableForDisplay(
      drugDefaults(),
      tryCatch(isolate(age()), error = function(e) 40),
      isolate(macThreshold())
    )
    tableGridInput("editThresholdsTable", thresholdGridColumns(), x, height = 350,
                   label = "Drug thresholds")
  })

  observeEvent(input$thresholdEditsOK, {
    req(input$editThresholdsTable)
    # No more rows than the dialog drew (Carbon's third UI audit, 2026-11-15, L1)
    tt <- tableGridRead(input$editThresholdsTable, thresholdGridColumns(),
                        maxRows = nrow(drugDefaults()) + 1L)
    req(tt)
    # Nor a thresholds table cut to fit (the same audit, finding 6)
    if (tableGridTruncated(tt)) {
      showNotification("Threshold not changed: the table holds more rows than the library has drugs.",
                       id = "thresholdInvalid", type = "error", duration = 10)
      return()
    }
    updated <- thresholdTableToDefaults(
      tt, drugDefaults(),
      tryCatch(isolate(age()), error = function(e) 40),
      macThreshold()
    )
    # An entry that is not a number is refused, not read as 0 (no threshold):
    # the dialog stays open, with every threshold as it was, until corrected.
    if (length(updated$invalid) > 0) {
      showNotification(
        paste0(
          "Threshold not changed: enter a number from 0 to 1,000,000,000 for ",
          paste(unique(updated$invalid), collapse = ", "),
          ". Enter 0 for no threshold."
        ),
        id = "thresholdInvalid", type = "error", duration = 10
      )
      return()
    }
    removeNotification("thresholdInvalid")
    removeModal()
    drugDefaults(updated$drugDefaults)
    macThreshold(updated$macThreshold)
    # The dialog offers the box only without normalization; otherwise
    # input$showThresholdModal is the value left from an earlier dialog, and
    # is not this one's (adversarial UI review, 2026-11, finding 13).
    if (identical(input$normalization, NORMALIZE_NONE) && !is.null(input$showThresholdModal)) {
      updateCheckboxInput(session, "showThreshold", value = isTRUE(input$showThresholdModal))
    }
  })

  outputComments("Reached the end of server()")
}
