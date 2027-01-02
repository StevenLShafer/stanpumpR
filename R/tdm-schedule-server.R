# The Suggest a schedule dialog (R/tdm-schedule.R, docs/tdm-dose-schedule.md):
# opened from the Bayesian Updating panel, it asks for the drug, the start,
# the unit, the time between levels (the dose changes only at a level), the
# target and its band, when it
# should be reached and how long held, and the dose step and largest dose;
# Suggest computes the schedule for the patient the plot draws and shows it
# with its predicted curve; Apply writes it into the dose table, keeping every
# row of the drug before the start.  Drafted by Claude Code, 2026-12-11, at
# the request of Steven L. Shafer ("Start phase 1 of the dose schedule tool").
#
# Every input is read as one value, whatever the browser sent, and every
# refusal is said with the dialog left open: an error in an observer ends the
# session (AGENTS.md, "An error in an observer ends the session").

# The dialog's inputs are all named tdmSchedule..., and every one is kept
# out of the bookmark (bookmarksToExclude, R/app_globals.R).

# A number typed in the dialog: NA when blank or unreadable
tdmScheduleNumber <- function(x)
{
  x <- trimws(asScalarString(x))
  if (!nzchar(x)) return(NA_real_)
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != 1 || !is.finite(value)) NA_real_ else value
}

# The first of the dialog's number fields that holds text but no number
# ("1,600"), named, or NULL: a field read as blank would drop a limit the
# user set (Devin's review of PR 1267: a largest dose of "1,600" was no
# largest dose at all)
tdmScheduleUnreadable <- function(fields)
{
  for (name in names(fields)) {
    x <- trimws(asScalarString(fields[[name]]))
    if (nzchar(x) && is.na(tdmScheduleNumber(x))) return(name)
  }
  NULL
}

# The longest plot of a time unit in words: "24 hours" (not "1 day") for
# minutes and hours
tdmSchedulePlotEnd <- function(longest)
{
  if (longest < MINS_PER_WEEK) paste(round(longest / MINS_PER_HOUR), "hours")
  else formatMinutes(longest)
}

# A number for a field: "" for NA, else up to six significant digits
tdmScheduleShown <- function(x)
{
  if (length(x) != 1 || !is.finite(x)) return("")
  trimws(formatC(signif(x, 6), digits = 6, format = "fg"))
}

# The next level in words: when, at what point of the dosing interval, why,
# and what the schedule predicts it will read
tdmScheduleNextLevelText <- function(n, target, format, reference, units, doseUnits = "")
{
  when <- function(minutes) bayesTimeLabel(minutes, format, reference)
  # A rate has no doses, so every metric is the concentration at the time
  # (tdmScheduleMetricRows())
  metric <- if (isTRUE(isScheduledUnit(doseUnits))) target$metric else "curve"
  point <- switch(metric,
    trough = paste0("a trough, just before the dose at ", when(n$time + TDM_SCHEDULE_TROUGH_OFFSET)),
    after = paste0(tdmScheduleShown(target$after / MINS_PER_HOUR),
                   " h after the dose before it, at ", when(n$time)),
    average = ,
    auc24 = paste0("at ", when(n$time), ", the middle of a dosing interval"),
    paste0("at ", when(n$time)))
  why <- switch(n$rule,
    beforeChange = paste0("near the end of ",
                          if (is.finite(n$dose)) paste0(tdmScheduleShown(n$dose), " ", doseUnits)
                          else "the first dose",
                          ", before the dose can next change, at ", when(n$change),
                          ": it shows whether that dose is right, in time to change it"),
    steady = "when the concentration is 90% of the way to where the schedule takes it",
    "at the hold-to time: the concentration is still on its way to where the schedule takes it")
  paste0("Next level: ", point, "; ", why, ". The schedule predicts ",
         trimws(formatC(n$value, digits = 3, format = "fg")), " ", units,
         " then. This is a sample rule (see More... above).")
}

# A course's area under the curve in words, against its target and band
tdmScheduleAucText <- function(auc, target, units)
{
  shown <- function(x) trimws(formatC(x, digits = 3, format = "fg"))
  where <- if (is.finite(target$lower) && auc < target$lower * (1 - 1e-9)) ", below the band" else
    if (is.finite(target$upper) && auc > target$upper * (1 + 1e-9)) ", above the band" else
      if (is.finite(target$lower) || is.finite(target$upper)) ", in the band" else ""
  paste0("The course's area under the curve is ", shown(auc), " ", units, " \u00D7 h (the target ",
         shown(target$value), where, ").")
}

# The schedule's rows in words: "From 28 (days): 200 mg/day PO", "Stop mg bid"
tdmScheduleRowText <- function(rows, format, reference, start, course = NA_real_)
{
  vapply(seq_len(nrow(rows)), function(i) {
    when <- minutesToEntryTime(rows$Time[i], format, reference)
    # A course's own stop at its end
    if (rows$Dose[i] == 0 && i == nrow(rows) && isTRUE(abs(rows$Time[i] - course) <= 1e-6))
      return(paste0("At ", when, ": stop (the course ends)"))
    last <- if (is.finite(course)) nrow(rows) - 1L else nrow(rows)
    if (rows$Dose[i] == 0 && rows$Units[i] != rows$Units[last] && rows$Time[i] == start)
      return(paste0("At ", when, ": stop ", rows$Units[i]))
    paste0("From ", when, ": ", tdmScheduleShown(rows$Dose[i]), " ", rows$Units[i],
           if (rows$Dose[i] == 0) " (hold)" else "")
  }, character(1))
}

# The rows of the committed table (text, in `format`) the schedule replaces:
# the drug's at or after the start.  What Apply deletes and what the dialog
# counts, one selection, so that a row the simulation skips (no dose or no
# unit) is counted too (CodeRabbit on PR 1267)
tdmScheduleReplaced <- function(dt, drug, start, format, reference)
{
  minutes <- displayTimeToMinutes(dt$Time, referenceForFormat(format, reference), format[["unit"]])
  as.character(dt$Drug) == drug & !is.na(minutes) & minutes >= start - 1e-6
}

# The dose table with the schedule written: the drug's rows at or after the
# start removed (the plan the schedule replaces), then the schedule's rows,
# before the table's blank rows.  `dt` is the committed table (text, in
# `format`); `rows` the schedule's rows (minutes).
tdmScheduleWrite <- function(dt, drug, start, rows, format, reference)
{
  dt <- dt[!tdmScheduleReplaced(dt, drug, start, format, reference), , drop = FALSE]
  blank <- is.na(dt$Drug) | !nzchar(as.character(dt$Drug))
  new <- dt[rep(1, nrow(rows)), , drop = FALSE]
  new[] <- lapply(new, function(x) rep("", nrow(rows)))
  new$Drug <- rows$Drug
  new$Time <- minutesToEntryTime(rows$Time, format, reference)
  # One at a time: format() gives a vector one number of decimals, which
  # wrote a stop beside an unrounded dose as "0.000000000000"
  new$Dose <- vapply(rows$Dose, plainDecimal, character(1), USE.NAMES = FALSE)
  new$Units <- rows$Units
  out <- rbind(dt[!blank, , drop = FALSE], new, dt[blank, , drop = FALSE])
  if (nrow(out) == 0 || nzchar(as.character(out$Drug[nrow(out)]))) out <- rbind(out, doseTableNewRow)
  rownames(out) <- NULL
  out
}

# The time between levels: a slider on a log scale, holding the position of
# one of TDM_SCHEDULE_LEVEL_TIMES (tdmScheduleLevelMinutes() reads it), its
# words written beside it for the page to show (formatLevelSlider() in
# inst/www/app.js).  A scheduled unit's slider starts at its own interval,
# the soonest its dose can change.
tdmScheduleLevelsInput <- function(minutes, units)
{
  last <- length(TDM_SCHEDULE_LEVEL_TIMES) - 1L
  first <- tdmScheduleLevelsFirst(units)
  tags$div(
    `data-level-labels` =
      as.character(jsonlite::toJSON(unname(tdmScheduleLevelLabel(TDM_SCHEDULE_LEVEL_TIMES)))),
    sliderInput("tdmScheduleLevels", "Time between levels", min = first, max = last, step = 1,
                ticks = FALSE, value = max(first, tdmScheduleLevelIndex(minutes))),
    tags$p(class = "small text-muted mt-n2", "The dose changes only where a level is drawn.")
  )
}

# The slider between fewer changes and closer to the target (Steven L.
# Shafer, 2026-12-14), holding the position of one of
# TDM_SCHEDULE_CHANGE_MISSES (tdmScheduleMissCost() reads it), its words
# written beside it as the time between levels' are
tdmScheduleChangeInput <- function(cost = TDM_SCHEDULE_CHANGE_COST)
{
  tags$div(
    `data-level-labels` =
      as.character(jsonlite::toJSON(tdmScheduleMissLabel(TDM_SCHEDULE_CHANGE_MISSES))),
    sliderInput("tdmScheduleChangeMiss", "Fewer changes or closer to the target",
                min = 0, max = length(TDM_SCHEDULE_CHANGE_MISSES) - 1L, step = 1, ticks = FALSE,
                value = tdmScheduleMissIndex(cost)),
    # the ends, under the slider's own width (Shiny's 300 px)
    tags$div(class = "d-flex justify-content-between small text-muted mt-n2 mb-1",
             style = "width: 300px; max-width: 100%;",
             tags$span("Fewer changes"), tags$span("Closer to the target")),
    tags$p(class = "small text-muted",
           "A rounded dose changes only where that brings the schedule closer to the target ",
           "than a steady miss of the size shown would cost.")
  )
}

# The slider's first position for a unit: its dosing interval for a
# scheduled unit, else the shortest time
tdmScheduleLevelsFirst <- function(units)
{
  if (!isTRUE(isScheduledUnit(units))) return(0L)
  interval <- scheduleInterval(units)
  first <- which(TDM_SCHEDULE_LEVEL_TIMES >= interval - 1e-6)
  if (length(first)) first[1] - 1L else length(TDM_SCHEDULE_LEVEL_TIMES) - 1L
}

#' The Suggest a schedule dialog's server
#'
#' @param input,output,session the app's
#' @param app a list of the app's reactives and functions: doseTable,
#'   doseTableDraft, commitDoseTable, doseTableFormat, referenceFor,
#'   doseTableIV, eventTableClean, scheduleDrugs, physiologyOffNormal,
#'   observations, drugDefaults,
#'   simulationBlocked, plotMaximum, antiseizureInteractions, hypoxiaStop
#' @noRd
tdmScheduleServer <- function(input, output, session, app)
{
  suggestion <- reactiveVal(NULL)
  # What the dialog's form is built for (output$tdmScheduleForm): this showing
  # of the dialog, counted, and the drug, which is the one the dialog opens on
  # and then the one chosen in it
  opened <- reactiveVal(0)
  formDrug <- reactiveVal("")

  # The drug list a schedule is for, or NULL while it cannot be built: the
  # patient the measured levels found, at normal physiology, since the
  # Physiology panel does not reach monitoring (scheduleDrugs() in
  # app_server(); Steven L. Shafer, 2026-12-15, "Schedule ignores sliders")
  currentDrugs <- function() {
    tryCatch(app$scheduleDrugs(), shiny.silent.error = function(e) NULL,
             error = function(e) NULL)
  }

  # The drugs the dialog offers: those of the dose table it can schedule.  A
  # component of a combination product in the table is not one: the
  # product's rows are what the table holds, so Apply could not replace the
  # component's doses the schedule replaces (Devin's review of PR 1267)
  offered <- function(drugs) {
    DT <- tryCatch(app$doseTableIV(), shiny.silent.error = function(e) NULL,
                   error = function(e) NULL)
    names <- intersect(tableDrugs(DT), names(drugs))
    held <- as.character(app$doseTable()$Drug)
    parts <- unlist(lapply(intersect(names(COMBINATION_PRODUCTS), held), combinationComponents))
    ok <- vapply(names, function(d) !d %in% parts && is.null(tdmScheduleDrugProblem(d, drugs[[d]])),
                 logical(1))
    list(ok = sortDrugNames(names[ok]), not = names[!ok])
  }

  observeEvent(input$tdmScheduleOpen, {
    suggestion(NULL)
    blocked <- app$simulationBlocked()
    if (!is.null(blocked)) {
      showNotification(paste("A schedule cannot be suggested:", blocked), type = "error", duration = 10)
      return()
    }
    drugs <- currentDrugs()
    choices <- if (is.null(drugs)) list(ok = character(0), not = character(0)) else offered(drugs)
    if (length(choices$ok) == 0) {
      # ... and why each drug is not offered, the measured ones first
      # (tdmScheduleNoneText()).  Nothing here may stop the notification: a
      # req() in an observer ends it in silence.
      measured <- tryCatch(unique(as.character(app$observations()$Drug)),
                           shiny.silent.error = function(e) character(0),
                           error = function(e) character(0))
      not <- c(intersect(measured, choices$not), setdiff(choices$not, measured))
      reasons <- unlist(lapply(not, function(d) tdmScheduleDrugProblem(d, drugs[[d]])))
      showNotification(tdmScheduleNoneText(reasons), type = "warning", duration = 15)
      return()
    }
    observed <- unique(as.character(app$observations()$Drug))
    selected <- intersect(observed, choices$ok)
    chosen <- if (length(selected)) selected[1] else choices$ok[1]
    dialog <- modalDialog(
      title = "Suggest a dose schedule",
      tags$p(class = "small text-muted",
             "A schedule from a start time on, for the patient the plot draws: the drug's ",
             "measured levels fit it, and with none the model's typical patient. ",
             "The doses before the start are kept. The schedule is for the most likely patient; ",
             "the next level is what corrects it.",
             tags$a(href = "#", `data-help-page` = "models/tdm-schedule", "More...")),
      selectInput("tdmScheduleDrug", "Drug", choices = choices$ok, selected = chosen),
      if (length(choices$not))
        tags$p(class = "small text-muted",
               "Not offered yet: ", paste(sortDrugNames(choices$not), collapse = ", "), "."),
      uiOutput("tdmScheduleForm"),
      uiOutput("tdmScheduleResult"),
      footer = tagList(
        # The page is covered from the click, with these words (inst/www/app.js,
        # data-working-text)
        tagAppendAttributes(actionButton("tdmScheduleSuggest", "Suggest", class = "btn-primary"),
                            `data-working-text` = TDM_SCHEDULE_WORKING_TEXT),
        modalButton("Cancel")
      ),
      size = "l",
      easyClose = TRUE
    )
    # The form is built for this showing and this drug, in this flush, and
    # the dialog is shown once the form has been sent: a browser draws an
    # output it is handed again with the last value it was sent, so a dialog
    # shown first would hold the form of its last showing until the new one
    # arrived (measured in a browser: half a second here, and as long as the
    # server is kept by other work), and Suggest pressed then would read that
    # form's entries
    opened(opened() + 1)
    formDrug(chosen)
    session$onFlushed(function() showModal(dialog, session = session), once = TRUE)
  })

  # The drug chosen in the dialog
  observeEvent(input$tdmScheduleDrug, formDrug(asScalarString(input$tdmScheduleDrug)))

  # A unit given less often than the time between levels moves the slider's
  # start to its dosing interval (and the slider with it, if it was below)
  observeEvent(input$tdmScheduleUnits, {
    units <- asScalarString(input$tdmScheduleUnits)
    updateSliderInput(session, "tdmScheduleLevels", min = tdmScheduleLevelsFirst(units))
  }, ignoreInit = TRUE)

  # An area metric (a course's AUC, or a maintenance AUC24) targets an area, so
  # the Target input's label gains " x h"; the label is built with the drug's
  # units when the dialog opens, so this follows a change of the read-as.
  observeEvent(input$tdmScheduleMetric, {
    drug <- asScalarString(input$tdmScheduleDrug)
    if (!nzchar(drug)) return()
    units <- concentrationUnitText(drug, app$drugDefaults(), app$international())
    area <- isTRUE(asScalarString(input$tdmScheduleMetric) %in% c("auc", "auc24"))
    updateTextInput(session, "tdmScheduleTarget",
                    label = paste0("Target (", units, if (area) " \u00D7 h" else "", ")"))
    # The default's numbers belong to the default's reading: under a reading
    # of another kind they are emptied, and put back with it (R/tdm-schedule.R,
    # "A target is a number and what it is read as, together")
    fields <- tdmScheduleTargetOnMetric(
      asScalarString(input$tdmScheduleMetric),
      list(input$tdmScheduleTarget, input$tdmScheduleLower, input$tdmScheduleUpper),
      defaultTarget(drug))
    if (!is.null(fields)) {
      updateTextInput(session, "tdmScheduleTarget", value = fields[["value"]])
      updateTextInput(session, "tdmScheduleLower", value = fields[["lower"]])
      updateTextInput(session, "tdmScheduleUpper", value = fields[["upper"]])
    }
  })

  # The drug's default target as the form shows it (tdmScheduleDefaults()
  # takes it from the drug and the session's Drug Library alone)
  defaultTarget <- function(drug)
    tdmScheduleShownTarget(tdmScheduleTargetDefault(drug, isolate(app$drugDefaults())))

  # The form is built when the dialog is shown and when the drug chosen in it
  # changes, and at no other time.  Everything else it shows (the time format,
  # the doses, the levels, the plot's length, the units) is read once, inside
  # isolate(): built again behind an open dialog it would lose what had been
  # typed in it.
  #
  # Until 2026-12-31 it was built for the drug chosen in the dialog alone.  A
  # second opening for the same drug changed nothing the form depended on, so
  # the browser drew the first opening's form again, whatever had been changed
  # in between, while readEntries() below takes the time format in force.  In
  # days the form's own hold-to time was 182; after the Time units were set to
  # weeks the same form came back, and Suggest read its 182 as 182 weeks and
  # refused it (Devin's browser check of PR 1494's preview, 2026-12-31).  A
  # level or a dose entered between two openings did not reach the form
  # either.  Tests test-tdm-schedule-reopen.R, and in a browser
  # tests/playwright/schedule-reopen.test.js.
  output$tdmScheduleForm <- renderUI({
    opened()
    drug <- formDrug()
    # nothing is asked of the simulation until a dialog has been shown
    if (!nzchar(drug)) return(NULL)
    drugs <- isolate(currentDrugs())
    entry <- drugs[[drug]]
    if (is.null(entry)) return(NULL)
    format <- isolate(app$doseTableFormat())
    reference <- isolate(app$referenceFor(format))
    DT <- isolate(tryCatch(app$doseTableIV(), error = function(e) NULL))
    obs <- isolate(app$observations())
    levels <- obs$Time[as.character(obs$Drug) == drug]
    d <- tdmScheduleDefaults(drug, entry, DT, levels, isolate(app$drugDefaults()),
                             isolate(app$plotMaximum()))
    time <- function(m) minutesToEntryTime(m, format, reference)
    label <- function(what) paste0(what, " (", timeEntryUnitText(format), ")")
    i <- match(drug, isolate(app$drugDefaults())$Drug)
    # The units the dialog types and reads in, which outside the United
    # States may be molar (R/internationalUnits.R); every number the dialog
    # takes in them is converted back by tdmScheduleTargetEntered()
    units <- concentrationUnitText(drug, isolate(app$drugDefaults()), isolate(app$international()))
    pair <- function(a, b) fluidRow(column(6, a), column(6, b))
    longest <- timeSliderRange(format[["unit"]])$max
    tagList(
      if (longest < MINS_PER_WEEK)
        tags$p(class = "small text-warning mb-2",
               paste0("In ", format[["unit"]], " the plot ends at ", tdmSchedulePlotEnd(longest),
                      ": for a schedule over days, set the Time units to days.")),
      tags$p(class = "small mb-2",
             if (length(levels)) sprintf("Fitted to %d measured level%s; the last at %s.",
                                          length(levels), if (length(levels) == 1) "" else "s",
                                          time(max(levels)))
             else paste0("No measured level of ", drug, ": the schedule is for the model's ",
                         "typical patient.")),
      pair(textInput("tdmScheduleStart", label("Start"), time(d$start)),
           selectInput("tdmScheduleUnits", "Dose unit", tdmScheduleEntryUnits(entry), d$units)),
      pair(tdmScheduleLevelsInput(d$levels, d$units),
           textInput("tdmScheduleMaintenance", label("Maintenance from"), time(d$maintenance))),
      pair(selectInput("tdmScheduleMetric", "Target read as", TDM_SCHEDULE_METRICS, d$target$metric),
           tagList(
             conditionalPanel("input.tdmScheduleMetric == 'after'",
                              textInput("tdmScheduleAfter", "Hours after each dose",
                                        tdmScheduleShown(d$target$after / MINS_PER_HOUR))),
             # A course's area starts where the course began, which may be
             # before the schedule's start (the doses given so far count)
             conditionalPanel("input.tdmScheduleMetric == 'auc'",
                              textInput("tdmScheduleAucFrom", label("Area from"),
                                        time(d$aucFrom))))),
      conditionalPanel("input.tdmScheduleMetric == 'auc'",
                       tags$p(class = "small text-muted",
                              paste0("The area under the curve of the course, from its start to ",
                                     "long after its end, in ", units, " \u00D7 hours: ",
                                     "type the target and band in those units. Tick A course."))),
      fluidRow(
        column(4, textInput("tdmScheduleTarget", paste0("Target (", units, ")"),
                            tdmScheduleShown(d$target$value))),
        column(4, textInput("tdmScheduleLower", "Band bottom", tdmScheduleShown(d$target$lower))),
        column(4, textInput("tdmScheduleUpper", "Band top", tdmScheduleShown(d$target$upper)))
      ),
      # said only while the reading is of the kind the numbers are for
      if (!is.null(tdmScheduleTargetNote(d$target)))
        conditionalPanel(tdmScheduleKindCondition("tdmScheduleMetric", d$target$metric),
                         tags$p(class = "small text-muted", tdmScheduleTargetNote(d$target))),
      pair(textInput("tdmScheduleReachBy", label("Reach the target by"), time(d$reachBy)),
           textInput("tdmScheduleHoldTo", label("Hold it to"), time(d$holdTo))),
      # A course of chemotherapy ends; a prescription runs on.  Ticked when the
      # drug's plan already ends in a stop (tdmScheduleDefaults())
      checkboxInput("tdmScheduleCourse",
                    "A course: stop the drug at the hold-to time (the last change is the last dose)",
                    isTRUE(d$course)),
      pair(textInput("tdmScheduleStep", "Round doses to (blank: no rounding)",
                     tdmScheduleShown(d$step)),
           textInput("tdmScheduleMax", "Largest dose (blank: none)", "")),
      tdmScheduleChangeInput()
    )
  })

  # Built in the flush that asks for it, not when the browser next reports
  # the output on screen: that is what puts the form before the dialog
  # (above).  It is built for nothing else: it depends on the two values the
  # opening sets and on the drug chosen in an open dialog.
  outputOptions(output, "tdmScheduleForm", suspendWhenHidden = FALSE)

  # The dialog's entries, read: a list, or a sentence saying what is wrong
  readEntries <- function() {
    format <- app$doseTableFormat()
    reference <- app$referenceFor(format)
    toMinutes <- function(x) {
      x <- trimws(asScalarString(x))
      if (!nzchar(x)) return(NA_real_)
      displayTimeToMinutes(validateTime(x), referenceForFormat(format, reference), format[["unit"]])
    }
    metric <- asScalarString(input$tdmScheduleMetric)
    times <- list(start = toMinutes(input$tdmScheduleStart),
                  maintenance = toMinutes(input$tdmScheduleMaintenance),
                  reachBy = toMinutes(input$tdmScheduleReachBy),
                  holdTo = toMinutes(input$tdmScheduleHoldTo))
    if (identical(metric, "auc")) times$aucFrom <- toMinutes(input$tdmScheduleAucFrom)
    if (any(!vapply(times, is.finite, logical(1))))
      return(paste0("A time could not be read: enter times as ", timeEntryUnitText(format), "."))
    # Each time as the dose table will hold it: a clock time is a whole
    # minute, so a start typed as 0.25 minutes would be written a quarter
    # minute early, beside a rate the schedule meant to replace (Devin's
    # review of PR 1267)
    times <- lapply(times, function(t) toMinutes(minutesToEntryTime(t, format, reference)))
    if (any(!vapply(times, is.finite, logical(1))))
      return(paste0("A time could not be read: enter times as ", timeEntryUnitText(format), "."))
    # In minutes or hours a plot is a day at most, and rows past its end are
    # not simulated (Devin's review of PR 1267)
    longest <- timeSliderRange(format[["unit"]])$max
    if (times$holdTo > longest + 1e-6)
      return(paste0("In ", format[["unit"]], " the plot ends at ", tdmSchedulePlotEnd(longest),
                    ", before the target is held to: ",
                    if (longest < MINS_PER_WEEK) "set the Time units to days, or " else "",
                    "hold it for a shorter time."))
    if (!is.finite(tdmScheduleLevelMinutes(input$tdmScheduleLevels)))
      return("Choose the time between levels.")
    # Before the slider reports, its default; a value it could not have sent
    # is refused
    changeCost <- if (is.null(input$tdmScheduleChangeMiss)) TDM_SCHEDULE_CHANGE_COST
                  else tdmScheduleMissCost(input$tdmScheduleChangeMiss)
    if (!is.finite(changeCost)) return("Choose between fewer changes and closer to the target.")
    unreadable <- tdmScheduleUnreadable(c(
      list(Target = input$tdmScheduleTarget, `Band bottom` = input$tdmScheduleLower,
           `Band top` = input$tdmScheduleUpper),
      if (identical(metric, "after")) list(`Hours after each dose` = input$tdmScheduleAfter),
      list(`Round doses to` = input$tdmScheduleStep, `Largest dose` = input$tdmScheduleMax)))
    if (!is.null(unreadable))
      return(paste0(unreadable, " could not be read: enter a number, such as 1600, ",
                    "with no commas or units."))
    # A default's number under a reading of another kind is refused, whatever
    # the page did with the fields
    carried <- tdmScheduleCarriedTarget(
      metric, list(input$tdmScheduleTarget, input$tdmScheduleLower, input$tdmScheduleUpper),
      defaultTarget(asScalarString(input$tdmScheduleDrug)))
    if (!is.null(carried)) return(carried)
    c(times, list(
      drug = asScalarString(input$tdmScheduleDrug),
      units = asScalarString(input$tdmScheduleUnits),
      change = tdmScheduleLevelMinutes(input$tdmScheduleLevels),
      # The target and its band are typed in the units the dialog asks for,
      # which outside the United States may be molar: the search, like every
      # engine, works in the drug's own units (R/internationalUnits.R)
      target = list(metric = metric,
                    value = tdmScheduleNumber(input$tdmScheduleTarget) / targetFactor(),
                    lower = tdmScheduleNumber(input$tdmScheduleLower) / targetFactor(),
                    upper = tdmScheduleNumber(input$tdmScheduleUpper) / targetFactor(),
                    after = tdmScheduleNumber(input$tdmScheduleAfter) * MINS_PER_HOUR,
                    from = if (is.null(times$aucFrom)) NA_real_ else times$aucFrom),
      step = tdmScheduleNumber(input$tdmScheduleStep),
      maxDose = tdmScheduleNumber(input$tdmScheduleMax),
      course = isTRUE(input$tdmScheduleCourse),
      changeCost = changeCost,
      format = format, reference = reference))
  }

  # The factor between the chosen drug's own unit and the one the dialog shows
  targetFactor <- function()
    concentrationFactor(asScalarString(input$tdmScheduleDrug),
                        isolate(app$drugDefaults()), isolate(app$international()))

  observeEvent(input$tdmScheduleSuggest, {
    suggestion(NULL)
    entries <- readEntries()
    if (is.character(entries)) {
      showNotification(entries, type = "error")
      return()
    }
    blocked <- app$simulationBlocked()
    if (!is.null(blocked)) {
      showNotification(paste("A schedule cannot be suggested:", blocked), type = "error", duration = 10)
      return()
    }
    # Nothing can be written while the dose grid holds unapplied edits
    # (commitDoseTable()), so that is said before the search runs
    if (!identicalTable(app$doseTableDraft(), app$doseTable())) {
      showNotification(DOSE_TABLE_UNAPPLIED_MESSAGE, type = "warning", duration = 10)
      return()
    }
    drugs <- currentDrugs()
    drug <- entries$drug
    if (is.null(drugs) || !drug %in% offered(drugs)$ok) {
      showNotification("Choose a drug from the list.", type = "error")
      return()
    }
    obs <- app$observations()
    levels <- obs$Time[as.character(obs$Drug) == drug]
    result <- tryCatch(
      tdmSchedule(drug, drugs, app$doseTableIV(), app$eventTableClean(),
                  start = entries$start, units = entries$units, change = entries$change,
                  maintenance = entries$maintenance, target = entries$target,
                  reachBy = entries$reachBy, holdTo = entries$holdTo,
                  step = entries$step, maxDose = entries$maxDose,
                  notBefore = if (length(levels)) max(levels) else NA_real_,
                  antiseizureInteractions = app$antiseizureInteractions(),
                  stopTime = { stop <- app$hypoxiaStop(); if (is.null(stop)) NA_real_ else stop },
                  course = entries$course, changeCost = entries$changeCost),
      tdmScheduleRefused = function(e) structure(conditionMessage(e), class = "tdmRefused"),
      shiny.silent.error = function(e) structure(
        "the simulation cannot run; the plot area says why.", class = "tdmRefused"),
      error = function(e) structure(paste("Suggest a schedule failed:", conditionMessage(e)),
                                    class = "tdmRefused")
    )
    if (inherits(result, "tdmRefused")) {
      showNotification(unclass(result), type = "error", duration = 12)
      return()
    }
    suggestion(list(result = result, drug = drug, start = entries$start, entries = entries,
                    table = app$doseTable(), format = entries$format,
                    observations = obs, pk = drugs[[drug]]$PK,
                    physiologyOff = isTRUE(tryCatch(app$physiologyOffNormal(),
                                                    error = function(e) FALSE)),
                    reference = entries$reference, levels = obs[as.character(obs$Drug) == drug, ]))
  })

  output$tdmScheduleResult <- renderUI({
    s <- suggestion()
    if (is.null(s)) return(NULL)
    r <- s$result
    format <- s$format
    target <- s$entries$target
    i <- match(s$drug, app$drugDefaults()$Drug)
    units <- concentrationUnitText(s$drug, app$drugDefaults(), app$international())
    # Everything the result says is in the units the dialog shows
    f <- concentrationFactor(s$drug, app$drugDefaults(), app$international())
    shown <- function(x) trimws(formatC(x * f, digits = 3, format = "fg"))
    metricName <- tolower(names(TDM_SCHEDULE_METRICS)[TDM_SCHEDULE_METRICS == target$metric])
    # AUC24 values are an area, the concentration units times hours
    metricUnits <- if (identical(target$metric, "auc24")) paste0(units, " \u00D7 h") else units
    removed <- sum(tdmScheduleReplaced(s$table, s$drug, s$start, format, s$reference))
    tagList(
      tags$hr(),
      tags$h6("The schedule"),
      tags$ul(class = "small", lapply(tdmScheduleRowText(r$rows, format, s$reference, s$start,
                                                         r$course), tags$li)),
      # One string: tags$p() puts a space between its children, which read
      # "of the time ; its highest"
      if (identical(target$metric, "auc"))
        tags$p(class = "small", tdmScheduleAucText(r$highest * f, tdmScheduleScaled(target, f),
                                                  units))
      else
      tags$p(class = "small", paste0(
             sprintf("From the reach-by time to the hold-to time the %s is in the band %s%% of the time",
                     metricName, round(100 * r$inBand)),
             sprintf("; its highest is %s %s", shown(r$highest), metricUnits),
             # The steady-state time is maintenance + five half-lives, not a
             # time on the grid: shown as the levels are (357.8, not 357.801584)
             if (is.finite(r$steady))
               sprintf("; on the maintenance it reaches %s %s at %s.", shown(r$steady), metricUnits,
                       bayesTimeLabel(r$steadyTime, format, s$reference))
             else ".")),
      if (length(r$notes)) tags$p(class = "small text-muted", paste(r$notes, collapse = " ")),
      if (isTRUE(s$physiologyOff)) tags$p(class = "small text-muted", TDM_SCHEDULE_PHYSIOLOGY_NOTE),
      # Offered, not given: often the clinician knows (Shafer, 2026-12-12)
      checkboxInput("tdmScheduleNextLevel", "Suggest when to take the next level", FALSE),
      uiOutput("tdmScheduleNextLevelText"),
      plotOutput("tdmSchedulePlot", height = "260px"),
      tags$p(class = "small text-muted",
             if (removed > 0)
               sprintf("Apply replaces the %d row%s of %s at or after the start.", removed,
                       if (removed == 1) "" else "s", s$drug)
             else "Apply adds these rows to the dose table; the rows before the start are kept."),
      actionButton("tdmScheduleApply", "Apply", class = "btn-success")
    )
  })
  # As the form is: opening the dialog clears the result (suggestion(NULL)),
  # and that reaches the browser before the dialog does, where the result of
  # the last showing, its Apply button with it, was drawn again until the
  # browser had reported the output on screen and been answered
  outputOptions(output, "tdmScheduleResult", suspendWhenHidden = FALSE)

  # The next level, when asked for (tdmScheduleNextLevel())
  nextLevel <- reactive({
    s <- suggestion()
    if (is.null(s) || !isTRUE(input$tdmScheduleNextLevel)) return(NULL)
    tdmScheduleNextLevel(s$result, s$entries$units, s$start, s$entries$target$metric,
                         TIME_UNITS[[s$format[["unit"]]]])
  })

  output$tdmScheduleNextLevelText <- renderUI({
    s <- suggestion()
    n <- nextLevel()
    if (is.null(s) || !isTRUE(input$tdmScheduleNextLevel)) return(NULL)
    if (is.null(n))
      return(tags$p(class = "small",
                    if (identical(s$entries$target$metric, "auc"))
                      paste("An area under the curve is not one level a draw would read: the rule",
                            "has nothing to suggest. Evans 1998 also measured methotrexate at 23 and",
                            "42 hours; the leucovorin rescue is not modelled here.")
                    else "The schedule has no reading after its start to suggest."))
    i <- match(s$drug, app$drugDefaults()$Drug)
    units <- concentrationUnitText(s$drug, app$drugDefaults(), app$international())
    f <- concentrationFactor(s$drug, app$drugDefaults(), app$international())
    n$value <- n$value * f
    tags$p(class = "small", tdmScheduleNextLevelText(n, tdmScheduleScaled(s$entries$target, f),
                                                      s$format, s$reference,
                                                      units, s$entries$units))
  })

  output$tdmSchedulePlot <- renderPlot({
    s <- suggestion()
    req(s)
    tdmSchedulePlot(s$result, s$entries, s$levels, s$format, s$drug,
                    concentrationUnitText(s$drug, app$drugDefaults(), app$international()),
                    nextLevel(),
                    factor = concentrationFactor(s$drug, app$drugDefaults(),
                                                 app$international()))
  })

  observeEvent(input$tdmScheduleApply, {
    s <- suggestion()
    if (is.null(s)) return()
    # The schedule was computed on the dose table as it was: a table changed
    # since (another dialog, an undo) is suggested afresh
    if (!identicalTable(app$doseTable(), s$table) || !identical(app$doseTableFormat(), s$format)) {
      suggestion(NULL)
      showNotification("The dose table changed after the schedule was suggested: suggest it again.",
                       type = "warning", duration = 10)
      return()
    }
    # ... and so is one for a patient the update now fits differently: a
    # level entered, or one that reached the fit after Suggest read it (the
    # measurements are debounced; CodeRabbit on PR 1267)
    now <- currentDrugs()[[s$drug]]
    if (!identical(app$observations(), s$observations) || is.null(now) ||
        !identical(now$PK, s$pk)) {
      suggestion(NULL)
      showNotification(paste("The measured levels, or the patient they fit, changed after the",
                             "schedule was suggested: suggest it again."),
                       type = "warning", duration = 10)
      return()
    }
    # ... and so is one whose entries were edited after it was suggested
    if (!identical(readEntries(), s$entries)) {
      suggestion(NULL)
      showNotification("The entries changed after the schedule was suggested: suggest it again.",
                       type = "warning", duration = 10)
      return()
    }
    dt <- tdmScheduleWrite(app$doseTable(), s$drug, s$start, s$result$rows, s$format, s$reference)
    refused <- tryCatch({ validateDoseTableInput(dt, app$drugDefaults()); NULL },
                        error = function(e) conditionMessage(e))
    if (!is.null(refused)) {
      showNotification(paste("The schedule cannot be written to the dose table:", refused),
                       type = "error", duration = 10)
      return()
    }
    if (isTRUE(app$commitDoseTable(dt))) {
      suggestion(NULL)
      removeModal()
      # Not "Undo takes it back": a write to the committed table starts the
      # draft's history afresh, as every dialog's does (CodeRabbit on PR 1267)
      showNotification(paste0("The schedule for ", s$drug, " is in the dose table."),
                       type = "message", duration = 6)
    }
  })

  invisible(list(suggestion = suggestion))
}

# The suggested schedule's predicted curve, for the dialog: the band, the
# target, the measured levels, the metric's values, and the start
#' A target and its band in the units shown
#'
#' The search works in the drug's own units; the dialog types and reports in
#' the units the box asks for (R/internationalUnits.R).  `after` is hours and
#' `from` a time, so neither is scaled.
#' @param target the entries' target
#' @param factor concentrationFactor()'s value
#' @keywords internal
tdmScheduleScaled <- function(target, factor = 1)
{
  if (!is.finite(factor) || factor == 1) return(target)
  for (field in c("value", "lower", "upper")) target[[field]] <- target[[field]] * factor
  target
}

tdmSchedulePlot <- function(result, entries, levels, format, drug, units, nextLevel = NULL,
                            factor = 1)
{
  unit <- format[["unit"]]
  scale <- TIME_UNITS[[unit]]
  # In the units the dialog shows (R/internationalUnits.R): the curve, the
  # target, its band, the metric's points and the measured levels together
  curve <- result$curve
  curve$Concentration <- curve$Concentration * factor
  result$metric$Value <- result$metric$Value * factor
  if (!is.null(levels) && nrow(levels)) levels$Concentration <- levels$Concentration * factor
  if (!is.null(nextLevel$value)) nextLevel$value <- nextLevel$value * factor
  target <- tdmScheduleScaled(entries$target, factor)
  # A course's area is no concentration to draw: the curve is shown past the
  # course's end, as long again as the course, where most of its area lies
  auc <- identical(target$metric, "auc")
  # A steady-state AUC24 is an area too, on its own axis: its band, target and
  # per-interval points are drawn, not the concentration curve or the measured
  # levels, which are in the drug's units and not the area's
  aucDaily <- identical(target$metric, "auc24")
  shownTo <- if (auc) entries$holdTo + (entries$holdTo - target$from) else entries$holdTo
  curve <- curve[curve$Time <= shownTo + 1e-6, , drop = FALSE]
  p <- ggplot2::ggplot()
  if (!auc && (is.finite(target$lower) || is.finite(target$upper)))
    p <- p + ggplot2::annotate("rect", xmin = -Inf, xmax = Inf,
                               ymin = if (is.finite(target$lower)) target$lower else -Inf,
                               ymax = if (is.finite(target$upper)) target$upper else Inf,
                               alpha = 0.12, fill = "#2E7D32")
  # Columns named as utils::globalVariables() knows them (R/stanpumpR-package.R)
  points <- function(time, value) data.frame(Time = time / scale, Y = value)
  p <- p + ggplot2::geom_vline(xintercept = entries$start / scale, linetype = "dotted")
  if (!aucDaily)
    p <- p + ggplot2::geom_line(data = points(curve$Time, curve$Concentration),
                                ggplot2::aes(x = Time, y = Y), color = "#1F4E79")
  p <- if (auc) p + ggplot2::geom_vline(xintercept = entries$holdTo / scale, linetype = "dashed",
                                        color = "#2E7D32")
  else p +
    ggplot2::geom_hline(yintercept = target$value, linetype = "dashed", color = "#2E7D32") +
    ggplot2::geom_point(data = points(result$metric$Time, result$metric$Value),
                        ggplot2::aes(x = Time, y = Y), color = "#1F4E79", size = 0.8)
  if (!is.null(levels) && nrow(levels) && !aucDaily)
    p <- p + ggplot2::geom_point(data = points(levels$Time, levels$Concentration),
                                 ggplot2::aes(x = Time, y = Y), color = "black", size = 2.2)
  # The next level suggested: an open circle where it would be taken.  Its
  # value is a concentration a draw reads, so it is not on the AUC24 axis.
  if (!is.null(nextLevel) && !aucDaily)
    p <- p + ggplot2::geom_point(data = points(nextLevel$time, nextLevel$value),
                                 ggplot2::aes(x = Time, y = Y), shape = 21, fill = "white",
                                 color = "#B71C1C", size = 3, stroke = 1.2)
  yLabel <- if (aucDaily) paste0("AUC24 (", units, " \u00D7 h)") else paste0(drug, " (", units, ")")
  p + ggplot2::labs(x = paste0("Time (", unit, ")"), y = yLabel) +
    ggplot2::theme_minimal(base_size = 11)
}
