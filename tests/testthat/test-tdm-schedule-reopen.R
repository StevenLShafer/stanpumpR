# Suggest a schedule's dialog is built again each time it opens
# (R/tdm-schedule-server.R).
#
# Until 2026-12-31 its form was computed when the drug chosen in it changed
# and at no other time, so a second opening for the same drug showed the
# first opening's form: its labels, its default times and the level it said
# it was fitted to, whatever had been changed in between, while Suggest read
# what the form held in the time format in force.  Found by Devin's browser
# check of PR 1494's preview (2026-12-31): in days the form's own hold-to time
# was 182; after a change of the Time units to weeks the same form came back,
# and its 182 was read as 182 weeks and refused.
#
# Every block but the last fails on 0731405, where the fault was.

local_mocked_bindings(outputComments = function(...) {})

reopenInputs <- function(unit, maximum)
  list(timeUnits = unit, timeMode = "relative", referenceTime = "08:00",
       maximum = as.character(maximum),
       plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
       weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 60, ageUnit = "1",
       sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range",
       logY = FALSE)

# Amiodarone, 800 mg a day from the start
reopenTable <- function() {
  dt <- doseTableInit
  dt[1, ] <- list("amiodarone", "0", "800", "mg/day PO")
  dt[2:6, ] <- list("", "", "", "")
  dt
}

# What the form shows: an attribute of one of its fields, a field's label, a
# list's chosen value, and its text without the markup
reopenAttribute <- function(html, id, attribute = "value") {
  found <- regmatches(html, regexec(sprintf('<input[^>]*id="%s"[^>]*%s="([^"]*)"', id, attribute),
                                    html))[[1]]
  if (length(found) < 2) NA_character_ else found[2]
}
reopenLabel <- function(html, id) {
  found <- regmatches(html, regexec(sprintf('for="%s">([^<]*)<', id), html))[[1]]
  if (length(found) < 2) NA_character_ else found[2]
}
reopenChosen <- function(html, id) {
  list <- regmatches(html, regexec(sprintf('(?s)<select[^>]*id="%s"[^>]*>(.*?)</select>', id), html,
                                   perl = TRUE))[[1]]
  if (length(list) < 2) return(NA_character_)
  found <- regmatches(list[2], regexec('<option value="([^"]*)" selected', list[2]))[[1]]
  if (length(found) < 2) NA_character_ else found[2]
}
reopenText <- function(html) gsub("\\s+", " ", gsub("<[^>]*>", " ", html))

# The entries a browser sends for the form as it is shown, nothing typed
reopenEntries <- function(html) {
  text <- c("tdmScheduleStart", "tdmScheduleMaintenance", "tdmScheduleAfter",
            "tdmScheduleAucFrom", "tdmScheduleTarget", "tdmScheduleLower", "tdmScheduleUpper",
            "tdmScheduleReachBy", "tdmScheduleHoldTo", "tdmScheduleStep", "tdmScheduleMax")
  entries <- lapply(stats::setNames(text, text), function(id) reopenAttribute(html, id))
  entries$tdmScheduleUnits <- reopenChosen(html, "tdmScheduleUnits")
  entries$tdmScheduleMetric <- reopenChosen(html, "tdmScheduleMetric")
  entries$tdmScheduleLevels <- as.numeric(reopenAttribute(html, "tdmScheduleLevels", "data-from"))
  entries$tdmScheduleChangeMiss <-
    as.numeric(reopenAttribute(html, "tdmScheduleChangeMiss", "data-from"))
  entries$tdmScheduleCourse <- grepl('<input[^>]*id="tdmScheduleCourse"[^>]*checked', html)
  entries
}

# The doses a result names, in the order it gives them
reopenDoses <- function(html) {
  if (length(html) != 1) return(character(0))
  regmatches(html, gregexpr("[0-9.]+ mg/day PO", html))[[1]]
}

test_that("the helpers read the form", {
  html <- paste0(
    '<label class="control-label" id="tdmScheduleStart-label" for="tdmScheduleStart">Start (days)</label>',
    '<input id="tdmScheduleStart" type="text" class="form-control" value="28"/>',
    '<input class="js-range-slider" id="tdmScheduleLevels" data-min="0" data-from="9"/>',
    '<select class="form-control" id="tdmScheduleUnits"><option value="mg PO bid">a</option>\n',
    '<option value="mg/day PO" selected>b</option></select>',
    '<select id="tdmScheduleMetric"><option value="curve" selected>c</option></select>',
    '<input id="tdmScheduleCourse" type="checkbox" class="shiny-input-checkbox"/>')
  expect_identical(reopenAttribute(html, "tdmScheduleStart"), "28")
  expect_identical(reopenAttribute(html, "tdmScheduleLevels", "data-from"), "9")
  expect_identical(reopenLabel(html, "tdmScheduleStart"), "Start (days)")
  expect_identical(reopenChosen(html, "tdmScheduleUnits"), "mg/day PO")
  expect_identical(reopenChosen(html, "tdmScheduleMetric"), "curve")
  expect_true(is.na(reopenAttribute(html, "tdmScheduleHoldTo")))
  entries <- reopenEntries(html)
  expect_identical(entries$tdmScheduleLevels, 9)
  expect_false(entries$tdmScheduleCourse)
  expect_true(reopenEntries(sub('checkbox"', 'checkbox" checked="checked"', html))$tdmScheduleCourse)
  expect_identical(reopenDoses("From 28: 275 mg/day PO ; From 91: 300 mg/day PO"),
                   c("275 mg/day PO", "300 mg/day PO"))
})

test_that("opened again after the Time units change, the form is in the new unit and is read as shown", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, reopenInputs("days", maximum = 182 * MINS_PER_DAY))
    setDoseTable(reopenTable(), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = list(rows = list(list("amiodarone", "28", "2.8"),
                                                    list("", "", "")),
                                        tag = "days/relative", seq = 1))
    session$elapse(2000)

    # In days: the level at day 28, the target held to day 182
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "amiodarone")
    days <- as.character(output$tdmScheduleForm$html)
    expect_identical(reopenLabel(days, "tdmScheduleStart"), "Start (days)")
    expect_identical(reopenLabel(days, "tdmScheduleHoldTo"), "Hold it to (days)")
    expect_identical(reopenAttribute(days, "tdmScheduleStart"), "28")
    expect_identical(reopenAttribute(days, "tdmScheduleMaintenance"), "119")
    expect_identical(reopenAttribute(days, "tdmScheduleReachBy"), "49")
    expect_identical(reopenAttribute(days, "tdmScheduleHoldTo"), "182")
    do.call(session$setInputs, reopenEntries(days))
    session$setInputs(tdmScheduleSuggest = 1)
    inDays <- as.character(output$tdmScheduleResult$html)
    expect_true(length(reopenDoses(inDays)) > 0)

    # The dialog is closed, the Time units set to weeks, the dialog opened
    # again for the same drug
    session$setInputs(timeUnits = "weeks", maximum = as.character(26 * MINS_PER_WEEK))
    session$flushReact()
    expect_identical(unname(doseTableFormat()[["unit"]]), "weeks")
    session$setInputs(tdmScheduleOpen = 2)
    session$flushReact()
    weeks <- as.character(output$tdmScheduleForm$html)
    for (field in c("tdmScheduleStart", "tdmScheduleMaintenance", "tdmScheduleReachBy",
                    "tdmScheduleHoldTo", "tdmScheduleAucFrom"))
      expect_match(reopenLabel(weeks, field), "(weeks)", fixed = TRUE)
    expect_false(grepl("(days)", weeks, fixed = TRUE))
    # The same times, as weeks
    expect_identical(reopenAttribute(weeks, "tdmScheduleStart"), "4")
    expect_identical(reopenAttribute(weeks, "tdmScheduleMaintenance"), "17")
    expect_identical(reopenAttribute(weeks, "tdmScheduleReachBy"), "7")
    expect_identical(reopenAttribute(weeks, "tdmScheduleHoldTo"), "26")
    expect_match(reopenText(weeks), "Fitted to 1 measured level; the last at 4.", fixed = TRUE)
    # Opening it clears the earlier result
    expect_null(output$tdmScheduleResult)

    # The form as shown is taken, and gives the schedule it gave in days:
    # read as weeks, the form of the first opening held the target to week
    # 182, past the end of any plot, and was refused
    do.call(session$setInputs, reopenEntries(weeks))
    session$setInputs(tdmScheduleSuggest = 2)
    expect_false(is.null(output$tdmScheduleResult))
    inWeeks <- as.character(output$tdmScheduleResult$html)
    expect_identical(reopenDoses(inWeeks), reopenDoses(inDays))
  })
})

test_that("a session that was in weeks from the start shows the same form", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  forms <- list()
  for (from in c("days", "weeks")) {
    shiny::testServer(app_server, {
      do.call(session$setInputs,
              reopenInputs(from, maximum = if (from == "days") 182 * MINS_PER_DAY
                                           else 26 * MINS_PER_WEEK))
      setDoseTable(reopenTable(), timeFormat(from, "relative"))
      session$flushReact()
      session$setInputs(bayesTable = list(rows = list(list("amiodarone",
                                                           if (from == "days") "28" else "4", "2.8"),
                                                      list("", "", "")),
                                          tag = paste0(from, "/relative"), seq = 1))
      session$elapse(2000)
      session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "amiodarone")
      if (from == "days") {
        session$setInputs(timeUnits = "weeks", maximum = as.character(26 * MINS_PER_WEEK))
        session$flushReact()
        session$setInputs(tdmScheduleOpen = 2)
        session$flushReact()
      }
      forms[[from]] <<- as.character(output$tdmScheduleForm$html)
    })
  }
  expect_true(nzchar(forms$weeks))
  expect_identical(forms$days, forms$weeks)
})

test_that("a level entered between two openings is in the second form", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, reopenInputs("days", maximum = 182 * MINS_PER_DAY))
    setDoseTable(reopenTable(), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "amiodarone")
    none <- as.character(output$tdmScheduleForm$html)
    expect_match(reopenText(none), "No measured level of amiodarone", fixed = TRUE)
    start <- reopenAttribute(none, "tdmScheduleStart")

    session$setInputs(bayesTable = list(rows = list(list("amiodarone", "28", "2.8"),
                                                    list("", "", "")),
                                        tag = "days/relative", seq = 1))
    session$elapse(2000)
    session$setInputs(tdmScheduleOpen = 2)
    session$flushReact()
    one <- as.character(output$tdmScheduleForm$html)
    expect_match(reopenText(one), "Fitted to 1 measured level; the last at 28.", fixed = TRUE)
    expect_false(grepl("No measured level", one, fixed = TRUE))
    expect_identical(reopenAttribute(one, "tdmScheduleStart"), "28")
    expect_false(identical(start, "28"))

    # A dose changed between two openings is in the next form too: the
    # start with no level follows the doses given
    session$setInputs(bayesTable = list(rows = list(list("", "", "")),
                                        tag = "days/relative", seq = 2))
    session$elapse(2000)
    later <- reopenTable()
    later[2, ] <- list("amiodarone", "40", "400", "mg/day PO")
    setDoseTable(later, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 3)
    session$flushReact()
    moved <- as.character(output$tdmScheduleForm$html)
    expect_match(reopenText(moved), "No measured level of amiodarone", fixed = TRUE)
    expect_false(identical(reopenAttribute(moved, "tdmScheduleStart"), start))
  })
})

test_that("the form is not built again while the dialog stays open", {
  # What it shows is read once, as the dialog opens: built again behind an
  # open dialog, the form would lose what had been typed in it
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, reopenInputs("days", maximum = 182 * MINS_PER_DAY))
    setDoseTable(reopenTable(), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 1, tdmScheduleDrug = "amiodarone")
    open <- as.character(output$tdmScheduleForm$html)
    expect_true(nzchar(open))
    session$setInputs(bayesTable = list(rows = list(list("amiodarone", "28", "2.8"),
                                                    list("", "", "")),
                                        tag = "days/relative", seq = 1))
    session$elapse(2000)
    session$setInputs(tdmScheduleStart = "30", tdmScheduleHoldTo = "100")
    session$flushReact()
    expect_identical(as.character(output$tdmScheduleForm$html), open)
    # Nor for anything else it shows: the doses, the Time units, the plot's
    # length.  A dialog covers the page, so a user changes none of these
    # while it is open; the form must not depend on that.
    later <- reopenTable()
    later[2, ] <- list("amiodarone", "40", "400", "mg/day PO")
    setDoseTable(later, timeFormat("days", "relative"))
    session$flushReact()
    expect_identical(as.character(output$tdmScheduleForm$html), open)
    session$setInputs(timeUnits = "weeks", maximum = as.character(26 * MINS_PER_WEEK))
    session$flushReact()
    expect_identical(unname(doseTableFormat()[["unit"]]), "weeks")
    expect_identical(as.character(output$tdmScheduleForm$html), open)
  })
})

test_that("the form is for the drug the dialog opens on, then for the one chosen in it", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shiny::testServer(app_server, {
    do.call(session$setInputs, reopenInputs("days", maximum = 28 * MINS_PER_DAY))
    two <- reopenTable()
    two[2, ] <- list("vancomycin", "0", "1000", "mg bid")
    setDoseTable(two, timeFormat("days", "relative"))
    session$flushReact()
    forDrug <- function(drug)
      grepl(paste0("No measured level of ", drug), reopenText(as.character(output$tdmScheduleForm$html)),
            fixed = TRUE)

    # Asked for, the dialog opens on amiodarone, the first of its list, and
    # its form is built before the browser has said what the list shows
    session$setInputs(tdmScheduleOpen = 1)
    session$flushReact()
    expect_true(forDrug("amiodarone"))
    first <- as.character(output$tdmScheduleForm$html)
    session$setInputs(tdmScheduleDrug = "amiodarone")
    expect_identical(as.character(output$tdmScheduleForm$html), first)

    # Another drug chosen in the open dialog
    session$setInputs(tdmScheduleDrug = "vancomycin")
    expect_true(forDrug("vancomycin"))
    expect_false(forDrug("amiodarone"))

    # Opened again, the list shows amiodarone again, and so does the form,
    # while the server still holds the last choice
    session$setInputs(tdmScheduleOpen = 2)
    session$flushReact()
    expect_identical(input$tdmScheduleDrug, "vancomycin")
    expect_true(forDrug("amiodarone"))
    expect_identical(as.character(output$tdmScheduleForm$html), first)
    session$setInputs(tdmScheduleDrug = "amiodarone")
    expect_identical(as.character(output$tdmScheduleForm$html), first)
  })
})

test_that("the dialog is shown once its form is built, and with no earlier result", {
  # A browser draws an output it is handed again with the last value it was
  # sent, so what it has been sent when the dialog arrives is what the dialog
  # shows first.  Here the dialog is caught as it is shown, and the two
  # outputs read as they stand then (the browser's side is
  # tests/playwright/schedule-reopen.test.js).
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  shownWith <- list()
  local_mocked_bindings(showModal = function(ui, session = shiny::getDefaultReactiveDomain()) {
    # the app's other dialogs (the startup menu) are not this one
    if (!grepl("tdmScheduleForm", as.character(ui), fixed = TRUE)) return(invisible(NULL))
    form <- session$getOutput("tdmScheduleForm")
    shownWith[[length(shownWith) + 1]] <<-
      list(form = if (is.null(form)) "" else as.character(form$html),
           result = is.null(session$getOutput("tdmScheduleResult")))
    invisible(NULL)
  })
  shiny::testServer(app_server, {
    do.call(session$setInputs, reopenInputs("days", maximum = 182 * MINS_PER_DAY))
    setDoseTable(reopenTable(), timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = list(rows = list(list("amiodarone", "28", "2.8"),
                                                    list("", "", "")),
                                        tag = "days/relative", seq = 1))
    session$elapse(2000)
    session$setInputs(tdmScheduleOpen = 1)
    session$flushReact()
    session$setInputs(tdmScheduleDrug = "amiodarone")
    days <- as.character(output$tdmScheduleForm$html)
    do.call(session$setInputs, reopenEntries(days))
    session$setInputs(tdmScheduleSuggest = 1)
    expect_false(is.null(output$tdmScheduleResult))

    session$setInputs(timeUnits = "weeks", maximum = as.character(26 * MINS_PER_WEEK))
    session$flushReact()
    session$setInputs(tdmScheduleOpen = 2)
    session$flushReact()
  })
  dialogs <- shownWith
  expect_length(dialogs, 2)
  # the first showing: its form is there, for the drug the dialog opens on
  expect_identical(reopenLabel(dialogs[[1]]$form, "tdmScheduleStart"), "Start (days)")
  expect_true(dialogs[[1]]$result)
  # the second: the form of this showing, and the result of the last cleared
  expect_identical(reopenLabel(dialogs[[2]]$form, "tdmScheduleStart"), "Start (weeks)")
  expect_identical(reopenAttribute(dialogs[[2]]$form, "tdmScheduleHoldTo"), "26")
  expect_true(dialogs[[2]]$result)
})

test_that("the form and the result are built when asked for, not when next on screen", {
  # Left to wait for the browser to report them on screen, they are built
  # after the dialog is shown, which is too late (above).  A test session has
  # no screen, so this holds only that both are told not to wait.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  told <- list()
  local_mocked_bindings(outputOptions = function(x, name, ...) {
    told[[name]] <<- list(...)
    invisible(NULL)
  })
  shiny::testServer(app_server, {
    session$flushReact()
  })
  expect_identical(told$tdmScheduleForm, list(suspendWhenHidden = FALSE))
  expect_identical(told$tdmScheduleResult, list(suspendWhenHidden = FALSE))
})
