# Gemini's (Antigravity) round-6 UI audit, 2026-12-03, of 7ff1944: the
# findings in app_server() and the scenarios, each reproduced on 8ae3e23f
# before it was fixed.  Drafted by Claude Code, 2026-12-04.

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

auditInputs <- list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
  plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "solid",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 50, ageUnit = "1",
  sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
  bayesPKVariability = 25, bayesResidualVariability = 5
)

# A session with propofol given 100 mg and fentanyl 50 mcg applied, and a
# ketamine row typed into the dose grid and not applied; records the
# notifications and the modal messages the server sends
auditStart <- function(session) {
  log <- new.env()
  log$notes <- character(0)
  log$modal <- character(0)
  session$sendNotification <- function(type, message) {
    if (identical(type, "show")) log$notes <- c(log$notes, as.character(message$html))
  }
  session$sendModal <- function(type, message) log$modal <- c(log$modal, type)
  do.call(session$setInputs, auditInputs)
  dt <- doseTableInit[c(1, 7:12), ]
  dt[1, ] <- list("propofol", "0", "100", "mg")
  dt[2, ] <- list("fentanyl", "0", "50", "mcg")
  session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
  session$flushReact()
  draft <- session$env$doseTableDraft()
  draft[3, ] <- list("ketamine", "5", "20", "mg")
  session$env$doseTableHistory()$do(draft)
  session$flushReact()
  log
}

test_that("Delete All Doses keeps the dose grid's unapplied edits (U-01)", {
  shiny::testServer(app_server, {
    log <- auditStart(session)
    committed <- doseTable()
    DrugTimeUnits(list(drug = "fentanyl"))
    showEditDrugModal("fentanyl")
    log$modal <- character(0)

    # the Edit doses dialog's button is refused, the dialog stays open
    session$setInputs(deleteAllDosesBtn = 1)
    expect_identical(doseTable(), committed)
    expect_equal(doseTableDraft()$Drug[3], "ketamine")
    expect_true(doseTableHistory()$can_undo)
    expect_true(any(grepl("have not been applied", log$notes)))
    expect_false("remove" %in% log$modal)

    # a confirmation opened before the edit is refused too, and stays open
    log$notes <- character(0)
    session$setInputs(confirmDeleteAllDoses = 1)
    expect_identical(doseTable(), committed)
    expect_equal(doseTableDraft()$Drug[3], "ketamine")
    expect_true(any(grepl("have not been applied", log$notes)))
    expect_false("remove" %in% log$modal)

    # once applied, the confirmation deletes and closes
    session$setInputs(dosetable_apply = 1)
    session$flushReact()
    session$setInputs(confirmDeleteAllDoses = 2)
    expect_false("fentanyl" %in% doseTable()$Drug)
    expect_true("ketamine" %in% doseTable()$Drug)
    expect_true("remove" %in% log$modal)
  })
})

test_that("Edit doses stays open when its write is refused (U-01)", {
  shiny::testServer(app_server, {
    log <- auditStart(session)
    committed <- doseTable()
    DrugTimeUnits(list(drug = "fentanyl"))
    showEditDrugModal("fentanyl")
    log$modal <- character(0)
    session$setInputs(
      editPriorDosesTable = tableGridInputValue(list(list(FALSE, "0", "75", "mcg")), tag = "fentanyl"),
      editDosesOK = 1)
    expect_identical(doseTable(), committed)
    expect_true(any(grepl("have not been applied", log$notes)))
    expect_false("remove" %in% log$modal)
    expect_equal(doseTableDraft()$Drug[3], "ketamine")

    # applied, the same Apply writes and closes
    session$setInputs(dosetable_apply = 1)
    session$flushReact()
    session$setInputs(editDosesOK = 2)
    expect_true(any(doseTable()$Drug == "fentanyl" & doseTable()$Dose == "75"))
    expect_true("remove" %in% log$modal)
  })
})

test_that("Suggest Dosing stays open when refused, and asks before it fits (U-01)", {
  fitted <- 0
  local_mocked_bindings(suggest = function(...) { fitted <<- fitted + 1; NULL })
  shiny::testServer(app_server, {
    log <- auditStart(session)
    committed <- doseTable()
    log$modal <- character(0)
    session$setInputs(targetDrug = "propofol", targetEndTime = "60",
                      targetTableHTML = tableGridInputValue(
                        c(list(list("0", 3)), rep(list(list("", "")), 5))))
    session$setInputs(targetOK = 1)
    # refused before the regression runs, the dialog left open
    expect_equal(fitted, 0)
    expect_identical(doseTable(), committed)
    expect_true(any(grepl("have not been applied", log$notes)))
    expect_false("remove" %in% log$modal)

    # applied: suggest() runs, finds nothing to suggest (mocked), and the
    # dialog stays open with its targets, where it closed first
    session$setInputs(dosetable_apply = 1)
    session$flushReact()
    log$notes <- character(0)
    session$setInputs(targetOK = 2)
    expect_equal(fitted, 1)
    expect_true(any(grepl(SUGGEST_NO_TARGETS_MESSAGE, log$notes, fixed = TRUE)))
    expect_false("remove" %in% log$modal)
  })
})

test_that("Reset to normal unticks the pH-stat display (P-01)", {
  shiny::testServer(app_server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    do.call(session$setInputs, auditInputs)
    session$setInputs(phStat = TRUE)
    session$setInputs(phStatYes = 1)
    expect_true(phStat())
    session$setInputs(physiologyReset = 1)
    expect_identical(sent$phStat$value, FALSE)
    # and the browser's untick asks nothing: no question is pending
    session$setInputs(phStat = FALSE)
    expect_false(phStat())
    expect_false(phStatAsked())
  })
})

test_that("loading a scenario replaces every Graph Option (P-01)", {
  session <- shiny::MockShinySession$new()
  sent <- list()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
  lockBinding("sendInputMessage", session)
  applyHelpScenario(session, helpScenarioById("propofol-bolus"),
                    shiny::reactiveVal(doseTableInit), shiny::reactiveVal(eventTableInit))
  for (id in c("showAdaptation", "showBloodGases", "phStat", "showEffect", OPIOID_RECEPTOR_INPUT))
    expect_identical(sent[[id]]$value, FALSE, info = id)
  expect_equal(as.numeric(sent[[OPIOID_SENSITIVITY_INPUT]]$value), OPIOID_SENSITIVITY_DEFAULT)
  expect_equal(as.numeric(sent[[BUPRENORPHINE_OFFSET_INPUT]]$value), BUPRENORPHINE_OFFSET_DEFAULT)
  # a scenario may set them, and the check holds them to their controls
  s <- helpScenario("x", "x", HELP_SCENARIO_GROUPS[1], "x",
                    doses = helpDoses(c("propofol", 0, 100, "mg")),
                    showEffect = TRUE, buprenorphineOffset = 2)
  sent <- list()
  applyHelpScenario(session, s, shiny::reactiveVal(doseTableInit), shiny::reactiveVal(eventTableInit))
  expect_identical(sent$showEffect$value, TRUE)
  expect_equal(as.numeric(sent[[BUPRENORPHINE_OFFSET_INPUT]]$value), 2)
  bad <- helpScenario("x", "x", HELP_SCENARIO_GROUPS[1], "x",
                      doses = helpDoses(c("propofol", 0, 100, "mg")), buprenorphineOffset = 3)
  expect_true(any(grepl("buprenorphineOffset", helpScenarioCheck(bad))))
})

test_that("the Visualizer says it shows the applied dose table (V-07)", {
  shiny::testServer(app_server, {
    log <- auditStart(session)
    launched <- 0
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "stanpumpR-viewer-run")) launched <<- launched + 1
    }
    session$setInputs(openViewerDrug = list(token = "t1", drug = "propofol"))
    expect_true(any(grepl(VIEWER_UNAPPLIED_MESSAGE, log$notes, fixed = TRUE)))
    # not blocked: the run is still sent
    expect_equal(launched, 1)

    # with nothing unapplied, nothing is said
    session$setInputs(dosetable_apply = 1)
    session$flushReact()
    log$notes <- character(0)
    session$setInputs(openViewerDrug = list(token = "t2", drug = "propofol"))
    expect_false(any(grepl(VIEWER_UNAPPLIED_MESSAGE, log$notes, fixed = TRUE)))
    expect_equal(launched, 2)
  })
})

.sprglobals$config <- oldConfig

# Shafer, 2026-12-04: with every event deleted the Events panel stayed drawn
test_that("deleting the last event unticks the Events panel", {
  shiny::testServer(app_server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    session$setInputs(addedPlots = PLOT_ID_EVENTS)
    eventTable(eventTableRows(10, "Physiology", physiologyEventEncode(c(temperature = 32))))
    session$flushReact()
    expect_null(sent$addedPlots)
    session$setInputs(confirmDeleteAllEvents = 1)
    expect_equal(nrow(eventTable()), 0)
    expect_false(PLOT_ID_EVENTS %in% unlist(sent$addedPlots$value))
    expect_false(is.null(sent$addedPlots))
  })
})

# Devin's review of PR 1192: an observer of the event table also fired on a
# scenario's load and sent the earlier selection back over the scenario's own
test_that("a scenario without events keeps its own Additional plots", {
  shiny::testServer(app_server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    session$setInputs(addedPlots = PLOT_ID_EVENTS)
    eventTable(eventTableRows(10, "Physiology", physiologyEventEncode(c(temperature = 32))))
    session$flushReact()
    s <- helpScenarioById("opioid-mac-interaction")
    applyHelpScenario(session, s, doseTable, eventTable)
    session$flushReact()
    expect_equal(nrow(eventTable()), 0)
    expect_true(PLOT_ID_MEAC %in% unlist(sent$addedPlots$value))
  })
})
