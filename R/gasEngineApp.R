# GasEngineR, the real-time gas simulator (Steven L. Shafer, 2026-12-07):
# the anesthesia machine screen is the controlling screen, the physiology
# panel beside it, and the 2D and 3D views open from the machine screen in
# windows of their own, all playing in step.  It is a second app of this
# package, with its own address, and the session behind it is
# R/gasEngineLive.R, on stanpumpR's own gas engine.
#
# The page shows the Visualizer (inst/www/stanpumpR-viewer.html) in a frame,
# its machine screen, and inst/www/gas-engine.js carries the messages between
# the two: the run, its extensions and the time to seek to, to the frame; the
# settings the machine screen changes, its requests for more, and the time
# shown when the physiology is applied, to the server.

#' Run GasEngineR, the real-time gas simulator
#'
#' The anesthesia machine screen of stanpumpR's Visualizer, whose flowmeters,
#' vaporizers and ventilator are set while the case runs in real time (or
#' faster), with a panel of physiology beside it.  The 2D and 3D views open
#' from the machine screen and play in step.  It runs stanpumpR's own gas
#' engine.
#'
#' A stanpumpR link opens a case in it: the patient, the gas rows of the
#' dose table and the physiology events.  Its \emph{Open in stanpumpR}
#' button writes the case up to the time shown as a stanpumpR link.
#'
#' @param stanpumpRUrl stanpumpR's address, which that button opens
#' @param ... passed to \code{shiny::shinyApp()}'s options
#' @returns a Shiny app object
#' @export
run_gas_app <- function(stanpumpRUrl = "https://stanpumpr.io/", ...)
{
  shiny::addResourcePath("stanpumpr-assets", system.file("www", package = "stanpumpR"))
  server <- function(input, output, session) gasEngineServer(input, output, session, stanpumpRUrl)
  shiny::shinyApp(gasEngineUI(), server, options = list(...))
}

#' GasEngineR's page
#' @keywords internal
gasEngineUI <- function()
{
  shiny::fluidPage(
    title = "GasEngineR",
    shiny::tags$head(
      shiny::tags$script(src = "stanpumpr-assets/gas-engine.js"),
      shiny::tags$style(shiny::HTML(paste(
        "body { background: #0e1a24; color: #e6edf5; margin: 0; }",
        ".gas-shell { display: flex; gap: 12px; height: 100vh; padding: 8px; box-sizing: border-box; }",
        ".gas-main { flex: 1; min-width: 0; }",
        ".gas-main iframe { width: 100%; height: 100%; border: 0; border-radius: 8px; }",
        # (Bootstrap's 15 px either side of the page taken back, and nothing
        # wider than the panel scrolls it sideways; Gemini's GasEngineR
        # audit, G6-01 and G6-04)
        ".container-fluid { padding-left: 0; padding-right: 0; }",
        ".gas-side { width: 290px; overflow-y: auto; overflow-x: hidden; font-size: 13px; }",
        ".gas-side .selectize-input input::placeholder { color: #8a9cb0; }",
        ".gas-side .selectize-control.single .selectize-input::after { border-top-color: #8a9cb0; }",
        ".gas-side h3 { font-size: 15px; margin: 10px 0 4px; }",
        ".gas-side .form-control, .gas-side .selectize-input { background: #1b2a38; color: #e6edf5; }",
        ".gas-side .small { color: #8a9cb0; }",
        ".gas-turn { display: none; }",
        # A control moved and not yet applied, and Apply, are marked
        # (Richard Epstein, 2026-12-09: nothing said a change was pending)
        ".gas-side .gas-pending { outline: 2px solid #f2c14e; outline-offset: 2px; border-radius: 4px; }",
        "#gasApply.gas-pending { background: #f2c14e; color: #111; border-color: #f2c14e; animation: gaspulse 1s ease-in-out infinite alternate; }",
        "@keyframes gaspulse { from { box-shadow: 0 0 0 0 rgba(242,193,78,0.8); } to { box-shadow: 0 0 0 6px rgba(242,193,78,0); } }",
        "@media (prefers-reduced-motion: reduce) { #gasApply.gas-pending { animation: none; } }",
        # A tablet: a narrower panel.  A phone (step 13): the machine above,
        # as wide as the screen at the machine's own proportions with room for
        # the Visualizer's controls, and the panel below it, to scroll to
        # A phone held sideways keeps the panel beside the machine, as the help
        # says, where one 760 px wide or less put it below (Gemini's GasEngineR
        # audit, G6-01); held upright, the machine's height leaves room for the
        # corner's buttons and the Visualizer's controls, which wrap to three
        # rows there (64 px left the machine 185 px high on a 390 px phone)
        "@media (max-width: 1000px) and (orientation: landscape) { .gas-side { width: 240px; } }",
        "@media (max-width: 760px) and (orientation: landscape) { .gas-shell { padding: 4px; gap: 6px; } .gas-side { width: 200px; } }",
        paste("@media (max-width: 1000px) and (orientation: portrait) {",
              ".gas-shell { flex-direction: column; height: auto; min-height: 100vh; padding: 4px; gap: 8px; }",
              ".gas-main { flex: none; width: 100%; height: calc(100vw * 2 / 3 + 150px); min-height: 300px; }",
              ".gas-side { width: auto; overflow: visible; padding: 0 6px 24px; }",
              "}"),
        "@media (max-width: 760px) and (orientation: portrait) { .gas-turn { display: block; } }",
        sep = "\n")))
    ),
    shiny::div(class = "gas-shell",
      shiny::div(class = "gas-main", shiny::uiOutput("gasViewerFrame", style = "height: 100%;")),
      shiny::div(class = "gas-side",
        shiny::h3("GasEngineR"),
        shiny::p(class = "small gas-turn", "Turn the phone sideways for a larger machine."),
        shiny::p(class = "small",
                 "Set the flowmeters, the vaporizer and the ventilator with the blue \u25b2 \u25bc buttons on the machine. ",
                 "The case runs in real time; Pause and the speed are under the screen. ",
                 "The 3D, Graphs and tile buttons open the other views in windows that play in step."),
        shiny::h3("Teaching cases"),
        shiny::selectInput("gasCase", NULL, gasLiveCaseChoices(), width = "100%"),
        shiny::uiOutput("gasCaseSummary"),
        shiny::actionButton("gasCaseOpen", "Open this case"),
        shiny::h3("Patient"),
        shiny::numericInput("gasWeight", "Weight (kg)", 70, min = 1, max = 250),
        shiny::numericInput("gasHeight", "Height (cm)", 170, min = 40, max = 230),
        shiny::numericInput("gasAge", "Age (years)", 40, min = 0, max = 100),
        shiny::selectInput("gasSex", "Sex", c(Male = "male", Female = "female")),
        shiny::checkboxInput("gasAdjustToFFM", "Adjust weight to fat-free mass", TRUE),
        # The patient is the case's: the fields are locked while it runs, and
        # a new patient is a new case (Shafer, 2026-12-09, on Richard
        # Epstein's review: "the patient covariates should be locked")
        shiny::p(class = "small gas-patient-locked", "The case runs on this patient. ",
                 "A different patient is a new case."),
        shiny::actionButton("gasEditPatient", "Change the patient"),
        shiny::actionButton("gasRestart", "Start a new case with this patient", style = "display: none;"),
        shiny::tags$button(id = "gasToStanpumpR", type = "button", class = "btn btn-default",
                           style = "margin-top: 6px;", "Open in stanpumpR"),
        shiny::p(class = "small", "The case to the time shown, as a stanpumpR plot."),
        shiny::tags$button(id = "gasShare", type = "button", class = "btn btn-default",
                           "Copy a link to this case"),
        shiny::tags$input(id = "gasShareLink", type = "text", readonly = NA, class = "form-control",
                          `aria-label` = "Link to this case", style = "display: none; margin-top: 6px;",
                          `data-shiny-no-bind-input` = NA),
        shiny::p(class = "small", "The case to the time shown, opening there, for anyone to open in GasEngineR."),
        shiny::h3("Units"),
        shiny::checkboxInput(INTERNATIONAL_UNITS_INPUT, INTERNATIONAL_UNITS_LABEL, FALSE),
        shiny::p(class = "small",
                 "Partial pressures in kPa rather than mmHg, and the hemoglobin in g/L, ",
                 "on the machine screen, the graphs and this panel. It changes only what is shown."),
        shiny::h3("Physiology"),
        gasLiveControlInputs(),
        shiny::actionButton("gasApply", "Apply at the time shown"),
        shiny::p(class = "small gas-pending-note", style = "display: none;",
                 "Not yet applied: click Apply to make the highlighted change."),
        shiny::p(class = "small", "A change applies from the time the machine shows. ",
                 "The altitude and the I:E ratio are the whole case's: a change runs the case again from the start. ",
                 "Changing a setting at an earlier time (move the time bar back) ",
                 "starts the case again from there."),
        shiny::uiOutput("gasStatus"),
        shiny::p(class = "small", style = "margin-top: 16px;",
                 "An advisory simulator intended to facilitate perioperative patient care, teaching ",
                 "and research. It does not control drug delivery, has not been reviewed or cleared by ",
                 "any regulatory agency, and how its predictions apply to a patient is a matter of ",
                 "clinical judgment.")
      )
    )
  )
}

# The physiology panel's controls: the event field each sets, its scale
# (the shunt is shown in per cent) and the slider's range and step (a
# function, the constants it reads being defined in files collated later)
# `international`: the units used outside the United States
# (R/internationalUnits.R).  Only the hemoglobin moves -- its scale IS the
# conversion, the mechanism the shunt and the dead space already use, so the
# panel reads and writes g/L without a second conversion anywhere -- and the
# bicarbonate's mEq/L is relabelled mmol/L, the same number.
gasLiveControls <- function(international = FALSE) list(
  gasCardiac = list(field = "cardiac", label = "Cardiac output (multiple of normal)",
                    scale = 1, min = 0.25, max = 2, step = 0.05),
  gasTemperature = list(field = "temperature", label = "Body temperature (&deg;C)",
                        scale = 1, min = PHYSIOLOGY_TEMPERATURE_MIN,
                        max = PHYSIOLOGY_TEMPERATURE_MAX, step = 0.5),
  gasAltitude = list(field = "altitude", label = "Altitude (m), for the whole case",
                     scale = 1, min = ALTITUDE_MIN, max = ALTITUDE_MAX, step = 100),
  gasHaemoglobin = local({
    u <- labUnit("haemoglobin", international)
    list(field = "haemoglobin", label = sprintf("Hemoglobin (%s)", u$unit),
         scale = u$factor, min = HAEMOGLOBIN_MIN * u$factor, max = HAEMOGLOBIN_MAX * u$factor,
         step = if (isTRUE(international)) 5 else HAEMOGLOBIN_STEP)
  }),
  gasMetabolism = list(field = "metabolism", label = "Metabolism (multiple of normal)",
                       scale = 1, min = GAS_METABOLISM_MIN, max = GAS_METABOLISM_MAX, step = 0.1),
  gasShunt = list(field = "shunt", label = "Shunt (%)", scale = 100, min = 0, max = 50, step = 1),
  # the two stanpumpR's Physiology panel has for a ventilated patient
  # (R/physiology.R), so a case carried either way keeps them (step 6)
  gasRQ = list(field = "respiratoryQuotient", label = "Respiratory quotient",
               scale = 1, min = GAS_RQ_MIN, max = GAS_RQ_MAX, step = GAS_RQ_STEP),
  gasBicarbonate = list(field = "bicarbonate",
                        label = labLabel("Bicarbonate", "bicarbonate", international),
                        scale = 1, min = GAS_BICARBONATE_MIN, max = GAS_BICARBONATE_MAX,
                        step = GAS_BICARBONATE_STEP),
  # the dead space, percent of each breath (gasDeadSpace(); 2026-12-07)
  gasDeadSpace = list(field = "deadSpace", label = "Dead space (% of each breath)",
                      scale = 100, min = 100 * GAS_DEAD_SPACE_MIN, max = 100 * GAS_DEAD_SPACE_MAX,
                      step = 100 * GAS_DEAD_SPACE_STEP),
  gasEndobronchial = list(field = "endobronchial", label = "Endobronchial intubation",
                          scale = 1, min = 0, max = 1, step = 1))

gasLiveControlInputs <- function(international = FALSE)
{
  normal <- gasLiveControlValues(physiologyEventNormal(), international)
  c(lapply(names(gasLiveControls(international)), function(id) {
    k <- gasLiveControls(international)[[id]]
    if (id == "gasEndobronchial") shiny::checkboxInput(id, k$label, FALSE)
    else shiny::sliderInput(id, shiny::HTML(k$label), k$min, k$max, normal[[id]], step = k$step)
  }),
  # One setting for the whole run, as in stanpumpR (gasInspiratoryFraction())
  list(shiny::selectInput("gasIE", "I:E ratio",
                          stats::setNames(unname(GAS_IE_RATIOS), names(GAS_IE_RATIOS)),
                          selected = GAS_IE_DEFAULT)))
}

# A physiology event's settings as the controls show them: scaled, held to
# each control's range and put on its step
gasLiveControlValues <- function(event, international = FALSE)
  vapply(names(gasLiveControls(international)), function(id) {
    k <- gasLiveControls(international)[[id]]
    v <- suppressWarnings(as.numeric(event[[k$field]])) * k$scale
    if (length(v) != 1 || !is.finite(v)) v <- 0
    v <- min(max(v, k$min), k$max)
    k$min + round((v - k$min) / k$step) * k$step
  }, numeric(1))

#' The physiology event that Apply records
#'
#' The settings in force at the time shown, with only the controls the user
#' moved since the panel last showed them: an imported or earlier event's
#' setting that no control moved, or that no control has (the liver, renal
#' and GI multiples, a value past a slider's range), is kept
#' (Devin's review of PR 1209).
#'
#' @param inForce the settings in force (physiologyEventInForce())
#' @param controls the controls' values, named by input id
#' @param shown gasLiveControlValues() of the settings the panel last showed
#' @returns a named vector of PHYSIOLOGY_EVENT_FIELDS
#' @keywords internal
gasLiveAppliedSettings <- function(inForce, controls, shown, international = FALSE)
{
  out <- unlist(inForce)[PHYSIOLOGY_EVENT_FIELDS]
  for (id in names(gasLiveControls(international))) {
    k <- gasLiveControls(international)[[id]]
    v <- suppressWarnings(as.numeric(controls[[id]]))
    if (length(v) != 1 || !is.finite(v)) next
    if (abs(v - shown[[id]]) >= k$step / 2) out[[k$field]] <- v / k$scale
  }
  out
}

#' GasEngineR's server
#' @keywords internal
gasEngineServer <- function(input, output, session, stanpumpRUrl = "https://stanpumpr.io/")
{
  token <- paste(sample(c(letters, 0:9), 20, replace = TRUE), collapse = "")
  output$gasViewerFrame <- shiny::renderUI(shiny::tags$iframe(
    id = "gasViewer", `data-token` = token, title = "Anesthesia machine",
    # the four panes fill the screen (Panes, tools/viewer/src/companions.js)
    allow = "fullscreen",
    src = paste0("stanpumpr-assets/stanpumpR-viewer.html?t=", token, "&view=machine&tile=1")))
  live <- NULL
  status <- shiny::reactiveVal(NULL)
  output$gasStatus <- shiny::renderUI({
    x <- status()
    if (is.null(x)) NULL else shiny::div(class = "alert alert-warning", style = "margin-top: 10px;", x)
  })

  # Each run loaded afresh is numbered, and a request for the time shown
  # (Copy a link, Open in stanpumpR) names the run it was read from: one read
  # from the run before a case was opened, whose new run has not yet reached
  # the page, is dropped (CodeRabbit on PR 1217)
  generation <- 0
  gasShareCurrent <- function(x) {
    g <- if (is.list(x)) suppressWarnings(as.numeric(x$generation)) else NA
    ok <- length(g) == 1 && isTRUE(g == generation)
    if (!ok) shiny::showNotification("The case is still loading; try again in a moment.",
                                     type = "warning", duration = 5)
    ok
  }
  send <- function(x) {
    if (is.null(x)) return(invisible())
    # The page keeps the case, so a reload opens it where it was
    # (gasLiveCaseQuery(); step 7)
    # (with a run loaded afresh, the time it opens at goes in the same
    # message, so a connection lost before the run arrives cannot leave the
    # new case kept at the old run's time; CodeRabbit on PR 1212)
    if (!is.null(live)) {
      fresh <- identical(x$kind, "load")
      at <- if (isTRUE(x$pause)) 60 * x$stopped else if (is.null(x$seek)) 0 else 60 * x$seek
      session$sendCustomMessage("gas-case", list(token = token, query = gasLiveCaseQuery(live),
                                                 t = if (fresh) at else NULL))
    }
    # The hypoxia stop is said on the machine screen, from the time it is
    # reached (machine.js: stopBox); in the panel it stayed while the case
    # was played again from before it (Richard Epstein, 2026-12-09)
    status(NULL)
    # Stopped where it started: the message alone
    if (is.null(x$run)) return(invisible())
    if (identical(x$kind, "load")) {
      generation <<- generation + 1
      lockPatient(TRUE)
    }
    session$sendCustomMessage("gas-run", list(
      token = token, kind = x$kind, run = x$run, generation = generation,
      seek = if (isTRUE(x$pause)) 60 * x$stopped else if (is.null(x$seek)) NULL else 60 * x$seek,
      pause = isTRUE(x$pause)))
  }
  attempt <- function(f) tryCatch(f(), error = function(e)
    shiny::showNotification(conditionMessage(e), type = "warning", duration = 8))
  # A stanpumpR link opens its case (R/gasEngineLink.R), read once, at the
  # first start, unless the page kept the case it was showing before a
  # reload (`ready$query`, the page's own copy of gasLiveCaseQuery(), read
  # as untrusted input as any link is), which opens at the time it was at;
  # Start again takes the patient from the inputs
  linked <- NULL
  linkRead <- FALSE
  start <- function(ready = NULL) attempt(function() {
    if (!linkRead) tryCatch({
      linkRead <<- TRUE
      kept <- if (is.list(ready) && is.character(ready$query) && length(ready$query) == 1)
        gasLiveFromLink(ready$query, local = TRUE) else NULL
      at <- 0
      search <- shiny::isolate(session$clientData$url_search)
      if (!is.null(kept)) {
        linked <<- kept
        at <- suppressWarnings(as.numeric(ready$t)) / 60
      } else {
        linked <<- gasLiveFromAddress(search)
        if (!is.null(linked) && is.null(linked$session)) {
          notes <- linked$notes
          linked <<- list(session = NULL, notes = notes)
        }
        if (!is.null(linked$case)) shiny::updateSelectInput(session, "gasCase", selected = linked$case)
        if (!is.null(linked$at)) at <- linked$at
      }
      if (!is.null(linked$session)) {
        live <<- linked$session
        showPatient(live$patient)
        out <- gasLiveStart(live, at)
        # the physiology in force at the time the case opens at, the start's
        # cap or a hypoxia stop applied (CodeRabbit on PR 1212: a case
        # reloaded at 25 minutes after a cooling at 20 showed 37 degrees)
        shownAt <- if (isTRUE(out$pause) && !is.null(out$stopped)) out$stopped else if (is.null(out$seek)) 0 else out$seek
        showPhysiology(physiologyEventInForce(live$events, shownAt), live$ieRatio)
        if (length(linked$notes) > 0)
          shiny::showNotification(paste(linked$notes, collapse = " "), type = "warning", duration = 15)
        return(send(out))
      }
      if (length(linked$notes) > 0)
        shiny::showNotification(paste(linked$notes, collapse = " "), type = "warning", duration = 15)
    }, error = function(e) {
      # A link, or the case a reload kept, that cannot be opened leaves the
      # page on a new case and says why, where it stayed on "Waiting for a
      # run" (Gemini's GasEngineR audit, G5-05)
      live <<- NULL
      shiny::showNotification(paste("The case in the link could not be opened:", conditionMessage(e),
                                    "A new case was started."), type = "warning", duration = 15)
    })
    L <- GAS_LIVE_PATIENT_LIMITS
    num <- function(x, lim, d) if (is.numeric(x) && length(x) == 1 && is.finite(x)) min(max(x, lim[1]), lim[2]) else d
    live <<- gasLiveNew(weight = num(input$gasWeight, L$weight, 70), age = num(input$gasAge, L$age, 40),
                        height = num(input$gasHeight, L$height, 170),
                        sex = if (identical(input$gasSex, "female")) "female" else "male",
                        adjustToFFM = !isFALSE(input$gasAdjustToFFM))
    # The fields show the patient the case runs on, and say where an entry
    # was held to a limit (Codex's GasEngineR audit, G3-01: 300 kg shown,
    # 250 kg run)
    showPatient(live$patient)
    held <- gasLivePatientHeld(input, live$patient)
    if (length(held) > 0)
      shiny::showNotification(paste0("Held to GasEngineR's limits: ", paste(held, collapse = ", "), "."),
                              type = "warning", duration = 10)
    # a new case starts at normal physiology
    showPhysiology(physiologyEventNormal())
    send(gasLiveStart(live))
  })

  # The Patient inputs show a case's patient
  showPatient <- function(p) {
    shiny::updateNumericInput(session, "gasWeight", value = p$weight)
    shiny::updateNumericInput(session, "gasHeight", value = p$height)
    shiny::updateNumericInput(session, "gasAge", value = p$age)
    shiny::updateSelectInput(session, "gasSex", selected = p$sex)
    shiny::updateCheckboxInput(session, "gasAdjustToFFM", value = !isFALSE(p$adjustToFFM))
  }

  # A teaching case (R/gasEngineCases.R): its summary as it is chosen, and
  # its patient, machine and physiology from 0 when it is opened
  output$gasCaseSummary <- shiny::renderUI({
    x <- gasLiveFromScenario(input$gasCase)
    if (is.null(x)) return(NULL)
    shiny::p(class = "small", x$scenario$summary, " ",
             shiny::a("Its page in stanpumpR", target = "_blank", rel = "noopener",
                      href = paste0(stanpumpRUrl, "?help=scenarios/", x$scenario$id)))
  })
  shiny::observeEvent(input$gasCaseOpen, attempt(function() {
    x <- gasLiveFromScenario(input$gasCase)
    if (is.null(x)) {
      shiny::showNotification("Choose a teaching case first.", type = "warning", duration = 5)
      return()
    }
    live <<- x$session
    showPatient(live$patient)
    showPhysiology(physiologyEventInForce(live$events, 0), live$ieRatio)
    send(gasLiveStart(live))
  }))

  shiny::observeEvent(input$gasReady, start(input$gasReady))
  # A case action clicked while a new case was still loading
  # (inst/www/gas-engine.js, actionTime())
  shiny::observeEvent(input$gasLoadingAction, shiny::showNotification(
    "The case is still loading: try again in a moment.", type = "message", duration = 4))
  # Open in stanpumpR: the page has opened a window, which this addresses
  # A request the server cannot answer sends no address, and the page closes
  # the window it opened (Gemini's GasEngineR audit, G8-01)
  shiny::observeEvent(input$gasExportAt, {
    url <- tryCatch({
      x <- input$gasExportAt
      if (is.null(live) || !is.list(x)) NULL else {
        u <- gasEngineStanpumpRLink(live, as.numeric(x$time) / 60, stanpumpRUrl)
        # a link stanpumpR's host would refuse (Gemini's GasEngineR audit,
        # G4-01: a 507-row case made a 27,389-character address)
        if (nchar(u) > MAX_BOOKMARK_URL_CHARS) {
          shiny::showNotification(paste("This case is too long to open in stanpumpR; open it at an",
                                        "earlier time."), type = "warning", duration = 10)
          NULL
        } else u
      }
    }, error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "warning", duration = 8)
      NULL
    })
    id <- tryCatch(suppressWarnings(as.numeric(input$gasExportAt$id)), error = function(e) NULL)
    session$sendCustomMessage("gas-open", list(token = token, url = url,
                                               id = if (length(id) == 1 && is.finite(id)) id else NULL))
  })
  # Copy a link to this case (step 12): the page shows and copies it
  shiny::observeEvent(input$gasShareAt, attempt(function() {
    if (is.null(live)) return()
    if (!gasShareCurrent(input$gasShareAt)) return()
    # the address GasEngineR is published at, where the deploy names it
    # (Gemini's GasEngineR audit, G5-03: a link from gasenginer.io named
    # shinyapps.io, the frame inside it), else the page's own
    base <- getOption("stanpumpR.gasEnginePublicUrl")
    if (!(is.character(base) && length(base) == 1 && grepl("^https://", base)))
      base <- gasEngineOwnAddress(session$clientData)
    if (is.null(base)) return()
    # The link carries the case, the patient among it: only to an https
    # address, or this machine's own for a local run, as the stanpumpR link
    # to GasEngineR (gasEngineUrlAccepted(); CodeRabbit on PR 1217)
    if (!gasEngineUrlAccepted(base)) {
      shiny::showNotification("A link to this case is made only where GasEngineR is served over https.",
                              type = "warning", duration = 8)
      return()
    }
    url <- gasEngineShareLink(live, as.numeric(input$gasShareAt$time) / 60, base)
    if (nchar(url) > MAX_BOOKMARK_URL_CHARS) {
      shiny::showNotification("This case is too long for a link; share it at an earlier time.",
                              type = "warning", duration = 10)
      return()
    }
    session$sendCustomMessage("gas-share", list(token = token, url = url))
  }))
  shiny::observeEvent(input$gasRestart, start())
  shiny::observeEvent(input$gasControl, {
    c <- input$gasControl
    if (is.null(live) || !is.list(c)) return()
    tryCatch(send(gasLiveSet(live, c$setting, c$value, as.numeric(c$time) / 60)), error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "warning", duration = 8)
      # The machine shows the setting in force again (CodeRabbit on PR 1208)
      if (is.character(c$setting) && length(c$setting) == 1)
        session$sendCustomMessage("gas-refuse", list(token = token, setting = c$setting,
          id = if (is.numeric(c$id) && length(c$id) == 1) c$id else NULL))
    })
  })
  # The units used outside the United States (R/internationalUnits.R): the
  # machine screen, the graphs and the hemoglobin slider follow the box.
  units <- function() internationalUnits(input[[INTERNATIONAL_UNITS_INPUT]])
  controlsOf <- function() lapply(stats::setNames(nm = names(gasLiveControls(units()))),
                                  function(id) if (id == "gasEndobronchial")
                                    as.numeric(isTRUE(input[[id]])) else input[[id]])
  # The endobronchial tube moves the shunt to its default, 50% with the tube
  # and 10% without, as stanpumpR's Physiology panel does (R/endobronchial.R;
  # CodeRabbit on PR 1208)
  shown <- gasLiveControlValues(physiologyEventNormal())
  shownTick <- shiny::reactiveVal(0)
  tubeSet <- FALSE
  # The panel shows a physiology event's settings
  showPhysiology <- function(event, ieRatio = GAS_IE_DEFAULT) {
    shiny::updateSelectInput(session, "gasIE", selected = checkIERatio(ieRatio))
    shown <<- gasLiveControlValues(event, units())
    shownTick(shiny::isolate(shownTick()) + 1)
    for (id in setdiff(names(shown), "gasEndobronchial"))
      shiny::updateSliderInput(session, id, value = shown[[id]])
    tube <- shown[["gasEndobronchial"]] > 0.5
    if (!identical(isTRUE(shiny::isolate(input$gasEndobronchial)), tube)) {
      tubeSet <<- TRUE
      shiny::updateCheckboxInput(session, "gasEndobronchial", value = tube)
    }
  }
  # Which controls differ from what the panel shows (the settings in force),
  # so the page marks them and Apply until they are applied (Richard
  # Epstein, 2026-12-09); `shownTick` reruns it when the panel is set
  shiny::observe({
    shownTick()
    differ <- Filter(function(id) {
      k <- gasLiveControls(units())[[id]]
      v <- if (id == "gasEndobronchial") as.numeric(isTRUE(input[[id]])) else suppressWarnings(as.numeric(input[[id]]))
      length(v) == 1 && is.finite(v) && abs(v - shown[[id]]) >= k$step / 2
    }, names(gasLiveControls(units())))
    ie <- tryCatch(ieRatioFromInput(input$gasIE), error = function(e) NA)
    if (!is.null(live) && is.finite(ie) && ie != live$ieRatio) differ <- c(differ, "gasIE")
    session$sendCustomMessage("gas-pending", list(token = token, ids = as.list(differ)))
  })
  # The patient's fields are locked while a case runs; Change the patient
  # opens them, and starting a new case locks them again
  lockPatient <- function(locked)
    session$sendCustomMessage("gas-patient", list(token = token, locked = isTRUE(locked)))
  shiny::observeEvent(input$gasEditPatient, lockPatient(FALSE))

  # The time shown passed a physiology event: the panel shows the physiology
  # in force there, unless its controls were moved (Gemini's GasEngineR
  # audit, G3-02)
  shiny::observeEvent(input$gasPhysiologyAt, attempt(function() {
    x <- input$gasPhysiologyAt
    if (is.null(live) || !is.list(x)) return()
    T <- suppressWarnings(as.numeric(x$time)) / 60
    if (!(length(T) == 1 && is.finite(T))) return()
    inForce <- physiologyEventInForce(live$events, T)
    controls <- controlsOf()
    if (!identical(gasLiveAppliedSettings(inForce, controls, shown, units()),
                   unlist(inForce)[PHYSIOLOGY_EVENT_FIELDS])) return()
    # (an I:E ratio chosen and not yet applied stays chosen; CodeRabbit on PR 1249)
    showPhysiology(inForce, ieRatioFromInput(input$gasIE))
  }))
  # The box: the hemoglobin slider's label, range and value follow it (the
  # same patient, said in the other unit), and the case is sent again so the
  # machine screen and the graphs take the new units.
  shiny::observeEvent(input[[INTERNATIONAL_UNITS_INPUT]], ignoreInit = TRUE, {
    si <- units()
    k <- gasLiveControls(si)$gasHaemoglobin
    was <- gasLiveControls(!si)$gasHaemoglobin
    value <- suppressWarnings(as.numeric(input$gasHaemoglobin))
    if (length(value) != 1 || !is.finite(value)) value <- ARTERIAL_OXYGEN_HAEMOGLOBIN * k$scale
    else value <- value * k$scale / was$scale
    shiny::updateSliderInput(session, "gasHaemoglobin", label = shiny::HTML(k$label),
                             min = k$min, max = k$max, step = k$step,
                             value = min(max(value, k$min), k$max))
    shiny::updateSliderInput(session, "gasBicarbonate",
                             label = shiny::HTML(gasLiveControls(si)$gasBicarbonate$label))
    shown <<- gasLiveControlValues(
      if (is.null(live)) physiologyEventNormal() else physiologyEventInForce(live$events, 0), si)
    shownTick(shiny::isolate(shownTick()) + 1)
  })
  # The run again, from the time shown, with the new units (gasLiveUnits())
  shiny::observeEvent(input$gasUnitsAt, attempt(function() {
    if (is.null(live) || !is.list(input$gasUnitsAt)) return()
    T <- suppressWarnings(as.numeric(input$gasUnitsAt$time)) / 60
    if (!(length(T) == 1 && is.finite(T))) T <- 0
    send(gasLiveUnits(live, units(), T))
  }))
  shiny::observeEvent(input$gasEndobronchial, ignoreInit = TRUE, {
    # the panel set the box to show an event: its shunt is the event's
    if (tubeSet) { tubeSet <<- FALSE; return() }
    shiny::updateSliderInput(session, "gasShunt",
                             value = 100 * gasShuntDefault(isTRUE(input$gasEndobronchial)))
  })
  shiny::observeEvent(input$gasMore, attempt(function() {
    # the run's end in seconds and the play speed (an older page sends the
    # time alone)
    m <- input$gasMore
    time <- if (is.list(m)) m$time else m
    if (!is.null(live)) send(gasLiveMore(live, suppressWarnings(as.numeric(time)) / 60,
                                         speed = if (is.list(m)) m$speed else 1))
  }))
  shiny::observeEvent(input$gasApplyAt, attempt(function() {
    if (is.null(live) || !is.list(input$gasApplyAt)) return()
    T <- as.numeric(input$gasApplyAt$time) / 60
    controls <- controlsOf()
    inForce <- physiologyEventInForce(live$events, T)
    settings <- gasLiveAppliedSettings(inForce, controls, shown, units())
    ratio <- ieRatioFromInput(input$gasIE)
    # The I:E ratio and the altitude are the case's: an Apply that changes
    # only them records no event, and runs the case again from 0 (as in
    # stanpumpR for the I:E ratio, R/physiologyApply.R; for the altitude,
    # Shafer, 2026-12-09)
    others <- setdiff(PHYSIOLOGY_EVENT_FIELDS, "altitude")
    same <- isTRUE(all(abs(settings[others] - unlist(inForce)[others]) < 1e-12))
    altitude <- settings[["altitude"]]
    caseChange <- ratio != live$ieRatio || abs(altitude - live$altitude) > 1e-9
    send(if (same && caseChange) gasLiveCaseSettings(live, T, ieRatio = ratio, altitude = altitude)
         else gasLivePhysiology(live, settings, T, ieRatio = ratio))
    showPhysiology(physiologyEventInForce(live$events, T), live$ieRatio)
  }))
  invisible()
}
