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
#' @param ... passed to \code{shiny::shinyApp()}'s options
#' @returns a Shiny app object
#' @export
run_gas_app <- function(...)
{
  shiny::addResourcePath("stanpumpr-assets", system.file("www", package = "stanpumpR"))
  shiny::shinyApp(gasEngineUI(), gasEngineServer, options = list(...))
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
        ".gas-side { width: 290px; overflow-y: auto; font-size: 13px; }",
        ".gas-side h3 { font-size: 15px; margin: 10px 0 4px; }",
        ".gas-side .form-control, .gas-side .selectize-input { background: #1b2a38; color: #e6edf5; }",
        ".gas-side .small { color: #8a9cb0; }",
        sep = "\n")))
    ),
    shiny::div(class = "gas-shell",
      shiny::div(class = "gas-main", shiny::uiOutput("gasViewerFrame", style = "height: 100%;")),
      shiny::div(class = "gas-side",
        shiny::h3("GasEngineR"),
        shiny::p(class = "small",
                 "Set the flowmeters, the vaporizer and the ventilator with the arrows on the machine. ",
                 "The case runs in real time; Pause and the speed are under the screen. ",
                 "The 3D button opens the other views in windows that play in step."),
        shiny::h3("Patient"),
        shiny::numericInput("gasWeight", "Weight (kg)", 70, min = 1, max = 250),
        shiny::numericInput("gasHeight", "Height (cm)", 170, min = 40, max = 230),
        shiny::numericInput("gasAge", "Age (years)", 40, min = 0, max = 100),
        shiny::selectInput("gasSex", "Sex", c(Male = "male", Female = "female")),
        shiny::actionButton("gasRestart", "Start again with this patient"),
        shiny::h3("Physiology"),
        shiny::sliderInput("gasCardiac", "Cardiac output (multiple of normal)", 0.25, 2, 1, step = 0.05),
        shiny::sliderInput("gasTemperature", shiny::HTML("Body temperature (&deg;C)"), PHYSIOLOGY_TEMPERATURE_MIN,
                           PHYSIOLOGY_TEMPERATURE_MAX, 37, step = 0.5),
        shiny::sliderInput("gasAltitude", "Altitude (m)", 0, 5000, 0, step = 100),
        shiny::sliderInput("gasHaemoglobin", "Hemoglobin (g/dL)", 4, 20, ARTERIAL_OXYGEN_HAEMOGLOBIN, step = 0.5),
        shiny::sliderInput("gasMetabolism", "Metabolism (multiple of normal)", GAS_METABOLISM_MIN,
                           GAS_METABOLISM_MAX, 1, step = 0.1),
        shiny::sliderInput("gasShunt", "Shunt (%)", 0, 50, 100 * GAS_SHUNT_ANESTHESIA, step = 1),
        shiny::checkboxInput("gasEndobronchial", "Endobronchial intubation", FALSE),
        shiny::actionButton("gasApply", "Apply at the time shown"),
        shiny::p(class = "small", "A change applies from the time the machine shows. ",
                 "Changing a setting at an earlier time (move the time bar back) ",
                 "starts the case again from there."),
        shiny::uiOutput("gasStatus"),
        shiny::p(class = "small", style = "margin-top: 16px;",
                 "An advisory simulator for teaching and research; it does not control drug delivery ",
                 "and has not been reviewed or cleared by any regulatory agency.")
      )
    )
  )
}

#' GasEngineR's server
#' @keywords internal
gasEngineServer <- function(input, output, session)
{
  token <- paste(sample(c(letters, 0:9), 20, replace = TRUE), collapse = "")
  output$gasViewerFrame <- shiny::renderUI(shiny::tags$iframe(
    id = "gasViewer", `data-token` = token, title = "Anesthesia machine",
    src = paste0("stanpumpr-assets/stanpumpR-viewer.html?t=", token, "&view=machine")))
  live <- NULL
  status <- shiny::reactiveVal(NULL)
  output$gasStatus <- shiny::renderUI({
    x <- status()
    if (is.null(x)) NULL else shiny::div(class = "alert alert-warning", style = "margin-top: 10px;", x)
  })

  send <- function(x) {
    if (is.null(x)) return(invisible())
    status(if (!is.null(x$stopped)) hypoxiaStopMessage(round(x$stopped, 1)) else NULL)
    # Stopped where it started: the message alone
    if (is.null(x$run)) return(invisible())
    session$sendCustomMessage("gas-run", list(
      token = token, kind = x$kind, run = x$run,
      seek = if (isTRUE(x$pause)) 60 * x$stopped else if (is.null(x$seek)) NULL else 60 * x$seek,
      pause = isTRUE(x$pause)))
  }
  attempt <- function(f) tryCatch(f(), error = function(e)
    shiny::showNotification(conditionMessage(e), type = "warning", duration = 8))
  start <- function() attempt(function() {
    num <- function(x, lo, hi, d) if (is.numeric(x) && length(x) == 1 && is.finite(x)) min(max(x, lo), hi) else d
    live <<- gasLiveNew(weight = num(input$gasWeight, 1, 250, 70), age = num(input$gasAge, 0, 100, 40),
                        height = num(input$gasHeight, 40, 230, 170),
                        sex = if (identical(input$gasSex, "female")) "female" else "male")
    send(gasLiveStart(live))
  })

  shiny::observeEvent(input$gasReady, start())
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
  # The endobronchial tube moves the shunt to its default, 50% with the tube
  # and 10% without, as stanpumpR's Physiology panel does (R/endobronchial.R;
  # CodeRabbit on PR 1208)
  shiny::observeEvent(input$gasEndobronchial, ignoreInit = TRUE, {
    shiny::updateSliderInput(session, "gasShunt",
                             value = 100 * gasShuntDefault(isTRUE(input$gasEndobronchial)))
  })
  shiny::observeEvent(input$gasMore, attempt(function() {
    if (!is.null(live)) send(gasLiveMore(live, as.numeric(input$gasMore) / 60))
  }))
  shiny::observeEvent(input$gasApplyAt, attempt(function() {
    if (is.null(live)) return()
    settings <- c(cardiac = input$gasCardiac, temperature = input$gasTemperature,
                  altitude = input$gasAltitude, haemoglobin = input$gasHaemoglobin,
                  metabolism = input$gasMetabolism, shunt = input$gasShunt / 100,
                  endobronchial = as.numeric(isTRUE(input$gasEndobronchial)))
    send(gasLivePhysiology(live, settings, as.numeric(input$gasApplyAt$time) / 60))
  }))
  invisible()
}
