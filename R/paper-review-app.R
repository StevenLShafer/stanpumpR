# Single Paper Review: the app.
#
# A tab of stanpumpR between Simulator and Help (paperReviewNavPanel(),
# paperReviewModuleServer()), and also an app of its own,
# run_paper_review_app().  Upload one manuscript (and optionally a
# supplement), have Claude extract its model, read the review report, then
# simulate the paper's drug -- and only that drug -- in memory.
#
# Confidentiality is the point of the design (docs/paper-review-privacy.md):
#   - an upload is read into this session's memory and its temporary file
#     deleted at once (paperReviewReadUpload());
#   - the manuscript's bytes are dropped as soon as the extraction returns,
#     and everything else when the user discards it or the session ends
#     (paperReviewDiscard(), session$onSessionEnded());
#   - no bookmarking, no URL state, no debug log, no stanpumpR console
#     comments (ECHO_OUTPUT_COMMENTS = NA; in stanpumpR, its inputs are
#     excluded from the bookmark and its computations run with comments off,
#     paperReviewSilently()), and errors are shown to the user
#     through validate(), which Shiny does not write to the server log;
#   - nothing is written to disk except the transient files Shiny itself uses
#     for a plot or a download, which are deleted as they are served.
#
# (Claude Code, 2026-10-30, at the request of Steven L. Shafer.)

#' A session's private store
#'
#' An environment, not a reactiveValues, so that discarding it is one
#' rm() and nothing lingers in a reactive graph.
#' @keywords internal
paperReviewStore <- function() new.env(parent = emptyenv())

# The namespace of the Single Paper Review tab in stanpumpR.
PAPER_REVIEW_MODULE_ID <- "paperReview"

# Evaluate with stanpumpR's comments off, so nothing about a paper reaches
# the console or the ?debug= log of the app it is a tab of.
paperReviewSilently <- function(expr)
{
  old <- options(ECHO_OUTPUT_COMMENTS = NA)
  on.exit(options(old), add = TRUE)
  expr
}

#' Discard everything a session holds about its paper
#'
#' R cannot overwrite freed memory; this removes every reference and asks the
#' garbage collector to reclaim it, which is as far as an R process can go.
#'
#' @param store the session's store
#' @keywords internal
paperReviewDiscard <- function(store)
{
  rm(list = ls(store, all.names = TRUE), envir = store)
  invisible(gc(verbose = FALSE))
}

#' Does a session's store hold anything that Discard would remove?
#'
#' Everything it can hold is about the paper (the manuscript, a supplement,
#' the manuscript in flight, the extraction, the review, its usage), so the
#' test is whatever paperReviewDiscard() would remove.
#' @param store the session's store
#' @keywords internal
paperReviewHolds <- function(store) length(ls(store, all.names = TRUE)) > 0

#' The page the report's download serves when there is no report to give
#' @param why one sentence
#' @keywords internal
paperReviewNoReportPage <- function(why)
{
  paste0("<!DOCTYPE html>\n", as.character(htmltools::tags$html(
    htmltools::tags$head(htmltools::tags$meta(charset = "utf-8"),
                         htmltools::tags$title("Single Paper Review")),
    htmltools::tags$body(style = "font-family: sans-serif; margin: 24px;",
                         htmltools::h3("Single Paper Review"), htmltools::p(why)))))
}

#' Is a path a file Shiny's own upload wrote?
#'
#' Shiny writes each upload to \code{tempdir()/<24 hex digits>/<n><ext>}
#' (its FileUploadContext and FileUploadOperation, shiny 1.14).  The path
#' comes from the browser's input, which a page can set to anything with
#' \code{Shiny.setInputValue()}: a forged path reached
#' \code{paperReviewReadUpload()}, which read the file and deleted it and its
#' directory, from a page that had uploaded nothing and ticked no box
#' (reproduced in a headless browser, 2026-11-14, checking Carbon's UI audit,
#' whose F6G saw only that a malformed one stopped the observer).
#'
#' @param datapath the upload's path
#' @returns TRUE for one existing file of that shape, with every symbolic link
#'   and \code{..} resolved first
#' @keywords internal
paperReviewIsUploadPath <- function(datapath)
{
  if (!is.character(datapath) || length(datapath) != 1 || is.na(datapath) ||
      !file.exists(datapath) || dir.exists(datapath))
    return(FALSE)
  # Both sides normalized alike: on Windows dirname() writes "/" where
  # normalizePath() writes "\", and its paths ignore case, so the first
  # version refused every upload there (CI, 2026-11-14)
  normal <- function(p) normalizePath(p, winslash = "/", mustWork = TRUE)
  path <- normal(datapath)
  dir <- dirname(path)
  parent <- normal(dirname(dir))
  root <- normal(tempdir())
  if (.Platform$OS.type == "windows") {
    parent <- tolower(parent)
    root <- tolower(root)
  }
  grepl("^[0-9]+([.][A-Za-z0-9]+)?$", basename(path)) &&
    grepl("^[0-9a-f]{24}$", basename(dir)) &&
    identical(parent, root)
}

#' Read an upload into memory and delete its temporary file
#'
#' Shiny writes each upload to a temporary directory of its own; the file is
#' read and then deleted, with its directory when that is left empty.  A path
#' that is not such an upload (\code{paperReviewIsUploadPath()}) is neither
#' read nor deleted.
#'
#' A file larger than \code{maxBytes} is deleted unread, and none are
#' returned, with its size as the attribute \code{oversize}.
#'
#' @param datapath the upload's path, from \code{input$<id>$datapath}
#' @param maxBytes the largest file that is read
#' @returns the file's bytes, or none for a path that is not an upload
#' @keywords internal
paperReviewReadUpload <- function(datapath, maxBytes = Inf)
{
  if (!paperReviewIsUploadPath(datapath)) return(raw(0))
  datapath <- normalizePath(datapath, mustWork = TRUE)
  on.exit({
    unlink(datapath, force = TRUE)
    dir <- dirname(datapath)
    if (dir.exists(dir) &&
        normalizePath(dir, mustWork = FALSE) != normalizePath(tempdir(), mustWork = FALSE) &&
        length(list.files(dir, all.files = TRUE, no.. = TRUE)) == 0)
      unlink(dir, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  size <- file.info(datapath)$size
  if (is.na(size)) return(raw(0))
  if (size > maxBytes) return(structure(raw(0), oversize = size))
  readBin(datapath, "raw", size)
}

# A file's size as people read it: "30 kB", not "0.0 MB" (Devin's stress test).
paperReviewSize <- function(bytes)
  if (bytes < 1024^2) paste(max(1, round(bytes / 1024)), "kB") else
    paste(format(round(bytes / 1024^2, 1), nsmall = 1), "MB")

# The tokens a review used, which set its cost: " (12,345 tokens read, 6,789
# written)", or "" when the reply did not say.
paperReviewUsageText <- function(usage)
{
  n <- function(x) suppressWarnings(as.numeric(x %or% NA))
  read <- sum(n(usage$input_tokens), n(usage$cache_read_input_tokens), n(usage$cache_creation_input_tokens),
              na.rm = TRUE)
  written <- n(usage$output_tokens)
  if (!is.finite(written) || read == 0) return("")
  paste0(" (", format(read, big.mark = ","), " tokens read, ", format(written, big.mark = ","), " written)")
}

#' Is this a PDF?
#' @keywords internal
paperReviewIsPdf <- function(bytes)
  length(bytes) > 4 && identical(rawToChar(bytes[1:4]), "%PDF")

#' The example extraction, a fictional paper shipped with the package
#' @keywords internal
paperReviewExample <- function()
  jsonlite::fromJSON(system.file("paper-review", "example-extraction.json", package = "stanpumpR"),
                     simplifyVector = FALSE)

paperReviewHelpHtml <- function()
{
  path <- system.file("paper-review", "help.md", package = "stanpumpR")
  if (!nzchar(path)) return(htmltools::p("Help not found."))
  htmltools::HTML(shiny::markdown(paste(readLines(path, warn = FALSE, encoding = "UTF-8"),
                                        collapse = "\n")))
}

# What both forms of the app put above the tabs: the style that greys a
# disabled upload field, and the banner shown while Claude reads the paper.
paperReviewHeader <- function(ns = shiny::NS(NULL))
{
  htmltools::tagList(
    # A disabled upload field looks disabled (shinyjs disables the input,
    # which leaves its Browse button looking live).
    htmltools::tags$style(htmltools::HTML(
      ".form-group:has(input[type=file]:disabled) { opacity: 0.45; pointer-events: none; }")),
    # Shown while Claude reads the paper.  A plain banner, shown and hidden
    # at once: Shiny's progress notification fades out with a jQuery
    # animation, which stalled in the desktop app's browser pane and left
    # the box flashing over the report after the review had finished.
    shinyjs::hidden(htmltools::div(
      id = ns("reviewBusy"), class = "alert alert-info", role = "status",
      style = "position: fixed; top: 64px; left: 50%; transform: translateX(-50%); z-index: 2000; box-shadow: 0 2px 8px rgba(0,0,0,0.2);",
      htmltools::strong(id = ns("reviewBusyTitle"), "Claude is reading the paper."),
      " This usually takes 2 to 7 minutes, depending on the paper, and stops at 20. Keep this page open:",
      " nothing is kept on the server, so closing it loses the review. The rest of stanpumpR can be used meanwhile.",
      # After PAPER_REVIEW_LATE_SEC, the choice of a quick review instead.
      shinyjs::hidden(htmltools::div(id = ns("reviewLate"), style = "margin-top: 8px;",
        htmltools::strong("This is taking longer than usual."),
        " You can keep waiting, or stop and run a quick review: the same paper read again at a lower",
        " effort, usually in 1 to 4 minutes, which may leave out secondary models and some per-patient detail.",
        htmltools::div(style = "margin-top: 6px;",
          shiny::actionButton(ns("keepWaiting"), "Keep waiting", class = "btn-sm btn-secondary"),
          shiny::actionButton(ns("quickReview"), "Stop and run a quick review",
                              class = "btn-sm btn-primary", style = "margin-left: 6px;")))))))
}

# Choosing a file in either upload field tells the server at once, before
# the file is uploaded, so that what that field held before is dropped then
# (`<id>Chosen`; paperReviewServer()).  The field shows the new file from
# that moment, and Review must never send one it no longer shows, even when
# Shiny refuses the new file before the app hears of it (over
# PAPER_REVIEW_MAX_UPLOAD_BYTES), which left the earlier manuscript held and
# Review sending it (Carbon's fourth UI audit, 2026-11-15, H5).  Only that a
# file was chosen is sent, as the choice's number in its field, never its
# name.  A delegated jQuery handler, so it also sees the change Shiny
# triggers for a file dropped on the field.
#
# An upload is tied to the choice that started it (CodeRabbit on #776,
# review comment 4635345129: a file chosen before Discard and still
# uploading when another was chosen was stored when it finished, and a
# Review sent the manuscript the user had discarded).  Shiny's upload value
# carries no choice, so the browser says which choice an upload belongs to
# just before its end reaches the server (`<id>Arrived`): this handler runs
# after Shiny's own (bound on the field itself, so first), which has made
# the choice's uploader, and wraps that uploader's onComplete(), which sends
# Shiny's `uploadEnd`.  A `priority: 'event'` input is sent at once, so the
# number reaches the server ahead of the upload.  Shiny itself abandons an
# upload when another file is chosen in its field (abortCurrentUpload(),
# 1.8 to 1.14), so the case cannot arise with Shiny's own script today; the
# number makes the server's rule not depend on that.  The uploader and its
# onComplete() are Shiny's internals: if they change, no number comes, and
# paperReviewServer() falls back to a rule that needs none.
paperReviewChosenScript <- function(ns = shiny::NS(NULL))
  htmltools::tags$script(htmltools::HTML(sprintf(paste0(
    "(function() { var choices = {};",
    " jQuery(document).on('change', '#%s, #%s', function() {",
    " if (!(this.files && this.files.length > 0 && window.Shiny && Shiny.setInputValue)) return;",
    " var id = this.id, n = choices[id] = (choices[id] || 0) + 1;",
    " Shiny.setInputValue(id + 'Chosen', n, {priority: 'event'});",
    " var uploader = jQuery(this).data('currentUploader');",
    " if (!uploader || typeof uploader.onComplete !== 'function') return;",
    " var complete = uploader.onComplete;",
    " uploader.onComplete = function() {",
    " Shiny.setInputValue(id + 'Arrived', n, {priority: 'event'});",
    " return complete.apply(this, arguments); }; }); })();"),
    ns("manuscript"), ns("supplement"))))

# The review's three tabs: Review, Simulator, Privacy and help.
paperReviewPanels <- function(ns = shiny::NS(NULL))
{
  list(
    bslib::nav_panel("Review", value = "review",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 320,
          # The confirmation comes first; until it is ticked the upload and
          # Review controls are greyed out (Shafer: unticked, the old order
          # let a paper be chosen and then refused, which confused).
          # Said before anything is uploaded when the server has no key
          # (Devin's stress test, 2026-11-08: the reason came only after a
          # paper had been chosen and the box ticked).
          shiny::uiOutput(ns("keyNotice")),
          shiny::checkboxInput(ns("consent"), paste(
            "I may share this paper with Anthropic, as the Privacy tab describes,",
            "to have it reviewed."), FALSE),
          shiny::fileInput(ns("manuscript"), "Manuscript (PDF)", accept = ".pdf"),
          shiny::fileInput(ns("supplement"), "Supplement (PDF, optional)", accept = ".pdf"),
          paperReviewChosenScript(ns),
          shiny::actionButton(ns("review"), "Review the paper", class = "btn-primary"),
          shiny::hr(),
          shiny::actionButton(ns("example"), "Try the example (nothing is sent)"),
          shiny::hr(),
          shiny::actionButton(ns("discard"), "Discard the paper now", class = "btn-danger"),
          shiny::uiOutput(ns("downloadUI")),
          shiny::div(style = "margin-top: 12px; font-size: 0.85em;", shiny::textOutput(ns("status"))),
          # The note the countdown's asterisk links to (Shafer, 2026-11-17).
          shiny::uiOutput(ns("sharedNote"))
        ),
        shiny::uiOutput(ns("report"))
      )),
    bslib::nav_panel("Simulator", value = "simulator",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 340,
          shinyjs::hidden(htmltools::div(id = ns("modelBox"),
            shiny::selectInput(ns("model"), "Model", character(0)))),
          shiny::numericInput(ns("weight"), "Weight (kg)", 70, min = MIN_WEIGHT, max = MAX_WEIGHT),
          shiny::numericInput(ns("height"), "Height (cm)", 170, min = MIN_HEIGHT, max = MAX_HEIGHT),
          shiny::numericInput(ns("age"), "Age (years)", 40, min = MIN_AGE, max = MAX_AGE),
          shiny::selectInput(ns("sex"), "Sex", SEX_VALUES),
          shiny::selectInput(ns("timeUnit"), "Time units", PAPER_REVIEW_SIM_TIME_UNITS, "min"),
          shiny::numericInput(ns("maximum"), "Max time", PAPER_REVIEW_MAX_TIME_DEFAULT, min = 0),
          shiny::selectInput(ns("regimen"), "Paper's regimen", character(0)),
          shiny::actionButton(ns("loadRegimen"), "Load regimen into the dose table"),
          shiny::selectInput(ns("overlay"), "Overlay a figure's points", character(0)),
          shiny::checkboxInput(ns("logY"), "Log concentration axis", FALSE)
        ),
        shiny::uiOutput(ns("simulatorNote")),
        shiny::plotOutput(ns("simPlot"), height = "460px"),
        shiny::h5("Dose table"),
        shiny::uiOutput(ns("dosesUI")),
        shiny::tableOutput(ns("simParameters"))
      )),
    bslib::nav_panel("Privacy and help", value = "help", paperReviewHelpHtml()))
}

# The app on its own (run_paper_review_app()).
paperReviewUI <- function()
{
  do.call(bslib::page_navbar, c(list(
    title = "stanpumpR: Single Paper Review",
    id = "nav",
    # Not fillable: a filled layout shrinks the plot and the dose table.
    fillable = FALSE,
    theme = bslib::bs_theme(version = 5),
    header = htmltools::tagList(shinyjs::useShinyjs(), paperReviewHeader())),
    paperReviewPanels()))
}

#' Single Paper Review as a tab of stanpumpR
#'
#' The same review, its own three tabs under one entry of stanpumpR's menu,
#' its inputs in the namespace \code{id} (paperReviewModuleServer()).  Its
#' inputs are kept out of stanpumpR's bookmarks (app_server()'s onBookmark).
#' @param id the module's namespace
#' @keywords internal
paperReviewNavPanel <- function(id = PAPER_REVIEW_MODULE_ID)
{
  ns <- shiny::NS(id)
  bslib::nav_panel("Single Paper Review", value = "Single Paper Review",
                   icon = shiny::icon("file-lines"),
    paperReviewHeader(ns),
    do.call(bslib::navset_underline, c(list(id = ns("nav")), paperReviewPanels(ns))))
}

# The time, through one function the tests can replace.
paperReviewNow <- function() Sys.time()

#' The server of the Single Paper Review tab
#' @param id the module's namespace
#' @keywords internal
paperReviewModuleServer <- function(id = PAPER_REVIEW_MODULE_ID)
  shiny::moduleServer(id, paperReviewServer)

paperReviewServer <- function(input, output, session)
{
  store <- paperReviewStore()
  version <- shiny::reactiveVal(0)
  status <- shiny::reactiveVal("Tick the box to upload a paper, or try the example.")
  doseTable <- shiny::reactiveVal(data.frame(Time = 0, Dose = 0, Units = "mg", stringsAsFactors = FALSE))
  # The time unit the dose table, Max time and the plot show.  The dose table
  # is held in minutes; only what is shown is converted.  Held apart from the
  # selector so that a change of unit converts the table rather than rereading
  # its old numbers in the new unit.
  tableUnit <- shiny::reactiveVal("min")
  unitMinutes <- function(u = tableUnit()) paperReviewMinutes(u)
  unitName <- function(u = tableUnit()) names(PAPER_REVIEW_SIM_TIME_UNITS)[PAPER_REVIEW_SIM_TIME_UNITS == u]
  # Show the table, Max time and the plot in unit u, Max time being
  # `maximumMinutes`.
  setUnit <- function(u, maximumMinutes) {
    tableUnit(u)
    shiny::updateSelectInput(session, "timeUnit", selected = u)
    shiny::updateNumericInput(session, "maximum", label = paste0("Max time (", unitName(u), ")"),
                              value = signif(maximumMinutes / paperReviewMinutes(u), 4))
  }
  bump <- function() version(version() + 1)
  # Is a manuscript in memory?  Drives the Review button, which stays
  # disabled until there is one and the box is ticked: the first real test
  # pressed it unticked and got only a line of status text.
  hasPdf <- shiny::reactiveVal(FALSE)
  # Does the session hold anything about a paper?  Drives Discard, which
  # followed hasPdf() and the review: a supplement uploaded alone, or an
  # extraction whose review could not be computed, stayed in memory with
  # Discard disabled until the page closed (Carbon's third UI audit,
  # 2026-11-15, H9).  The store is an environment, which no reactive sees
  # change, so every change to it calls stored().
  storeChanged <- shiny::reactiveVal(0)
  stored <- function() storeChanged(shiny::isolate(storeChanged()) + 1)
  holdsPaper <- shiny::reactive({ storeChanged(); version(); paperReviewHolds(store) })
  # The page closed: the review still running is stopped as well, not left
  # reading the manuscript (and billed) for an answer nobody will see, and a
  # quick review's reserved place is given back (Carbon's repository audit,
  # 2026-11-18).  stopRunningReview() and releaseReserved() are defined
  # below; this runs only when the session ends.
  session$onSessionEnded(function() {
    paperReviewDiscard(store)
    stopRunningReview()
    shiny::isolate(releaseReserved())
  })
  # Can this server review a paper at all?  With the operator's key
  # (Shafer's, the default for now: R/paper-review-usage.R counts its uses)
  # or a key the user enters for this session; without either only the
  # example runs, so nothing may be uploaded for nothing.
  serverKeyed <- !is.null(paperReviewApiKey(NULL))
  # The user's own key, held only in this session's input: never stored,
  # logged or bookmarked (app_server() keeps every paperReview- input out of
  # the URL; the review app has bookmarking off).  With the operator's key
  # on the server it is used only while "Supply my own key" is ticked, which
  # shows its field in place of the countdown of the shared key's reviews
  # left this month (Shafer, 2026-11-17).
  useOwn <- shiny::reactive(!serverKeyed || isTRUE(input$ownKeyUse))
  ownKey <- shiny::reactive(if (useOwn()) paperReviewOwnKey(input$ownKey))
  # The shared key's reviews left this month: NULL while counting, a list
  # from paperReviewSharedKeyRemaining(), or list(error = TRUE).
  sharedLeft <- shiny::reactiveVal(NULL)
  sharedLimit <- paperReviewSharedKeyLimit()
  countShared <- function() {
    if (!serverKeyed) return(invisible(NULL))
    promises::then(paperReviewSharedKeyRemaining(),
      onFulfilled = function(x) sharedLeft(x),
      onRejected = function(e) sharedLeft(list(error = TRUE)))
    invisible(NULL)
  }
  # Counted when the countdown is on screen, not for every session of
  # stanpumpR (a count logs in to the mail account), and again after each
  # review.
  countdownHidden <- paste0("output_", session$ns("sharedCount"), "_hidden")
  shiny::observe({
    if (isFALSE(session$clientData[[countdownHidden]])) shiny::isolate(countShared())
  })
  keyed <- shiny::reactive(
    if (useOwn()) !is.null(ownKey()) else !isTRUE(sharedLeft()$remaining == 0))
  ownKeyField <- function()
    htmltools::tagList(
      shiny::passwordInput(session$ns("ownKey"), NULL, placeholder = "sk-ant-..."),
      htmltools::p(class = "text-muted", style = "margin-bottom: 0;",
        "Your key is held only in this page's session, sent only to Anthropic with your review ",
        "(which your Anthropic account then pays for), and never saved or logged."),
      shiny::uiOutput(session$ns("ownKeyNote")))
  output$keyNotice <- shiny::renderUI({
    if (!serverKeyed) return(htmltools::tagList(
      htmltools::div(
        class = "alert alert-warning", role = "status", style = "font-size: 0.9em; padding: 8px 10px;",
        htmltools::strong("Reviews on this server need your own Anthropic API key. "),
        "Enter it below to turn uploading on; the example still works without one, and sends nothing."),
      htmltools::tags$details(open = NA, style = "font-size: 0.9em; margin-bottom: 10px;",
        htmltools::tags$summary("Your Anthropic API key"), ownKeyField())))
    htmltools::div(style = "font-size: 0.9em; margin-bottom: 6px;",
      shiny::conditionalPanel("!input.ownKeyUse", ns = session$ns,
        shiny::uiOutput(session$ns("sharedCount"))),
      shiny::checkboxInput(session$ns("ownKeyUse"), PAPER_REVIEW_OWN_KEY_LABEL, FALSE),
      shiny::conditionalPanel("input.ownKeyUse", ns = session$ns,
        htmltools::div(style = "margin-bottom: 10px;", ownKeyField())))
  })
  output$sharedCount <- shiny::renderUI({
    x <- sharedLeft()
    star <- htmltools::tags$a(href = paste0("#", session$ns("sharedNote")), "*",
                              title = "About these reviews", style = "text-decoration: none;")
    line <- function(...) htmltools::p(style = "margin: 0 0 4px;", ...)
    if (is.null(x)) return(line(class = "text-muted", "Counting this month's reviews...", star))
    if (isTRUE(x$error))
      return(line(class = "text-muted", "This month's reviews could not be counted just now.", star))
    if (x$remaining == 0)
      return(htmltools::div(class = "alert alert-warning", role = "status",
        style = "padding: 6px 10px; margin-bottom: 4px;",
        "This month's ", x$limit, " reviews with stanpumpR's key have been used. They renew on ",
        paperReviewDayMonth(x$renews), "; to review now, tick \"", PAPER_REVIEW_OWN_KEY_LABEL, "\".", star))
    line("Reviews left this month: ", htmltools::strong(x$remaining), " of ", x$limit, star)
  })
  output$sharedNote <- shiny::renderUI({
    if (!serverKeyed) return(NULL)
    htmltools::p(class = "text-muted", style = "font-size: 0.8em; margin-top: 16px;",
      paste0("* Dr. Shafer is providing ", sharedLimit, " Single Paper Reviews per month through ",
             "stanpumpR. However, if someone wants to upload many papers, supplying their own ",
             "Anthropic API key would be welcome."))
  })
  output$ownKeyNote <- shiny::renderUI({
    typed <- asScalarString(input$ownKey)
    if (!nzchar(trimws(typed))) return(NULL)
    if (is.null(paperReviewOwnKey(typed)))
      htmltools::p(class = "text-danger", style = "margin: 4px 0 0;",
                   "That is not an Anthropic API key (they begin sk-ant-), so it is not used.")
    else htmltools::p(class = "text-success", style = "margin: 4px 0 0;", "Your key will be used.")
  })
  # The review runs in a background process (paperReviewExtractAsync()), so
  # this session and every other on the worker stay live while it runs.
  # A review with the operator's key is first admitted against its limit
  # (paperReviewSharedKeyAdmit(), R/paper-review-usage.R), unless its place
  # was reserved already (a quick review's).  The function that stops its
  # background process is kept, for a quick review.
  running <- new.env(parent = emptyenv())
  # Counts the reviews sent, so that a quick review's place that comes back
  # late is not applied to a later review (CodeRabbit, PR #720).
  running$generation <- 0L
  # Stops the background process of the review now running, if any.  Its
  # promise then fails, and the status observer below tidies up as for any
  # failed review; an answer was not awaited, so nothing is shown.
  # The review it stops is marked as unwanted first (running$cancelled, its
  # generation), so that one still waiting on the shared key's count, or
  # whose background process has not yet started, is not sent when it gets
  # there: a Discard, or the page closed, in those seconds stopped nothing,
  # and the manuscript was sent and the review counted after "Nothing about
  # the paper remains" (Carbon's second repository audit, 2026-11-19, A2-F13).
  stopRunningReview <- function() {
    running$cancelled <- running$generation
    stopFn <- running$stop
    running$stop <- NULL
    if (is.function(stopFn)) tryCatch(stopFn(), error = function(e) FALSE)
    invisible(NULL)
  }
  reviewTask <- shiny::ExtendedTask$new(function(pdf, supplement, key, inferenceGeo, shared, effort, admitted) {
    running$stop <- NULL
    generation <- running$generation
    unwanted <- function() identical(running$cancelled, generation)
    send <- function(...) {
      if (unwanted()) {
        # Its place in the shared key's count was taken for a review that is
        # not sent
        if (isTRUE(shared)) paperReviewSharedKeyRelease()
        stop(paperReviewError("discarded", "The review was discarded before it was sent."))
      }
      paperReviewTrackUse(
        paperReviewExtractAsync(pdf, supplement, key = key, inferenceGeo = inferenceGeo, effort = effort,
                                onJob = function(stopFn) {
                                  if (unwanted()) stopFn() else running$stop <- stopFn
                                }),
        shared = shared)
    }
    if (!isTRUE(shared) || isTRUE(admitted)) return(send())
    promises::then(paperReviewSharedKeyAdmit(), send)
  })
  reviewing <- shiny::reactive(identical(reviewTask$status(), "running"))
  # The review now running: when it started, whether it is the quick one,
  # whether the user has been offered the quick one, and whether they took it.
  reviewStarted <- shiny::reactiveVal(NULL)
  quick <- shiny::reactiveVal(FALSE)
  lateOffered <- shiny::reactiveVal(FALSE)
  stopForQuick <- shiny::reactiveVal(FALSE)
  # A quick review's place within the shared key's limit, reserved before
  # the full review is stopped.
  preAdmitted <- shiny::reactiveVal(FALSE)
  # A quick review's place being asked for (a second click waits for it).
  admitting <- shiny::reactiveVal(FALSE)
  releaseReserved <- function() if (isTRUE(preAdmitted())) {
    preAdmitted(FALSE)
    paperReviewSharedKeyRelease()
  }
  # The review's key and settings, kept with the manuscript (store$inFlight)
  # so that the quick review can be sent without asking again.
  sendReview <- function(effort, admitted = FALSE) {
    running$generation <- running$generation + 1L
    f <- store$inFlight
    reviewStarted(paperReviewNow())
    lateOffered(FALSE)
    quick(!identical(effort, PAPER_REVIEW_EFFORT))
    # A review whose place is already reserved keeps the operator's key even
    # if another session has since reached the limit (CodeRabbit, PR #720).
    reviewTask$invoke(f$pdf, f$supplement, paperReviewApiKey(f$own, admitted = admitted),
                      paperReviewConfig("paper_review_inference_geo"),
                      is.null(f$own), effort, admitted)
  }
  # Is the running review still wanted?  Discarding while Claude reads the
  # paper stops the read, and anything that still comes back is dropped.
  awaited <- shiny::reactiveVal(FALSE)
  shiny::observe({
    consent <- isTRUE(input$consent) && keyed()
    shinyjs::toggleState("consent", condition = keyed())
    shinyjs::toggleState("manuscript", condition = consent)
    shinyjs::toggleState("supplement", condition = consent)
    shinyjs::toggleState("review", condition = hasPdf() && consent && !reviewing())
    # Discard is live only when there is something to discard.
    shinyjs::toggleState("discard", condition = holdsPaper() || reviewing())
  })

  receive <- function(file, slot, label) {
    if (is.null(file)) return()
    # One upload: Shiny's is a data frame of one row, and a value that is not
    # (a string, several paths) stopped this observer and ended the session
    # (Carbon's UI audit, 2026-11-14, F6G).  Its path is checked where it is
    # read (paperReviewIsUploadPath()).
    datapath <- if (is.list(file)) file$datapath else NULL
    if (!is.character(datapath) || length(datapath) != 1) return()
    # An upload is stored only if it belongs to the field's latest choice
    # and that choice was made after the last Discard; any other is dropped
    # unread (uploadStale()).
    stale <- uploadStale(slot)
    if (!is.null(stale)) {
      paperReviewReadUpload(datapath, maxBytes = -1)
      status(paste0(label, " ", stale))
      return()
    }
    # A new upload replaces what its field held, whatever it turns out to
    # be: the field shows the new file, and a replacement that was not a PDF
    # left the earlier one held and sent by Review (Carbon's fourth UI
    # audit, 2026-11-15, H5).
    # (In a browser the field's change has dropped it already, chosen().)
    replaced <- dropSlot(slot) || isTRUE(droppedOnChoice[[slot]])
    droppedOnChoice[[slot]] <<- FALSE
    before <- if (replaced) paste0(", as was the ", tolower(sub("^The ", "", label)), " held before it") else ""
    # Refused here if the request could not carry it: alone over the API's
    # 20 MB, or over it with the file the other field holds.  Found at
    # Review, it discarded both files, a valid supplement included.
    other <- if (slot == "pdf") "supplement" else "pdf"
    otherBytes <- if (exists(other, envir = store)) length(get(other, envir = store)) else 0
    bytes <- paperReviewReadUpload(datapath, maxBytes = PAPER_REVIEW_MAX_PDF_BYTES - otherBytes)
    oversize <- attr(bytes, "oversize")
    if (!is.null(oversize)) {
      status(paste0(label, " (", paperReviewSize(oversize), ") was discarded", before, ": ",
        if (otherBytes > 0)
          paste0("with the ", if (other == "pdf") "manuscript" else "supplement", " held (",
                 paperReviewSize(otherBytes), ") the files come to more than the 20 MB a review can send.")
        else "a review can send at most 20 MB."))
      return()
    }
    if (!paperReviewIsPdf(bytes)) {
      status(paste0(label, " is not a PDF and was discarded", before, "."))
      return()
    }
    assign(slot, bytes, envir = store)
    stored()
    if (slot == "pdf") hasPdf(TRUE)
    status(paste0(label, " received (", paperReviewSize(length(bytes)),
                  "), held in this session's memory only."))
  }
  # Empty a field's slot; TRUE when it held a file.
  dropSlot <- function(slot) {
    held <- exists(slot, envir = store)
    if (held) {
      rm(list = slot, envir = store)
      stored()
    }
    if (slot == "pdf") hasPdf(FALSE)
    held
  }
  shiny::observeEvent(input$manuscript, receive(input$manuscript, "pdf", "The manuscript"))
  shiny::observeEvent(input$supplement, receive(input$supplement, "supplement", "The supplement"))
  # A file chosen in a field, before it is uploaded (paperReviewChosenScript()).
  # What it dropped is remembered, so that receive() can say so of a file
  # it then refuses.
  droppedOnChoice <- c(pdf = FALSE, supplement = FALSE)
  # Each field's choices, numbered by the browser: the latest reported;
  # the latest at the last Discard (NA before any), every choice up to it
  # being discarded; the choice the next upload belongs to, as the browser
  # says just before it (NA when it has not); the latest choice when the
  # field's last upload arrived; and whether a Discard was made while a
  # choice's upload was still on its way, which an upload the browser has
  # said nothing of cannot be told apart from.
  latestChoice <- c(pdf = 0, supplement = 0)
  discardedThrough <- c(pdf = NA_real_, supplement = NA_real_)
  arrivingChoice <- c(pdf = NA_real_, supplement = NA_real_)
  choiceAtArrival <- c(pdf = 0, supplement = 0)
  uncertain <- c(pdf = FALSE, supplement = FALSE)
  # A choice's number from the browser, a value no control sends checked
  # (NA when it is not one finite number).
  choiceNumber <- function(value) {
    n <- suppressWarnings(as.numeric(unlist(value)))
    if (length(n) == 1 && is.finite(n)) n else NA_real_
  }
  # Why an upload arriving now must not be stored, or NULL when it may.
  # Marked by the browser, it must be the latest choice and come after the
  # last Discard: one chosen before a Discard, or superseded by a later
  # choice, is not what the field shows.  Unmarked (Shiny's upload script
  # changed, or no browser), it is taken as the latest choice unless no
  # choice has been made since the last Discard, or a Discard was made
  # while an upload was on its way and another file has been chosen since:
  # that upload may be the discarded one, so it is dropped and the user
  # asked to choose again (CodeRabbit on #776).
  uploadStale <- function(slot) {
    marked <- arrivingChoice[[slot]]
    arrivingChoice[[slot]] <<- NA_real_
    latest <- latestChoice[[slot]]
    discarded <- discardedThrough[[slot]]
    wasUncertain <- uncertain[[slot]]
    choiceAtArrival[[slot]] <<- latest
    uncertain[[slot]] <<- FALSE
    afterDiscard <- function(n) is.na(discarded) || n > discarded
    if (!is.na(marked)) {
      if (!afterDiscard(marked))
        return("was still uploading when the paper was discarded, and was dropped unread.")
      if (marked != latest)
        return("was replaced by a later choice before it arrived, and was dropped unread.")
      return(NULL)
    }
    if (!afterDiscard(latest))
      return("was still uploading when the paper was discarded, and was dropped unread.")
    if (wasUncertain)
      return(paste("arrived after a Discard, and stanpumpR could not tell whether it was the file",
                   "chosen before the Discard, so it was dropped unread: please choose it again."))
    NULL
  }
  chosen <- function(slot, label, value) {
    # A number that does not follow the last is taken as the next; the
    # browser's number for its upload then differs, and that upload is
    # dropped (the safe way).
    n <- choiceNumber(value)
    if (is.na(n) || n <= latestChoice[[slot]]) n <- latestChoice[[slot]] + 1
    latestChoice[[slot]] <<- n
    if (!dropSlot(slot)) return()
    droppedOnChoice[[slot]] <<- TRUE
    status(paste0("Another ", label, " was chosen, so the one held before has been discarded."))
  }
  shiny::observeEvent(input$manuscriptChosen,
                      chosen("pdf", "manuscript", input$manuscriptChosen))
  shiny::observeEvent(input$supplementChosen,
                      chosen("supplement", "supplement", input$supplementChosen))
  shiny::observeEvent(input$manuscriptArrived,
                      arrivingChoice[["pdf"]] <<- choiceNumber(input$manuscriptArrived))
  shiny::observeEvent(input$supplementArrived,
                      arrivingChoice[["supplement"]] <<- choiceNumber(input$supplementArrived))

  runReview <- function(extraction, example = FALSE, quick = FALSE) {
    review <- tryCatch(paperReviewQuietly(function() paperReviewRun(extraction)),
                       error = function(e) NULL)
    if (!is.null(review)) review$quick <- quick
    if (is.null(review)) {
      status("The extraction came back but the review could not be computed from it.")
      assign("extraction", extraction, envir = store)
      bump()
      return(invisible(FALSE))
    }
    assign("extraction", extraction, envir = store)
    assign("review", review, envir = store)
    assign("example", example, envir = store)
    bump()
    invisible(TRUE)
  }

  shiny::observeEvent(input$review, {
    if (reviewing()) return(status("A review is already running."))
    if (!exists("pdf", envir = store)) return(status("Upload a manuscript first."))
    if (!isTRUE(input$consent)) return(status("Tick the box to confirm the manuscript may be sent."))
    # receive() keeps the two within the limit; refused here, not at the
    # request, which would discard them both.
    if (length(store$pdf) + length(get0("supplement", envir = store)) > PAPER_REVIEW_MAX_PDF_BYTES)
      return(status("The files come to more than the 20 MB a review can send."))
    own <- ownKey()
    # Ticked with no key in the field, the review is not sent with the
    # operator's key instead.
    if (serverKeyed && useOwn() && is.null(own))
      return(status(paste0("Enter your own Anthropic API key, or untick \"", PAPER_REVIEW_OWN_KEY_LABEL,
                           "\" to use stanpumpR's.")))
    key <- paperReviewApiKey(own)
    if (is.null(key)) return(status(if (serverKeyed)
      paste0("stanpumpR's own key cannot be used just now; tick \"", PAPER_REVIEW_OWN_KEY_LABEL,
             "\" and enter yours.")
      else "No Anthropic API key is configured on this server; enter your own."))
    shinyjs::show("reviewBusy")
    shinyjs::hide("reviewLate")
    shinyjs::html("reviewBusyTitle", "Claude is reading the paper.")
    shinyjs::disable("review")
    status("Claude is reading the paper.")
    awaited(TRUE)
    rm(key)
    # The report of the LAST paper is dropped as this one is sent, with its
    # download links (output$downloadUI returns NULL without a review).  It
    # had stayed on screen under "Claude is reading the paper", unlabelled
    # and still downloadable, so the previous paper's findings read as the
    # findings of the paper now being read -- and the file a user saved then
    # was the earlier manuscript's (ChatGPT's soak audit, round 1 finding 6,
    # confirmed in round 2).  Nothing of a paper outlives its own review in
    # this tab, which is the whole design of it.
    suppressWarnings(rm(list = intersect("review", ls(store)), envir = store))
    bump()
    # The manuscript stays in the session's memory, out of the upload slot,
    # only until Claude's answer returns, so that a quick review can be sent
    # if this one is slow; then it is dropped, whatever the outcome (and at
    # Discard or the session's end before that).  The key is the user's own
    # or the operator's, resolved again when sent.
    store$inFlight <- list(pdf = store$pdf,
                           supplement = if (exists("supplement", envir = store)) store$supplement,
                           own = own)
    suppressWarnings(rm(list = intersect(c("pdf", "supplement"), ls(store)), envir = store))
    stored()
    hasPdf(FALSE)
    sendReview(PAPER_REVIEW_EFFORT)
  })

  # A full review still running after PAPER_REVIEW_LATE_SEC is offered a
  # quick one, once.
  shiny::observe({
    if (!reviewing() || quick() || lateOffered() || is.null(reviewStarted())) return()
    left <- PAPER_REVIEW_LATE_SEC - as.numeric(difftime(paperReviewNow(), reviewStarted(), units = "secs"))
    if (left > 0) return(shiny::invalidateLater(ceiling(left * 1000)))
    lateOffered(TRUE)
    shinyjs::show("reviewLate")
  })
  shiny::observeEvent(input$keepWaiting, shinyjs::hide("reviewLate"))
  shiny::observeEvent(input$quickReview, {
    shinyjs::hide("reviewLate")
    if (!reviewing() || quick() || stopForQuick() || admitting() || !exists("inFlight", envir = store)) return()
    # The stopped review is billed for what it had read, and counted.
    # A stop that cannot be confirmed leaves the full review running and
    # sends no quick one, rather than pay for two (CodeRabbit, PR #720).
    stopFull <- function() {
      stopForQuick(TRUE)
      status("Stopping the full review and starting a quick one.")
      if (is.function(running$stop) && isTRUE(running$stop())) return(invisible(TRUE))
      stopForQuick(FALSE)
      releaseReserved()
      status("The full review could not be stopped, so it goes on; no quick review was sent.")
      invisible(FALSE)
    }
    if (!is.null(store$inFlight$own)) return(stopFull())
    # With stanpumpR's own key, the quick review's place within the limit is
    # reserved first; with none left, the full review goes on (CodeRabbit,
    # PR #720).
    status("Checking that a quick review can be sent.")
    admitting(TRUE)
    askedFor <- running$generation
    promises::then(paperReviewSharedKeyAdmit(),
      onFulfilled = function(...) {
        admitting(FALSE)
        # A place that comes back after the review has moved on is given back.
        if (running$generation != askedFor || !shiny::isolate(reviewing()) || shiny::isolate(quick()) ||
            shiny::isolate(stopForQuick()) || !exists("inFlight", envir = store))
          return(paperReviewSharedKeyRelease())
        preAdmitted(TRUE)
        stopFull()
      },
      onRejected = function(e) {
        admitting(FALSE)
        status(paste("A quick review cannot be sent:", conditionMessage(e), "The full review goes on."))
      })
    NULL
  })

  shiny::observeEvent(reviewTask$status(), {
    if (reviewTask$status() %in% c("initial", "running")) return()
    # The full review stopped for a quick one: send the quick one now.
    if (isTRUE(stopForQuick())) {
      stopForQuick(FALSE)
      # (A full review that finished before it could be stopped is kept.)
      if (identical(reviewTask$status(), "error") && awaited() && exists("inFlight", envir = store)) {
        shinyjs::html("reviewBusyTitle", "Claude is reading the paper again, for a quick review.")
        status("Claude is reading the paper again, for a quick review.")
        admitted <- preAdmitted()
        preAdmitted(FALSE)
        sendReview(PAPER_REVIEW_QUICK_EFFORT, admitted = admitted)
        return()
      }
    }
    releaseReserved()
    shinyjs::hide("reviewBusy")
    shinyjs::hide("reviewLate")
    running$stop <- NULL
    # The countdown, with this review counted (or given back).
    countShared()
    # Whose key was sent, for the message if the API refuses it.
    sentOwn <- exists("inFlight", envir = store) && !is.null(store$inFlight$own)
    suppressWarnings(rm(list = intersect("inFlight", ls(store)), envir = store))
    stored()
    if (!awaited()) return()
    awaited(FALSE)
    result <- tryCatch(reviewTask$result(),
      paper_review_error = function(e) e,
      error = function(e) paperReviewError("unexpected", "The review failed unexpectedly."))
    if (inherits(result, "paper_review_error")) {
      advice <- paperReviewKeyAdvice(result$code, sentOwn)
      status(paste(conditionMessage(result), if (nzchar(advice)) advice,
                   "The manuscript has been discarded; upload it again to retry."))
      return()
    }
    assign("usage", result$usage, envir = store)
    # A review that could not be computed keeps runReview()'s word for it,
    # which this line wrote over with "Reviewed" (found reproducing Carbon's
    # third UI audit, 2026-11-15, H9)
    if (!runReview(result$extraction, quick = quick())) return()
    status(paste0(if (quick()) "A quick review, done" else "Reviewed", paperReviewUsageText(result$usage),
                  ". The manuscript itself has been ",
                  "discarded; the extraction is held in this session's memory until you discard it ",
                  "or close the page."))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$example, {
    runReview(paperReviewExample(), example = TRUE)
    status("Showing the built-in example, a fictional paper. Nothing was sent anywhere.")
  })

  shiny::observeEvent(input$discard, {
    paperReviewDiscard(store)
    droppedOnChoice[] <<- FALSE
    awaited(FALSE)
    stopForQuick(FALSE)
    releaseReserved()
    # Discarding while Claude reads the paper stops the read, rather than
    # only dropping its answer when it comes (Carbon's repository audit,
    # 2026-11-18): the manuscript is no longer being processed, nor billed.
    stopRunningReview()
    shinyjs::hide("reviewBusy")
    shinyjs::hide("reviewLate")
    hasPdf(FALSE)
    bump()
    # The fields showed the discarded files' names and "Upload complete"
    # (Shafer's test of 2026-11-17); they are emptied as the store is.
    for (field in c("manuscript", "supplement")) shinyjs::reset(field)
    # Every choice so far is discarded, and an upload still on its way is
    # dropped when it arrives (uploadStale()).
    uncertain[] <<- latestChoice > choiceAtArrival
    discardedThrough[] <<- latestChoice
    status("Discarded. Nothing about the paper remains in this session.")
  })

  review <- shiny::reactive({ version(); if (exists("review", envir = store)) store$review else NULL })

  output$status <- shiny::renderText(status())

  output$report <- shiny::renderUI({
    r <- review()
    if (is.null(r))
      return(htmltools::div(htmltools::h3("Single Paper Review"),
        htmltools::p("Upload one pharmacokinetic manuscript. Claude reads it, the model it describes is ",
                     "checked in stanpumpR for identifiability, internal consistency, its covariates and ",
                     "its figures, and the drug can then be simulated in the Simulator tab."),
        htmltools::p("Read the Privacy and help tab before uploading a confidential manuscript.")))
    tags <- tryCatch(paperReviewSilently(paperReviewReportTags(r, plots = TRUE)), error = function(e) NULL)
    shiny::validate(shiny::need(!is.null(tags), "The report could not be rendered."))
    htmltools::tagList(
      if (isTRUE(store$example)) htmltools::div(class = "alert alert-info",
        "This is the built-in example: a fictional paper with a deliberate misprint."),
      tags)
  })

  output$downloadUI <- shiny::renderUI({
    if (is.null(review()) || !isTRUE(paperReviewConfig("paper_review_download", TRUE))) return(NULL)
    htmltools::div(style = "margin-top: 12px;",
      shiny::downloadButton(session$ns("download"), "Download the report (HTML)"),
      shiny::downloadButton(session$ns("downloadWord"), "Download the report (Word)",
                            style = "margin-top: 6px;"))
  })
  # Shiny writes the page to a temporary file it owns and deletes once served.
  # The link can be followed after Discard (the button goes, a link already
  # taken does not) or for a report that cannot be written; each gets a page
  # that says so.  After Discard it served paperReviewReportPage(NULL), which
  # says "Claude found no pharmacokinetic model in this document" of a paper
  # never read, and a report that failed served the browser an error
  # (Carbon's third UI audit, 2026-11-15, L1).
  output$download <- shiny::downloadHandler(
    filename = "single-paper-review.html",
    content = function(file) {
      r <- review()
      page <- if (is.null(r)) NULL
              else tryCatch(paperReviewSilently(paperReviewReportPage(r)), error = function(e) NULL)
      if (is.null(page)) page <- paperReviewNoReportPage(
        if (is.null(r)) "There is no review to download: it was discarded, or none has been made."
        else "The report could not be written.")
      writeLines(page, file, useBytes = TRUE)
    },
    contentType = "text/html")
  # The same report as a Word document (Shafer, 2026-11-16), built from the
  # same tags (R/paper-review-word.R), which leaves nothing in tempdir() but
  # the file Shiny serves and deletes.  As above, a link followed after
  # Discard, or a report that cannot be written, gets a document that says so.
  output$downloadWord <- shiny::downloadHandler(
    filename = "single-paper-review.docx",
    content = function(file) {
      r <- review()
      written <- !is.null(r) &&
        isTRUE(tryCatch({
          paperReviewSilently(paperReviewReportDocx(r, file))
          TRUE
        }, error = function(e) FALSE))
      if (!written) paperReviewNoReportDocx(
        if (is.null(r)) "There is no review to download: it was discarded, or none has been made."
        else "The report could not be written.", file)
    },
    contentType = PAPER_REVIEW_DOCX_TYPE)

  # --- Simulator ---------------------------------------------------------------

  # A paper with several models (a drug in two populations, two drugs) is
  # simulated one model at a time, chosen here; one model needs no choice.
  currentReview <- shiny::reactive({
    r <- review()
    if (is.null(r) || is.null(r$models)) return(r)
    m <- input$model
    if (is.character(m) && length(m) == 1 && m %in% names(r$models)) r$models[[m]] else r$models[[1]]
  })
  shiny::observeEvent(version(), {
    r <- review()
    if (!is.null(r) && !is.null(r$models)) {
      shiny::updateSelectInput(session, "model", choices = names(r$models), selected = names(r$models)[1])
      shinyjs::show("modelBox")
    } else {
      shinyjs::hide("modelBox")
    }
  }, ignoreInit = FALSE)

  shiny::observeEvent(list(version(), input$model), {
    r <- currentReview()
    if (is.null(r)) {
      shiny::updateSelectInput(session, "regimen", choices = character(0))
      shiny::updateSelectInput(session, "overlay", choices = character(0))
      doseTable(data.frame(Time = 0, Dose = 0, Units = "mg", stringsAsFactors = FALSE))
      return()
    }
    ref <- r$reference
    shiny::updateNumericInput(session, "weight", value = signif(ref$weight, 3))
    shiny::updateNumericInput(session, "height", value = signif(ref$height, 3))
    shiny::updateNumericInput(session, "age", value = signif(ref$age, 3))
    shiny::updateSelectInput(session, "sex", selected = ref$sex)
    regs <- r$extraction$regimens %or% list()
    ids <- vapply(regs, function(x) x$id %or% "", character(1))
    # paste0() of zero ids still gives one label, so a paper with no regimen
    # (the Duzitol editorial) needs its own case.
    labels <- if (length(ids)) paste0(ids, ": ", vapply(regs, function(x) x$description %or% "", character(1)))
              else character(0)
    shiny::updateSelectInput(session, "regimen", choices = stats::setNames(ids, labels))
    figs <- vapply(Filter(function(f) !identical(f$kind, "decrement"), r$figures),
                   function(f) f$id, character(1))
    shiny::updateSelectInput(session, "overlay", choices = c("None" = "", figs))
    units <- r$drug$units
    doseTable(data.frame(Time = 0, Dose = 0, Units = if (length(units)) units[1] else "mg",
                         stringsAsFactors = FALSE))
    first <- if (length(regs)) regs[[1]] else NULL
    setUnit(paperReviewRegimenTimeUnit(r$extraction, first), PAPER_REVIEW_MAX_TIME_DEFAULT)
  }, ignoreInit = FALSE)

  # The user picked another unit: convert what is shown.
  shiny::observeEvent(input$timeUnit, {
    # One of the offered units: another was stored as the table's unit, and
    # every later conversion read it as no unit (Carbon's UI audit,
    # 2026-11-14, F6G)
    if (!isTRUE(asScalarString(input$timeUnit) %in% PAPER_REVIEW_SIM_TIME_UNITS)) return()
    if (identical(input$timeUnit, tableUnit())) return()
    # A Max time that cannot be used (blank, say) becomes the default rather
    # than following the table into the new unit as NA.
    maximumMinutes <- paperReviewMaxTimeMinutes(input$maximum, unitMinutes())
    if (is.na(maximumMinutes)) maximumMinutes <- PAPER_REVIEW_MAX_TIME_DEFAULT
    # A table cut to fit (more rows than the grid holds, which only a forged
    # value can send) is not stored cut: the unit stays as it was and the
    # table is left to be refused by the simulation (CodeRabbit, PR #691)
    if (!is.null(input$doses) &&
        tableGridTruncated(tableGridRead(input$doses, paperReviewDoseColumns("", character(0))))) {
      shiny::showNotification(sprintf("The dose table holds at most %d rows; the time unit was not changed.",
                                      MAX_DOSE_ROWS - 1L), type = "warning")
      setUnit(tableUnit(), maximumMinutes)
      return()
    }
    current <- dosesNow()
    attr(current, "problem") <- NULL
    doseTable(current)
    setUnit(input$timeUnit, maximumMinutes)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$loadRegimen, {
    r <- currentReview(); if (is.null(r)) return()
    if (length(r$severalDrugs) > 1) {
      shiny::showNotification(paperReviewSeveralDrugsMessage(r$severalDrugs),
                              type = "error", duration = 15)
      return()
    }
    regimen <- paperReviewRegimen(r$extraction, input$regimen)
    if (is.null(regimen)) return()
    rd <- paperReviewRegimenDoses(regimen)
    d <- rd$doses
    # Every dose of another substance is left out, and said: the regimen of a
    # reversal or interaction study doses two drugs and the dose table holds
    # the one this model describes (paperReviewModelledDoses(); ChatGPT's
    # round-3 soak audit, finding 1).
    if (length(rd$others)) {
      shiny::showNotification(sprintf(
        "Left out, as this model is of %s: %s.",
        r$extraction$drug$name %or% "the drug whose concentrations the paper models",
        paste(rd$others, collapse = ", ")),
        type = "message", duration = 10)
    }
    if (nrow(d) == 0) {
      if (length(rd$others)) shiny::showNotification(
        "This regimen doses no drug this paper models, so there is nothing to load.",
        type = "warning")
      return()
    }
    # The grid holds MAX_DOSE_ROWS - 1 rows; a longer regimen (an hourly
    # bolus for 500 hours) would be cut by the browser and then refused, or
    # cut without a word by a change of time unit, so it is refused here.
    if (nrow(d) > MAX_DOSE_ROWS - 1L) {
      shiny::showNotification(sprintf(
        "This regimen has %d doses; the dose table holds at most %d. Enter a shorter part of it by hand.",
        nrow(d), MAX_DOSE_ROWS - 1L), type = "warning")
      return()
    }
    doseTable(d)
    # In the unit the paper uses for this regimen.
    # Twice the regimen, within the limit the Max time is held to: a regimen
    # past day 182.5 set a Max time paperReviewMaxTimeMinutes() refused, and
    # the plot asked for a value the app had chosen itself (the code review
    # of PR #682, 2026-11-15)
    setUnit(paperReviewRegimenTimeUnit(r$extraction, regimen),
            min(PAPER_REVIEW_MAX_TIME_LIMIT, max(PAPER_REVIEW_MAX_TIME_DEFAULT, ceiling(max(d$Time) * 2))))
  })

  # The doses as text, read as R reads them (validateDose()): a numeric
  # column parsed "1,000" as 1 and "1,5" as 1.5, and refused nothing where it
  # was typed (docs/grid-replacement.md, step 3 of the migration order)
  output$dosesUI <- shiny::renderUI({
    r <- currentReview()
    units <- if (is.null(r)) "mg" else r$drug$units
    d <- doseTable()
    d$Units <- as.character(d$Units)
    d$Time <- signif(d$Time / unitMinutes(), 6)
    # Up to four blank rows to type into, never past the grid's limit, which
    # would make tableGridRead() report the table as cut.
    blankRows <- max(0L, min(4L, MAX_DOSE_ROWS - 1L - nrow(d)))
    blank <- data.frame(Time = rep(NA_real_, blankRows), Dose = rep(NA_real_, blankRows),
                        Units = rep(NA_character_, blankRows))
    shiny::div(style = "max-width: 520px",
      tableGridInput(session$ns("doses"), paperReviewDoseColumns(unitName(), units),
                     rbind(d, blank), rowMenu = TRUE, height = 230, label = "Doses"))
  })

  dosesNow <- shiny::reactive({
    # Minutes, whatever the table shows.
    shown <- !is.null(input$doses)
    d <- if (shown) tableGridRead(input$doses, paperReviewDoseColumns("", character(0))) else doseTable()
    if (is.null(d)) d <- doseTable()
    names(d)[1:3] <- c("Time", "Dose", "Units")
    # A row the grid would not have sent, from a browser that may send
    # anything: a time or dose validateDose() refuses (past MAX_DOSE_VALUE,
    # say), or a unit the paper's drug does not offer.  Read before, it was
    # simulated without a word, an unoffered "mcg" or "g" as itself and
    # anything else as mg (ChatGPT's fourth review, F01).  A row still
    # being filled in, with a cell blank, is passed over as before.
    problem <- NULL
    # A table cut to fit was never one the grid sent (Gemini's production
    # audit, 2026-11-08, finding 6)
    if (shown && tableGridTruncated(d)) {
      problem <- sprintf("The dose table holds at most %d rows.", MAX_DOSE_ROWS - 1L)
    }
    if (shown) {
      r <- currentReview()
      units <- if (is.null(r)) character(0) else as.character(r$drug$units)
      filled <- nzchar(trimws(d$Time)) & nzchar(trimws(d$Dose)) & !is.na(d$Units) & nzchar(d$Units)
      readable <- function(x) vapply(x, function(v) nzchar(validateDose(v)), logical(1), USE.NAMES = FALSE)
      bad <- filled & !(readable(d$Time) & readable(d$Dose) & d$Units %in% units)
      if (any(bad)) {
        problem <- paste(c(problem, sprintf(paste0("Row %s cannot be simulated: enter a time and a dose from 0 to ",
                                                   "1,000,000,000, and a unit from the list (%s)."),
                                            paste(which(bad), collapse = ", "), paste(units, collapse = ", "))),
                         collapse = " ")
        d <- d[!bad, , drop = FALSE]
      }
      # Read as validateDose() reads them: "1,000" passed the check above and
      # was then dropped by as.numeric() below without a word (the same audit)
      # A blank is left blank: validateDose() reads it as 0, which put a row
      # still being filled in (a dose and unit, no time) at time 0 (CodeRabbit)
      fill <- function(x) vapply(x, function(v) {
        if (isBlankEntry(v)) return(v)
        r <- validateDose(v)
        if (nzchar(r)) r else v
      }, character(1), USE.NAMES = FALSE)
      d$Time <- fill(d$Time)
      d$Dose <- fill(d$Dose)
    }
    d <- d[is.finite(suppressWarnings(as.numeric(d$Time))) &
             is.finite(suppressWarnings(as.numeric(d$Dose))) & !is.na(d$Units) & nzchar(d$Units), ,
           drop = FALSE]
    d$Time <- as.numeric(d$Time) * if (shown) unitMinutes() else 1
    d$Dose <- as.numeric(d$Dose)
    d <- d[order(d$Time), , drop = FALSE]
    attr(d, "problem") <- problem
    d
  })

  patient <- shiny::reactive(list(weight = input$weight, height = input$height,
                                  age = input$age, sex = input$sex))

  simulation <- shiny::reactive({
    r <- currentReview()
    shiny::validate(shiny::need(!is.null(r), "Review a paper, or try the example, first."))
    # A paper that models more than one drug is not simulated at all: the
    # model built from it could hold one drug's parameters under another's
    # name, and that is the curve a reviewer would be looking at (Shafer,
    # 2026-12-13; paperReviewSeveralDrugs()).
    shiny::validate(shiny::need(length(r$severalDrugs) < 2,
                                paperReviewSeveralDrugsMessage(r$severalDrugs)))
    p <- patient()
    shiny::validate(shiny::need(
      is_valid_number(p$weight, MIN_WEIGHT, MAX_WEIGHT) && is_valid_number(p$height, MIN_HEIGHT, MAX_HEIGHT) &&
        is_valid_number(p$age, MIN_AGE, MAX_AGE), "Enter a weight, height and age in range."))
    d <- dosesNow()
    shiny::validate(shiny::need(is.null(attr(d, "problem")), attr(d, "problem")))
    shiny::validate(shiny::need(nrow(d) > 0 && any(d$Dose > 0), "Enter a dose."))
    drug <- paperReviewSilently(paperReviewDrug(r$extraction, p, r$identifiability$closed,
                                                absorption = simAbsorption(), absorptions = r$absorptions))
    shiny::validate(shiny::need(drug$ok, paste(drug$problems, collapse = " ")))
    maximum <- paperReviewMaxTimeMinutes(input$maximum, unitMinutes())
    # The limit in the unit shown, and in days where that is another unit
    # ("365 days (365 days)" read twice in days)
    shiny::validate(shiny::need(!is.na(maximum), sprintf(
      "Enter a Max time greater than 0 and no longer than %s %s%s.",
      format(signif(PAPER_REVIEW_MAX_TIME_LIMIT / unitMinutes(), 6), big.mark = ",", scientific = FALSE),
      unitName(), if (unitMinutes() == MINS_PER_DAY) "" else " (365 days)")))
    maximum <- max(maximum, max(d$Time) + 1)
    # Run on far enough to cover an overlaid figure's points.
    fig <- Filter(function(f) identical(f$id, input$overlay), r$figures)
    if (length(fig)) maximum <- max(maximum, max(fig[[1]]$points$time, na.rm = TRUE) * 1.05)
    sim <- tryCatch(paperReviewSimulate(drug, p, d, maximum), error = function(e) e)
    shiny::validate(shiny::need(!inherits(sim, "error"),
                                if (inherits(sim, "error")) conditionMessage(sim) else ""))
    list(drug = drug, sim = sim)
  })

  # The absorption extravascular doses take: the selected regimen's when it
  # has one (each formulation its own), else the first regimen that does.
  simAbsorption <- shiny::reactive({
    r <- currentReview()
    if (is.null(r)) return(NULL)
    usable <- Filter(function(a) isTRUE(a$ok), r$absorptions %or% list())
    if (length(usable) == 0) return(NULL)
    own <- usable[[asScalarString(input$regimen)]]
    if (is.null(own)) usable[[1]] else own
  })

  output$simulatorNote <- shiny::renderUI({
    r <- currentReview()
    if (is.null(r)) return(NULL)
    # A refused paper has no model, so this must not say it has one: the
    # note described "the paper's model, built in this session's memory"
    # beside a simulator that refuses to build one (CodeRabbit's review of
    # PR 1303).  The refusal itself is said where the curve would be.
    if (length(r$severalDrugs) > 1) return(NULL)
    a <- simAbsorption()
    absorptionText <- if (is.null(a)) NULL else {
      regimen <- paperReviewRegimen(r$extraction, a$regimen)
      htmltools::p(style = "margin: 6px 0 0 0;", paste0(
        "Extravascular doses use the absorption of ",
        if (is.null(regimen)) gsub("_", " ", a$route) else paste0(a$regimen, " (", regimen$description, ")"),
        ": ka ", prFmt(a$ka * 60), " /h from ", a$sources[["ka"]] %or% "printed",
        "; F ", prFmt(a$F), if (!is.null(a$sources[["F"]])) paste0(" from ", a$sources[["F"]]) else "",
        if (a$fraction != 1) paste0("; each dosed mg is ", prFmt(a$fraction), " mg of the analyte") else "",
        ". Choose another regimen above to use its absorption."))
    }
    htmltools::div(class = "alert alert-secondary", style = "font-size: 0.9em;",
      htmltools::strong(r$drug$defaults$Drug), ": the paper's model, built in this session's ",
      "memory for the patient entered. It is not a stanpumpR library drug and was not reviewed ",
      "by anyone. Covariates the simulator does not take are held at their reference values.",
      absorptionText)
  })

  output$simPlot <- shiny::renderPlot({
    s <- simulation()
    curve <- s$sim$curve
    Time <- Concentration <- Site <- time <- observed <- NULL
    long <- rbind(data.frame(Time = curve$Time, Concentration = curve$Cp, Site = "Plasma"),
                  if (any(is.finite(curve$Ce)) && any(curve$Ce > 0))
                    data.frame(Time = curve$Time, Concentration = curve$Ce, Site = "Effect site"))
    if (isTRUE(input$logY)) long <- long[long$Concentration > 0, ]
    axis <- list(minutes = unitMinutes(), label = unitName())
    long$Time <- long$Time / axis$minutes
    # stanpumpR's convention: plasma solid, effect site dashed.
    p <- ggplot2::ggplot(long, ggplot2::aes(Time, Concentration, linetype = Site)) +
      ggplot2::geom_line(colour = "#1f4e9c", linewidth = 1) +
      ggplot2::scale_linetype_manual(values = c(Plasma = "solid", `Effect site` = "dashed")) +
      ggplot2::labs(x = paste0("Time (", axis$label, ")"), linetype = NULL,
                    y = paste0("Concentration (", s$drug$defaults$Concentration.Units, "/mL)"),
                    title = s$drug$defaults$Drug) +
      ggplot2::theme_bw(base_size = 14)
    r <- currentReview()
    if (nzchar(asScalarString(input$overlay))) {
      fig <- Filter(function(f) identical(f$id, input$overlay), r$figures)
      if (length(fig)) {
        pts <- fig[[1]]$points
        pts$time <- pts$time / axis$minutes
        p <- p + ggplot2::geom_point(data = pts, ggplot2::aes(time, observed),
                                     inherit.aes = FALSE, size = 2.5)
      }
    }
    if (isTRUE(input$logY)) p <- p + ggplot2::scale_y_log10()
    p
  })

  output$simParameters <- shiny::renderTable({
    # Every parameter the model implies for this patient, as Convert.xls
    # lists them: the covariates act on the volumes and clearances, and the
    # rest follows.
    paperReviewPKTable(simulation()$sim$pk$PK$default, tableUnit())
  }, caption = "Every parameter of the model, for this patient")
}

# A setting of the review app's configuration.
paperReviewConfig <- function(name, default = NULL)
{
  config <- .sprglobals$config
  value <- if (is.list(config)) config[[name]] else NULL
  if (is.null(value)) default else value
}

#' Launch Single Paper Review
#'
#' A separate app from \code{run_app()}: upload one pharmacokinetic
#' manuscript, have Claude extract its model through the Anthropic API, read a
#' review of it computed in stanpumpR, and simulate the paper's drug.  The API
#' key is the user's own, entered for the session, or else the operator's,
#' read from the \code{STANPUMPR_ANTHROPIC_API_KEY} or
#' \code{ANTHROPIC_API_KEY} environment variable or \code{anthropic_api_key}
#' in the config file (unless \code{paper_review_shared_key} is
#' \code{false}).  See
#' \code{docs/paper-review.md} and \code{docs/paper-review-privacy.md}.
#'
#' @param config_file Path to a YAML configuration file, read by
#'   [config::get()].
#' @return A Shiny app object.
#' @export
run_paper_review_app <- function(config_file = "config.yml")
{
  config <- tryCatch(config::get(file = config_file), error = function(e) list())
  config <- configWithEnvironment(config)
  .sprglobals$config <- config
  # Nothing from stanpumpR's own comment log reaches the console in this app.
  options(ECHO_OUTPUT_COMMENTS = NA)
  options(shiny.maxRequestSize = PAPER_REVIEW_MAX_UPLOAD_BYTES)
  shiny::shinyApp(paperReviewUI(), function(input, output, session) {
    # A dropped connection (a hidden pane, a sleeping laptop) may rejoin the
    # same session rather than leave an upload with nowhere to go.
    session$allowReconnect(TRUE)
    paperReviewServer(input, output, session)
  }, enableBookmarking = "disable")
}
