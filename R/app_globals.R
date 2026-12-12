blanks <- rep("", 6)
# The dose table the app opened with before the startup drug menu, and what
# the menu gives when Start is pressed with those four drugs ticked
# (startupDoseTable(STARTUP_DRUGS_DEFAULT); test-startup-drugs.R holds them
# equal).
doseTableInit <- data.frame(
  Drug = c("propofol","propofol","fentanyl","remifentanil","remifentanil","rocuronium", blanks),
  Time = c(as.character(rep(0,6)), blanks),
  Dose = c(as.character(rep(0,6)), blanks),
  Units = c("mg","mcg/kg/min","mcg","mcg","mcg/kg/min","mg", blanks)
)
doseTableNewRow <-  doseTableInit[7, ]
# The dose table a session holds until the startup menu fills it
doseTableBlank <- doseTableInit[7:12, ]
rownames(doseTableBlank) <- NULL

# One blank row with `template`'s columns: the least a dose table can hold,
# since the dose grid always keeps a row to type in.
blankDoseTableRow <- function(template) {
  row <- template[0, , drop = FALSE]
  row[1, ] <- ""
  rownames(row) <- NULL
  row
}

eventTableInit <- data.frame(
  Time = numeric(0),
  Event = character(0),
  # A Physiology row's recorded settings (physiologyEventEncode(),
  # R/physiologyEvents.R); "" for every other event
  Settings = character(0)
)

bookmarksToExclude <- c(
  # The pH-stat question's buttons
  "phStatYes", "phStatNo",
  # "Keep this case open" (R/session-restore.R): traffic, not a setting, and
  # in the link it would rewrite the case's address at every click
  "keepAlive",
  # The Bayesian Updating table, saved by onBookmark() as measurements
  "bayesTable",
  "bayesClear",
  # The Suggest a schedule dialog (R/tdm-schedule-server.R): what it writes
  # travels in the dose table, as any rows do
  "tdmScheduleOpen", "tdmScheduleDrug", "tdmScheduleDrug-selectized", "tdmScheduleStart",
  "tdmScheduleUnits", "tdmScheduleUnits-selectized", "tdmScheduleChange",
  "tdmScheduleChange-selectized", "tdmScheduleMaintenance", "tdmScheduleMetric",
  "tdmScheduleMetric-selectized", "tdmScheduleAfter", "tdmScheduleTarget", "tdmScheduleLower",
  "tdmScheduleUpper", "tdmScheduleReachBy", "tdmScheduleHoldTo", "tdmScheduleStep",
  "tdmScheduleMax", "tdmScheduleSuggest", "tdmScheduleApply", "tdmScheduleNextLevel",
  "editThresholds",
  "plotContainer_full_screen",
  "thresholdEditsOK",
  "editThresholdsTable",
  "showThresholdModal",
  "editEventsTableHTML",
  # The audit's "Break this session" button (R/self-test.R): a click, not a
  # state.  Restoring it from a link would re-fire the observer as the page
  # is built and end the session the link was opened to show.
  "selfTestFail",
  # The Visualizer's buttons: a click, not a state (Devin's round-6 audit,
  # L-5: a link carried openViewerDrug)
  "openViewer", "openViewerDrug", "viewerBlocked",
  "doseGrid",
  "doseGrid_history",
  "setTarget",
  "targetDrug",
  "targetDrug-selectized",
  "targetEndTime",
  "targetOK",
  "plot_click",
  "plot_dblclick",
  "plot_hover",
  "sidebarCollapsed",
  "sidebarItemExpanded",
  "simType",
  "maximum-selectized",
  "timeUnits-selectized",
  "showLongTermTime",
  "targetTableHTML",
  "editPriorDosesTable",
  "addDoseDrug",
  "addDoseAmount",
  "clickEvent",
  "clickEvent-selectized",
  "addDoseBtn",
  "addNewDrug",
  "addEventBtn",
  # The physiology panel's Create event dialog (R/physiologyEvents.R): a
  # bookmark restored the button press and created the event again
  # (ChatGPT's review of PR #796, finding 3).  Replaced by Apply on
  # 2026-12-04 (R/physiologyApply.R, whose controls are excluded with
  # PHYSIOLOGY_CONTROL_INPUTS); kept, since an older link may carry them
  "physiologyCreateEvent",
  "physiologyCreateEventBtn",
  "physiologyEventTime",
  # The panel's Reset to normal: a link made after a click carried the
  # click, so reopening it reset the physiology the link had saved (a
  # haemoglobin of 10 g/dL reopened at 15; Devin's QA of PR 1036, 2026-11-28)
  "physiologyReset",
  "addDoseTime",
  "clickTimeEvent",
  "addDoseUnits",
  "deleteAllDosesBtn",
  "confirmDeleteAllDoses",
  "deleteAllEventsBtn",
  "confirmDeleteAllEvents",
  "confirmRemoveMEAC",
  "confirmRemoveInteraction",
  "editDosesOK",
  "skipNextDoseBtn",
  "stopAdministrationBtn",
  "editEvents",
  "editEventsOK",
  "sendSlide",
  "recipient",
  "emailComments",
  "commentSafe",
  "drugEditsOK",
  "editDrugsHTML",
  "editDrugs",
  "hoverInfo",
  "debug_level",
  "profiler_threshold",
  "plotWidth",
  "show_intro_modal",
  # The startup drug menu (R/startup-drugs.R): what it chose is in the dose
  # table.  One checkbox group per entry in DRUG_CATEGORIES, which loads after
  # this file; test-startup-drugs.R checks that every one is listed here.
  "startup_ok",
  "startup_tour",
  "startupDrugs_1", "startupDrugs_2", "startupDrugs_3", "startupDrugs_4",
  "startupDrugs_5", "startupDrugs_6", "startupDrugs_7", "startupDrugs_8",
  "startupDrugs_9", "startupDrugs_10", "startupDrugs_11", "startupDrugs_12",
  "startupDrugs_13", "startupDrugs_14", "startupDrugs_15", "startupDrugs_16",
  "startupDrugs_17", "startupDrugs_18", "startupDrugs_19", "startupDrugs_20",
  "startupDrugs_21", "startupDrugs_22", "startupDrugs_23", "startupDrugs_all",
  "client_time",
  "dosetable_apply",
  "dosetable_undo",
  "dosetable_redo",
  "debug_area",
  "shinyalert",
  # The Help tab (R/help-server.R): which tab and page are open is not part of
  # a simulation
  "mainNav",
  "help_goto",
  "help_search",
  "help_scenario_load",
  "investigator_show"
)

# The installed build: the package version and the commit it was built from.
# The commit is the `commit` setting of config.yml, which the deploy workflows
# write with the SHA they check out and install, or, failing that, the
# RemoteSha that remotes::install_github() records in the DESCRIPTION (which
# shinyapps.io, installing from the manifest, does not carry).  Shown in the
# debug log at the start of every session and as the tooltip of the Source
# link, so that a browser session can be matched to a commit: a successful
# deploy run is not by itself the revision that is live.  (Claude Code,
# 2026-10-14, at the request of Steven L. Shafer.)
# The soak deployment's own marker.  A host that publishes from git runs
# neither deploy workflow, so it writes no config.yml and there is no `commit`
# to show: Posit Connect Cloud installs what renv.lock names and runs app.R
# from the checkout, and the Source tooltip there reads "commit not recorded",
# which leaves a session with no way to name the build it is running.  The
# adversarial UI audit needs that name -- a report is only worth anything
# against the build that produced it, and the soak is republished between
# rounds -- so the build carries a number of its own, bumped in the commit
# that precedes each republish and mapped to its commit in
# docs/audits/ui-soak/README.md.  It is deliberately NOT a SHA: a file cannot
# record the commit that contains it.  The soak publishes from master, so
# master is what carries the marker -- the first draft of this said master
# holds 0, which was written before anyone checked which branch the soak
# publishes from, and would have meant the marker never appeared at all.  A
# build of 0 is no marker and shows nothing, which is what a host with a real
# commit (shinyapps.io) wants.
# `pendingDeploy` is read from the GitHub copy of this file by the browser,
# not from here, so that a notice can change without a redeploy.
# (Claude Code, 2026-12-11, at the request of Steven L. Shafer.)
soakDeploy <- function(path = system.file("extdata", "deploy.json",
                                          package = "stanpumpR")) {
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !nzchar(path) || !file.exists(path)) return(NULL)
  value <- tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE),
                    error = function(e) NULL)
  if (!is.list(value)) return(NULL)
  scalar <- function(x) if (is.atomic(x) && length(x) >= 1L) x[1] else NA
  build <- suppressWarnings(as.integer(scalar(value$soakBuild)))
  if (length(build) != 1L || is.na(build) || build <= 0L) return(NULL)
  round <- suppressWarnings(as.integer(scalar(value$soakRound)))
  if (length(round) != 1L) round <- NA_integer_
  published <- scalar(value$soakPublished)
  published <- if (is.character(published) && !is.na(published) &&
                   nzchar(published)) published else NA_character_
  list(build = build, round = round, published = published)
}

stanpumpRBuild <- function(description = utils::packageDescription("stanpumpR"),
                           config = .sprglobals$config,
                           soak = soakDeploy()) {
  version <- if (is.list(description) && !is.null(description$Version)) as.character(description$Version) else NA_character_
  commit <- if (is.list(config) && is.character(config$commit) && nzchar(config$commit[1])) {
    config$commit[1]
  } else if (is.list(description) && !is.null(description$RemoteSha)) {
    as.character(description$RemoteSha)
  } else NA_character_
  label <- paste0("stanpumpR ", version,
                  if (!is.na(commit)) paste0(", commit ", substr(commit, 1, 7)) else ", commit not recorded",
                  if (is.list(soak)) paste0(", soak build ", soak$build,
                                            if (!is.na(soak$published)) paste0(" of ", soak$published) else "") else "")
  list(version = version, commit = commit, soak = soak, label = label)
}

outputComments <- function(
    ...,
    level = DEBUG_LEVEL_NORMAL,
    echo = getOption("ECHO_OUTPUT_COMMENTS", TRUE),
    sep = " ")
{
  isolate({
    session <- getDefaultReactiveDomain()

    if (!is.null(session) &&
        is.environment(session$userData) &&
        is.reactive(session$userData$debug) &&
        session$userData$debug() < level) {
      return()
    }

    argslist <- list(...)
    if (length(argslist) == 1) {
      text <- argslist[[1]]
    } else {
      text <- paste(argslist, collapse = sep)
    }

    # If this is called within a shiny app, try to get the active session
    # and write to the session's logger
    commentsLog <- function(x) invisible(NULL)
    if (!is.null(session) &&
        is.environment(session$userData) &&
        is.reactive(session$userData$commentsLog))
    {
      commentsLog <- session$userData$commentsLog
    }

    if (is.na(echo)) return()
    if (is.data.frame((text)))
    {
      con <- textConnection("outputString","w",local=TRUE)
      utils::capture.output(print(text, digits = 3), file = con, type="output", split = FALSE)
      close(con)
      # The table itself goes only to the session's own debug panel, which its
      # user sees; the server's log, kept by the host, gets its size.  A dose
      # or event table is a patient's regimen, and ?debug=1 is open to anyone
      # (the external security audit of 2026-11-02).
      if (echo)
      {
        cat(sprintf("<table: %d rows x %d columns>", nrow(text), ncol(text)), "\n")
      }
      # In one write: a line at a time copied the whole log once per line of
      # the table (Carbon's third UI audit, 2026-11-15, M7).
      commentsLog(appendDebugLog(commentsLog(), outputString))
    } else {
      if (echo)
      {
        cat(text, "\n")
      }
      commentsLog(appendDebugLog(commentsLog(), text))
    }
  })
}

# The debug log with `lines` added, each on a line of its own, and held to
# about DEBUG_LOG_MAX_CHARS: past it, the oldest lines go, all but the first
# line written, which names the build (app_server()), and a line says so.
appendDebugLog <- function(log, lines)
{
  out <- paste(c(log, lines), collapse = "\n")
  n <- nchar(out)
  if (n <= DEBUG_LOG_MAX_CHARS) return(out)
  dropped <- "\n[earlier lines dropped]"
  head <- regmatches(out, regexpr("^\n?[^\n]*", out))
  tail <- substring(out, n - DEBUG_LOG_MAX_CHARS + nchar(head) + nchar(dropped) + 1)
  # From the start of a line, and without an earlier note of what was dropped.
  tail <- sub("^[^\n]*", "", tail)
  if (startsWith(tail, dropped)) tail <- substring(tail, nchar(dropped) + 1)
  paste0(head, dropped, tail)
}

# Said when the Visualizer is opened while the dose grid holds edits not yet
# applied: it draws the plot, which is the applied dose table (launchViewer()
# in app_server(); Gemini's round-6 UI audit, V-07)
VIEWER_UNAPPLIED_MESSAGE <- paste(
  "The Visualizer shows the last applied dose table.",
  "Click Apply Changes to include your edits, and open it again.")
