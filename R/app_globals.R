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
  "tdmScheduleUnits", "tdmScheduleUnits-selectized", "tdmScheduleLevels",
  "tdmScheduleMaintenance", "tdmScheduleMetric",
  "tdmScheduleMetric-selectized", "tdmScheduleAfter", "tdmScheduleTarget", "tdmScheduleLower",
  "tdmScheduleUpper", "tdmScheduleReachBy", "tdmScheduleHoldTo", "tdmScheduleStep",
  "tdmScheduleMax", "tdmScheduleSuggest", "tdmScheduleApply", "tdmScheduleNextLevel",
  "tdmScheduleAucFrom", "tdmScheduleCourse", "tdmScheduleChangeMiss",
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
  # The email's comment box and its "no PHI" box, which the page no longer
  # has (2026-12-30; generateBodyText() in R/sendSlide.R).  They stay here
  # because a bookmark carries every input the browser sent, whether or not
  # the page has a control for it, and the email links to the bookmark: with
  # these two names dropped from the list, a comment a page forged under its
  # old name travelled in the emailed link, where before the box was removed
  # it had not (Devin's review of PR 1491, reproduced in a browser).  Nothing
  # reads either input; this keeps what is sent under them out of a link.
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

# The commit of the checkout the app is RUNNING FROM, read out of .git without
# calling git: `.git/HEAD` names a ref and the ref file holds the SHA (or HEAD
# holds the SHA itself, a detached checkout, which is what a publish usually
# leaves).  A packed ref is read from `.git/packed-refs`.  NA for anything
# unreadable, and for a worktree or submodule, whose `.git` is a file.
#
# This exists for a host that PUBLISHES FROM GIT and so runs neither deploy
# workflow: Posit Connect Cloud installs what renv.lock names and runs app.R
# from the checkout, writing no config.yml, so a session there said "commit not
# recorded" and could not be matched to a build -- which an audit, or a
# clinical report of a wrong number, needs (measured on the soak, 2026-12-10).
# Shafer's rule for the stamp is that the publish sets it and not a person
# (2026-12-13, "Absolutely set by the publish, not by a person"); on such a
# host the checkout IS what the publish left, so reading it is that rule kept
# rather than worked around.  It is the LAST resort: config.yml wins where a
# workflow wrote one, then the DESCRIPTION's RemoteSha.
# `want = "file"` answers with the path the SHA was read out of instead of
# the SHA itself, for deployedAt(): git rewrites the ref that HEAD points at
# whenever the commit moves, so that file's mtime is when this checkout BECAME
# this commit.  One walk serves both, so the commit and its date can never be
# read from different places.
commitFromCheckout <- function(root = ".", package = "stanpumpR",
                               want = c("sha", "file")) {
  want <- match.arg(want)
  tryCatch({
    # ... and only where the checkout is THIS package's own.  An installed
    # copy -- the Windows binary, which R CMD INSTALL builds and so carries no
    # RemoteSha -- run inside the user's own git-backed project would
    # otherwise report THAT project's HEAD as stanpumpR's commit, in the
    # Source tooltip and in the Simulation API's meta.build, which is a claim
    # about code that is not running (Devin's finding on PR 1311).  The
    # checkout must hold a DESCRIPTION naming this package: a host that
    # publishes from git has one, since the content IS the repository, and an
    # analysis project has none.
    described <- file.path(root, "DESCRIPTION")
    if (!file.exists(described)) return(NA_character_)
    named <- tryCatch(read.dcf(described, fields = "Package")[1, 1],
                      error = function(e) NA_character_)
    if (is.na(named) || !identical(as.character(named), package)) return(NA_character_)
    git <- file.path(root, ".git")
    if (!dir.exists(git)) {
      # a worktree's or submodule's .git is a FILE naming the real directory
      if (!file.exists(git)) return(NA_character_)
      pointer <- trimws(readLines(git, n = 1, warn = FALSE))
      if (!length(pointer) || !grepl("^gitdir:", pointer)) return(NA_character_)
      git <- trimws(sub("^gitdir:", "", pointer))
      # ... resolved where git resolves it, against the directory holding the
      # .git FILE and not the process's working directory, which is what a
      # submodule's relative pointer needs: read against the working directory
      # it gave NA for a checkout whose metadata was there all along
      # (CodeRabbit on PR 1311).  An absolute pointer -- what git writes for a
      # worktree -- is left alone.
      if (!grepl("^([A-Za-z]:)?[/\\\\]", git)) git <- file.path(root, git)
      if (!dir.exists(git)) return(NA_character_)
    }
    head <- file.path(git, "HEAD")
    if (!file.exists(head)) return(NA_character_)
    line <- trimws(readLines(head, n = 1, warn = FALSE))
    if (!length(line) || !nzchar(line)) return(NA_character_)
    # A worktree keeps its own HEAD but shares its REFS with the repository it
    # was cut from, which `commondir` names (relative to the worktree's own git
    # directory), so both places are looked in.
    dirs <- git
    common <- file.path(git, "commondir")
    if (file.exists(common)) {
      where <- trimws(readLines(common, n = 1, warn = FALSE))
      if (length(where) == 1 && nzchar(where)) {
        dirs <- c(dirs, if (grepl("^([A-Za-z]:)?[/\\\\]", where)) where
                        else file.path(git, where))
      }
    }
    # The file the SHA comes out of, which `want = "file"` answers with: HEAD
    # itself when it is detached, else the ref it names, else packed-refs.
    from <- head
    sha <- if (grepl("^ref:", line)) {
      ref <- trimws(sub("^ref:", "", line))
      at <- file.path(dirs, ref)
      at <- at[file.exists(at)]
      if (length(at)) {
        from <- at[[1]]
        trimws(readLines(at[[1]], n = 1, warn = FALSE))
      } else {
        packed <- file.path(dirs, "packed-refs")
        packed <- packed[file.exists(packed)]
        if (!length(packed)) return(NA_character_)
        from <- packed[[1]]
        rows <- readLines(packed[[1]], warn = FALSE)
        # The ref NAME is compared as text, never as a pattern: a branch may
        # hold a dot or a plus, which a regular expression reads as operators,
        # so `release/1.2.3` also matched `release/1-2-3` and took whichever
        # row came first -- another branch's commit (Devin's finding on PR
        # 1311, reproduced: the decoy's SHA was returned).
        fields <- strsplit(trimws(rows), "[ \t]+")
        hit <- Filter(function(f) length(f) >= 2 && identical(f[[2]], ref), fields)
        if (!length(hit)) return(NA_character_)
        hit[[1]][[1]]
      }
    } else line
    if (length(sha) != 1 || !grepl("^[0-9a-f]{7,40}$", sha)) return(NA_character_)
    if (identical(want, "file")) from else sha
  }, error = function(e) NA_character_)
}

# When the running copy was DEPLOYED, as a UTC string, or NA where nothing
# records it.  Three sources, in the order commitFromCheckout()'s own commit
# takes, so that a host which records one records both:
#
#   config$deployed    a value written into config.yml at publish time, the
#                      path the shinyapps.io deploy workflow already uses for
#                      `commit`.  It is deliberately NOT one of the content
#                      environment variables of R/config-environment.R, and
#                      that is not an oversight (Devin's finding on PR 1391):
#                      a host that has no config.yml is one where a person
#                      would have to type the value, it is read before the
#                      checkout and so wins, and nothing rewrites it at the
#                      next publish -- so it would be frozen at whatever was
#                      typed and would state a deployment time that is false,
#                      which is the failure the paragraph below exists to
#                      prevent.  Such a host dates itself from its checkout,
#                      and needs nobody to maintain it;
#   description$Built  the timestamp R CMD INSTALL writes into an installed
#                      package's DESCRIPTION ("R 4.6.1; ; 2026-12-23 07:01:12
#                      UTC; unix"), which is what the Windows binary carries.
#                      R writes that field in UTC, which is why it is read as
#                      UTC here;
#   the checkout's own DESCRIPTION mtime, which on a host that publishes from
#                      git is when it cloned the repository, and so is the
#                      build.  Only where the checkout is THIS package's,
#                      for the reason commitFromCheckout() gives at length:
#                      an installed copy run inside the user's own git-backed
#                      project would otherwise report that project's files.
#
# NEVER the process start time.  On Posit Connect Cloud a worker starts when
# the first user connects after an idle stretch, not when the content was
# published: measured 2026-12-23, the production worker started at 04:42 PST
# for a deployment made at 11:01 PM the night before, so a process clock
# would report a cold start as a deployment -- and it is printed on every
# figure, where a wrong answer is worse than none.
deployedAt <- function(description = utils::packageDescription("stanpumpR"),
                       config = .sprglobals$config,
                       root = ".", package = "stanpumpR") {
  shown <- function(x) {
    if (!length(x) || is.na(x[1])) return(NA_character_)
    text <- trimws(as.character(x[1]))
    if (!nzchar(text)) return(NA_character_)
    # The WHOLE value has to be a timestamp carrying a time, checked by shape
    # before it is parsed.  R's own parser tries a date-only format and
    # ignores whatever follows, so "2026-12-22 not a time" read as midnight
    # on the 22nd, and -- worse -- the ISO-8601 "2026-12-22T23:01:00Z" that a
    # workflow or an operator would naturally write lost its time and read as
    # midnight too, 23 hours out (CodeRabbit's finding on PR 1391, both
    # reproduced).  A wrong time printed on every figure is worse than none,
    # which is why a bare date is refused as well.
    text <- sub("[[:space:]]*([Zz]|[+-]00:?00)$", "", text)
    text <- sub("[[:space:]]+(UTC|GMT)$", "", text)
    text <- sub("^([0-9]{4}-[0-9]{2}-[0-9]{2})[Tt]", "\\1 ", text)
    if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}(:[0-9]{2})?$", text))
      return(NA_character_)
    # tryCatch, not suppressWarnings: as.POSIXct() THROWS on a string it
    # cannot read ("character string is not in a standard unambiguous
    # format"), so an unreadable value would have taken down the top line
    # that carries this (caught by test-build.R).  An out-of-range date --
    # "2026-13-45 00:00" passes the shape above -- lands here as NA.
    when <- tryCatch(as.POSIXct(text, tz = "UTC"),
                     error = function(e) NA, warning = function(w) NA)
    if (length(when) != 1 || is.na(when)) return(NA_character_)
    format(when, "%Y-%m-%d %H:%M UTC", tz = "UTC")
  }

  if (is.list(config) && is.character(config$deployed)) {
    said <- shown(config$deployed)
    if (!is.na(said)) return(said)
  }

  if (is.list(description) && !is.null(description$Built)) {
    fields <- trimws(strsplit(as.character(description$Built)[1], ";", fixed = TRUE)[[1]])
    if (length(fields) >= 3) {
      built <- shown(fields[3])
      if (!is.na(built)) return(built)
    }
  }

  tryCatch({
    described <- file.path(root, "DESCRIPTION")
    if (!file.exists(described)) return(NA_character_)
    named <- tryCatch(read.dcf(described, fields = "Package")[1, 1],
                      error = function(e) NA_character_)
    if (is.na(named) || !identical(as.character(named), package)) return(NA_character_)
    # The COMMIT's own file dates the checkout, not DESCRIPTION's: measured
    # 2026-12-23, a fast-forward pull left DESCRIPTION's mtime alone (and
    # .git/HEAD's too, HEAD still naming the same ref) while rewriting
    # .git/refs/heads/master, so dating it by DESCRIPTION would pair a new
    # commit with the previous checkout's time (Devin's finding on PR 1391).
    # A checkout with no git metadata -- a bundle the host unpacked -- has
    # only DESCRIPTION, whose mtime is then when the host wrote it.
    at <- commitFromCheckout(root, package, want = "file")
    dated <- if (is.character(at) && length(at) == 1 && !is.na(at)) at else described
    changed <- file.info(dated)$mtime
    if (length(changed) != 1 || is.na(changed)) return(NA_character_)
    format(changed, "%Y-%m-%d %H:%M UTC", tz = "UTC")
  }, error = function(e) NA_character_)
}

stanpumpRBuild <- function(description = utils::packageDescription("stanpumpR"),
                           config = .sprglobals$config,
                           soak = soakDeploy(),
                           checkout = commitFromCheckout(),
                           deployed = deployedAt(description, config)) {
  version <- if (is.list(description) && !is.null(description$Version)) as.character(description$Version) else NA_character_
  commit <- if (is.list(config) && is.character(config$commit) && nzchar(config$commit[1])) {
    config$commit[1]
  } else if (is.list(description) && !is.null(description$RemoteSha)) {
    as.character(description$RemoteSha)
  } else if (is.character(checkout) && length(checkout) == 1 && !is.na(checkout)) {
    checkout
  } else NA_character_
  deployed <- if (is.character(deployed) && length(deployed) == 1 && !is.na(deployed) &&
                  nzchar(deployed)) deployed else NA_character_
  label <- paste0("stanpumpR ", version,
                  if (!is.na(commit)) paste0(", commit ", substr(commit, 1, 7)) else ", commit not recorded",
                  if (!is.na(deployed)) paste0(", deployed ", deployed) else "",
                  if (is.list(soak)) paste0(", soak build ", soak$build,
                                            if (!is.na(soak$published)) paste0(" of ", soak$published) else "") else "")
  list(version = version, commit = commit, deployed = deployed, soak = soak, label = label)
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
