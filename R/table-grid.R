# The table grid: the dialogs' grids (inst/www/table-grid.js), in place of
# rhandsontable (docs/grid-replacement.md).  A grid is drawn from a column
# specification and the rows to show, and is read when its dialog's Apply or
# OK is pressed.

# The grids' scripts and styles, as one dependency that every grid carries,
# so a page loads them once with the first grid it draws: the app with its dose
# grid, the Single Paper Review app (run_paper_review_app()) with its doses.
# grid-funs.js holds what the grids share with R (validateTime(),
# validateDose(), the messages); dose-grid.js the dose grid; table-grid.js the
# dialogs' grid.
GRID_DEPENDENCY_SCRIPTS <- c("grid-funs.js", "dose-grid.js", "table-grid.js")
GRID_DEPENDENCY_STYLESHEET <- "grids.css"

gridDependency <- function() {
  htmltools::htmlDependency(
    name = "stanpumpr-grids",
    version = gridDependencyVersion(),
    src = system.file("www", package = "stanpumpR"),
    script = GRID_DEPENDENCY_SCRIPTS,
    stylesheet = GRID_DEPENDENCY_STYLESHEET,
    all_files = FALSE
  )
}

# The version and the files' own checksums, as the browser caches them by.
# NUMBERS, not the checksums' hex: htmltools resolves a dependency through
# numeric_version(), so a version with a letter in it stops every page that
# draws a grid (caught by test-table-grid.R's own render).  Seven hex
# digits a file, which is under the 2^31 a version component may hold.
gridVersionFrom <- function(version, sums) {
  if (!length(sums) || anyNA(sums)) return(version)
  parts <- suppressWarnings(strtoi(substr(sums, 1, 7), 16L))
  if (anyNA(parts)) return(version)
  paste(c(version, parts), collapse = ".")
}

# What a browser caches the grids' files by.
#
# The version goes in the URL the browser fetches, so a version that does
# not change when the files do is a stale copy waiting to happen.  It was
# the PACKAGE version, which is the same at every merge, and the files are
# served with Last-Modified and NO Cache-Control, so a browser applies
# heuristic freshness -- a tenth of the file's age -- and may use an old
# copy without asking.  Measured on 2026-12-13: a page served a grids.css
# without a rule that had just been added, which is how the Drug Thresholds
# fix came to look as though it had not arrived.  New HTML with old CSS or
# JS is the hazard, and it reaches every front-end change, not only that
# one: the HTML is never cached, so a change that moves behaviour from the
# R side into these files lands half-applied until the cache expires
# (Shafer, 2026-12-13: "Yes, fix the caching risk for grids.css").
#
# The files' own checksums answer it: the URL changes exactly when a file
# does, and not otherwise.  Read once for the process, an installed file
# not changing under a running app.
gridDependencyVersion <- function() {
  if (!is.null(.sprglobals$gridDependencyVersion))
    return(.sprglobals$gridDependencyVersion)
  version <- as.character(utils::packageVersion("stanpumpR"))
  www <- system.file("www", package = "stanpumpR")
  sums <- if (!nzchar(www)) NA_character_ else tryCatch(
    unname(tools::md5sum(file.path(www, c(GRID_DEPENDENCY_SCRIPTS, GRID_DEPENDENCY_STYLESHEET)))),
    error = function(e) NA_character_)
  out <- gridVersionFrom(version, sums)
  .sprglobals$gridDependencyVersion <- out
  out
}

# One column of a table grid.
#   type: "text", "time" (read as validateTime() reads it), "dose" and
#     "number" (as validateDose() reads them: 0 to MAX_DOSE_VALUE), "checkbox",
#     "select" (one of `options`, or of rowOptions[[i]] in row i) or
#     "readonly".
#   readonlyRows: the rows (1-based) whose cell cannot be changed.
#   wrapUnits: a select of dose units, shown wrapped after the route
#     (unitWrapText()).
tableColumn <- function(name, label = name,
                        type = c("text", "time", "dose", "number", "checkbox", "select", "readonly"),
                        options = NULL, rowOptions = NULL, readonlyRows = NULL,
                        width = NULL, wrapUnits = FALSE, tip = NULL) {
  type <- match.arg(type)
  col <- list(name = name, label = label, type = type)
  if (!is.null(options)) col$options <- I(as.character(options))
  if (!is.null(rowOptions)) col$rowOptions <- lapply(rowOptions, function(o) I(as.character(o)))
  if (length(readonlyRows) > 0) col$readonlyRows <- I(as.integer(readonlyRows) - 1L)
  if (!is.null(width)) col$width <- width
  if (isTRUE(wrapUnits)) col$wrapUnits <- TRUE
  if (!is.null(tip)) col$tip <- tip
  col
}

# The grid, with `data` (a data frame, one column per entry of `columns`, in
# order) as its rows.  `tag` is returned with every value (the Edit doses
# dialog's drug, so that Apply cannot write one drug's rows as another's from
# a grid left over from an earlier dialog).  `rowMenu`: rows can be inserted
# and removed (Shift+F10, the context-menu key or a right click), up to
# `maxRows`.  `label` names the grid to a screen reader (its caption), which
# is also told the keys.
#
# `height` is the grid's own scroll container's limit, carried as the custom
# property --table-grid-max-height, which grids.css applies to
# .table-grid-scroll: the grid must have ONE scroller, not two.  Until
# 2026-12-13 this div scrolled as well, so a long grid had the browser's
# vertical scrollbar twice over, the TABLE sized itself to the inner box's
# full width, and its last column's right 13 px sat under the inner
# scrollbar.  In the Drug Thresholds dialog, whose numbers are right
# aligned, that strip is where the value's last characters are: propofol's
# "1" was invisible, diazepam's "606" read "60" and vecuronium's "110" read
# "11" -- the dialog a clinician opens to READ the thresholds displayed a
# different number from the one it holds (Gemini's round-3 soak audit,
# F-10, carried as "clipping" through two rounds; measured here at 1280x712
# as 13 px of 89, and 0 px with one scroller).  The header, sticky inside
# the inner box while the outer was what scrolled, also left the dialog
# altogether on a wheel scroll (measured 2,000 px out of view; no auditor
# reported it).
tableGridInput <- function(inputId, columns, data, tag = NULL, rowMenu = FALSE,
                           maxRows = MAX_DOSE_ROWS - 1L, height = NULL, label = "Table") {
  rows <- lapply(seq_len(NROW(data)), function(i) {
    lapply(seq_along(columns), function(j) {
      v <- if (j <= NCOL(data)) data[[j]][[i]] else NA
      if (identical(columns[[j]]$type, "checkbox")) return(isTRUE(as.logical(v)))
      if (length(v) != 1 || is.na(v)) return("")
      if (is.numeric(v)) return(format(v, scientific = FALSE, digits = 15, trim = TRUE))
      as.character(v)
    })
  })
  spec <- list(columns = columns, rows = rows, rowMenu = isTRUE(rowMenu), maxRows = maxRows,
               label = label)
  if (!is.null(tag)) spec$tag <- tag
  htmltools::tagList(gridDependency(), htmltools::tags$div(
    id = inputId,
    class = "stanpumpr-table-grid",
    style = if (!is.null(height)) sprintf("--table-grid-max-height:%dpx", as.integer(height)),
    `data-spec` = as.character(jsonlite::toJSON(spec, auto_unbox = TRUE, null = "null"))
  ))
}

# What a table grid sent, as a data frame named by `columns` (text, and
# logical for a checkbox), or NULL for anything that is not a grid's value.
# Never an error, whatever the browser sent: an error in the observer that
# reads it would end the session.  A cell that is not one value is blank (or
# unticked); rows past `maxRows` are cut, and the table returned says so
# (tableGridTruncated()): a grid never sends more rows than it was drawn to
# hold, so a handler refuses such a table rather than store the cut one.
tableGridRead <- function(value, columns, maxRows = MAX_DOSE_ROWS - 1L) {
  if (!is.list(value) || is.null(value$rows)) return(NULL)
  rows <- value$rows
  if (is.matrix(rows)) rows <- lapply(seq_len(nrow(rows)), function(i) rows[i, ])
  if (!is.list(rows) && !is.character(rows)) return(NULL)
  rows <- as.list(rows)
  truncated <- length(rows) > maxRows
  if (truncated) rows <- rows[seq_len(maxRows)]
  out <- lapply(seq_along(columns), function(j) {
    checkbox <- identical(columns[[j]]$type, "checkbox")
    vals <- lapply(rows, function(r) {
      r <- if (is.list(r) || is.atomic(r)) as.list(r) else list()
      cell <- if (j <= length(r)) r[[j]] else NULL
      if (checkbox) {
        if (is.list(cell) && length(cell) == 1) cell <- cell[[1]]
        return(isTRUE(cell))
      }
      doseGridCell(cell)
    })
    if (checkbox) vapply(vals, isTRUE, logical(1)) else vapply(vals, identity, "")
  })
  names(out) <- vapply(columns, `[[`, "", "name")
  out <- as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
  if (truncated) attr(out, "truncated") <- TRUE
  out
}

# Did tableGridRead() cut the rows the browser sent?
tableGridTruncated <- function(table) isTRUE(attr(table, "truncated"))

# The tag the grid was drawn with (tableGridInput()), or ""
tableGridTag <- function(value) {
  if (!is.list(value)) return("")
  doseGridCell(value$tag)
}

# --- The dialogs' grids -------------------------------------------------------------

# Edit doses: Delete, Time, Dose (headed `doseLabel`, "Dose or Target" for a
# drug with TCI units, as the Add a dose dialog: app_server()'s
# doseFieldLabel()), and the drug's units
editDosesGridColumns <- function(units, doseLabel = "Dose") {
  list(
    tableColumn("Delete", type = "checkbox", width = 55),
    tableColumn("Time", type = "time", width = 70),
    tableColumn("Dose", label = doseLabel, type = "dose", width = 100),
    tableColumn("Units", type = "select", options = units, wrapUnits = TRUE)
  )
}

# Edit events: Delete, Time, and an event from the list
editEventsGridColumns <- function(events) {
  list(
    tableColumn("Delete", type = "checkbox", width = 55),
    tableColumn("Time", type = "time", width = 70),
    # wide enough for "Physiology" on one line: it was drawn a letter to a
    # line in the small dialog (Shafer, 2026-12-04)
    tableColumn("Event", type = "select", options = events, width = 190),
    # A Physiology row's recorded settings (R/physiologyEvents.R), shown and
    # carried back; made only by the Physiology panel's Apply
    tableColumn("Settings", type = "readonly", width = 160)
  )
}

# Suggest Dosing's targets: a time and a target concentration
targetGridColumns <- function() {
  list(
    tableColumn("Time", type = "time"),
    tableColumn("Target", type = "number")
  )
}

# Drug thresholds: the drug, which cannot be changed, and its threshold
thresholdGridColumns <- function() {
  list(
    tableColumn("Drug", type = "readonly"),
    tableColumn("Threshold", type = "number", width = 90)
  )
}

# The Drug Thresholds dialog (app_server()'s input$editThresholds), whose
# grid is thresholdGridColumns() and whose Apply is input$thresholdEditsOK.
# `showBox` offers the Show time until threshold box, which the dialog has
# only without normalization; `showThreshold` is its value.
#
# It is the ordinary width, not modalDialog()'s "s", which is 350 px and
# left the Drug cell 209 px: of the library's 506 rows two run past it,
# levodopaEntacaponeIntestinalGel at 31 characters and
# vancomycinKidneyTransplant at 26, so the dialog cut the NAME of the drug
# whose threshold was being read (Devin's round-3 soak audit, finding 5,
# raised by Gemini in round 2).  At the ordinary 500 px the longest name
# needs 252 px of the 352 the cell then holds, measured in the browser at
# 1280x712, so every name in the library fits.  The Edit events dialog was
# widened for the same reason (Shafer, 2026-12-04, "Physiology" drawn a
# letter to a line).
#
# `international` adds a line saying that the thresholds are in each drug's
# own unit even while the plot shows the units used outside the United States
# (R/internationalUnits.R): a threshold is stored and read back in the
# library's unit, and for a drug the plot shows in moles a number typed in
# those would be read as mcg/mL or ng/mL.
drugThresholdsModal <- function(showBox, showThreshold, international = FALSE) {
  modalDialog(
    title = "Drug Thresholds",
    p("Set the threshold concentration for each drug."),
    if (isTRUE(international))
      p(class = "small text-muted",
        INTERNATIONAL_THRESHOLDS_NOTE),
    p(class = "small text-muted",
      "Inhaled agents are in %, shown for this patient's age at 37 \u00b0C; the plot moves them with body temperature as MAC moves. The MAC row is in MAC equivalents (multiples of the age-adjusted MAC)."),
    if (isTRUE(showBox))
      checkboxInput("showThresholdModal", "Show time until threshold",
                    value = isTRUE(showThreshold)),
    shinycssloaders::withSpinner(uiOutput("editThresholdsUI")),
    br(),
    actionButton("thresholdEditsOK", "Apply", class = "btn-primary"),
    tags$button(
      type = "button",
      class = "btn float-right",
      `data-bs-dismiss` = "modal",
      "Cancel"
    ),
    footer = NULL,
    easyClose = TRUE
  )
}

# The Drug Library (drugLibraryGridData()).  mcg and ng differ only by the
# factor shown, so the concentration list offers those two; a drug in %,
# mmol or mOsm (an inhaled agent, calcium, mannitol) is simulated in those
# units by its own engine or conversion, and switching it to mcg or ng would
# break the dose conversion in simCpCe(), so its cell cannot be changed
# (Claude Code, 2026-10-17, from an external review).  The numbers are number
# cells, read as validateDose() reads them, so "1,000" is 1000 in the cell and
# at Apply alike; drugLibraryProblems() holds them to the same limits.  Class
# (what makes a drug an inhaled agent) is read-only (Gemini's production
# audit, 2026-11-08, finding 4).
drugLibraryGridColumns <- function(x) {
  list(
    tableColumn("Drug", type = "readonly", width = 130),
    tableColumn("Concentration.Units", type = "select", options = c("mcg", "ng"),
                readonlyRows = which(concentrationUnitsLocked(as.character(x$Drug),
                                                              as.character(x$Concentration.Units))),
                width = 90),
    tableColumn("Bolus.Units", type = "select", options = bolusUnits, width = 90),
    tableColumn("Infusion.Units", type = "select", options = infusionUnits, width = 110),
    tableColumn("Default.Units", type = "select", options = allUnits, wrapUnits = TRUE, width = 120),
    tableColumn("Units", width = 260),
    tableColumn("Color", width = 80),
    tableColumn("Lower", type = "number", width = 60),
    tableColumn("Upper", type = "number", width = 60),
    tableColumn("Typical", type = "number", width = 60),
    tableColumn("MEAC", type = "number", width = 60),
    tableColumn("Class", type = "readonly", width = 60)
  )
}

# Single Paper Review's doses: a time in the paper's unit, a dose and one of
# the drug's units
paperReviewDoseColumns <- function(unit, units) {
  list(
    tableColumn("Time", label = paste0("Time (", unit, ")"), type = "number"),
    tableColumn("Dose", type = "dose"),
    tableColumn("Units", type = "select", options = units)
  )
}
