# The tables a bookmark link restores, read as untrusted input.
#
# A bookmark is the address bar's query string, so anyone can write one and
# send it.  Until 2026-11-02 (the external security audit of that day,
# re-checked in a browser) onRestored() put the link's dose and event tables
# straight into the session: validateDoseTableInput() reads only complete
# rows (cleanDoseTable() drops the rest), so an incomplete row of any text, of
# any length, reached the dose grid unchecked; an unknown event replaced the
# plot with "Event table contains an unknown event"; an event table without
# an Event column stopped the restore part way; and a dose table that was a
# string rather than a table ended the session at startup.  Handsontable
# draws every cell as text, so none of it ran as script (that was tested:
# HTML-shaped cells, the editors open), but the grid is a frozen 6.2.2 with
# known advisories, and what it is handed should be what the user could have
# typed.
#
# So each table is rebuilt from what can be read: a cell that is not what the
# grid would accept is blanked (never replaced: a unit swapped for the drug's
# default could be a dose a thousand times off), the rows are capped, and the
# caller says so when anything was dropped.

#' The dose table of a bookmark link, as the grid would accept it
#'
#' @param x the link's `DT` value, as Shiny parsed it (anything)
#' @param drugDefaults the session's drug table
#' @param limit the most rows kept: the dose grid's, MAX_DOSE_ROWS - 1, but
#'   for GasEngineR's own saved case (gasLiveFromLink(local = TRUE))
#' @returns list(table = a dose table of character columns Drug, Time, Dose,
#'   Units with at least one row, changed = TRUE when anything was blanked or
#'   dropped, notes = sentences saying what a renamed drug's rows became,
#'   which the caller shows as they are)
#' @noRd
restoredDoseTable <- function(x, drugDefaults, limit = MAX_DOSE_ROWS - 1L)
{
  columns <- c("Drug", "Time", "Dose", "Units")
  blank <- data.frame(Drug = "", Time = "", Dose = "", Units = "", stringsAsFactors = FALSE)
  table <- tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.list(x) || is.null(table) || !all(columns %in% names(table))) {
    return(list(table = blank, changed = !is.null(x), notes = character(0)))
  }
  table <- table[, columns, drop = FALSE]
  changed <- FALSE
  text <- function(v) {
    v <- if (is.list(v)) vapply(v, function(e) if (length(e) == 1 && !is.na(e)) as.character(e) else "", "")
         else as.character(v)
    v[is.na(v)] <- ""
    v
  }
  # The grid holds at most MAX_DOSE_ROWS - 1 rows.  Blank rows past them (the
  # one the new grid keeps below 499 doses) are dropped without a word; only
  # a row that held something is said (the external review of 2026-11-06,
  # Gemini's final pass: every table of 499 doses was said to be cut).
  keep <- limit
  if (nrow(table) > keep) {
    extra <- table[-seq_len(keep), , drop = FALSE]
    if (any(vapply(columns, function(cl) any(nzchar(trimws(text(extra[[cl]])))), logical(1)))) changed <- TRUE
    table <- table[seq_len(keep), , drop = FALSE]
  }
  for (col in columns) table[[col]] <- text(table[[col]])

  notes <- character(0)
  for (i in seq_len(nrow(table))) {
    renamed <- renamedDoseRow(table$Drug[i], table$Units[i], table$Dose[i])
    if (!is.null(renamed)) {
      table$Drug[i] <- renamed$drug
      table$Units[i] <- renamed$units
      table$Dose[i] <- renamed$dose
      notes <- union(notes, renamed$note)
    }
    row <- table[i, ]
    drug <- row$Drug
    # A model group's candidate is not offered for dosing (visibleDrugNames()),
    # so a link or a grid row naming one is read as an unknown drug.
    if (!nzchar(drug) || !drug %in% drugDefaults$Drug || drug %in% modelCandidates()) {
      # No drug, or one the library does not have: the row is empty
      if (any(nzchar(unlist(row)))) changed <- TRUE
      table[i, ] <- ""
      next
    }
    if (nzchar(row$Time)) {
      time <- if (nchar(row$Time) > MAX_TIME_STRING_LENGTH) "" else validateTime(row$Time)
      if (!nzchar(time)) changed <- TRUE
      table$Time[i] <- time
    }
    if (nzchar(row$Dose)) {
      dose <- if (nchar(row$Dose) > MAX_TIME_STRING_LENGTH) "" else validateDose(row$Dose)
      if (!nzchar(dose)) changed <- TRUE
      table$Dose[i] <- dose
    }
    if (nzchar(row$Units)) {
      offered <- unlist(drugDefaults$Units[match(drug, drugDefaults$Drug)])
      if (!row$Units %in% offered) {
        table$Units[i] <- ""
        changed <- TRUE
      }
    }
  }
  if (nrow(table) == 0) table <- blank
  rownames(table) <- NULL
  list(table = table, changed = changed, notes = notes)
}

#' A dose row of a drug since renamed, as its new name reads it
#'
#' Piperacillin was dosed itself until 2026-11-28, in "mg pip-tazo" (the
#' product's combined weight) or in mg of piperacillin; it is now given as
#' Zosyn, dosed by the product's weight (R/combination-products.R).  A
#' "pip-tazo" unit is exactly Zosyn's unit of the same name without the word;
#' a plain unit was piperacillin, 8/9 of Zosyn's weight, so a dose above 0 is
#' converted to the product at 9/8 in the same unit and said, and a 0 (a
#' stop on either basis) is kept as it is (Devin's QA and review of PR #1041).
#'
#' caffeineNeonatal was dosed itself until 2026-12-27, when Steven L. Shafer
#' retired it, `caffeine` having gained a clearance maturation that covers its
#' population (R/drugs_caffeine.R).  Its four units are all offered by
#' caffeine, which gained `mg citrate qd` and `mg/kg citrate qd` for this, and
#' both drugs dose caffeine citrate against a curve of caffeine base at the
#' same CAFFEINE_BASE_PER_CITRATE, so the row carries over unchanged and only
#' the name differs.  The curve does move a little -- `caffeine` runs about
#' 1.10 times the retired model over Lee's own patients -- which the note says,
#' because a clinician reopening a saved case should know the curve is not the
#' one they saved.
#'
#' @param drug,units,dose one row's Drug, Units and Dose, as text
#' @returns NULL for a row that names no renamed drug, else list(drug, units,
#'   dose, note), the note NULL where nothing needs saying
#' @noRd
# A measured level saved under a drug that no longer simulates under that name.
# renamedDoseRow() moves a link's DOSE rows, and until 2026-12-28 nothing moved
# the levels, so a saved case of caffeineNeonatal doses and caffeine levels
# reopened with the doses migrated and the levels stranded: the retired drug
# still has a library row, so restoredBayesObservations() kept them, and the
# fit then matched them against no simulated drug and the plot drew none of
# them (Devin's review of PR #1470).
#
# THE TWO RENAMES ARE NOT THE SAME KIND, which is why this is a list of its own
# and not renamedDoseRow()'s.  caffeineNeonatal is a RETIREMENT: nothing
# simulates under that name any more, so a level has to move with the doses.
# piperacillin is a PRODUCT rename: the dose rows become Zosyn, but
# expandCombinationProducts() turns those back into piperacillin rows before
# bayesUpdate() reads them (doseTableIV() in app_server()), so the simulated
# drug is still piperacillin and a level saved under it already matches --
# moving it to Zosyn would break what works.  A new rename has to decide which
# kind it is; test-caffeine-retirement-review.R holds both.
renamedObservationDrug <- function(drug)
{
  if (identical(drug, "caffeineNeonatal")) return("caffeine")
  NULL
}

renamedDoseRow <- function(drug, units, dose = "")
{
  if (identical(drug, "caffeineNeonatal")) {
    return(list(
      drug = "caffeine",
      units = if (is.na(units)) "" else units,
      dose = if (is.na(dose)) "" else dose,
      note = paste0(
        "caffeineNeonatal has been retired: caffeine now matures its clearance ",
        "with postmenstrual age and covers preterm neonates, so the link's rows ",
        "were read as caffeine, in the same units and doses. Enter the ",
        "Gestational age at birth in the Patient Profile. The curve is close to ",
        "the retired model's but not identical, about 1.10 times its clearance ",
        "in the patients it was fitted to.")))
  }
  if (!identical(drug, "piperacillin")) return(NULL)
  units <- if (is.na(units)) "" else units
  dose <- if (is.na(dose)) "" else dose
  keep <- list(drug = "Zosyn", units = units, dose = dose, note = NULL)
  if (!nzchar(units)) return(keep)
  product <- sub(" pip-tazo", "", units, fixed = TRUE)
  if (!identical(product, units)) { keep$units <- product; return(keep) }
  # A plain unit was mg of piperacillin. A 0 is a stop on either basis and is
  # kept as it is (Devin's review of PR #1041: clearing its unit dropped the
  # row and the infusion ran on); any other dose is converted exactly to the
  # product, 9/8 of it, in the same unit, and said.
  # read as the grid reads it, so "4,000" converts as 4000 (CodeRabbit on #1041)
  value <- suppressWarnings(as.numeric(tryCatch(validateDose(dose), error = function(e) "")))
  if (!is.finite(value) || value == 0) return(keep)
  keep$dose <- format(signif(value * 9 / 8, 10), scientific = FALSE, trim = TRUE)
  keep$note <- paste0(
    "Piperacillin is now dosed as Zosyn (piperacillin and tazobactam). The link's ",
    "piperacillin doses were converted to Zosyn, 9/8 of the piperacillin dose ",
    "(4 g piperacillin is 4.5 g of Zosyn), so the curve is unchanged.")
  keep
}

#' The event table of a bookmark link: the rows with a known event and a time
#'
#' @param x the link's `ET` value, as Shiny parsed it (anything)
#' @param eventDefaults the event table
#' @param empty the table to return when no row survives (eventTableInit)
#' @returns list(table, changed)
#' @noRd
restoredEventTable <- function(x, eventDefaults, empty)
{
  table <- tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function(e) NULL)
  if (!is.list(x) || is.null(table) || nrow(table) == 0) {
    return(list(table = empty, changed = !is.null(x) && !is.null(table) && nrow(table) > 0))
  }
  if (!all(c("Time", "Event") %in% names(table))) return(list(table = empty, changed = TRUE))
  event <- if (is.list(table$Event)) vapply(table$Event, function(e) if (length(e) == 1) as.character(e) else "", "")
           else as.character(table$Event)
  time <- suppressWarnings(as.numeric(if (is.list(table$Time)) vapply(table$Time, function(e)
    if (length(e) == 1) as.character(e) else "", "") else as.character(table$Time)))
  # A Physiology row keeps only settings physiologyEventDecode() reads, and
  # is dropped without them; every other row carries none
  settings <- if ("Settings" %in% names(table)) {
    s <- table[["Settings"]]
    if (is.list(s)) vapply(s, function(e) if (length(e) == 1) as.character(e) else "", "")
    else as.character(s)
  } else rep("", length(event))
  settings[is.na(settings)] <- ""
  physiology <- !is.na(event) & event == PHYSIOLOGY_EVENT_NAME
  readable <- !physiology | vapply(settings, function(x) !is.null(physiologyEventDecode(x)), TRUE)
  settings[!physiology] <- ""
  ok <- !is.na(event) & event %in% eventDefaults$Event & is.finite(time) & time >= 0 & readable
  ok[seq_along(ok) > MAX_EVENT_ROWS] <- FALSE
  ok[physiology & cumsum(physiology & ok) > PHYSIOLOGY_EVENT_MAX] <- FALSE
  if (!any(ok)) return(list(table = empty, changed = TRUE))
  list(table = eventTableRows(time[ok], event[ok], settings[ok]),
       changed = !all(ok))
}

# The settings a link carries, sent to the controls where the page build did
# not restore them.
#
# Shiny restores an input as the PAGE IS BUILT: every control calls
# shiny::restoreInput() and takes the link's value (app_ui()'s request
# function, which is also where an unreadable link is refused).  That needs
# the page build to be given the query string, and **Posit Connect Cloud does
# not give it one**: the same address serves the same bytes whatever it
# carries, so no input restores itself there.  What onRestored() applies from
# `_values_` -- the dose table, the events, the saved format -- comes back as
# it always did, because the server session builds its own restore context
# from the address the browser reports over the websocket.  So a shared link
# reopened with the right doses on the wrong patient: a default 60 kg,
# 50-year-old (the soak audit of 2026-12-11, Devin's finding 1 and Gemini's
# F-01, both confirmed as the host's; round 2's F-01 added timeMode,
# doseTableFormat, referenceTime, maximum and addedPlots).  It is the finding
# that decides whether stanpumpR.io can move there, because the same gap
# breaks "Reload this case", which is the whole of R/session-restore.R.
#
# Two properties make sending them from here safe on every host:
#
#   - **Only what differs is sent.**  Where the page build did restore the
#     inputs, every value already matches and nothing is sent at all, so on
#     shinyapps.io this changes nothing: no observer fires that did not fire
#     before, and the startup cost is unchanged.  The fix is inert on the
#     host we are on and acts only on the one that needs it.
#   - **Every value is checked here.**  app_ui() answers a link it cannot
#     build the page from with HTTP 400 (unreadableLinkResponse()), but that
#     guard reads the REQUEST'S query string, so on a host that withholds it
#     the guard never runs either.  This function is then the only thing
#     between the link and the controls, so it takes one ordinary value and
#     nothing else: a list or a vector where a control takes one value is
#     what stopped the page build in Carbon's UI audit of 2026-11-14 (F5),
#     and a string longer than a control's own limit is left out rather than
#     sent.  The readers downstream still hold each value to its own choices
#     (choiceOf(), asScalarNumeric()); this is the layer above them, not a
#     replacement for it.
#
# The time settings are deliberately not among them (BOOKMARK_INPUT_DEFERRED):
# the Max time and Min time sliders' range and step follow the unit, so
# setting one without the other leaves a value the slider cannot show.
# onRestored() sets all four together through timeApi$showTimeSettings().

# The time settings, which onRestored() sets together rather than one by one
BOOKMARK_INPUT_DEFERRED <- c("timeUnits", "timeMode", "maximum", "minimum")

# The page's controls that take MORE than one value, and the values each
# takes.  Additional plots is a checkbox group: it sends every box ticked, so
# the one-value rule below would drop a link with two of them ticked and
# restore neither (Devin's review of PR 1287).  Each is held to its own
# choices here, since nothing downstream does: the plot reads them with %in%,
# which an unknown value passes through in silence.
#
# A function and not a constant because R collates this file before
# constants.R, so PLOT_ID_MEAC and its kin do not exist while it is sourced.
bookmarkMultipleInputs <- function() {
  list(addedPlots = c(PLOT_ID_MEAC, PLOT_ID_INTERACTION, PLOT_ID_EVENTS))
}

#' The values of a control that takes more than one, or NULL for no change
#'
#' @param link what the link carried (anything)
#' @param choices the control's own values
#' @param held what the control holds now
#' @returns a character vector of the link's values that the control offers,
#'   or NULL where that is what it already holds
#' @noRd
restoredMultipleValue <- function(link, choices, held)
{
  if (is.null(link)) link <- character(0)
  if (!is.atomic(link) || is.factor(link)) return(NULL)
  link <- as.character(link)
  link <- unique(link[!is.na(link) & link %in% choices])
  if (!is.atomic(held) || is.factor(held)) held <- character(0)
  held <- as.character(held)
  held <- held[!is.na(held)]
  if (setequal(link, held)) return(NULL)
  link
}

#' The inputs of a bookmark link that the controls do not already hold
#'
#' @param stateInput onRestored()'s `state$input` (anything)
#' @param current function(name) giving the value that input holds now
#' @param exclude names to leave to the caller
#' @returns a named list of single values to send, in the link's own order
#' @noRd
restoredInputValues <- function(stateInput, current = function(name) NULL,
                                exclude = BOOKMARK_INPUT_DEFERRED)
{
  if (!is.list(stateInput)) return(list())
  names <- names(stateInput)
  if (is.null(names)) return(list())
  multiple <- bookmarkMultipleInputs()
  out <- list()
  for (i in seq_along(stateInput)) {
    name <- names[[i]]
    if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) next
    if (name %in% exclude) next
    value <- stateInput[[i]]
    if (name %in% names(multiple)) {
      value <- restoredMultipleValue(value, multiple[[name]], current(name))
      # [name] <- list(): a control with nothing ticked is character(0), and
      # [[name]] <- character(0) removes the entry rather than storing it
      if (!is.null(value)) out[name] <- list(value)
      next
    }
    # one ordinary value, or nothing: a list, a vector, a factor or a missing
    # value is not something a control sends
    if (!is.atomic(value) || length(value) != 1L || is.factor(value)) next
    if (is.na(value)) next
    if (is.character(value) && nchar(value, type = "bytes") > MAX_BOOKMARK_INPUT_CHARS) next
    if (sameBookmarkInput(value, current(name))) next
    out[[name]] <- value
  }
  out
}

#' Does a control already hold the link's value?
#'
#' Compared across the types a link and a control can differ in: a link's
#' JSON gives 50 where the control holds 50L, and "TRUE" where it holds TRUE.
#' Anything that is not one value is not a match, so the link's value is sent.
#'
#' @noRd
sameBookmarkInput <- function(link, held)
{
  if (!is.atomic(held) || length(held) != 1L || is.na(held)) return(FALSE)
  if (is.logical(link) || is.logical(held)) {
    return(identical(as.logical(link), as.logical(held)))
  }
  if (is.numeric(link) && is.numeric(held)) {
    return(isTRUE(all.equal(as.numeric(link), as.numeric(held))))
  }
  identical(as.character(link), as.character(held))
}

# A level is saved in the units the OLD drug's row was showing, so a rename
# into a row with different units has to convert it.  Both of today's pairs
# show mcg/mL, so this returns 1; it exists because the next rename may not,
# and reading a level on the wrong basis is a thousandfold error.
renameConcentrationScale <- function(from, to, defaults)
{
  units <- function(d) {
    row <- defaults$Concentration.Units[defaults$Drug == d]
    if (length(row) == 1) as.character(row) else NA_character_
  }
  a <- units(from)
  b <- units(to)
  if (is.na(a) || is.na(b)) return(1)
  mcgPerMlScale(a) / mcgPerMlScale(b)
}
