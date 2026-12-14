#' What the gas rules changed, in words
#'
#' The rows of `after` that `before` does not hold, as a sentence for a
#' notification: the rules write into a table the user built when the
#' altitude, the weight or the Procedure start changes, and they did so
#' without a word (Devin's round-6 audit, F-02: oxygen 2 became 3.4 L/min
#' when the altitude reached 7,000 m, and stayed 3.4 at sea level again).
#' @param before,after dose tables
#' @returns a string, or NULL when no row is new
#' @noRd
gasRulesChangeText <- function(before, after)
{
  key <- function(d) paste(d$Drug, d$Time, d$Dose, d$Units, sep = "\r")
  new <- after[!(key(after) %in% key(before)), , drop = FALSE]
  if (is.null(new) || !nrow(new)) return(NULL)
  rows <- sprintf("%s %s %s at %s", new$Drug, new$Dose, new$Units, new$Time)
  paste0("For the new settings the gas rules set ", paste(rows, collapse = "; "),
         ". Moving the setting back does not undo this: change the dose table to undo it.")
}

#####
# Functions that span the three input tables: dose table, events table, target table
#####

# Check if a drug has any non-zero doses in a dose table
drugHasNonZeroDoses <- function(dt, drug) {
  drugDoses <- dt[dt$Drug == drug & dt$Dose != "", ]
  any(suppressWarnings(as.numeric(drugDoses$Dose)) != 0, na.rm = TRUE)
}

# Coerce all columns to the correct data type and only keep full rows.  A
# missing cell (NA) is an empty one: NA != "" is NA, which kept a row of NAs.
cleanDoseTable <- function(DT) {
  DT$Drug    <- as.character(DT$Drug)
  DT$Units   <- as.character(DT$Units)
  DT$Dose    <- suppressWarnings(as.numeric(DT$Dose))
  DT$Time    <- as.character(DT$Time)
  filled <- function(x) !is.na(x) & x != ""
  DT <- DT[filled(DT$Drug) & !is.na(DT$Dose) & filled(DT$Time) & filled(DT$Units), ]
  DT
}

# The text columns of a table read from a grid, with every missing cell ("",
# NA) made "".  A table restored from a bookmark, or written by code, can hold
# NA where a grid holds "".
# Logical columns (a Delete checkbox) are left to the caller.
blankMissingCells <- function(table) {
  for (col in names(table)) {
    x <- table[[col]]
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) {
      x[is.na(x)] <- ""
      table[[col]] <- x
    }
  }
  table
}

# A Delete checkbox column as TRUE or FALSE: a pasted entry that is not a
# boolean reaches R as NA, and !NA kept a row of NAs (adversarial UI review,
# 2026-11, finding 13).  Treated as not ticked.
tickedRows <- function(x) {
  if (is.null(x)) return(logical(0))
  x %in% TRUE
}

# Guarantee a usable ventilation setting whenever a gas is in the dose table.
#
# Provenance: drafted by Claude Code (Claude Fable 5.1), 2026-10-05, at the
# request of Steven L. Shafer; run and verified on R 4.6.1 by
# tests/testthat/test-input-tables.R.
#
# Why: with no ventilation row the gas engine reads alveolar ventilation as
# 0 L/min, i.e. apnea.  Nothing then carries gas from the circuit to the
# alveoli, so every agent sits at 0% and oxygen is simply consumed.  The rule
# (Shafer): ventilation must be > 0 if a gas is present, so as soon as a gas is
# entered a ventilation row is added, and a ventilation dose that is blank,
# non-numeric or below 0 is replaced by the default, as is a 0 on the
# earliest row; a 0 on a later row is apnoea and stands (Shafer, 2026-12-09).
#
# Works on the RAW dose table (character columns, trailing blank rows), so the
# row it adds is visible and editable in the table rather than being a hidden
# engine default.  Returns DT untouched when there is nothing to do, so callers
# can use identicalTable() to see whether anything changed.
# The earliest ventilation row, as the rules choose it, named by its own
# three fields.  This IS the ownership token: the rules remember the row they
# wrote, and the row in front of them is theirs only while it still equals
# that, field for field.
#
# Ownership was first inferred -- the rate equalling the default for the
# patient the rules last ran on -- and both reviewers of PR 1307 broke it
# with the same shape of example: a rate the CLINICIAN typed that happens to
# equal some patient's default is adopted as the rules' own as soon as the
# recorded patient is that patient, and is then overwritten on the next
# change.  A number cannot say who wrote it, so it is recorded instead.
gasVentilationRow <- function(DT, reference = NULL) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(NULL)
  vent <- which(as.character(DT$Drug) == "ventilation")
  if (length(vent) == 0) return(NULL)
  filled <- function(x) !is.na(x) & as.character(x) != ""
  kept <- vent[filled(DT$Time[vent]) & filled(DT$Units[vent])]
  first <- gasEarliestRow(as.character(DT$Time), if (length(kept) > 0) kept else vent, reference)
  if (length(first) != 1) return(NULL)
  list(time = as.character(DT$Time[first]), dose = as.character(DT$Dose[first]),
       units = as.character(DT$Units[first]))
}

# `written` is the row the rules last wrote (gasVentilationRow()), NULL when
# they have written none: such a row -- a link's, a scenario's, or one typed
# before this session -- is never rewritten, there being nothing that says it
# was theirs.  `record` is an environment the rules report into, so that the
# caller learns what they wrote without the table carrying an attribute
# (identicalTable() compares with identical(), so an attribute there would
# make every table differ from itself and loop the renderer).
ensureGasVentilation <- function(DT, weight = 70, reference = NULL, body = NULL,
                                 written = NULL, record = NULL) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)

  drug <- as.character(DT$Drug)
  # any gas, the ventilation row itself included: a ventilation row typed
  # alone is given the default too, its rate blank or the 0 the dose grid
  # writes for a drug just named
  if (!any(drug %in% gasDrugNames())) return(DT)

  default <- as.character(defaultGasVentilation(weight, body = body))
  # A ventilation row the rules add, or complete, is in the fresh gas
  # compensation unit, the ventilation row's default since 2026-12-03 (Steven
  # L. Shafer, 2026-12-02: the Stanford Primus has a fresh gas decoupling
  # valve).  A row that has a unit, the user's or a link's, keeps it.
  defaultUnits <- GAS_VENTILATION_FGC_UNITS
  defaultFGC <- as.character(defaultGasVentilation(weight, compensated = TRUE, body = body))
  vent <- which(drug == "ventilation")
  # a row in the fresh gas compensation unit (GAS_VENTILATION_FGC_UNITS)
  # takes that unit's default and floor
  fgc <- function(rows) as.character(DT$Units[rows]) %in% GAS_VENTILATION_FGC_UNITS
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose[vent])))
  # A row with no usable rate (blank, unreadable, below 0, or the 0 the dose
  # grid writes for a drug just named, which has no time yet) is given the
  # default; so is a 0 on the earliest row, the ventilator having to start.
  # A 0 on a LATER row is apnoea and stands (Steven L. Shafer, 2026-12-09:
  # "0 ventilation means apnea here", after Devin's audit for Charles Minto
  # found Stop ventilation's 0 turned back into the default).
  bad  <- vent[is.na(dose) | dose < 0 | (dose == 0 & !(!is.na(DT$Time[vent]) & as.character(DT$Time[vent]) != ""))]
  # The ventilator may not START below the least ventilation that oxygenates
  # the patient on room air (minimumGasVentilation(); Steven L. Shafer,
  # 2026-12-01: "There should also be a minimum ventilator setting that
  # assures oxygenation on room air.  The ventilator can start faster than
  # that setting, but not slower").  Only the earliest row: a later one may
  # go lower, and the simulation stops if the patient cannot sustain it.
  floor <- minimumGasVentilation(weight, body = body)
  floorFGC <- minimumGasVentilation(weight, compensated = TRUE, body = body)
  # ... the earliest the simulation will keep (a row with no time or units is
  # dropped by cleanDoseTable(); CodeRabbit on PR 1142), and of two at one
  # time the last, which is the one the engine reads (Devin and CodeRabbit)
  filled <- function(x) !is.na(x) & as.character(x) != ""
  kept <- vent[filled(DT$Time[vent]) & filled(DT$Units[vent])]
  # A ventilation with a rate and no time or no units, and no complete row
  # beside it, would be dropped whole by cleanDoseTable() and the patient
  # left apnoeic, the simulation stopping for hypoxia within the minute: it
  # is given the time 0 and the default unit, as a row with no usable rate is
  # below (Gemini's round-4 audit, C-01)
  unfinished <- setdiff(vent[!(is.na(dose) | dose <= 0)], kept)
  if (length(kept) == 0 && length(unfinished) > 0) {
    for (col in c("Time", "Units")) DT[[col]] <- as.character(DT[[col]])
    DT$Time[unfinished][!filled(DT$Time[unfinished])]   <- "0"
    DT$Units[unfinished][!filled(DT$Units[unfinished])] <- defaultUnits
    return(ensureGasVentilation(DT, weight, reference, body, written, record))
  }
  # A timed 0 with no units is given the default unit only, its 0 kept, so
  # that it is a row the earliest is chosen among: cleanDoseTable() would
  # drop it, and the start with it (CodeRabbit on PR 1251)
  unitless <- vent[!is.na(dose) & dose == 0 & filled(DT$Time[vent]) & !filled(DT$Units[vent])]
  if (length(unitless) > 0) {
    DT$Units <- as.character(DT$Units)
    DT$Units[unitless] <- defaultUnits
    return(ensureGasVentilation(DT, weight, reference, body, written, record))
  }
  first <- gasEarliestRow(as.character(DT$Time), if (length(kept) > 0) kept else vent, reference)
  # The earliest row's 0 is the ventilator's start, and is given its default;
  # only once every other row is repaired, a repaired row moved to time 0
  # being the earliest then, so a later 0 stays apnoea (CodeRabbit on PR 1251)
  if (length(bad) == 0) {
    zeroFirst <- intersect(first, vent[!is.na(dose) & dose == 0])
    if (length(zeroFirst)) bad <- zeroFirst
  }
  if (length(first) == 1 && fgc(first)) floor <- floorFGC
  # (only once every row is usable: a row repaired below may turn out to be
  # the earliest, and the floor is then that row's; CodeRabbit on PR 1147)
  # A row the rules themselves wrote follows the patient, up or down: they
  # otherwise only ever RAISE, so a row written for a 60 kg default stayed at
  # that rate for a 70 kg patient and settled his arterial carbon dioxide at
  # 43.1 rather than 40 (the round-1 soak audit; Shafer, 2026-12-13, asked
  # whether it should be recomputed: "Yes").
  #
  # Ownership is settled BEFORE the floor, so that such a row takes the new
  # patient's default -- which already satisfies the floor -- rather than
  # being clamped to the floor and thereby ceasing to equal any default at
  # all, which lost ownership for good (Devin's finding on PR 1307: at 60 to
  # 100 kg the row stopped at the 6.3 minimum instead of the 8.1 default, and
  # returning to 60 kg left it there).
  owned <- length(bad) == 0 && length(first) == 1 &&
    !is.null(written) && identical(gasVentilationRow(DT, reference), written)
  stale <- integer(0)
  if (isTRUE(owned)) {
    now <- as.character(defaultGasVentilation(weight, compensated = fgc(first), body = body))
    if (!identical(as.character(DT$Dose[first]), now)) stale <- first
  }
  # The floor is for a rate the CLINICIAN set: raising theirs is all the rules
  # may do to it, so a floor-raised row is not theirs afterwards either -- the
  # number came from the clinician and only its size was corrected.
  slow <- if (length(bad) == 0 && length(stale) == 0 && length(first) == 1 &&
              dose[match(first, vent)] < floor) first else integer(0)
  if (length(vent) > 0 && length(bad) == 0 && length(slow) == 0 && length(stale) == 0) {
    if (!is.null(record)) record$wrote <- if (isTRUE(owned)) written else NULL
    return(DT)
  }

  # Something has to be written, so make sure the columns can take it.
  for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])

  if (length(vent) == 0) {
    # Insert directly below the last filled row, above the trailing blank rows.
    last <- max(which(drug != ""))
    new  <- DT[last, , drop = FALSE]
    new$Drug <- "ventilation"; new$Time <- "0"; new$Dose <- defaultFGC; new$Units <- defaultUnits
    DT <- rbind(DT[seq_len(last), , drop = FALSE], new, DT[-seq_len(last), , drop = FALSE])
    rownames(DT) <- NULL
  } else {
    was <- gasVentilationRow(DT, reference)   # the earliest row before the repair
    # A row with no time or units would be dropped by cleanDoseTable(), leaving
    # the patient apneic after all.  The unit first: it decides the default.
    DT$Time[bad][is.na(DT$Time[bad]) | DT$Time[bad] == ""]    <- "0"
    DT$Units[bad][is.na(DT$Units[bad]) | DT$Units[bad] == ""] <- defaultUnits
    DT$Dose[bad] <- ifelse(fgc(bad), defaultFGC, default)
    DT$Dose[slow] <- as.character(floor)
    # The rules' own row follows the patient (gasVentilationRow())
    if (length(stale) > 0)
      DT$Dose[stale] <- as.character(defaultGasVentilation(weight, compensated = fgc(stale),
                                                           body = body))
    # ... and with the rows repaired, the floor for the earliest of them.  The
    # recursion is told who owns the row IN FRONT OF IT: where the repair
    # changed the earliest row -- it was the repaired one, or a repaired row
    # became the earliest -- that row is the rules' own and goes in as
    # `written`, since otherwise the recursion would disown a row written a
    # moment earlier.  Where it did NOT change, ownership is untouched and
    # `written` passes through: handing the recursion the earliest row
    # whatever had been repaired claimed a CLINICIAN's row whenever some
    # other row needed repair, and replaced its rate on the spot -- the very
    # thing recorded ownership exists to prevent (CodeRabbit on PR 1307; a
    # clinician's 8.1 L/min beside a later blank row became 6.2).
    if (length(bad) > 0) {
      now <- gasVentilationRow(DT, reference)
      return(ensureGasVentilation(DT, weight, reference, body,
                                  written = if (identical(now, was)) written else now,
                                  record = record))
    }
  }
  # What the rules wrote, for the caller to remember: a row they supplied
  # whole (inserted, repaired, or refreshed to this patient's default) is
  # theirs; one they only raised to the floor is not.
  if (!is.null(record))
    record$wrote <- if (length(vent) == 0 || length(stale) > 0)
      gasVentilationRow(DT, reference) else if (isTRUE(owned)) written else NULL
  DT
}

# The earliest of `rows` by its Time, the last entered of a tie (the setting
# the engine reads); in table order where the times cannot be compared (a
# clock time beside an offset).
gasEarliestRow <- function(time, rows, reference = NULL) {
  if (length(rows) == 0) return(integer(0))
  when <- gasTimeValue(time[rows], reference)
  if (!anyNA(when$value) && length(unique(when$clock)) == 1)
    rows <- rows[order(when$value, -seq_along(rows))]
  rows[1]
}

# Guarantee an oxygen row whenever nitrous oxide is in the dose table.
#
# Provenance: drafted by Claude Code (Claude Fable 5.1), 2026-10-05, at the
# request of Steven L. Shafer; run and verified on R 4.6.1 by
# tests/testthat/test-input-tables.R.
#
# The rule (Shafer): as soon as nitrous oxide is added, add oxygen if it is not
# already present, starting at 21% of total gas flow.
#
# "21% of total gas flow" is implemented as: the oxygen flow that makes the
# FRESH-GAS OXYGEN FRACTION 21%, counting the oxygen that any air flow already
# carries.  With nitrous oxide alone that is Q_O2 = 0.21 / 0.79 * Q_N2O.
#
# The nitrous oxide row usually arrives before its flow does (the drug name is
# typed first), and 21% of an unknown total cannot be computed.  So the oxygen
# row is added at once with a BLANK dose, and a blank oxygen dose is filled in
# when the nitrous oxide flow becomes known.  An oxygen dose the user has
# entered -- including an explicit 0 -- is never overwritten.
ensureGasOxygen <- function(DT, altitude = 0, reference = NULL) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)

  drug <- as.character(DT$Drug)
  n2o  <- which(drug == "nitrousOxide")
  if (length(n2o) == 0) return(DT)

  dose <- suppressWarnings(as.numeric(as.character(DT$Dose)))
  # The first flow above 0 in TIME, as the simulation reads the table, and
  # not in the order of its rows (Codex's round-4 audit, C-01: nitrous oxide
  # 1 L/min at 10 entered above 4 L/min at 0 was given 0.27 L/min of oxygen
  # from 10, and the same rows the other way round 1.1 L/min from 0).  Rows
  # whose time cannot be read come after those that can, in table order.
  when <- gasTimeValue(as.character(DT$Time), reference)$value
  firstRow <- function(rows) {
    # Of several settings at one time the last entered is in force, as the
    # engine reads them (settingAt()), so a flow a later row at the same
    # time replaced, with 0 or another flow, never ran (Devin's review of
    # PR 1174).
    rows <- rows[!is.na(dose[rows])]
    timed <- !is.na(when[rows])
    rows <- rows[!timed | !duplicated(when[rows], fromLast = TRUE)]
    rows <- rows[dose[rows] > 0]
    if (length(rows) == 0) return(NA_integer_)
    rows[order(is.na(when[rows]), when[rows], rows)][1]
  }
  firstFlow <- function(rows) { r <- firstRow(rows); if (is.na(r)) 0 else dose[r] }
  Q_N2O <- firstFlow(n2o)
  # The air flowing when the nitrous oxide starts: the air setting in force
  # at that time, the last entered of several at one time, and none before
  # air's first row (Devin's review of PR 1174: air's first flow was used
  # whenever it ran, so 6 L/min at 0 sized the oxygen for nitrous oxide
  # started at 5 beside 1 L/min of air).  Where a time cannot be read,
  # air's first flow, as before.
  airAt <- function(rows, at) {
    rows <- rows[!is.na(dose[rows])]
    if (is.na(at) || anyNA(when[rows])) return(firstFlow(rows))
    rows <- rows[when[rows] <= at]
    if (length(rows) == 0) return(0)
    dose[rows[order(when[rows], rows)][length(rows)]]
  }
  startRow <- firstRow(n2o)
  Q_air <- airAt(which(drug == "air"), if (is.na(startRow)) NA_real_ else when[startRow])

  # Oxygen flow giving a fresh-gas oxygen fraction of GAS_INITIAL_O2_FRACTION:
  #   (Q_O2 + AIR_FRACTION_O2 * Q_air) / (Q_O2 + Q_N2O + Q_air) = f
  # Blank until there is a nitrous oxide flow to take 21% of.
  # (at altitude, the fraction that gives sea-level air's inspired oxygen:
  # gasStartOxygenFraction())
  f <- max(GAS_INITIAL_O2_FRACTION, gasStartOxygenFraction(altitude))
  target <- if (Q_N2O > 0) {
    as.character(max(0, gasFlowRound((f * (Q_N2O + Q_air) - AIR_FRACTION_O2 * Q_air) / (1 - f))))
  } else {
    ""
  }

  o2 <- which(drug == "oxygen")
  blank <- o2[is.na(DT$Dose[o2]) | as.character(DT$Dose[o2]) == ""]
  if (length(o2) > 0 && (length(blank) == 0 || target == "")) return(DT)

  for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])

  if (length(o2) == 0) {
    # Directly below the last nitrous oxide row, starting when it starts.
    at  <- max(n2o)
    new <- DT[at, , drop = FALSE]
    first <- firstRow(n2o)
    start <- DT$Time[if (is.na(first)) n2o[1] else first]
    new$Drug <- "oxygen"; new$Dose <- target; new$Units <- "L/min"
    new$Time <- if (is.na(start) || start == "") "0" else start
    DT <- rbind(DT[seq_len(at), , drop = FALSE], new, DT[-seq_len(at), , drop = FALSE])
    rownames(DT) <- NULL
  } else {
    DT$Dose[blank] <- target
  }
  DT
}

# A gas flow as a flowmeter is set: to 0.1 L/min from 1 L/min, and to two
# significant figures below it (Steven L. Shafer, 2026-12-01, "Yes"; the
# default ventilation's own rounding, defaultGasVentilation()).  Until then
# every flow was rounded to 0.1 L/min, so an infant's 0.064 L/min of air
# became 0.1 and a flow of 0.04 became 0 (the round-3 audits).
gasFlowRound <- function(x) ifelse(abs(x) >= 1, round(x, 1), signif(x, 2))

# Round the gas flows and the ventilation to the nearest 0.1 L/min, or below
# 1 L/min to two significant figures (gasFlowRound(); Shafer,
# 2026-10-05).  Flowmeters and ventilators are not set more finely than that.
# The vaporiser settings, in %, are left alone.  Only doses that actually change
# are rewritten, so "2" stays "2" rather than becoming "2.0" or vice versa.
roundGasFlows <- function(DT) {
  if (!is.data.frame(DT) || !all(c("Drug", "Dose", "Units") %in% names(DT))) return(DT)

  flow <- which(isGasDrug(as.character(DT$Drug)) &
                  as.character(DT$Units) %in% c("L/min", GAS_VENTILATION_FGC_UNITS))
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose[flow])))
  change <- !is.na(dose) & abs(gasFlowRound(dose) - dose) > 1e-9 * pmax(abs(dose), 1e-6)
  if (!any(change)) return(DT)

  DT$Dose <- as.character(DT$Dose)
  DT$Dose[flow[change]] <- as.character(gasFlowRound(dose[change]))
  DT
}

# Guarantee a fresh gas from the moment the patient is ventilated: air, at the
# ventilator's rate.
#
# The rule (Steven L. Shafer, 2026-11-29): "When any gas is started, air is
# selected automatically, with 21% oxygen of course. Start the ventilator at
# the nominal rate ... Start Air at the same rate as the ventilator. Set the
# gas to 0 (unless it's air, in which case the above applies). That will open
# the plot with a patient who is ventilated and at least on room air."
# And, 2026-11-30, of a table whose first fresh gas started only later and of
# one holding a ventilation row alone: "As soon as ventilation is added it
# should appear on the plot. Additionally, as soon as ventilation is added,
# air should be added to maintain the equivalent alveolar oxygen as breathing
# room air."
#
# Why: with a ventilation set and no fresh gas the engine's circle is closed,
# and the oxygen in it is consumed within minutes.  Until 2026-11-30 the rule
# looked for a fresh gas anywhere in the table, so oxygen that started at
# minute 10 left the patient on a closed circle until then, the alveolar
# oxygen at 0 mmHg before it arrived (CodeRabbit and Devin on PR 1081 and
# 1083).
#
# An air row is added, at the first ventilation's time and rate, when the
# fresh gas flowing when that ventilation starts (gasFlowsAtStart()) brings
# less oxygen than the patient consumes (gasOxygenAtFlowmeter(); none at all
# included) and the table has no air row of the user's own at that
# time; an air row named by hand with its flow still blank is given the same
# rate, and so is an air flow of 0 in force at that time (Shafer, 2026-12-01:
# "Do not start at air = 0"; until then a 0 the user entered was left alone,
# as the way to ask for a closed circle).  An air flow above 0 the user set
# is left alone.  At altitude oxygen is added with the air (below).  Run after
# ensureGasVentilation(), whose rate it reads.  Like the other rules it writes
# a visible, editable row, not a hidden engine default, and returns DT
# untouched when there is nothing to do.
ensureGasAir <- function(DT, weight = 70, altitude = 0, reference = NULL, body = NULL) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)
  unchanged <- DT

  drug <- as.character(DT$Drug)
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose)))
  # Only the rows the simulation will keep (cleanDoseTable()): a row with no
  # units or time is dropped there, and must not stop a gas here
  filled <- function(x) !is.na(x) & x != ""
  complete <- !is.na(dose) & filled(drug) & filled(as.character(DT$Time)) &
    filled(as.character(DT$Units))
  vent <- which(drug == "ventilation" & complete & dose > 0)
  if (length(vent) == 0) return(DT)
  # The EARLIEST ventilation, whatever the order of the rows (the last of
  # two at one time, which the engine reads); in table order where the times
  # cannot be compared
  vent <- gasEarliestRow(as.character(DT$Time), vent, reference)
  start <- as.character(DT$Time[vent[1]])
  # Each fresh gas's setting in force when the ventilation starts: its last
  # row at or before that time, as the engine reads the table, so oxygen
  # turned off before the ventilation starts is not a flow (Devin on PR 1088)
  inForce <- vapply(GAS_FLOW_GASES, function(g)
    gasSettingAtStart(as.character(DT$Time), dose, drug == g & complete, start, reference), numeric(1))
  # ... and the oxygen those flows bring, against what the patient consumes
  # (Steven L. Shafer, 2026-12-01: "When oxygen is on, the ventilator is on,
  # and the rules kick in.  stanpumpR does not support oxygen in the absence
  # of oxygen delivery", and of adding air at the start, "Yes").  Until then
  # any flow above 0 counted, so oxygen at 0.2 L/min for a 70 kg patient
  # (0.26 L/min consumed, read at the flowmeter) started with no air and the
  # run stopped for unsustainable hypoxia at 4 minutes; and nitrous oxide at
  # 0.1 L/min, whose 21% of oxygen rounds to 0, started with none at all
  # (Gemini's round-3 audit, G-01).  Normal metabolism: the rules do not read
  # the Physiology panel.
  flow <- ifelse(is.na(inForce), 0, inForce)
  # The vapours in force then: their share of the fresh gas sets the oxygen
  # fraction the carrier must have at altitude (below)
  percent <- as.character(DT$Units) == "%"
  vapour <- vapply(unique(drug[percent & complete]), function(g)
    gasSettingAtStart(as.character(DT$Time), dose, drug == g & percent & complete, start, reference), numeric(1))
  # (a variable-bypass vaporizer keeps its partial pressure, so at altitude
  # its vapour is a larger share of the fresh gas; the desflurane vaporizer
  # keeps its volume per cent: gasSettingsAt(); Devin on PR 1147)
  ratio <- gasRulePressureRatio(altitude)
  byVolume <- names(vapour) %in% ALTITUDE_VOLUME_PERCENT_VAPORIZERS
  vapour[!byVolume] <- vapour[!byVolume] / ratio
  carrier <- max(0, 1 - sum(vapour, na.rm = TRUE) / 100)
  # The vaporizers add their vapour to the carrier (gasSettingsAt(vapourAdds
  # =); Shafer, 2026-12-02), so the oxygen the flowmeters meter all arrives;
  # until then the vapour displaced its share of it
  supplied <- flow[["oxygen"]] + AIR_FRACTION_O2 * flow[["air"]]
  # the flowmeters read a volume at the ambient pressure, which holds fewer
  # molecules at altitude (Devin on PR 1147: 0.47 L/min at 5,000 m)
  consumed <- gasOxygenAtFlowmeter(weight, body) / ratio
  # At altitude the fresh gas is air and oxygen in the proportion whose
  # inspired oxygen is sea-level air's (Steven L. Shafer, 2026-12-01: "Yes to
  # adding oxygen when at altitude"), the two together at the ventilation's
  # rate; at sea level the fraction is air's own and no oxygen is added.
  fraction <- gasStartOxygenFraction(altitude)
  enrich <- fraction > AIR_FRACTION_O2 + 1e-6
  # ... of the whole fresh gas, so the carrier's share is higher behind a vapour
  if (enrich && carrier > 0) fraction <- min(GAS_START_OXYGEN_MAX_FRACTION, fraction / carrier)
  for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])
  original <- DT
  time <- DT$Time
  # One gas's flow at the start: over its 0 in force then (Shafer, 2026-12-01:
  # "Do not start at air = 0. As soon as ventilation appears, air is set per
  # the rules described. The user can switch it, but at least it is starting
  # at a good value"; the dose grid writes 0 for a drug just named), into its
  # blank row for the start, or as a new row above the ventilation's.  A flow
  # above 0 the user set is never reached here.
  setFlow <- function(DT, gas, rate) {
    drug <- as.character(DT$Drug)
    dose <- suppressWarnings(as.numeric(DT$Dose))
    filled <- function(x) !is.na(x) & x != ""
    complete <- !is.na(dose) & filled(drug) & filled(DT$Time) & filled(DT$Units)
    at <- gasRowAtStart(DT$Time, dose, drug == gas & complete, start, reference)
    if (is.na(at)) {
      rows <- which(drug == gas)
      blank <- rows[(is.na(DT$Dose[rows]) | DT$Dose[rows] == "") &
                      gasFlowsAtStart(DT$Time, start, reference)[rows]]
      if (length(blank) > 0) at <- blank[1]
    }
    if (!is.na(at)) {
      DT$Dose[at] <- rate
      if (is.na(DT$Time[at]) || DT$Time[at] == "") DT$Time[at] <- start
      if (is.na(DT$Units[at]) || DT$Units[at] == "") DT$Units[at] <- "L/min"
      return(DT)
    }
    # directly above the earliest ventilation row, with the other gases
    v <- which(drug == "ventilation" & DT$Time == start)[1]
    new <- DT[v, , drop = FALSE]
    new$Drug <- gas; new$Time <- start; new$Units <- "L/min"; new$Dose <- rate
    DT <- rbind(DT[seq_len(v - 1), , drop = FALSE], new, DT[v:nrow(DT), , drop = FALSE])
    rownames(DT) <- NULL
    DT
  }
  # as a flowmeter is set (gasFlowRound())
  asFlow <- function(x) as.character(gasFlowRound(x))

  # Air, when the fresh gas brings less oxygen than is consumed and no air
  # flow above 0 is in force
  if (supplied < consumed && flow[["air"]] <= 0) {
    rate <- dose[vent[1]] * (1 - fraction) / (1 - AIR_FRACTION_O2)
    DT <- setFlow(DT, "air", asFlow(rate))
    flow[["air"]] <- as.numeric(asFlow(rate))
  }
  # Oxygen, at altitude: at least the flow that brings the other fresh gases
  # to that fraction.  A floor on the starting oxygen, as the ventilation has
  # one: a flow below it is raised, the user's own included, because the rule
  # cannot tell its own earlier row from a row the user set, and oxygen added
  # at 100 m stayed as it was at 7,000 m (Devin on PR 1147).  Nothing below
  # GAS_START_OXYGEN_MIN_SHARE of the other gases, a few hundred metres.
  if (enrich) {
    others <- sum(flow[setdiff(names(flow), "oxygen")])
    need <- (fraction * others - AIR_FRACTION_O2 * flow[["air"]]) / (1 - fraction)
    if (others > 0 && need > GAS_START_OXYGEN_MIN_SHARE * others &&
        flow[["oxygen"]] < gasFlowRound(need))
      DT <- setFlow(DT, "oxygen", asFlow(need))
  }
  if (identical(DT$Dose, original$Dose) && nrow(DT) == nrow(original)) return(unchanged)
  DT
}

# The oxygen fraction of the fresh gas a ventilated patient starts on: air's
# at sea level, and at altitude the fraction whose humidified inspired oxygen
# is that of air at sea level, at most GAS_START_OXYGEN_MAX_FRACTION.  An
# unreadable altitude is sea level.
gasStartOxygenFraction <- function(altitude = 0) {
  altitude <- suppressWarnings(as.numeric(altitude))
  if (length(altitude) != 1 || !is.finite(altitude) || altitude <= 0) return(AIR_FRACTION_O2)
  altitude <- min(altitude, ALTITUDE_MAX)
  seaLevel <- barometricPressure(0) - WATER_VAPOUR_PRESSURE
  min(GAS_START_OXYGEN_MAX_FRACTION,
      AIR_FRACTION_O2 * seaLevel / (barometricPressure(altitude) - WATER_VAPOUR_PRESSURE))
}
GAS_START_OXYGEN_MAX_FRACTION <- 0.95
GAS_START_OXYGEN_MIN_SHARE <- 0.02

# Barometric pressure at an altitude over sea level's, 1 for an unreadable one
gasRulePressureRatio <- function(altitude = 0) {
  altitude <- suppressWarnings(as.numeric(altitude))
  if (length(altitude) != 1 || !is.finite(altitude) || altitude <= 0) return(1)
  barometricPressure(min(altitude, ALTITUDE_MAX)) / barometricPressure(0)
}

# The oxygen a patient consumes, L/min as a flowmeter reads it (dry, at
# GAS_FLOWMETER_TEMPERATURE): the fresh gas must bring at least this much.
gasOxygenAtFlowmeter <- function(weight = 70, body = NULL) {
  weight <- suppressWarnings(as.numeric(weight))
  if (length(weight) != 1 || !is.finite(weight) || weight <= 0) weight <- 70
  GAS_VO2_70KG * gasMetabolicSize(weight, body) * (273.15 + GAS_FLOWMETER_TEMPERATURE) / 273.15
}

# The setting of one gas in force at `start`: the dose of its last row at or
# before that time (of rows at one time, the last entered), NA when it has no
# such row with a dose.  `rows` marks the gas's rows.
gasSettingAtStart <- function(time, dose, rows, start, reference = NULL) {
  at <- gasRowAtStart(time, dose, rows, start, reference)
  if (is.na(at)) NA_real_ else dose[at]
}

# ... and the row that gives it, NA for none
gasRowAtStart <- function(time, dose, rows, start, reference = NULL) {
  at <- which(rows & !is.na(dose) & gasFlowsAtStart(time, start, reference))
  if (length(at) == 0) return(NA_integer_)
  t <- gasTimeValue(time[at], reference)$value
  t[is.na(t)] <- Inf   # a time read only as the ventilation's own: at the start
  at[max(which(t == max(t)))]
}

# A dose table time as a number for ordering.  `clock` marks the values that
# can only be compared with one another.
#
# With `reference`, how the table's times are read -- list(reference =, unit =),
# the Procedure start (or REFERENCE_TIME_NONE) and the table's unit, or the
# Procedure start alone for a table in minutes -- every time is its minutes
# since the start exactly as the simulation reads it (displayTimeToMinutes()),
# on one scale: 00:10 after a start of 23:00 is later than 23:50, and an
# offset typed beside clock times ("1", a minute after the start) is compared
# with them (Steven L. Shafer, 2026-12-02: "Do both ... the midnight fix";
# Devin's review of PR 1167, where an oxygen shut off at "1" was not seen
# from a ventilation started at 00:00).
#
# Without it, or with a Procedure start that cannot be read: a number as it
# is, a clock time (HH:MM) as its minutes of the day, NA for anything else,
# and the two kinds are not compared with each other.
gasTimeValue <- function(time, reference = NULL) {
  how <- gasRuleTiming(reference)
  if (!is.null(how)) {
    value <- displayTimeToMinutes(time, how$reference, how$unit)
    return(list(value = value, clock = rep(FALSE, length(value))))
  }
  value <- suppressWarnings(as.numeric(time))
  clock <- is.na(value) & grepl("^\\s*\\d{1,2}:\\d{2}\\s*$", time)
  value[clock] <- vapply(strsplit(trimws(time[clock]), ":"),
                         function(p) as.numeric(p[1]) * 60 + as.numeric(p[2]), numeric(1))
  list(value = value, clock = clock)
}

# How the gas rules are to read the table's times: list(reference, unit), or
# NULL for the reading by kind (no timing given, or a clock table whose
# Procedure start cannot be read).
gasRuleTiming <- function(reference = NULL) {
  if (is.null(reference)) return(NULL)
  unit <- TIME_UNIT_DEFAULT
  if (is.list(reference)) {
    if (!is.null(reference$unit)) unit <- reference$unit
    reference <- reference$reference
  }
  if (!is.character(reference) || length(reference) != 1 || is.na(reference)) return(NULL)
  if (!identical(reference, REFERENCE_TIME_NONE) && !isValidReferenceTime(reference)) return(NULL)
  if (!is.character(unit) || length(unit) != 1 || !unit %in% names(TIME_UNITS)) unit <- TIME_UNIT_DEFAULT
  list(reference = reference, unit = unit)
}

# Which rows' times are at or before the time the ventilation starts.  The
# dose table holds its times as typed, and with `reference` (gasTimeValue())
# they are compared as the simulation reads them, in minutes since the
# Procedure start, so a gas started before midnight is running when the
# ventilation starts after it.  Without it (a caller that gives none, or a
# start that cannot be read) numbers are compared as numbers and clock times
# by the time of day, which is right except across midnight.  Anything else
# counts only when it is the ventilation's own text.
gasFlowsAtStart <- function(time, start, reference = NULL) {
  time[is.na(time) | time == ""] <- "0"
  same <- trimws(time) == trimws(start)
  t <- gasTimeValue(time, reference); s <- gasTimeValue(start, reference)
  if (is.na(s$value)) return(same)
  same | (!is.na(t$value) & t$clock == s$clock & t$value <= s$value)
}

# Every rule the dose table must satisfy once a gas is in it, in the order they
# depend on one another: oxygen first (it is a gas, so it can trigger the
# ventilation row), then rounding (which can round a tiny ventilation to 0),
# then ventilation (which replaces a 0), then air (at the ventilation's rate).
# Returns DT untouched when no rule applies, so callers can detect a change
# with identicalTable().
# `written` is the ventilation row the rules last wrote (gasVentilationRow()),
# so that the row they wrote themselves follows a change of patient.  NULL --
# every caller that keeps no record, the tests and the API among them --
# leaves such a row alone, which is what the rules did before.  `record` is an
# environment they report into: `record$wrote` is the row they wrote, or NULL
# where the row in front of them is the clinician's.  Passing no `record`
# leaves the call free of side effects, which is what the diagnostic callers
# need (gasRowsProblem(); Devin's and CodeRabbit's findings on PR 1307).
applyGasTableRules <- function(DT, weight = 70, altitude = 0, reference = NULL, body = NULL,
                               written = NULL, record = NULL) {
  DT <- ensureGasOxygen(DT, altitude, reference)
  DT <- roundGasFlows(DT)
  DT <- ensureGasVentilation(DT, weight, reference, body, written, record)
  ensureGasAir(DT, weight, altitude, reference, body)
}

# The dose table held to its row limit: at most MAX_DOSE_ROWS - 1 rows, blank
# rows included, the dose grid's own limit (doseGridInput()) and what
# storeGridEdit() and restoredDoseTable() keep.  Blank rows past it are
# dropped, the last first; NULL when the doses alone are more.  Every table a
# dialog writes to doseTable() passes through it (commitDoseTable() in
# app_server()): Add a dose, Skip next dose and Stop each appended rows
# unchecked, and a table past MAX_DOSE_ROWS fails validateDoseTableInput(),
# which replaced the dose grid and the plot with an error while the write
# cleared the undo history, leaving nothing to undo or edit (Carbon's UI
# audit, 2026-11-14, F3).
doseTableWithinLimit <- function(DT, limit = MAX_DOSE_ROWS - 1L) {
  if (nrow(DT) <= limit) return(DT)
  drug <- as.character(DT$Drug)
  blank <- is.na(drug) | !nzchar(trimws(drug))
  if (sum(!blank) > limit) return(NULL)
  DT <- DT[-utils::tail(which(blank), nrow(DT) - limit), , drop = FALSE]
  rownames(DT) <- NULL
  DT
}

validateDoseTableInput <- function(DT, drugDefaults = getDrugDefaultsGlobal()) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) {
    stop(shiny::safeError("Invalid dose table structure."))
  }
  if (nrow(DT) > MAX_DOSE_ROWS) stop(shiny::safeError("Dose table exceeds the permitted row limit."))

  DT <- cleanDoseTable(DT)
  if (nrow(DT) == 0L) return(invisible(TRUE))

  if (any(
    nchar(DT$Drug) > MAX_DRUGNAME_LENGTH |
    nchar(DT$Time) > MAX_TIME_STRING_LENGTH |
    nchar(DT$Units) > MAX_UNIT_STRING_LENGTH,
    na.rm = TRUE
  )) {
    stop(shiny::safeError("Dose table contains a value that's too long."))
  }

  if (any(!DT$Drug %in% drugDefaults$Drug)) stop(shiny::safeError("Dose table contains an unknown drug."))
  if (any(!DT$Units %in% c(allUnits, gasUnits, tciUnits, scheduledUnits))) stop(shiny::safeError("Dose table contains unknown dose units."))
  if (any(!is.finite(DT$Dose) | DT$Dose < 0 | DT$Dose > MAX_DOSE_VALUE)) {
    stop(shiny::safeError("Dose must be finite, non-negative, and within the permitted limit."))
  }
  if (any(vapply(DT$Time, function(x) !identical(validateTime(x), x), logical(1)))) {
    stop(shiny::safeError("Dose table contains an invalid time."))
  }
  invisible(TRUE)
}

validateEventTableInput <- function(ET, eventDefaults = getEventDefaults()) {
  if (!is.data.frame(ET) || !all(c("Time", "Event") %in% names(ET))) stop(shiny::safeError("Invalid event table structure."))
  if (nrow(ET) > MAX_EVENT_ROWS) stop(shiny::safeError("Event table exceeds the permitted row limit."))
  event <- as.character(ET$Event)
  if (any(nchar(as.character(ET$Time)) > MAX_TIME_STRING_LENGTH | nchar(event) > MAX_DRUGNAME_LENGTH, na.rm = TRUE)) {
    stop(shiny::safeError("Event table contains a value that's too long."))
  }
  if (any(!event %in% eventDefaults$Event)) stop(shiny::safeError("Event table contains an unknown event."))
  physiologyProblem <- physiologyEventsProblem(ET)
  if (!is.null(physiologyProblem)) stop(shiny::safeError(physiologyProblem))
  # Event times are minutes, stored as numbers whatever the time unit.  They
  # are checked as numbers: as text, as.character(1e5) is "1e+05", which is
  # not a valid time string, so an event 100000 minutes in stopped the plot.
  time <- ET$Time
  if (!is.numeric(time)) time <- suppressWarnings(as.numeric(as.character(time)))
  if (any(!is.finite(time) | time < 0)) {
    stop(shiny::safeError("Event table contains an invalid time."))
  }
  invisible(TRUE)
}

validateTargetTableInput <- function(targetTable) {
  if (!is.data.frame(targetTable) || !all(c("Time", "Target") %in% names(targetTable))) {
    stop(shiny::safeError("Invalid target table structure."))
  }
  if (nrow(targetTable) > MAX_TARGET_ROWS) stop(shiny::safeError("Target table exceeds the permitted row limit."))
  # A missing cell (NA, from a row inserted through the context menu or a
  # cleared numeric cell) is an empty one.  nzchar(NA) is TRUE, so the row
  # was read as filled and refused as an invalid time.
  time <- as.character(targetTable$Time)
  time[is.na(time)] <- ""
  targetText <- as.character(targetTable$Target)
  targetText[is.na(targetText)] <- ""
  target <- suppressWarnings(as.numeric(targetText))
  if (any(nchar(time) > MAX_TIME_STRING_LENGTH)) stop(shiny::safeError("Target table contains an overlong time."))
  if (any(nzchar(time) & vapply(time, function(x) !identical(validateTime(x), x), logical(1)))) {
    stop(shiny::safeError("Target table contains an invalid time."))
  }
  if (any(nzchar(time) & !nzchar(targetText))) {
    stop(shiny::safeError("Each time in the target table needs a target concentration."))
  }
  if (any(nzchar(targetText) & (!is.finite(target) | target < 0 | target > MAX_DOSE_VALUE), na.rm = TRUE)) {
    stop(shiny::safeError("Target concentrations must be finite and within the permitted limit."))
  }
  invisible(TRUE)
}

# What is wrong with a target table, or NULL.  The Suggest Dosing dialog says
# it and stays open: raised from the OK observer, validateTargetTableInput()'s
# error ended the session (adversarial UI review, 2026-11, findings 1 and 2).
targetTableProblem <- function(targetTable) {
  tryCatch({
    validateTargetTableInput(targetTable)
    NULL
  }, error = function(e) conditionMessage(e))
}
