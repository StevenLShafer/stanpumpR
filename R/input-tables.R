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
# non-numeric or <= 0 is replaced by the default.
#
# Works on the RAW dose table (character columns, trailing blank rows), so the
# row it adds is visible and editable in the table rather than being a hidden
# engine default.  Returns DT untouched when there is nothing to do, so callers
# can use identicalTable() to see whether anything changed.
ensureGasVentilation <- function(DT, weight = 70) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)

  drug <- as.character(DT$Drug)
  # any gas, the ventilation row itself included: a ventilation row typed
  # alone is given the default too, its rate blank or the 0 the dose grid
  # writes for a drug just named
  if (!any(drug %in% gasDrugNames())) return(DT)

  default <- as.character(defaultGasVentilation(weight))
  vent <- which(drug == "ventilation")
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose[vent])))
  bad  <- vent[is.na(dose) | dose <= 0]
  # The ventilator may not START below the least ventilation that oxygenates
  # the patient on room air (minimumGasVentilation(); Steven L. Shafer,
  # 2026-12-01: "There should also be a minimum ventilator setting that
  # assures oxygenation on room air.  The ventilator can start faster than
  # that setting, but not slower").  Only the earliest row: a later one may
  # go lower, and the simulation stops if the patient cannot sustain it.
  floor <- minimumGasVentilation(weight)
  first <- gasEarliestRow(as.character(DT$Time), vent)
  slow <- if (length(first) == 1 && !first %in% bad &&
              dose[match(first, vent)] < floor) first else integer(0)
  if (length(vent) > 0 && length(bad) == 0 && length(slow) == 0) return(DT)

  # Something has to be written, so make sure the columns can take it.
  for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])

  if (length(vent) == 0) {
    # Insert directly below the last filled row, above the trailing blank rows.
    last <- max(which(drug != ""))
    new  <- DT[last, , drop = FALSE]
    new$Drug <- "ventilation"; new$Time <- "0"; new$Dose <- default; new$Units <- "L/min"
    DT <- rbind(DT[seq_len(last), , drop = FALSE], new, DT[-seq_len(last), , drop = FALSE])
    rownames(DT) <- NULL
  } else {
    DT$Dose[bad] <- default
    DT$Dose[slow] <- as.character(floor)
    # A row with no time or units would be dropped by cleanDoseTable(), leaving
    # the patient apneic after all.
    DT$Time[bad][is.na(DT$Time[bad]) | DT$Time[bad] == ""]    <- "0"
    DT$Units[bad][is.na(DT$Units[bad]) | DT$Units[bad] == ""] <- "L/min"
  }
  DT
}

# The earliest of `rows` by its Time, the first entered of a tie; in table
# order where the times cannot be compared (a clock time beside an offset).
gasEarliestRow <- function(time, rows) {
  if (length(rows) == 0) return(integer(0))
  when <- gasTimeValue(time[rows])
  if (!anyNA(when$value) && length(unique(when$clock)) == 1)
    rows <- rows[order(when$value, seq_along(rows))]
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
ensureGasOxygen <- function(DT) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)

  drug <- as.character(DT$Drug)
  n2o  <- which(drug == "nitrousOxide")
  if (length(n2o) == 0) return(DT)

  dose <- suppressWarnings(as.numeric(as.character(DT$Dose)))
  firstFlow <- function(rows) {
    d <- dose[rows]
    d <- d[!is.na(d) & d > 0]
    if (length(d) == 0) 0 else d[1]
  }
  Q_N2O <- firstFlow(n2o)
  Q_air <- firstFlow(which(drug == "air"))

  # Oxygen flow giving a fresh-gas oxygen fraction of GAS_INITIAL_O2_FRACTION:
  #   (Q_O2 + AIR_FRACTION_O2 * Q_air) / (Q_O2 + Q_N2O + Q_air) = f
  # Blank until there is a nitrous oxide flow to take 21% of.
  f <- GAS_INITIAL_O2_FRACTION
  target <- if (Q_N2O > 0) {
    as.character(max(0, round((f * (Q_N2O + Q_air) - AIR_FRACTION_O2 * Q_air) / (1 - f), 1)))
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
    start <- DT$Time[n2o[1]]
    new$Drug <- "oxygen"; new$Dose <- target; new$Units <- "L/min"
    new$Time <- if (is.na(start) || start == "") "0" else start
    DT <- rbind(DT[seq_len(at), , drop = FALSE], new, DT[-seq_len(at), , drop = FALSE])
    rownames(DT) <- NULL
  } else {
    DT$Dose[blank] <- target
  }
  DT
}

# Round the gas flows and the ventilation to the nearest 0.1 L/min (Shafer,
# 2026-10-05).  Flowmeters and ventilators are not set more finely than that.
# The vaporiser settings, in %, are left alone.  Only doses that actually change
# are rewritten, so "2" stays "2" rather than becoming "2.0" or vice versa.
roundGasFlows <- function(DT) {
  if (!is.data.frame(DT) || !all(c("Drug", "Dose", "Units") %in% names(DT))) return(DT)

  flow <- which(isGasDrug(as.character(DT$Drug)) & as.character(DT$Units) == "L/min")
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose[flow])))
  change <- !is.na(dose) & abs(round(dose, 1) - dose) > 1e-9
  if (!any(change)) return(DT)

  DT$Dose <- as.character(DT$Dose)
  DT$Dose[flow[change]] <- as.character(round(dose[change], 1))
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
# rate.  An air flow the user entered for that time, 0 included, is left
# alone: that is how a closed circle is asked for.  Run after
# ensureGasVentilation(), whose rate it reads.  Like the other rules it writes
# a visible, editable row, not a hidden engine default, and returns DT
# untouched when there is nothing to do.
ensureGasAir <- function(DT, weight = 70) {
  if (!is.data.frame(DT) || !all(c("Drug", "Time", "Dose", "Units") %in% names(DT))) return(DT)

  drug <- as.character(DT$Drug)
  dose <- suppressWarnings(as.numeric(as.character(DT$Dose)))
  # Only the rows the simulation will keep (cleanDoseTable()): a row with no
  # units or time is dropped there, and must not stop a gas here
  filled <- function(x) !is.na(x) & x != ""
  complete <- !is.na(dose) & filled(drug) & filled(as.character(DT$Time)) &
    filled(as.character(DT$Units))
  vent <- which(drug == "ventilation" & complete & dose > 0)
  if (length(vent) == 0) return(DT)
  # The EARLIEST ventilation, whatever the order of the rows (the first of
  # two at one time); in table order where the times cannot be compared
  when <- gasTimeValue(as.character(DT$Time[vent]))
  if (!anyNA(when$value) && length(unique(when$clock)) == 1)
    vent <- vent[order(when$value, seq_along(vent))]
  start <- as.character(DT$Time[vent[1]])
  # Each fresh gas's setting in force when the ventilation starts: its last
  # row at or before that time, as the engine reads the table, so oxygen
  # turned off before the ventilation starts is not a flow (Devin on PR 1088)
  inForce <- vapply(GAS_FLOW_GASES, function(g)
    gasSettingAtStart(as.character(DT$Time), dose, drug == g & complete, start), numeric(1))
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
  supplied <- flow[["oxygen"]] + AIR_FRACTION_O2 * flow[["air"]]
  consumed <- gasOxygenAtFlowmeter(weight)
  if (supplied >= consumed) return(DT)
  # a flowmeter's 0.1 L/min (roundGasFlows()), and never 0
  rate <- as.character(max(round(dose[vent[1]], 1), 0.1))

  # Air named by hand, its flow not yet typed: the same rate.  A flow the
  # user entered for the start, 0 included, is never overwritten.
  # (only one at or before the start: a blank air row for later must not
  # leave the circle closed until then; CodeRabbit on PR 1088)
  air <- which(drug == "air")
  # An air setting in force at the start, 0 included, is left alone: a blank
  # air row before the start is not filled over it (CodeRabbit on PR 1095)
  if (!is.na(inForce[["air"]])) return(DT)
  atStart <- gasFlowsAtStart(as.character(DT$Time), start)
  blank <- air[(is.na(DT$Dose[air]) | as.character(DT$Dose[air]) == "") & atStart[air]]
  if (length(blank) > 0) {
    for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])
    first <- blank[1]
    DT$Dose[first] <- rate
    if (is.na(DT$Time[first]) || DT$Time[first] == "") DT$Time[first] <- start
    if (is.na(DT$Units[first]) || DT$Units[first] == "") DT$Units[first] <- "L/min"
    return(DT)
  }

  for (col in c("Drug", "Time", "Dose", "Units")) DT[[col]] <- as.character(DT[[col]])
  # directly above the ventilation row, with the other gases
  at <- vent[1]
  new <- DT[at, , drop = FALSE]
  new$Drug <- "air"; new$Time <- start; new$Units <- "L/min"
  new$Dose <- rate
  DT <- rbind(DT[seq_len(at - 1), , drop = FALSE], new, DT[at:nrow(DT), , drop = FALSE])
  rownames(DT) <- NULL
  DT
}

# The oxygen a patient consumes, L/min as a flowmeter reads it (dry, at
# GAS_FLOWMETER_TEMPERATURE): the fresh gas must bring at least this much.
gasOxygenAtFlowmeter <- function(weight = 70) {
  weight <- suppressWarnings(as.numeric(weight))
  if (length(weight) != 1 || !is.finite(weight) || weight <= 0) weight <- 70
  getGasBody(weight)$VO2 * (273.15 + GAS_FLOWMETER_TEMPERATURE) / 273.15
}

# The setting of one gas in force at `start`: the dose of its last row at or
# before that time (of rows at one time, the last entered), NA when it has no
# such row with a dose.  `rows` marks the gas's rows.
gasSettingAtStart <- function(time, dose, rows, start) {
  at <- which(rows & !is.na(dose) & gasFlowsAtStart(time, start))
  if (length(at) == 0) return(NA_real_)
  t <- gasTimeValue(time[at])$value
  t[is.na(t)] <- Inf   # a time read only as the ventilation's own: at the start
  dose[at[max(which(t == max(t)))]]
}

# A dose table time as a number for ordering: a number as it is, a clock time
# (HH:MM) as its minutes of the day, NA for anything else.  `clock` says which.
gasTimeValue <- function(time) {
  value <- suppressWarnings(as.numeric(time))
  clock <- is.na(value) & grepl("^\\s*\\d{1,2}:\\d{2}\\s*$", time)
  value[clock] <- vapply(strsplit(trimws(time[clock]), ":"),
                         function(p) as.numeric(p[1]) * 60 + as.numeric(p[2]), numeric(1))
  list(value = value, clock = clock)
}

# Which rows' times are at or before the time the ventilation starts.  The
# dose table holds its times as typed, in a format this rule is not told:
# numbers (minutes, hours, days) are compared as numbers and clock times
# (HH:MM) by the time of day, which is right except across midnight, where a
# gas started before midnight reads as later and air is added that the user
# can remove.  Anything else counts only when it is the ventilation's own text.
gasFlowsAtStart <- function(time, start) {
  time[is.na(time) | time == ""] <- "0"
  same <- trimws(time) == trimws(start)
  t <- gasTimeValue(time); s <- gasTimeValue(start)
  if (is.na(s$value)) return(same)
  same | (!is.na(t$value) & t$clock == s$clock & t$value <= s$value)
}

# Every rule the dose table must satisfy once a gas is in it, in the order they
# depend on one another: oxygen first (it is a gas, so it can trigger the
# ventilation row), then rounding (which can round a tiny ventilation to 0),
# then ventilation (which replaces a 0), then air (at the ventilation's rate).
# Returns DT untouched when no rule applies, so callers can detect a change
# with identicalTable().
applyGasTableRules <- function(DT, weight = 70) {
  DT <- ensureGasOxygen(DT)
  DT <- roundGasFlows(DT)
  DT <- ensureGasVentilation(DT, weight)
  ensureGasAir(DT, weight)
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
