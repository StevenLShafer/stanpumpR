# Convert clock times (x) to difference from the reference time
clockTimeToDelta <- function(reference, x) {
  # An NA or vector reference failed in the `==` below (Carbon's second
  # repository audit, 2026-11-19, A2-F8).
  if (!is.character(reference) || length(reference) != 1L || is.na(reference))
    return(rep(NA_real_, length(x)))
  if (reference == REFERENCE_TIME_NONE) {
    FIX <- grepl(":",x)
    x[FIX] <- as.numeric(unlist(lapply(x[FIX],FUN = hourMinute)))
    x <- as.numeric(x)
    return(x)
  }
  start <- hourMinute(reference)
  if (is.na(start)) return(NA)
  FIX <- grepl(":",x)
  x[FIX] <- as.numeric(unlist(lapply(x[FIX],FUN = hourMinute))) - start
  x <- suppressWarnings(as.numeric(x))
  # Wrap around midnight.  A blank or unreadable cell is NA, which must not
  # reach the subscript (NAs are not allowed in subscripted assignments).
  neg <- !is.na(x) & x < 0
  x[neg] <- x[neg] + MINS_PER_DAY
  x
}

# Convert delta time (x) from the reference time to an actual clock time
deltaToClockTime <- function(reference, x)
{
  if (!is.character(reference) || length(reference) != 1L || is.na(reference))
    return(rep(NA_character_, length(x)))
  if (reference == REFERENCE_TIME_NONE) {
    return(as.numeric(x))
  }
  start <- hourMinute(reference)
  x <- suppressWarnings(as.numeric(x))
  out <- rep(NA_character_, length(x))
  if (length(start) != 1L || is.na(start)) return(out)
  # Only finite times are formatted: sprintf("%02d") stops on Inf or NaN, so
  # marking them NA after formatting, as the first version did, came too late
  # (Carbon's second repository audit, 2026-11-19, A2-F8).
  ok <- is.finite(x)
  # Round to whole minutes BEFORE splitting off the hours.  Rounding the
  # minutes afterwards turned 59.6 minutes past the hour into "HH:60".
  m <- round(x[ok] + start)
  xHours <- floor(m/60)
  xMinutes <- m - xHours * 60
  xHours <- xHours %% 24
  out[ok] <- sprintf("%02d:%02d", as.integer(xHours), as.integer(xMinutes))
  out
}

# A clock time to minutes after midnight, NA_real_ where it cannot be read.
# Used for clock times (clockTimeToDelta, displayTimeToMinutes, the Procedure
# start); it wraps 24:xx to 0:xx and cannot read 25:00 or more, so an elapsed
# H:MM is read with elapsedHourMinute() instead.  Vectorised.
#
# Read: "H:MM" or "HH:MM" (also "HHMM", "H.MM", "HHhMM") and an optional
# am/pm, which is applied.  Seconds are not read, as the dose grid refuses
# them (validateTime()) and as before.  Anything else is NA, so
# the Procedure start says it cannot be read.  lubridate's "HM" order, used
# until 2026-11-19, ignored a trailing am/pm and any other trailing text:
# "2:30 pm" was 02:30, twelve hours early, with no warning, and "12:30abc" was
# 12:30 (Carbon's second repository audit, 2026-11-19, A2-F7).  It never
# returns a POSIXct NA: one of those made deltaToClockTime() fail on a
# reference with seconds ("23:59:59").
hourMinute <- function(x)
{
  x <- tolower(trimws(as.character(x)))
  out <- rep(NA_real_, length(x))
  pattern <- paste0("^([0-9]{1,2})(?:[:.h]([0-9]{1,2})|([0-9]{2}))",
                    "[[:space:]]*(am|pm|a[.]m[.]|p[.]m[.])?$")
  ok <- !is.na(x) & grepl(pattern, x, perl = TRUE)
  if (!any(ok)) return(out)
  parts <- regmatches(x[ok], regexec(pattern, x[ok], perl = TRUE))
  minutes <- vapply(parts, function(p) {
    hh <- as.numeric(p[2])
    mm <- as.numeric(if (nzchar(p[3])) p[3] else p[4])
    meridiem <- substr(p[5], 1, 1)
    if (mm > 59) return(NA_real_)
    if (nzchar(meridiem)) {
      if (hh < 1 || hh > 12) return(NA_real_)
      hh <- hh %% 12 + if (meridiem == "p") 12 else 0
    } else if (hh > 24) {
      return(NA_real_)
    }
    (hh %% 24) * MINS_PER_HOUR + mm
  }, numeric(1))
  out[ok] <- minutes
  out
}

getReferenceTime <- function(time) {
  time <- gsub("[^[:digit:]:. APMapm]","",time) # Get rid of strange formatting characters
  time <- lubridate::parse_date_time(time, c("HMSOp","HMOp","HMS","HM"), quiet=TRUE)
  if (is.na(time)) return(NA)
  time <- 60*lubridate::hour(time) + lubridate::minute(time)
  time <- floor(time / 15) * 15
  HH   <- floor(time / 60)
  MM   <- time %% 60
  start <- sprintf("%02d:%02d",HH,MM)
  start
}

# Format a duration given in minutes as a human-readable number of
# minutes/hours/days/weeks/years. Month is skipped because it's so irregular.
formatMinutes <- function(minutes) {
  vapply(minutes, function(mins) {
    if (!is_valid_number(mins) || mins < 0) return(NA_character_)
    if (mins < MINS_PER_HOUR) return(pluralNoun(mins, "minute"))
    if (mins < MINS_PER_DAY) return(pluralNoun(round(mins / MINS_PER_HOUR, 1), "hour"))
    if (mins < MINS_PER_WEEK) return(withRemainder(mins, MINS_PER_DAY, "day", MINS_PER_HOUR, "hour"))
    if (mins < MINS_PER_YEAR) return(withRemainder(mins, MINS_PER_WEEK, "week", MINS_PER_DAY, "day"))
    withRemainder(mins, MINS_PER_YEAR, "year", MINS_PER_WEEK, "week")
  }, character(1))
}

# Label a duration as whole "major" units plus any remainder in "minor" units,
# e.g. "2 days 4 hours"
withRemainder <- function(mins, majorSize, majorUnit, minorSize, minorUnit) {
  major <- mins %/% majorSize
  minor <- round((mins %% majorSize) / minorSize, 1)

  if (minor * minorSize >= majorSize) {
    major <- major + 1
    minor <- 0
  }

  if (minor == 0) {
    pluralNoun(major, majorUnit)
  } else {
    paste(pluralNoun(major, majorUnit), pluralNoun(minor, minorUnit))
  }
}

# Pluralize a noun if there is more than 1 of it
pluralNoun <- function(n, unit) {
  paste0(n, " ", unit, if (n == 1) "" else "s")
}

# -----------------------------------------------------------------------------
# Time units
# -----------------------------------------------------------------------------
# Provenance: drafted by Claude Code, 2026-10-07, at the request of Steven L.
# Shafer; verified by tests/testthat/test-utils-time.R and
# tests/testthat/test-time-units-server.R.
#
# The engine works in minutes.  The user picks a time unit (minutes, hours,
# days, weeks) and, for minutes and hours, whether times are clock times
# ("Actual time") or elapsed.  The dose table holds its times AS TYPED, so its
# Time strings only mean something together with the format they were typed
# in: a "time format", c(unit = , mode = ), which the server keeps beside the
# table (doseTableFormat() in R/app_server.R).  The rules for a Time string:
#
#   - a bare number ("90", "1.5") is an offset in the unit: from 0 when
#     elapsed, from the procedure start in clock mode;
#   - an entry with a colon is a clock time in clock mode ("09:30") and an
#     elapsed hours:minutes otherwise ("36:00" is 2160 minutes).  It is never
#     scaled by the unit.
#
# Changing the unit or the mode rewrites the table into the new format
# (rebaseDoseTimes()), so the minutes the engine sees do not change.

# A time unit name, or the default when it is missing or not a unit
validTimeUnit <- function(unit) {
  if (is.character(unit) && length(unit) == 1 && !is.na(unit) && unit %in% names(TIME_UNITS)) {
    unit
  } else {
    TIME_UNIT_DEFAULT
  }
}

# The format a set of Time strings is written in: c(unit = , mode = ).  Clock
# mode exists only for CLOCK_TIME_UNITS; any other unit is elapsed.  An
# unknown unit is the default; an unknown mode is TIME_MODE_DEFAULT, as the UI
# starts.
timeFormat <- function(unit = TIME_UNIT_DEFAULT, mode = TIME_MODE_DEFAULT) {
  unit <- validTimeUnit(unit)
  if (!(is.character(mode) && length(mode) == 1 && !is.na(mode) && mode %in% TIME_MODES)) {
    mode <- TIME_MODE_DEFAULT
  }
  if (!unit %in% CLOCK_TIME_UNITS) mode <- "relative"
  c(unit = unit, mode = mode)
}

# "days/relative": the form a time format travels in (bookmarks, the grid)
timeFormatString <- function(format) {
  paste(format[["unit"]], format[["mode"]], sep = "/")
}

# The inverse of timeFormatString(); NULL for anything that is not one
parseTimeFormat <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return(NULL)
  parts <- strsplit(x, "/", fixed = TRUE)[[1]]
  if (length(parts) != 2 || !parts[1] %in% names(TIME_UNITS) || !parts[2] %in% TIME_MODES) {
    return(NULL)
  }
  timeFormat(parts[1], parts[2])
}

isClockFormat <- function(format) {
  identical(format[["mode"]], "clock")
}

# The "Time Display" choices for a unit
timeModeChoices <- function(unit) {
  if (validTimeUnit(unit) %in% CLOCK_TIME_UNITS) {
    c("Actual time" = "clock", "Elapsed time" = "relative")
  } else {
    c("Elapsed time" = "relative")
  }
}

# What the times in a format are, for labels: "days", or for clock mode
# "HH:MM or minutes" (a bare number is still an offset, from the start)
timeEntryUnitText <- function(format) {
  if (isClockFormat(format)) {
    paste0("HH:MM or ", format[["unit"]])
  } else {
    format[["unit"]]
  }
}

# The time settings in a few words, for the header of the collapsed Time
# panel: "(days, Elapsed time)", "(hours, Actual time)".  The display is
# named as the Time Display selector names it (timeModeChoices()); the
# procedure start is not repeated here, to keep the header to one line in
# the sidebar.
timeSettingsText <- function(format) {
  choices <- timeModeChoices(format[["unit"]])
  display <- names(choices)[match(format[["mode"]], choices)]
  if (is.na(display)) display <- names(choices)[1]
  paste0("(", format[["unit"]], ", ", display, ")")
}

# The label of a time field in a dialog: "Time (days)"
timeEntryLabel <- function(format) {
  paste0("Time (", timeEntryUnitText(format), ")")
}

# Minutes as the value of a Max time choice.  as.character(1e5) is "1e+05".
maxTimeValue <- function(x) {
  vapply(x, function(v) format(v, scientific = FALSE, trim = TRUE), character(1),
         USE.NAMES = FALSE)
}

# The Max time choices for a unit: labels ("365 days") naming the values
# (minutes, as character)
maxTimeChoices <- function(unit) {
  unit <- validTimeUnit(unit)
  times <- MAX_TIMES[[unit]]$times
  labelUnit <- MAX_TIME_LABEL_UNITS[[unit]]
  size <- c(hour = MINS_PER_HOUR, day = MINS_PER_DAY, week = MINS_PER_WEEK)[[labelUnit]]
  labels <- vapply(times / size, pluralNoun, character(1), unit = labelUnit)
  stats::setNames(maxTimeValue(times), labels)
}

# The label of one Max time in a unit ("24 hours"), or NA if it is not a choice
maxTimeLabel <- function(maximum, unit) {
  choices <- maxTimeChoices(unit)
  names(choices)[match(maxTimeValue(maximum), choices)]
}

# The Max time and Min time sliders' range for a unit, in minutes: 0 to the
# unit's longest Max time, in the unit's step (TIME_SLIDER_STEPS).  The Max
# time slider starts one step up, so that a plot always has a length.
timeSliderRange <- function(unit) {
  unit <- validTimeUnit(unit)
  list(min = 0, max = max(MAX_TIMES[[unit]]$times), step = TIME_SLIDER_STEPS[[unit]])
}

# A Max time (minutes) the unit's slider can show: x rounded up to a whole
# step, at least one step and at most the unit's longest.  NA or a non-number
# is the unit's first (default) Max time.
snapMaximum <- function(x, unit) {
  r <- timeSliderRange(unit)
  x <- asScalarNumeric(x)
  if (length(x) != 1 || !is.finite(x)) return(MAX_TIMES[[validTimeUnit(unit)]]$times[1])
  # The tolerance keeps a whole number of steps, read back from a string,
  # from being rounded up to the next one
  min(max(ceiling(x / r$step - 1e-9) * r$step, r$step), r$max)
}

# A plot lengthened to show what follows its last dose or event: when that
# time, `maxTime`, comes within the unit's margin (TIME_EXTEND_MARGIN) of the
# end asked for, the plot ends at the margin past it, rounded up to the ticks
# of the unit's next longer Max time (minutes and hours: 30 minutes, as
# always).  Never past `longest`, the unit's longest Max time: a longer plot
# is a matter of choosing a larger unit.  NULL when the plot is long enough.
lengthenedPlot <- function(requestedMaximum, maxTime, unit, plotMinimum = 0,
                           longest = timeSliderRange(unit)$max) {
  maxTimes <- MAX_TIMES[[unit]]
  margin <- TIME_EXTEND_MARGIN[[unit]]
  if (!is.finite(maxTime) || (maxTime + margin - 1) < requestedMaximum) return(NULL)
  steps <- maxTimes$steps[maxTimes$times >= (maxTime + margin)][1]
  if (is.na(steps)) steps <- utils::tail(maxTimes$steps, 1)
  plotMaximum <- ceiling((maxTime + margin)/steps) * steps
  if (plotMaximum > longest) {
    plotMaximum <- longest
    steps <- utils::tail(maxTimes$steps, 1)
  }
  # A window that does not start at 0 is ticked for its own width
  if (plotMinimum > 0) steps <- axisTimeStep(plotMinimum, plotMaximum, unit)
  list(plotMaximum = plotMaximum, steps = steps)
}

# The Max time (minutes) the slider should show for a plot lengthened to
# `plotMaximum` while it shows `shown`: the lengthened end on the slider's
# step and within its range, or NULL when the slider already shows at least
# that (the plot was not lengthened, or stopped at the unit's longest length).
# Where the lengthened end falls between the slider's steps (2.5 days on a
# slider of whole days) the slider takes the next step, 3 days, and the plot
# then runs to it: the slider cannot show 2.5, and a plot half a day longer
# than the lengthening rule asked for is the price of the two agreeing
# (Devin's review of PR 1036 raised it; kept).
lengthenedMaximum <- function(plotMaximum, shown, unit) {
  plotMaximum <- asScalarNumeric(plotMaximum)
  shown <- asScalarNumeric(shown)
  if (!is.finite(plotMaximum) || !is.finite(shown) || plotMaximum <= shown) return(NULL)
  target <- snapMaximum(plotMaximum, unit)
  if (target <= shown) NULL else target
}

# A Min time (minutes) the unit's slider can show, below `maximum`: x rounded
# down to a whole step, from 0 to one step short of `maximum`.  NA or a
# non-number is 0.
snapMinimum <- function(x, maximum, unit) {
  r <- timeSliderRange(unit)
  x <- asScalarNumeric(x)
  if (length(x) != 1 || !is.finite(x)) return(0)
  x <- floor(x / r$step + 1e-9) * r$step
  max(0, min(x, maximum - r$step))
}

# The Max and Min time (minutes) a unit's sliders can show for the plot the
# session last asked for, `wanted` (a list of `maximum` and `minimum`, in
# minutes, as they were asked for).  A coarse unit's slider cannot show every
# length a fine one can -- a slider of whole days cannot show three hours --
# so what is SHOWN is rounded to the unit (snapMaximum(), snapMinimum()) while
# `wanted` keeps what was asked for.  The sliders are therefore always
# re-snapped from `wanted` rather than from what they happen to show, which is
# what makes a change of unit and back leave the plot the length it had: until
# 2026-12-17 a 180-minute plot became 1440 minutes by way of days and stayed
# there, which ChatGPT and Fable each reported independently in round 1 of the
# Connect Cloud black-box audit, and which the slider carried into the link.
timeSliderValues <- function(wanted, unit) {
  maximum <- snapMaximum(wanted$maximum, unit)
  list(maximum = maximum, minimum = snapMinimum(wanted$minimum, maximum, unit))
}

# The tick spacing (minutes) of a plot from `minimum` to `maximum`: a Max
# time's own (MAX_TIMES) on a plot from 0 of that length, so those plots keep
# the ticks they always had; otherwise the smallest of the unit's
# AXIS_TICK_STEPS that leaves at most AXIS_MAX_TICK_INTERVALS intervals.
axisTimeStep <- function(minimum, maximum, unit) {
  unit <- validTimeUnit(unit)
  standard <- MAX_TIMES[[unit]]
  if (minimum == 0 && maximum %in% standard$times) {
    return(standard$steps[standard$times == maximum])
  }
  steps <- AXIS_TICK_STEPS[[unit]]
  fits <- steps[(maximum - minimum) / steps <= AXIS_MAX_TICK_INTERVALS]
  if (length(fits) > 0) fits[1] else max(steps)
}

# The axis breaks (minutes) of a plot from `minimum` to `maximum`: the
# multiples of `step` inside it.  As multiples, not as minimum + k step, so
# that a window from 15 weeks ticks at whole weeks whatever its start.
axisTimeBreaks <- function(minimum, maximum, step) {
  first <- ceiling(minimum / step - 1e-9)
  last  <- floor(maximum / step + 1e-9)
  if (last < first) return(minimum)
  (first:last) * step
}

# The unit a bookmark opens in: its own where that is one of the units, and
# otherwise the one its Max time implies.  Not one of them covers a bookmark
# made before there were time units (which carries none) and a link whose
# unit is anything else, forged or cut short.
#
# app_ui() and onRestored() BOTH need this and must not drift: the page build
# resolves it for the controls, and onRestored() resolves it again for the
# format the dose table is written into, because on a host that gives the
# page build no query string the page build did not resolve anything.  They
# were written twice and disagreed on an invalid unit -- the page gave days
# and the server minutes, which clamped a week-long Max time to one day
# (CodeRabbit on PR 1287, after the same reviewer's earlier finding about a
# MISSING unit was fixed in one of the two places).
bookmarkTimeUnit <- function(unit, maximum) {
  if (identical(validTimeUnit(unit), unit)) unit else legacyTimeUnit(maximum)
}

# The unit for a bookmark made before there were time units: minutes, unless
# its Max time was more than a day.
legacyTimeUnit <- function(maximum) {
  maximum <- asScalarNumeric(maximum)
  if (length(maximum) == 1 && is.finite(maximum) && maximum > MINS_PER_DAY) "days" else "minutes"
}

# Minutes from midnight of a procedure start ("08:30"), or NA
referenceMinutes <- function(reference) {
  if (!is.character(reference) || length(reference) != 1 || is.na(reference) ||
      reference == REFERENCE_TIME_NONE) {
    return(NA_real_)
  }
  as.numeric(hourMinute(reference))
}

isValidReferenceTime <- function(reference) {
  !is.na(referenceMinutes(reference))
}

# The procedure start tidied for the box, or NULL to leave what was typed
# alone.  The app writes the tidied form back into the Procedure start so
# that "8:00" becomes "08:00"; the hazard is that it writes into a box the
# user is still typing in, because hourMinute() reads an incomplete entry as
# a complete time: "10:3" is a valid 10:03, so the fourth keystroke of
# "10:30" was answered by "10:03" in the box, the caret jumped to the end,
# and the fifth keystroke made "10:031".  Every one of the three round-2
# auditors of the Connect Cloud soak found it independently, with the same
# transposition each time -- ChatGPT "20:30" -> "20:03", Devin "09:30" ->
# "09:03" (2 of 4 human-speed trials), Gemini "10:30" -> "10:03" -- and the
# bare-digit form was an hour out as well, "100" reading as 01:00 while
# "1000" was being typed.
#
# So only ONE shape is ever tidied: a single-digit hour with two minute
# digits and nothing else ("8:00"), which is the case the tidying was added
# for and the only form that cannot be the prefix of a different time.  A
# minute field of one digit is someone mid-entry; the bare-digit, dotted
# ("8.00") and am/pm forms are left exactly as typed, where they still read
# correctly through hourMinute().  The rule is idempotent -- the tidied value
# no longer matches it -- so an observer may write its answer back without
# answering itself.
procedureStartTidied <- function(typed) {
  typed <- trimws(asScalarString(typed))
  if (!grepl("^[0-9]:[0-9]{2}$", typed)) return(NULL)
  minutes <- referenceMinutes(typed)
  if (is.na(minutes)) return(NULL)
  tidy <- deltaToClockTime(typed, 0)
  if (!is.character(tidy) || length(tidy) != 1 || is.na(tidy) ||
      identical(tidy, typed)) {
    return(NULL)
  }
  tidy
}

# The dose table's times after the procedure start moves from `old` to `new`.
#
# EVERYTHING IN stanpumpR IS ELAPSED TIME FROM 0 (Steven L. Shafer,
# 2026-12-14): "never, ever, ever should the program think that doses, events,
# or physiological changes as happening at fixed time ... In the classroom, or
# planning an anesthetic the night before, it will always be elapsed time."  A
# wall clock is a way of SHOWING those times where a start is given, and the
# operating room and the ICU are the few places that want it.
#
# The dose table keeps its times as typed (doseTableFormat()), so a clock
# string is read against whatever the start now is (displayTimeToMinutes()):
# leave it alone and moving the start re-points the dose, which is the program
# thinking the dose happens at a fixed wall-clock time.  So each clock string
# is rewritten to show the new start's wall clock for the SAME elapsed time.
# A time typed as a bare number is already elapsed and is untouched, and so is
# every time while the Time Display is elapsed.
#
# This reverses the anchoring of 2026-12-12 ("Yes, anchor it", on Gemini's
# round-1 F-02 of the Connect Cloud soak), and with it eventTimesForStart()
# and anyClockDoseTimes(), which moved the EVENTS to keep step with doses that
# kept their wall clock.  Events are kept in minutes after the start, which is
# elapsed time already, so under this rule they do not move at all and nothing
# has to decide on their behalf what format they were typed in -- the question
# that was about to cost a column on ET.
rebaseDoseTimesForStart <- function(times, old, new, format) {
  times <- as.character(times)
  if (!isClockFormat(format)) return(times)
  from <- referenceMinutes(old)
  to <- referenceMinutes(new)
  if (is.na(from) || is.na(to) || from == to) return(times)
  clock <- !is.na(times) & nzchar(trimws(times)) & grepl(":", times, fixed = TRUE)
  if (!any(clock)) return(times)
  elapsed <- displayTimeToMinutes(times[clock], old, format[["unit"]])
  ok <- !is.na(elapsed)
  if (!any(ok)) return(times)
  # minutesToEntryTime() writes a clock time only within the 24 hours after
  # the start and a bare number beyond it, which is what the grid can express;
  # either way the elapsed time is unchanged, which is the whole point.
  times[which(clock)[ok]] <- minutesToEntryTime(elapsed[ok], format, new)
  times
}

# The reference a format's times are read against: the procedure start in
# clock mode, else none
referenceForFormat <- function(format, reference) {
  if (isClockFormat(format)) reference else REFERENCE_TIME_NONE
}

# Elapsed "H:MM" as minutes, by arithmetic, so that "36:00" is 2160 (lubridate,
# in hourMinute(), wraps 24:xx to 0:xx and cannot read 25:00).  NA if x is not
# digits, a colon and digits.
elapsedHourMinute <- function(x) {
  x <- trimws(as.character(x))
  ok <- !is.na(x) & grepl("^[0-9]*:[0-9]*$", x)
  out <- rep(NA_real_, length(x))
  if (any(ok)) {
    hh <- suppressWarnings(as.numeric(sub(":.*$", "", x[ok])))
    mm <- suppressWarnings(as.numeric(sub("^.*:", "", x[ok])))
    hh[is.na(hh)] <- 0   # ":30" and "1:" read as validateTime() writes them
    mm[is.na(mm)] <- 0
    out[ok] <- hh * MINS_PER_HOUR + mm
  }
  out
}

# Time strings (as typed, in `unit`) to minutes.  `reference` is the procedure
# start in clock mode, or REFERENCE_TIME_NONE.  Blank, NA or unreadable
# entries are NA, as is a clock time when the procedure start is unreadable.
#   bare number: x * minutes per unit, rounded to 0.001 minute unless the unit
#                is minutes (so the minute plots stay exactly as they were)
#   colon, clock:   minutes after the reference, wrapping past midnight
#   colon, elapsed: H * 60 + MM
# A number of `unit` in minutes, the ONE conversion every caller uses, so that
# a duration and a dose time given as the same number land on the same minute.
# Rounded to TIME_SNAP_DIGITS unless the unit is minutes (so the minute plots
# stay exactly as they were).  The API's endpoint multiplied the duration
# itself and so read 0.48 hours as 28.799999999999997 where a dose at 0.48
# read as 28.8, and rejected the dose as later than the simulation (Devin's
# finding on PR 1305).
minutesInUnit <- function(value, unit = TIME_UNIT_DEFAULT) {
  unit <- validTimeUnit(unit)
  m <- value * TIME_UNITS[[unit]]
  if (unit != "minutes") m <- round(m, TIME_SNAP_DIGITS)
  m
}

displayTimeToMinutes <- function(x, reference = REFERENCE_TIME_NONE, unit = TIME_UNIT_DEFAULT) {
  unit <- validTimeUnit(unit)
  x <- trimws(as.character(x))
  out <- rep(NA_real_, length(x))
  present <- !is.na(x) & nzchar(x)
  colon <- present & grepl(":", x, fixed = TRUE)
  bare <- present & grepl("^([0-9]+\\.?[0-9]*|\\.[0-9]+)$", x)

  if (any(bare)) out[bare] <- minutesInUnit(as.numeric(x[bare]), unit)

  if (any(colon)) {
    if (identical(reference, REFERENCE_TIME_NONE)) {
      out[colon] <- elapsedHourMinute(x[colon])
    } else {
      start <- referenceMinutes(reference)
      if (!is.na(start)) {
        m <- as.numeric(unlist(lapply(x[colon], hourMinute))) - start
        m[!is.na(m) & m < 0] <- m[!is.na(m) & m < 0] + MINS_PER_DAY # Wrap around midnight
        out[colon] <- m
      }
    }
  }
  out
}

# Minutes as Time strings in `unit`: a number with TIME_STRING_DIGITS
# significant digits after rounding to 0.001 minute, never in scientific
# notation, and always a fixed point of validateTime().  NA is "".
minutesToDisplayTime <- function(m, unit = TIME_UNIT_DEFAULT) {
  unit <- validTimeUnit(unit)
  m <- suppressWarnings(as.numeric(m))
  out <- rep("", length(m))
  ok <- is.finite(m)
  if (any(ok)) {
    value <- signif(round(m[ok], TIME_SNAP_DIGITS) / TIME_UNITS[[unit]], TIME_STRING_DIGITS)
    out[ok] <- trimws(formatC(value, digits = TIME_STRING_DIGITS, format = "fg", decimal.mark = "."))
  }
  out
}

# Minutes as a time to put in front of the user in an entry field, in the
# format the dose table is in: "HH:MM" in clock mode for times in the 24 hours
# after the procedure start, else (and if the start is unreadable) a number in
# the unit, which clock mode reads as an offset from the start.
minutesToEntryTime <- function(m, format, reference) {
  m <- suppressWarnings(as.numeric(m))
  out <- minutesToDisplayTime(m, format[["unit"]])
  if (isClockFormat(format) && isValidReferenceTime(reference)) {
    # round(): deltaToClockTime() rounds to the minute, and 1439.7 minutes
    # would come back as the start itself
    clock <- is.finite(m) & m >= 0 & round(m) < MINS_PER_DAY
    if (any(clock)) out[clock] <- deltaToClockTime(reference, m[clock])
  }
  out
}

# Rewrite a dose table's Time strings from one format to another.
#
# Only rows with a drug and a time are touched.  Each time is read in `from`
# and written in `to`: as a number in the new unit, except that a clock time
# stays as typed when both formats are clock.  `reference` is the procedure
# start (input$referenceTime); it is used only for a clock-mode `from`.
#
# Returns list(table, ok).  ok is FALSE, and the table is returned unchanged,
# when any time cannot be read (a clock time with no readable procedure
# start): a time is never replaced by a blank or NA.  When nothing changes the
# table comes back identical(), so callers can tell.
rebaseDoseTimes <- function(dt, from, to, reference = REFERENCE_TIME_NONE) {
  if (identical(from, to)) return(list(table = dt, ok = TRUE))
  drug <- as.character(dt$Drug)
  time <- as.character(dt$Time)
  rows <- which(!is.na(drug) & nzchar(drug) & !is.na(time) & nzchar(trimws(time)))
  if (length(rows) == 0) return(list(table = dt, ok = TRUE))

  old <- time[rows]
  keep <- isClockFormat(from) & isClockFormat(to) & grepl(":", old, fixed = TRUE)
  new <- old
  if (any(!keep)) {
    m <- displayTimeToMinutes(old[!keep], referenceForFormat(from, reference), from[["unit"]])
    if (anyNA(m)) return(list(table = dt, ok = FALSE))
    new[!keep] <- minutesToDisplayTime(m, to[["unit"]])
  }
  if (identical(new, old)) return(list(table = dt, ok = TRUE))

  dt$Time <- time
  dt$Time[rows] <- new
  list(table = dt, ok = TRUE)
}

# The minutes of a column of times after the user has edited it in a dialog
# that showed `shownText` for times of `shownMinutes`.  A row whose text is as
# shown keeps its minutes exactly: the text may be rounded (a clock time to
# the minute, 1/7 day as "0.1428571429"), and reading it back would move
# every time the user did not touch.  An edited row is cleaned like any typed
# time and read in `format`.  Blank or unreadable is NA.
editedTimesToMinutes <- function(text, shownText, shownMinutes, format, reference) {
  text <- as.character(text)
  blank <- is.na(text) | !nzchar(trimws(text))
  cleaned <- text
  cleaned[!blank] <- vapply(text[!blank], validateTime, character(1), USE.NAMES = FALSE)
  minutes <- displayTimeToMinutes(cleaned, referenceForFormat(format, reference), format[["unit"]])
  minutes[blank] <- NA
  if (length(shownText) == length(text) && length(shownMinutes) == length(text)) {
    same <- !blank & !is.na(shownText) & text == shownText
    minutes[same] <- shownMinutes[same]
  }
  minutes
}

# How a plot's end falls among the dose and event times: how many of each
# the plot cannot reach, and how many doses sit exactly at its end.
#
# A dose AT the end is given and drawn -- a bolus produces its peak at the
# instant it is given, as at time 0 -- so it is not beyond the plot
# (simCpCe(); Shafer, 2026-12-13).  An event at the end still is: the
# engine's segments start from it and have no time left to run.  A dose at
# the end is counted separately so that it can be said, since on an
# extravascular route nothing visible happens there at all.
plotTimeCounts <- function(doseTimes, eventTimes, plotMaximum)
{
  doses <- suppressWarnings(as.numeric(doseTimes))
  events <- suppressWarnings(as.numeric(eventTimes))
  doses <- doses[is.finite(doses)]
  events <- events[is.finite(events)]
  if (!is.numeric(plotMaximum) || length(plotMaximum) != 1L || !is.finite(plotMaximum))
    return(list(beyond = c(doses = 0L, events = 0L), atEnd = 0L))
  list(beyond = c(doses = sum(doses > plotMaximum), events = sum(events >= plotMaximum)),
       atEnd = sum(doses == plotMaximum))
}
