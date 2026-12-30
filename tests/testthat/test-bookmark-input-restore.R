# The inputs of a bookmark link, sent to the controls where the page build
# did not restore them (restoredInputValues(), R/bookmark-restore.R).
#
# The fix exists because Posit Connect Cloud does not give the page build the
# query string, so shiny::restoreInput() applies nothing there and a shared
# link reopens with the right doses on a default patient (the soak audit of
# 2026-12-11: Devin's finding 1, Gemini's F-01, both confirmed as the host's).

# What the link carried, as Shiny parses `_inputs_`
linkInputs <- function(...) list(...)

# A session whose page build DID restore the link: every control already
# holds the link's value (shinyapps.io)
heldAll <- function(link) function(name) link[[name]]

# A session whose page build restored nothing: every control holds its own
# default (Posit Connect Cloud)
heldDefaults <- function(defaults) function(name) defaults[[name]]

test_that("nothing is sent where the page build restored the inputs", {
  link <- linkInputs(age = 72, weight = 95, sex = "male", adjustToFFM = TRUE,
                     cyp2d6 = "poor", logY = FALSE, referenceTime = "07:30")
  # This is the property the change rests on: on the host stanpumpR is served
  # from today the controls already hold every one of these, so not one
  # message is sent, no observer fires that did not fire before, and the
  # startup cost is unchanged.
  expect_identical(restoredInputValues(link, heldAll(link)), list())
})

test_that("a control holding its default is sent the link's value", {
  link <- linkInputs(age = 72, weight = 95, sex = "male", cyp2d6 = "poor")
  held <- heldDefaults(list(age = 50, weight = 60, sex = "female", cyp2d6 = "normal"))
  sent <- restoredInputValues(link, held)
  expect_identical(sent, list(age = 72, weight = 95, sex = "male", cyp2d6 = "poor"))
})

test_that("only what differs is sent, one control at a time", {
  link <- linkInputs(age = 72, weight = 60, sex = "male")
  held <- heldDefaults(list(age = 50, weight = 60, sex = "male"))
  expect_identical(restoredInputValues(link, held), list(age = 72))
})

test_that("a value is matched across the types a link and a control differ in", {
  # the link's JSON gives a plain number where the control holds an integer,
  # and a logical where a checkbox holds one
  expect_true(sameBookmarkInput(50, 50L))
  expect_true(sameBookmarkInput(1.5, 1.5))
  expect_true(sameBookmarkInput(TRUE, TRUE))
  expect_true(sameBookmarkInput("female", "female"))
  expect_false(sameBookmarkInput(50, 51))
  expect_false(sameBookmarkInput(TRUE, FALSE))
  expect_false(sameBookmarkInput("female", "male"))
  # a control that holds nothing, or more than one value, is not a match, so
  # the link's value is sent
  expect_false(sameBookmarkInput(50, NULL))
  expect_false(sameBookmarkInput(50, c(1, 2)))
  expect_false(sameBookmarkInput(50, NA))
})

test_that("anything that is not one ordinary value is left out", {
  # app_ui() answers such a link with HTTP 400, but that guard reads the
  # request's query string, so on a host that withholds it the guard never
  # runs and this is the only one left (Carbon's UI audit of 2026-11-14, F5:
  # a list or a vector where a control takes one value stopped the page
  # build).
  held <- heldDefaults(list(age = 50, weight = 60, sex = "female",
                            logY = FALSE, cyp2d6 = "normal"))
  link <- linkInputs(age = list(1, 2), weight = c(70, 80), sex = factor("male"),
                     logY = NA, cyp2d6 = "poor")
  expect_identical(restoredInputValues(link, held), list(cyp2d6 = "poor"))
})

test_that("a string longer than any control's is left out", {
  # (two names no control has: the rule is about the string, not the name)
  held <- heldDefaults(list(tooLong = "", atTheLimit = ""))
  ok <- strrep("a", MAX_BOOKMARK_INPUT_CHARS)
  link <- linkInputs(tooLong = strrep("a", MAX_BOOKMARK_INPUT_CHARS + 1L),
                     atTheLimit = ok)
  sent <- restoredInputValues(link, held)
  expect_identical(names(sent), "atTheLimit")
  expect_identical(sent$atTheLimit, ok)
})

test_that("the time settings are left to the caller", {
  # their sliders' range and step follow the unit, so onRestored() sets all
  # four together through timeApi$showTimeSettings()
  held <- heldDefaults(list(timeUnits = "minutes", timeMode = "relative",
                            maximum = 180, minimum = 0, age = 50))
  link <- linkInputs(timeUnits = "days", timeMode = "clock", maximum = 1440,
                     minimum = 60, age = 72)
  expect_identical(restoredInputValues(link, held), list(age = 72))
  expect_true(all(BOOKMARK_INPUT_DEFERRED %in% names(link)))
})

test_that("a link that is not a list, or has no names, sends nothing", {
  expect_identical(restoredInputValues(NULL), list())
  expect_identical(restoredInputValues("DT"), list())
  expect_identical(restoredInputValues(list(1, 2)), list())
  expect_identical(restoredInputValues(list()), list())
})

test_that("an unnamed or empty name among the inputs is passed over", {
  held <- heldDefaults(list(age = 50))
  link <- list(72, age = 72)
  names(link)[1] <- ""
  expect_identical(restoredInputValues(link, held), list(age = 72))
})

test_that("the link's order is kept", {
  link <- linkInputs(weight = 95, age = 72, sex = "male")
  held <- heldDefaults(list(weight = 60, age = 50, sex = "female"))
  expect_identical(names(restoredInputValues(link, held)), c("weight", "age", "sex"))
})

# A control that takes more than one value (Devin's review of PR 1287)

test_that("both of two added plots are restored, not neither", {
  # Additional plots is a checkbox group, so the link carries a vector; the
  # one-value rule dropped it whole and restored neither plot.
  held <- heldDefaults(list(addedPlots = character(0)))
  link <- linkInputs(addedPlots = c(PLOT_ID_MEAC, PLOT_ID_EVENTS))
  sent <- restoredInputValues(link, held)
  expect_identical(sent, list(addedPlots = c(PLOT_ID_MEAC, PLOT_ID_EVENTS)))
})

test_that("one added plot is restored as well", {
  held <- heldDefaults(list(addedPlots = character(0)))
  expect_identical(restoredInputValues(linkInputs(addedPlots = PLOT_ID_EVENTS), held),
                   list(addedPlots = PLOT_ID_EVENTS))
})

test_that("a group the control already shows is not sent, whatever the order", {
  held <- heldDefaults(list(addedPlots = c(PLOT_ID_EVENTS, PLOT_ID_MEAC)))
  link <- linkInputs(addedPlots = c(PLOT_ID_MEAC, PLOT_ID_EVENTS))
  expect_identical(restoredInputValues(link, held), list())
})

test_that("a plot the group does not offer is left out", {
  # nothing downstream checks: the plot reads them with %in%, which an
  # unknown value passes through in silence
  held <- heldDefaults(list(addedPlots = character(0)))
  link <- linkInputs(addedPlots = c(PLOT_ID_MEAC, "Interaction'); drop--", NA))
  expect_identical(restoredInputValues(link, held), list(addedPlots = PLOT_ID_MEAC))
})

test_that("a link with no plots ticked clears a group that has some", {
  held <- heldDefaults(list(addedPlots = PLOT_ID_MEAC))
  sent <- restoredInputValues(linkInputs(addedPlots = character(0)), held)
  expect_identical(names(sent), "addedPlots")
  expect_identical(sent$addedPlots, character(0))
})

test_that("a group that is a list or a factor is left alone", {
  held <- heldDefaults(list(addedPlots = character(0)))
  expect_identical(restoredInputValues(linkInputs(addedPlots = list(1, 2)), held), list())
  expect_identical(restoredInputValues(linkInputs(addedPlots = factor(PLOT_ID_MEAC)), held), list())
})

test_that("a legacy bookmark's unit is read from its Max time", {
  # onRestored() falls back to legacyTimeUnit() for a bookmark that carries
  # no timeUnits, because app_ui() does and does not run on a host that is
  # given no query string: a week-long bookmark opened in minutes had its
  # Max time snapped to the one day that slider shows.
  expect_identical(legacyTimeUnit(7 * MINS_PER_DAY), "days")
  expect_identical(legacyTimeUnit(180), "minutes")
  expect_identical(legacyTimeUnit(NULL), "minutes")
})

test_that("a measurement's time is written against the start it is given", {
  # bayes$restore() took the Procedure start from the control, which on a
  # host whose page build is given no query string still holds the default
  # when a link is restored: a measurement saved at 60 minutes was written
  # against the wrong start and read back at the wrong time, moving a
  # measured concentration and changing the patient the update fits
  # (CodeRabbit on PR 1287).  onRestored() now hands over the link's start.
  obs <- data.frame(Drug = "propofol", Time = 60, Concentration = 2,
                    stringsAsFactors = FALSE)
  clock <- timeFormat("minutes", "clock")
  at8 <- bayesObservationsToRows(obs, clock, "08:00")
  at10 <- bayesObservationsToRows(obs, clock, "10:00")
  expect_false(identical(at8$Time, at10$Time))
  expect_identical(at8$Time, "09:00")
  expect_identical(at10$Time, "11:00")
})

test_that("a link's time unit is resolved the same way for the page and the server", {
  # app_ui() resolves it for the controls and onRestored() for the format the
  # dose table is written into; on a host that gives the page build no query
  # string only the second happens.  They were written twice and disagreed on
  # an INVALID unit -- the page gave days and the server minutes, which
  # clamped a week-long Max time to the one day the minutes slider shows
  # (CodeRabbit on PR 1287).  One function now, so a test of it is a test of
  # both.
  week <- 16L * MINS_PER_DAY
  expect_identical(bookmarkTimeUnit("days", 180), "days")
  expect_identical(bookmarkTimeUnit("hours", week), "hours")
  # no unit at all: a bookmark from before there were time units
  expect_identical(bookmarkTimeUnit(NULL, week), "days")
  expect_identical(bookmarkTimeUnit(NULL, 180), "minutes")
  # a unit that is not one, forged or cut short, is read as none
  expect_identical(bookmarkTimeUnit("invalid", week), "days")
  expect_identical(bookmarkTimeUnit("invalid", 180), "minutes")
  expect_identical(bookmarkTimeUnit(c("days", "hours"), week), "days")
  expect_identical(bookmarkTimeUnit(list("days"), week), "days")
  expect_identical(bookmarkTimeUnit(NA_character_, week), "days")
})
