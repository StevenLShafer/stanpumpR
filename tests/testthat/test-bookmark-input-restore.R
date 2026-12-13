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
  held <- heldDefaults(list(referenceTime = "", emailComments = ""))
  ok <- strrep("a", MAX_BOOKMARK_INPUT_CHARS)
  link <- linkInputs(referenceTime = strrep("a", MAX_BOOKMARK_INPUT_CHARS + 1L),
                     emailComments = ok)
  sent <- restoredInputValues(link, held)
  expect_identical(names(sent), "emailComments")
  expect_identical(sent$emailComments, ok)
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
