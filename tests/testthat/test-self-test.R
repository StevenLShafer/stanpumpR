# The audit's button that ends the session on purpose (R/self-test.R).
#
# What matters about it is as much where it is ABSENT as what it does: it
# must not exist on a deployment that has not asked for it, and a forged
# input must not be able to end a session there.

test_that("the button is off unless a deployment genuinely asks for it", {
  expect_false(selfTestEnabled(NULL))
  expect_false(selfTestEnabled(list()))
  expect_false(selfTestEnabled(DEFAULT_CONFIG))
  expect_false(selfTestEnabled(list(self_test = FALSE)))
  # Nothing that merely looks like a yes turns it on
  expect_false(selfTestEnabled(list(self_test = NA)))
  expect_false(selfTestEnabled(list(self_test = "true")))
  expect_false(selfTestEnabled(list(self_test = 1)))
  expect_false(selfTestEnabled(list(self_test = c(TRUE, TRUE))))
  expect_true(selfTestEnabled(list(self_test = TRUE)))
})

test_that("the environment can turn it on, as a logical", {
  # configWithEnvironment() reads the setting's type, so "true" from a
  # content environment variable arrives as TRUE and reaches the flag
  withr::with_envvar(c(STANPUMPR_SELF_TEST = "true"), {
    expect_true(selfTestEnabled(configWithEnvironment(list())))
  })
  withr::with_envvar(c(STANPUMPR_SELF_TEST = "false"), {
    expect_false(selfTestEnabled(configWithEnvironment(list())))
  })
  # A value that does not read as a logical is left out and falls through to
  # the default, rather than reaching the app as NA
  withr::with_envvar(c(STANPUMPR_SELF_TEST = "perhaps"), {
    expect_false(selfTestEnabled(configWithEnvironment(list())))
  })
  # config.yml still wins where it names the setting
  withr::with_envvar(c(STANPUMPR_SELF_TEST = "true"), {
    expect_false(selfTestEnabled(configWithEnvironment(list(self_test = FALSE))))
  })
})

test_that("the nav item is absent where the flag is off", {
  expect_null(selfTestNavItem(NULL))
  expect_null(selfTestNavItem(DEFAULT_CONFIG))
  item <- selfTestNavItem(list(self_test = TRUE))
  expect_false(is.null(item))
  expect_true(grepl("selfTestFail", paste(as.character(item), collapse = "")))
})

test_that("the failure closes the session, because neither of the obvious things does", {
  # Not a division by zero: R gives Inf and raises nothing
  expect_true(is.infinite(1 / 0))
  expect_true(is.na(1L %/% 0L))
  # And not an uncaught error either: measured in a browser against the Shiny
  # this package pins, stop() in an observeEvent() handler is logged as a
  # warning and the session carries on, so it disconnects nobody.  What ends
  # a session is closing it.
  closed <- FALSE
  expect_message(
    selfTestFailure(list(close = function() closed <<- TRUE)),
    "ended on purpose"
  )
  expect_true(closed)
})

test_that("the failure says why, and survives having no session to close", {
  expect_message(expect_false(selfTestFailure(NULL)), "ended on purpose")
  expect_message(expect_false(selfTestFailure(list())), "ended on purpose")
  # The reason reaches the log before anything closes, so a deployment with
  # the button on records why a session ended
  expect_match(
    paste(capture.output(selfTestFailure(NULL), type = "message"), collapse = " "),
    "Break this session"
  )
})

test_that("the observer closes the session on a click, and not on the page load", {
  closed <- 0L
  stub <- list(close = function() closed <<- closed + 1L)
  shiny::testServer(
    function(input, output, session) selfTestServer(input, list(self_test = TRUE), stub),
    {
      session$setInputs(selfTestFail = 0)   # the page loads
      expect_identical(closed, 0L)          # ignoreInit: nothing closes here
      suppressMessages(session$setInputs(selfTestFail = 1))   # the auditor clicks
      expect_identical(closed, 1L)
    }
  )
})

test_that("the button's click never travels in a link", {
  # Restoring it would re-fire the observer as the page is built and end the
  # session the link was opened to show
  expect_true("selfTestFail" %in% bookmarksToExclude)
})

test_that("the flag is a setting the environment knows about", {
  expect_true("self_test" %in% names(CONFIG_ENV_SETTINGS))
  expect_identical(CONFIG_ENV_SETTINGS[["self_test"]], "logical")
  expect_true("self_test" %in% names(DEFAULT_CONFIG))
})
