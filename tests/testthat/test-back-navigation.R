# The browser's own restore of form fields is off on every control
# (withoutFormRestore() in R/app_ui.R).  On Back the browser put the values
# its controls had held back onto controls matched by their order in the
# page; selectize and Shiny change that order, so the Time Display came back
# as Actual time and the Procedure start as "0", and the plot was replaced by
# a clock-time error (Devin's browser QA of PR 1043, 2026-11-29).  The
# browser test is tests/playwright/back-navigation.test.js.

uiPage <- function(request = list()) {
  # app_ui() uses numericInput(updateOn = ), which needs shiny 1.10
  skip_if_not(utils::packageVersion("shiny") >= "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  as.character(htmltools::renderTags(app_ui()(request))$html)
}

controlsWithout <- function(html) {
  controls <- regmatches(html, gregexpr("<(input|select|textarea)\\b[^>]*>", html, perl = TRUE))[[1]]
  list(n = length(controls),
       missing = controls[!grepl('autocomplete="off"', controls, fixed = TRUE)])
}

test_that("every control of the page tells the browser not to restore it", {
  found <- controlsWithout(uiPage())
  expect_gt(found$n, 50)
  expect_identical(found$missing, character(0))
})

test_that("the Time Display and the Procedure start, which Back broke, carry it", {
  html <- uiPage()
  expect_match(html, '<select[^>]*autocomplete="off"[^>]*id="timeMode"|<select[^>]*id="timeMode"[^>]*autocomplete="off"')
  expect_match(html, '<input[^>]*id="referenceTime"[^>]*autocomplete="off"')
})

test_that("a control's own autocomplete is kept, and every other control gets off", {
  ui <- htmltools::tagList(htmltools::tags$input(id = "a"),
                           htmltools::tags$input(id = "d", autocomplete = "on"),
                           htmltools::tags$div(htmltools::tags$select(id = "b"),
                                               htmltools::tags$textarea(id = "c")))
  html <- as.character(withoutFormRestore(ui))
  for (id in c("a", "b", "c")) {
    expect_match(html, sprintf('<[a-z]+ id="%s" autocomplete="off"', id))
  }
  expect_match(html, '<input id="d" autocomplete="on"/>', fixed = TRUE)
})
