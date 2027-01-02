# The plot's width, and a plot that is not on screen.
#
# The page measures the plot's own element and sends its width
# (input$plotWidth, watchPlotWidth() in inst/www/app.js), and the server draws
# the plot at it.  (The element Shiny draws the image in: until 2027-01-02 the
# page measured the card around it, 32 px wider, and every plot was laid out
# for a width it was not drawn at; the last block here.)
# An element that is not shown measures 0: the Simulator's, while the Help tab
# or Single Paper Review is open.  That 0 was sent and read as a width, which
# is not one the plot can be drawn at, so coming back from Help showed "The
# simulation could not be drawn. Invalid plot width." until the real width
# had arrived and the whole plot had been built and drawn again (Devin's
# browser QA of pull request 1478, 2026-12-28; reproduced on master with one
# propofol scenario).  The page no longer sends it, and the server reads a 0
# as "not on screen" and keeps the width it has (plotWidth() in app_server(),
# plotWidthHidden() in R/utils.R), for a browser that still holds app.js as
# it was.
#
# (Claude Code, 2026-12-29, at the request of Steven L. Shafer.  The browser
# itself is tests/playwright/help-return.test.js.)

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG
withr::defer(.sprglobals$config <- oldConfig, teardown_env())

widthInputs <- function(width) list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
  plotWidth = width, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
  sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE
)

propofolTable <- function() {
  dt <- doseTableInit[1, ]
  dt[1, ] <- list("propofol", "0", "2", "mg/kg")
  dt[2, ] <- list("", "", "", "")
  rownames(dt) <- NULL
  dt
}

startAtWidth <- function(session, width) {
  do.call(session$setInputs, widthInputs(width))
  session$env$setDoseTable(propofolTable(), timeFormat("minutes", "relative"))
  session$flushReact()
}

# Every build of the plot, with the width it was built at
countingPlot <- function(env = parent.frame()) {
  built <- new.env()
  built$widths <- numeric(0)
  real <- simulationPlot
  local_mocked_bindings(
    simulationPlot = function(...) {
      built$widths <- c(built$widths, list(...)$width)
      real(...)
    },
    .env = env
  )
  built
}

invalidWidth <- paste0(PLOT_FAILURE_PREFIX, "Invalid plot width.")

test_that("a width of 0, or none yet, is a plot that is not on screen", {
  expect_true(plotWidthHidden(NULL))
  expect_true(plotWidthHidden(0))
  expect_true(plotWidthHidden(0L))
  # anything else is a width, to be drawn at or refused
  expect_false(plotWidthHidden(496))
  expect_false(plotWidthHidden(0.5))
  expect_false(plotWidthHidden(-1))
  expect_false(plotWidthHidden(NA_real_))
  expect_false(plotWidthHidden(c(0, 0)))
  expect_false(plotWidthHidden("0"))
  expect_false(plotWidthHidden(list(0)))
})

test_that("a plot that goes off screen keeps its width and is not built again", {
  built <- countingPlot()
  shiny::testServer(app_server, {
    startAtWidth(session, 800)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_equal(plotWidth(), 800)
    n <- length(built$widths)
    expect_gte(n, 1)
    expect_equal(built$widths[[n]], 800)

    # The Help tab is opened: the plot measures 0.  Nothing is
    # said, the plot is still the plot, and nothing is built
    session$setInputs(plotWidth = 0)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_equal(plotWidth(), 800)
    expect_length(built$widths, n)

    # Back to the Simulator: the same width is no change, so nothing is
    # built now either
    session$setInputs(plotWidth = 800)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_length(built$widths, n)

    # A real change of width is drawn, at the new width
    session$setInputs(plotWidth = 600)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_equal(plotWidth(), 600)
    expect_length(built$widths, n + 1)
    expect_equal(built$widths[[n + 1]], 600)

    # and a change made while the plot is off screen is drawn at the width
    # the plot had, not refused for the 0
    session$setInputs(plotWidth = 0)
    session$setInputs(yaxisHeight = 250)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_equal(built$widths[[length(built$widths)]], 600)
  })
})

test_that("a session that opens with the plot off screen waits, and says nothing", {
  # a ?help= link: the Help tab is shown first, the Simulator behind it
  built <- countingPlot()
  shiny::testServer(app_server, {
    startAtWidth(session, 0)
    expect_null(plotWidth())
    expect_null(plotMessage())
    expect_null(main_plot())
    expect_length(built$widths, 0)
    # the Simulator is shown: its width arrives and the plot is drawn
    session$setInputs(plotWidth = 800)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
    expect_equal(built$widths[[length(built$widths)]], 800)
  })
})

test_that("a width the plot cannot be drawn at is still refused", {
  shiny::testServer(app_server, {
    startAtWidth(session, 800)
    expect_null(plotMessage())
    for (width in list(MIN_PLOT_WIDTH - 1, MAX_PLOT_WIDTH + 1, -5, "wide", c(400, 500))) {
      session$setInputs(plotWidth = width)
      expect_identical(plotMessage(), invalidWidth, label = paste("width", toString(width)))
    }
    # and a width it can be drawn at puts the plot back
    session$setInputs(plotWidth = MIN_PLOT_WIDTH)
    expect_null(plotMessage())
    expect_s3_class(main_plot(), "ggplot")
  })
})

test_that("nothing but the width in force reads the page's width", {
  # A reader of input$plotWidth would take the 0 of a hidden plot for a width.
  # Read off the function itself, not its file: R CMD check tests the installed
  # package, which has no R/app_server.R, and the first version of this test
  # read that file, found nothing and failed there (pull request 1479's first
  # check).  A deparsed body has no comments, so the ones that name the input
  # are not counted.
  server <- deparse(body(app_server), width.cutoff = 500L)
  expect_gt(length(server), 1000)
  expect_true(any(grepl("plotWidth()", server, fixed = TRUE)))
  readers <- grep("input$plotWidth", server, fixed = TRUE, value = TRUE)
  expect_identical(trimws(readers), "width <- input$plotWidth")
})

# --- The page ---------------------------------------------------------------

test_that("the page sends the plot's width only while the plot is on screen", {
  skipWithoutNode()
  out <- appJS("
    PLOT_WIDTH_DELAY = 5;
    let resize = null, watched = null;
    globalThis.ResizeObserver = function (f) { resize = f; this.observe = function (box) { watched = box; }; };
    const box = {id: 'plotContainer'};
    const observer = watchPlotWidth(box);
    const measured = function (w) { resize([{contentRect: {width: w}}]); };
    const wait = function (ms) { return new Promise(function (r) { setTimeout(r, ms); }); };
    const widths = function () {
      return sent.filter(function (s) { return s[0] === 'plotWidth'; }).map(function (s) { return s[1]; });
    };
    const seen = {};
    measured(496);
    return wait(60).then(function () {
      seen.shown = widths();
      measured(0);                       // the Help tab is opened
      return wait(60);
    }).then(function () {
      seen.hidden = widths();
      measured(496);                     // and the Simulator again
      return wait(60);
    }).then(function () {
      seen.back = widths();
      measured(700); measured(0);        // resized, and hidden before it was sent
      return wait(60);
    }).then(function () {
      seen.hiddenAtOnce = widths();
      measured(300); measured(310); measured(320);   // a drag: only where it ends
      return wait(60);
    }).then(function () {
      seen.dragged = widths();
      return {seen: seen, observed: observer !== null && watched === box,
              noBox: watchPlotWidth(null) === null,
              onScreen: [496, 0.5, 0, -1, NaN, Infinity, '496', null, undefined].map(plotWidthOnScreen)};
    });
  ")
  expect_true(out$observed)
  expect_true(out$noBox)
  expect_identical(out$onScreen, c(TRUE, TRUE, rep(FALSE, 7)))
  expect_equal(out$seen$shown, 496)
  # the 0 of a hidden plot is not sent
  expect_equal(out$seen$hidden, 496)
  # the width on the way back is the one the server has, which Shiny does not
  # send as a change (the stub records every call)
  expect_equal(out$seen$back, c(496, 496))
  # a width measured just before the plot was hidden is still the plot's
  expect_equal(out$seen$hiddenAtOnce, c(496, 496, 700))
  expect_equal(out$seen$dragged, c(496, 496, 700, 320))
})

test_that("the page starts watching the plot's own width as the session starts", {
  # The plot's own element, the one Shiny draws the image in, and not the card
  # around it.  Until 2027-01-02 the page measured the card (#plotContainer),
  # which is wider than the image by the card's padding, 32 px, so the server
  # laid every plot out for a width it was not drawn at, and on a narrow plot
  # the panels came out shorter than the text beside them had been sized for
  # ("lexmedetomidin" on stanpumpR.io; Devin's browser check of PR 1512).
  skipWithoutNode()
  out <- appJS("
    let watched = null;
    globalThis.ResizeObserver = function (f) { this.observe = function (box) { watched = box; }; };
    const card = document.createElement('div');
    card.id = 'plotContainer';
    document.body.appendChild(card);
    const plot = document.createElement('div');
    plot.id = 'PlotSimulation';
    document.body.appendChild(plot);
    // each handler of the event on its own: the time sliders' needs jQuery's
    // data(), which the stub has not, and is not what is tested here
    let ran = 0;
    (handlers['shiny:sessioninitialized'] || []).forEach(function (f) {
      try { f({}); ran++; } catch (err) {}
    });
    return {watched: watched === plot, card: watched === card, ran: ran, id: PLOT_OUTPUT_ID};
  ")
  expect_gte(out$ran, 1)
  expect_true(out$watched)
  expect_false(out$card)
  # and that element is the plot's output on the page: the id the script
  # watches is the one app_ui() gives the plot, inside the card
  expect_identical(out$id, "PlotSimulation")
  page <- paste(deparse(body(app_ui), width.cutoff = 500L), collapse = "\n")
  expect_match(page, sprintf('outputId = "%s"', out$id), fixed = TRUE)
  expect_match(page, 'id = "plotContainer"', fixed = TRUE)
  expect_lt(regexpr('id = "plotContainer"', page, fixed = TRUE),
            regexpr(sprintf('outputId = "%s"', out$id), page, fixed = TRUE))
})
