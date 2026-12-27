# The app's half of the probability of target attainment (R/targetAttainment.R
# wired into app_server()): the panel, the redose prompt, and the cache that
# makes the panel affordable.  shiny::testServer(), as
# test-stop-administration-server.R.

local_mocked_bindings(outputComments = function(...) {})

oldConfig <- .sprglobals$config
.sprglobals$config <- DEFAULT_CONFIG

ptaInputs <- list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
  maximum = "480", minimum = "0",
  plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid",
  effectsiteLinetype = "blank",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40,
  ageUnit = "1", sex = "male", creatinine = 0.9,
  showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
  bayesPKVariability = BAYES_PK_VARIABILITY_DEFAULT,
  bayesVolumeVariability = BAYES_VOLUME_VARIABILITY_DEFAULT,
  bayesResidualVariability = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
  showTargetAttainment = TRUE
)

cefazolinTable <- function(doses = c(0, 240)) {
  dt <- doseTableInit
  for (i in seq_along(doses))
    dt[i, ] <- list("cefazolin", as.character(doses[[i]]), "2000", "mg")
  if (length(doses) < nrow(dt))
    dt[(length(doses) + 1):nrow(dt), ] <- list("", "", "", "")
  dt
}

test_that("the panel is computed once and reused, and the prompt names the redose", {
  # Four samples, not TARGET_ATTAINMENT_SAMPLES: the default is 400 and would
  # take about eight seconds here for each run (half a minute until
  # 2026-12-27).  Mocking the constant is the whole point of its being one.
  local_mocked_bindings(TARGET_ATTAINMENT_SAMPLES = 4L)
  calls <- 0L
  realProcess <- processdoseTable
  local_mocked_bindings(processdoseTable = function(...) {
    calls <<- calls + 1L
    realProcess(...)
  })
  shiny::testServer(app_server, {
    do.call(session$setInputs, ptaInputs)
    setDoseTable(cefazolinTable(), timeFormat("minutes", "relative"))
    session$flushReact()

    expect_equal(targetAttainmentDrugs(), "cefazolin")
    expect_true(targetAttainmentDrawn())
    runs <- targetAttainmentRuns()
    expect_named(runs, "cefazolin")
    expect_equal(attr(runs[["cefazolin"]], "target"), 2)
    expect_equal(attr(runs[["cefazolin"]], "samples"), 4L)
    expect_true(all(runs[["cefazolin"]]$probability >= 0 &
                    runs[["cefazolin"]]$probability <= 1))

    # The cache: a redraw that changes nothing the run depends on must not
    # simulate again.  A line type is such a change.
    after <- calls
    session$setInputs(plasmaLinetype = "dashed")
    session$flushReact()
    expect_identical(targetAttainmentRuns()[["cefazolin"]]$probability,
                     runs[["cefazolin"]]$probability)
    expect_equal(calls, after)

    # A dose that changes the curve does simulate again
    setDoseTable(cefazolinTable(0), timeFormat("minutes", "relative"))
    session$flushReact()
    oneDose <- targetAttainmentRuns()[["cefazolin"]]
    expect_gt(calls, after)
    # one dose holds the target for less of the plot than two
    expect_lt(sum(oneDose$probability >= TARGET_ATTAINMENT_PROBABILITY),
              sum(runs[["cefazolin"]]$probability >= TARGET_ATTAINMENT_PROBABILITY))

    # The plot itself carries the panel, directly under the drug's own
    drawn <- simulationPlotRetval()
    wraps <- unique(as.character(drawn$plotResults$Wrap))
    panel <- grep("target attainment", wraps, value = TRUE)
    expect_length(panel, 1)
    expect_equal(which(wraps == panel), which(grepl("^cefazolin\n", wraps)) + 1)
    expect_true(all(drawn$plotResults$Y[as.character(drawn$plotResults$Wrap) == panel]
                    %in% (100 * targetAttainmentRuns()[["cefazolin"]]$probability)))
    # kept out of the colour legend, as the other derived panels are
    expect_false(panel %in% drawn$plotObject$scales$get_scales("colour")$breaks)
    # and Log Y is off while it is drawn, as it is for the other derived panels
    isLog <- function(p) {
      sc <- p$plotObject$scales$get_scales("y")
      tr <- if (is.null(sc)) NULL
            else if (!is.null(sc$transformation)) sc$transformation else sc$trans
      !is.null(tr) && grepl("log", tr$name)
    }
    expect_false(isLog(drawn))
    session$setInputs(logY = TRUE)
    session$flushReact()
    expect_false(isLog(simulationPlotRetval()))
    # with the panel gone, the same tick does log the axis
    session$setInputs(showTargetAttainment = FALSE)
    session$flushReact()
    expect_true(isLog(simulationPlotRetval()))
    session$setInputs(showTargetAttainment = TRUE, logY = FALSE)
    session$flushReact()

    # The prompt
    notice <- targetAttainmentNotice()
    expect_length(notice, 1)
    expect_match(notice, "Redose cefazolin")
    expect_match(notice, "2 mcg/ml", fixed = TRUE)
    expect_match(as.character(output$hypoxiaNotice$html), "Redose cefazolin")

    # Unticking the box stops the computation and the prompt
    session$setInputs(showTargetAttainment = FALSE)
    session$flushReact()
    expect_length(targetAttainmentRuns(), 0)
    expect_null(targetAttainmentNotice())
    expect_false(targetAttainmentDrawn())
  })
})

test_that("normalization and an ineligible drug leave the panel out", {
  local_mocked_bindings(TARGET_ATTAINMENT_SAMPLES = 4L)
  shiny::testServer(app_server, {
    do.call(session$setInputs, ptaInputs)
    setDoseTable(cefazolinTable(), timeFormat("minutes", "relative"))
    session$flushReact()
    expect_true(targetAttainmentDrawn())
    # Under normalization the panels are dropped, so nothing is computed
    session$setInputs(normalization = "Peak plasma")
    session$flushReact()
    expect_false(targetAttainmentDrawn())
    expect_length(targetAttainmentRuns(), 0)
    session$setInputs(normalization = "none")

    # A drug with no read variability is not a candidate
    dt <- doseTableInit
    dt[1, ] <- list("propofol", "0", "200", "mg")
    dt[2:nrow(dt), ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_length(targetAttainmentDrugs(), 0)
    expect_false(targetAttainmentDrawn())
  })
})

test_that("a drug given no dose is not sampled", {
  # every drug in the table is drawn (Shafer, 2026-11-19), but a drug at 0 has
  # a flat zero probability and sampling it 400 times would be pure waste
  local_mocked_bindings(TARGET_ATTAINMENT_SAMPLES = 4L)
  shiny::testServer(app_server, {
    do.call(session$setInputs, ptaInputs)
    dt <- doseTableInit
    dt[1, ] <- list("cefazolin", "0", "0", "mg")
    dt[2:nrow(dt), ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_length(targetAttainmentDrugs(), 0)
    expect_length(targetAttainmentRuns(), 0)
    expect_null(targetAttainmentNotice())
  })
})

.sprglobals$config <- oldConfig
