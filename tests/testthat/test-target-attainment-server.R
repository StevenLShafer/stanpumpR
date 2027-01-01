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

test_that("a shortfall that a redose ends is drawn and prompted", {
  # A dose's own time is read AFTER the dose, so the lowest share of a regimen
  # of boluses, the one just before a redose, is at none of the panel's even
  # steps unless one happens to fall there.  Where the share first falls below
  # the probability held to between the last even step before a redose and the
  # redose itself, the panel drew no dip and the prompt named the fall after
  # the NEXT dose (found 2026-12-28: cefazolin 2000 mg at 0 and at 192.25 min,
  # 400 samples, the share 0.95 at the even step 189.58, 0.9475 at 192.24 and
  # 1 at 192.25, the shortfall reported at 403 min).  Built here from the
  # app's own run of one dose, so that it stays such a regimen whatever the
  # model and the samples are: the redose is put a few hundredths of a minute
  # before the even step at which one dose first falls short.
  local_mocked_bindings(TARGET_ATTAINMENT_SAMPLES = 4L)
  runsMade <- 0L
  realAttainment <- targetAttainment
  local_mocked_bindings(targetAttainment = function(...) {
    runsMade <<- runsMade + 1L
    realAttainment(...)
  })
  # the same patient and regimen from a script, with no app behind it
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  fromScript <- function(doses, times)
    realAttainment(
      dose = data.frame(Drug = "cefazolin", Time = doses, Dose = 2000, Units = "mg",
                        stringsAsFactors = FALSE),
      events = noEvents, weight = 70, height = 170, age = 40, sex = "male",
      maximum = 480, drug = "cefazolin", target = 2, times = times, n = 4L,
      creatinine = 0.9)
  shiny::testServer(app_server, {
    do.call(session$setInputs, ptaInputs)
    even <- seq(0, 480, length.out = TARGET_ATTAINMENT_PANEL_TIMES)

    # One dose: the even step at which the share is first below the
    # probability held to.  The dose at 0 is an even step itself and nothing
    # is read before the start, so this table is the even steps alone.
    setDoseTable(cefazolinTable(0), timeFormat("minutes", "relative"))
    session$flushReact()
    one <- targetAttainmentRuns()[["cefazolin"]]
    expect_equal(one$Time, even)
    falls <- targetAttainmentShortfall(one)
    expect_true(is.finite(falls) && falls > even[2] && falls < 400)
    before <- even[match(falls, even) - 1]

    # The redose: 0.02 to 0.03 min before that step, so the step is read after
    # it and the step before is still at or above the probability.  What the
    # construction needs: the share is already short at the instant before
    # the redose (it is, unless the crossing lies in the step's last 0.04 min)
    redose <- as.numeric(sprintf("%.2f", falls - 0.025))
    instant <- redose - TARGET_ATTAINMENT_BEFORE_DOSE
    expect_gt(instant, before)
    expect_lt(redose, falls)
    expect_lt(fromScript(0, instant)$probability, TARGET_ATTAINMENT_PROBABILITY)

    made <- runsMade
    setDoseTable(cefazolinTable(c(0, redose)), timeFormat("minutes", "relative"))
    session$flushReact()
    two <- targetAttainmentRuns()[["cefazolin"]]
    expect_equal(runsMade, made + 1L)

    # The table holds the redose's own time and the instant before it, beside
    # the even steps
    expect_equal(two$Time, sort(c(even, instant, redose)))
    share <- function(t) two$probability[match(t, two$Time)]
    expect_lt(share(instant), TARGET_ATTAINMENT_PROBABILITY)   # what the redose ends
    expect_equal(share(redose), 1)                            # what it restores
    # and the even steps alone do not show it: at or above the probability
    # before the redose, 1 after it, so that read alone they name a later
    # fall, or none, which is the defect
    expect_gte(share(before), TARGET_ATTAINMENT_PROBABILITY)
    expect_equal(share(falls), 1)
    onEven <- targetAttainmentShortfall(two[two$Time %in% even, ])
    expect_true(is.na(onEven) || onEven > redose + 60)

    # The first shortfall is the instant before the redose
    expect_equal(targetAttainmentShortfall(two), instant)

    # The app's own path reads that instant BEFORE the dose and the dose's own
    # time AFTER it, as a script's path does: the same shares and the same
    # concentrations at every time, and at that instant the one-dose curve
    plain <- fromScript(c(0, redose), two$Time)
    expect_equal(two$probability, plain$probability)
    expect_equal(two$p50, plain$p50, tolerance = 1e-8)
    expect_equal(two$p05, plain$p05, tolerance = 1e-8)
    at <- match(c(instant, redose), two$Time)
    expect_equal(two$p50[at[1]], fromScript(0, instant)$p50, tolerance = 1e-8)
    expect_gt(two$p05[at[2]], two$p95[at[1]])   # every sampled patient jumps

    # The prompt names it, rounded down
    notice <- targetAttainmentNotice()
    expect_length(notice, 1)
    rounded <- floor(instant / TARGET_ATTAINMENT_ROUNDING) * TARGET_ATTAINMENT_ROUNDING
    expect_match(notice, paste0("Redose cefazolin: by ", rounded, " minutes "), fixed = TRUE)

    # The panel draws it: down to the share at the instant before the redose,
    # then straight up at the redose
    drawn <- simulationPlotRetval()$plotResults
    panel <- drawn[grepl("target attainment", drawn$Wrap), ]
    expect_equal(panel$Y[match(c(instant, redose), panel$Time)],
                 100 * c(share(instant), 1))
    expect_equal(nrow(panel), nrow(two))

    # The cache.  The times are part of its key, and they follow this drug's
    # doses and the window, which the key already held: a change that moves
    # neither reuses the run.  A line type is one, and so is ANOTHER drug's
    # dose, whose time is no time of this drug's.
    made <- runsMade
    session$setInputs(plasmaLinetype = "dashed")
    session$flushReact()
    expect_identical(targetAttainmentRuns()[["cefazolin"]], two)
    both <- cefazolinTable(c(0, redose))
    both[3, ] <- list("propofol", "77", "100", "mg")
    setDoseTable(both, timeFormat("minutes", "relative"))
    session$flushReact()
    expect_named(drugs(), c("cefazolin", "propofol"), ignore.order = TRUE)
    expect_identical(targetAttainmentRuns()[["cefazolin"]], two)
    expect_false(77 %in% targetAttainmentRuns()[["cefazolin"]]$Time)
    expect_equal(runsMade, made)
    # moving the redose is a new run, read at the new times
    later <- as.numeric(sprintf("%.2f", redose + 30))   # as the table will read it
    setDoseTable(cefazolinTable(c(0, later)), timeFormat("minutes", "relative"))
    session$flushReact()
    moved <- targetAttainmentRuns()[["cefazolin"]]
    expect_equal(runsMade, made + 1L)
    expect_true(all(c(later - TARGET_ATTAINMENT_BEFORE_DOSE, later) %in% moved$Time))
    expect_false(any(c(instant, redose) %in% moved$Time))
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

test_that("a drug given only as a combination product is sampled on its own rows", {
  # The dose table names the PRODUCT (Unasyn) and drugs() draws the COMPONENT
  # (ampicillin), which is what carries the model, the threshold and the
  # variability row.  Two places had to learn that, and each fails on its own:
  # targetAttainmentDrugs() intersected the drawn names with the table's, which
  # held only the product, so the panel never appeared; and
  # targetAttainmentRuns() selected DT[DT$Drug == drug, ], which for a product
  # table is NO ROW AT ALL, so the panel would have read 0% for a drug that was
  # given -- worse than not drawing it.  Both are fixed by expanding the
  # product's name and its rows (R/combination-products.R).
  local_mocked_bindings(TARGET_ATTAINMENT_SAMPLES = 4L)
  shiny::testServer(app_server, {
    do.call(session$setInputs, ptaInputs)
    dt <- doseTableInit
    dt[1, ] <- list("Unasyn", "0", "3", "g over 15 min")
    dt[2, ] <- list("Unasyn", "240", "3", "g over 15 min")
    dt[3:nrow(dt), ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()

    # the component is drawn, and is the candidate
    expect_named(drugs(), "ampicillin")
    expect_equal(targetAttainmentDrugs(), "ampicillin")
    expect_true(targetAttainmentDrawn())

    runs <- targetAttainmentRuns()
    expect_named(runs, "ampicillin")
    r <- runs[["ampicillin"]]
    # the library row's endCe, which is 2 mg/L of free drug on the curve
    expect_equal(attr(r, "target"), 2.4)
    expect_true(all(r$probability >= 0 & r$probability <= 1))
    # and it was computed on the component's OWN rows, not on an empty table:
    # an empty table gives a share of 0 at every time, so any time above 0 is
    # proof the doses reached the sampler
    expect_true(any(r$probability > 0))
  })
})

.sprglobals$config <- oldConfig
