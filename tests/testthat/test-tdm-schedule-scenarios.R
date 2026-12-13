# The amiodarone teaching scenario of Suggest a schedule (R/tdm-schedule.R),
# run as its page tells the user to run it.  The methotrexate scenario's test
# is in test-tdm-schedule-course.R, beside the course it needs.

local_mocked_bindings(outputComments = function(...) {})

day <- MINS_PER_DAY

test_that("the amiodarone teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/amiodarone-level-taper.md quotes these, so a
  # change to the model, the update or the tool that moves them fails here
  # before the page is wrong
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("amiodarone-level-taper")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(conc, seq)
    list(rows = c(Map(function(t, c) list("amiodarone", as.character(t / day), as.character(c)),
                      s$measurements$Time, conc), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex, showThreshold = FALSE,
                      normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    at <- function(name, days) {
      w <- drugs()[[name]]$wide
      stats::approx(w$Time, w$Plasma, days * day - 1e-6)$y
    }
    # The page's entries: the dialog's defaults, and Round doses to 100
    defaults <- function() {
      drugs <- bayesUpdate()$drugs
      tdmScheduleDefaults("amiodarone", drugs$amiodarone, doseTableIV(),
                          s$measurements$Time, drugDefaults(), plotMaximum())
    }
    suggest <- function() {
      session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "amiodarone")
      session$setInputs(tdmScheduleStart = "28", tdmScheduleUnits = "mg/day PO",
                        tdmScheduleChange = "week", tdmScheduleMaintenance = "119",
                        tdmScheduleMetric = "curve", tdmScheduleAfter = "",
                        tdmScheduleAucFrom = "0", tdmScheduleTarget = "1.5",
                        tdmScheduleLower = "1", tdmScheduleUpper = "2.5",
                        tdmScheduleReachBy = "49", tdmScheduleHoldTo = "182",
                        tdmScheduleStep = "100", tdmScheduleMax = "",
                        tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
      session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
      text(output$tdmScheduleResult$html)
    }
    fitted <- function() bayesUpdate()$fits$amiodarone

    session$setInputs(bayesTable = levels(s$measurements$Concentration, 1))
    session$elapse(3000)
    # The entries the page says the dialog starts with
    d <- defaults()
    expect_equal(c(d$start, d$maintenance, d$reachBy, d$holdTo) / day, c(28, 119, 49, 182))
    expect_equal(d$change, "week")
    expect_equal(d$step, 25)
    expect_equal(unlist(d$target[c("metric", "value", "lower", "upper")]),
                 c(metric = "curve", value = "1.5", lower = "1", upper = "2.5"))
    # The model's typical patient, and the update from 2.8 mg/L at day 28
    expect_equal(at("amiodarone (population)", c(28, 56, 182)), c(1.81, 1.88, 1.70),
                 tolerance = 0.005)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.81, 0.78), tolerance = 0.01)
    expect_equal(at("amiodarone", c(28, 56, 182)), c(2.28, 2.35, 2.11), tolerance = 0.005)

    result <- suggest()
    expect_match(result, "From 28: 100 mg/day PO From 42: 200 mg/day PO From 49: 300 mg/day PO",
                 fixed = TRUE)
    expect_match(result, "in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 1.82 mcg/ml", fixed = TRUE)
    expect_match(result, "it reaches 1.59 mcg/ml at 365", fixed = TRUE)
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "Next level: at 41;", fixed = TRUE)
    expect_match(nextLevel, "predicts 1.17 mcg/ml", fixed = TRUE)

    # Within-patient variability of 5%: a week's hold, and 200 mg/day at the end
    session$setInputs(bayesResidualVariability = 5)
    session$elapse(3000)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.68, 0.64), tolerance = 0.01)
    expect_equal(at("amiodarone", 28), 2.75, tolerance = 0.005)
    expect_match(suggest(), paste("From 28: 0 mg/day PO (hold) From 35: 100 mg/day PO",
                                  "From 42: 200 mg/day PO From 91: 300 mg/day PO",
                                  "From 119: 200 mg/day PO"), fixed = TRUE)
    session$setInputs(bayesResidualVariability = 23)
    session$elapse(3000)

    # A low level, 1.1 mg/L: a clearance 1.26 times the model's, and the dose raised
    session$setInputs(bayesTable = levels(1.1, 2))
    session$elapse(3000)
    expect_equal(fitted()$clearance, 1.26, tolerance = 0.005)
    expect_match(suggest(), paste("From 28: 700 mg/day PO From 49: 600 mg/day PO",
                                  "From 63: 500 mg/day PO From 119: 400 mg/day PO"), fixed = TRUE)

    # Apply, from his own level, replaces the 600 and 400 mg/day rows
    session$setInputs(bayesTable = levels(s$measurements$Concentration, 3))
    session$elapse(3000)
    suggest()
    session$setInputs(tdmScheduleApply = sample(1e6, 1))
    written <- doseTable()
    written <- written[written$Drug == "amiodarone", ]
    expect_equal(written$Time, c("0", "14", "28", "42", "49"))
    expect_equal(written$Dose, c("1200", "800", "100", "200", "300"))
    expect_equal(at("amiodarone", c(42, 56, 84, 182)), c(1.16, 1.44, 1.49, 1.56),
                 tolerance = 0.005)
  })
})
