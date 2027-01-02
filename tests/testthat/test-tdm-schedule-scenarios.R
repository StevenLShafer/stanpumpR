# The amiodarone teaching scenario of Suggest a schedule (R/tdm-schedule.R),
# run as its page tells the user to run it.  The methotrexate scenario's test
# is in test-tdm-schedule-course.R, beside the course it needs.

local_mocked_bindings(outputComments = function(...) {})

day <- MINS_PER_DAY
hour <- MINS_PER_HOUR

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
                        tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_WEEK),
                        tdmScheduleMaintenance = "119",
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
    expect_equal(d$levels, MINS_PER_WEEK)
    expect_equal(d$step, 25)
    expect_equal(unlist(d$target[c("metric", "value", "lower", "upper")]),
                 c(metric = "curve", value = "1.5", lower = "1", upper = "2.5"))
    # The model's typical patient, and the update from 2.8 mg/L at day 28
    expect_equal(at("amiodarone (population)", c(28, 56, 182)), c(1.81, 1.88, 1.70),
                 tolerance = 0.005)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.81, 0.78), tolerance = 0.01)
    expect_equal(at("amiodarone", c(28, 56, 182)), c(2.28, 2.35, 2.11), tolerance = 0.005)

    # A hold, then one change: each change of dose costs TDM_SCHEDULE_CHANGE_COST
    result <- suggest()
    expect_match(result, "From 28: 0 mg/day PO (hold) From 42: 300 mg/day PO From the reach-by",
                 fixed = TRUE)
    expect_match(result, "in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 1.75 mcg/ml", fixed = TRUE)
    expect_match(result, "it reaches 1.59 mcg/ml at 365", fixed = TRUE)
    expect_no_match(result, "not shown to be the closest", fixed = TRUE)
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "Next level: at 34;", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 35", fixed = TRUE)
    expect_match(nextLevel, "predicts 1.07 mcg/ml", fixed = TRUE)
    session$setInputs(tdmScheduleNextLevel = FALSE)

    # Try next: a level every two weeks, the same schedule, and the next
    # level at the end of the hold; every four weeks, 200 mg/day until the
    # first level; every 90 days, 300 mg/day from the start, the hold out of
    # reach
    levelsEvery <- function(days) {
      session$setInputs(tdmScheduleLevels = tdmScheduleLevelIndex(days * day),
                        tdmScheduleSuggest = sample(1e6, 1))
      session$setInputs(tdmScheduleNextLevel = TRUE)
      out <- list(result = text(output$tdmScheduleResult$html),
                  nextLevel = text(output$tdmScheduleNextLevelText$html))
      session$setInputs(tdmScheduleNextLevel = FALSE)
      out
    }
    two <- levelsEvery(14)
    expect_match(two$result, "From 28: 0 mg/day PO (hold) From 42: 300 mg/day PO From the reach-by",
                 fixed = TRUE)
    expect_match(two$nextLevel, "Next level: at 41;", fixed = TRUE)
    expect_match(two$nextLevel, "predicts 0.972 mcg/ml", fixed = TRUE)
    four <- levelsEvery(28)
    expect_match(four$result, "From 28: 200 mg/day PO From 56: 300 mg/day PO From the reach-by",
                 fixed = TRUE)
    expect_match(four$result, "its highest is 1.89 mcg/ml", fixed = TRUE)
    expect_match(four$nextLevel, "Next level: at 55;", fixed = TRUE)
    expect_match(four$nextLevel, "predicts 1.32 mcg/ml", fixed = TRUE)
    quarter <- levelsEvery(90)
    expect_match(quarter$result, "From 28: 300 mg/day PO From the reach-by", fixed = TRUE)
    expect_match(quarter$result, "its highest is 1.96 mcg/ml", fixed = TRUE)
    session$setInputs(tdmScheduleLevels = tdmScheduleLevelIndex(7 * day))

    # Try next: the target reached by day 35, no change at all; the default
    # step of 25, no change either, on a dose no tablet gives
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "amiodarone")
    session$setInputs(tdmScheduleReachBy = "35", tdmScheduleSuggest = sample(1e6, 1))
    early <- text(output$tdmScheduleResult$html)
    expect_match(early, "From 28: 300 mg/day PO From the reach-by", fixed = TRUE)
    expect_match(early, "its highest is 1.96 mcg/ml", fixed = TRUE)
    expect_match(early, "in the band 100% of the time", fixed = TRUE)
    session$setInputs(tdmScheduleReachBy = "49", tdmScheduleStep = "25",
                      tdmScheduleSuggest = sample(1e6, 1))
    expect_match(text(output$tdmScheduleResult$html), "From 28: 275 mg/day PO From the reach-by",
                 fixed = TRUE)

    # Within-patient variability of 5%: 200 mg/day, and no change
    session$setInputs(bayesResidualVariability = 5)
    session$elapse(3000)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.68, 0.64), tolerance = 0.01)
    expect_equal(at("amiodarone", 28), 2.75, tolerance = 0.005)
    low <- suggest()
    expect_match(low, "From 28: 200 mg/day PO From the reach-by", fixed = TRUE)
    expect_match(low, "in the band 100% of the time", fixed = TRUE)
    expect_match(low, "it reaches 1.27 mcg/ml at 365", fixed = TRUE)
    session$setInputs(bayesResidualVariability = 23)
    session$elapse(3000)

    # The volume's variability at 100%: the level read as a smaller volume,
    # and a hold of one week; the clearance's at 100% instead: a slower
    # clearance, and a line that rises above the band
    session$setInputs(bayesVolumeVariability = 100)
    session$elapse(3000)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.88, 0.57), tolerance = 0.01)
    expect_equal(at("amiodarone", c(28, 182)), c(2.54, 1.97), tolerance = 0.005)
    expect_match(suggest(), "From 28: 0 mg/day PO (hold) From 35: 300 mg/day PO From the reach-by",
                 fixed = TRUE)
    session$setInputs(bayesVolumeVariability = 35, bayesPKVariability = 100)
    session$elapse(3000)
    f <- fitted()
    expect_equal(c(f$clearance, f$volume), c(0.58, 0.85), tolerance = 0.01)
    expect_equal(at("amiodarone", 182), 2.80, tolerance = 0.005)
    session$setInputs(bayesPKVariability = 35)
    session$elapse(3000)

    # A low level, 1.1 mg/L: a clearance 1.26 times the model's, and the dose raised
    session$setInputs(bayesTable = levels(1.1, 2))
    session$elapse(3000)
    expect_equal(fitted()$clearance, 1.26, tolerance = 0.005)
    expect_match(suggest(), "From 28: 600 mg/day PO From 98: 400 mg/day PO From the reach-by",
                 fixed = TRUE)

    # Apply, from his own level, replaces the 600 and 400 mg/day rows with two
    session$setInputs(bayesTable = levels(s$measurements$Concentration, 3))
    session$elapse(3000)
    suggest()
    session$setInputs(tdmScheduleApply = sample(1e6, 1))
    written <- doseTable()
    written <- written[written$Drug == "amiodarone", ]
    expect_equal(written$Time, c("0", "14", "28", "42"))
    expect_equal(written$Dose, c("1200", "800", "0", "300"))
    expect_equal(at("amiodarone", c(42, 49, 56, 84, 182)), c(0.96, 1.40, 1.42, 1.47, 1.56),
                 tolerance = 0.005)
  })
})

test_that("the vancomycin AUC24 teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/vancomycin-auc-guided.md quotes these, so a change
  # to the model, the update or the AUC24 metric that moves them fails here
  # before the page is wrong
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("vancomycin-auc-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("vancomycin", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(5000)

    # The update reads the two levels as a slower clearance; the AUC24 on the
    # empiric 1000 mg q12h is daily dose / (CL in L/min * 60), above the band
    f <- bayesUpdate()$fits$vancomycin
    expect_equal(c(f$clearance, f$volume), c(0.683, 0.944), tolerance = 0.01)
    cl <- drugs()$vancomycin$PK$default$cl1
    expect_equal(2000 / (cl * 60), 680, tolerance = 3)

    # The entries the page says the dialog opens with: vancomycin has no
    # drawn range, and its recorded target (inst/extdata/tdmTargets.csv) is
    # filled in, the area under the curve over 24 hours, 500 in 400 to 600
    d <- tdmScheduleDefaults("vancomycin", bayesUpdate()$drugs$vancomycin, doseTableIV(),
                             s$measurements$Time, drugDefaults(), plotMaximum())
    expect_equal(c(d$start, d$maintenance, d$reachBy, d$holdTo) / day, c(2.5, 5.5, 4, 7))
    expect_identical(d$units, "mg bid")
    expect_equal(d$levels, 12 * hour)
    expect_equal(d$step, 250)
    expect_identical(d$target$metric, "auc24")
    expect_equal(c(d$target$value, d$target$lower, d$target$upper), c(500, 400, 600))
    expect_match(tdmScheduleTargetNote(d$target), "^A recorded target, not a therapeutic range")

    # The page's entries: those, with the target reached at the start
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "vancomycin")
    session$setInputs(tdmScheduleStart = "2.5", tdmScheduleUnits = "mg bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(12 * hour),
                      tdmScheduleMaintenance = "5.5", tdmScheduleMetric = "auc24",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "500", tdmScheduleLower = "400", tdmScheduleUpper = "600",
                      tdmScheduleReachBy = "2.5", tdmScheduleHoldTo = "7",
                      tdmScheduleStep = "250", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, lowered from 1000 to 750 mg q12h; the AUC24 held in the band
    expect_match(result, "From 2.5: 750 mg bid From the reach-by", fixed = TRUE)
    expect_match(result, "area under the curve over 24 hours is in the band 100% of the time",
                 fixed = TRUE)
    expect_match(result, "its highest is 507 mcg/ml", fixed = TRUE)   # mcg/ml x h
    expect_match(result, "it reaches 510 mcg/ml", fixed = TRUE)

    # The next level reads a concentration (a draw reads mg/L, not an area), at
    # the middle of the dosing interval
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "at 2.75, the middle of a dosing interval", fixed = TRUE)
    expect_match(nextLevel, "predicts 20.2 mcg/ml", fixed = TRUE)

    # The recorded numbers are the area's.  Left in the fields with the
    # reading changed to a trough they were a trough of 500 mcg/mL, for which
    # the tool wrote 36,750 mg twice a day (Devin's review of PR 1510): they
    # are refused, whole or in part, and the sentence under them is shown
    # only for the area's reading
    session$setInputs(tdmScheduleNextLevel = FALSE)
    expect_match(as.character(output$tdmScheduleForm$html),
                 "[&#39;auc24&#39;].indexOf(input.tdmScheduleMetric) &gt;= 0", fixed = TRUE)
    resuggest <- function(...) {
      session$setInputs(...)
      session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
      text(output$tdmScheduleResult$html)
    }
    # (a refused Suggest leaves no result at all)
    expect_false(any(grepl("From ", resuggest(tdmScheduleMetric = "trough"), fixed = TRUE)))
    expect_false(any(grepl("From ", resuggest(tdmScheduleTarget = "15"), fixed = TRUE)))
    # a trough of its own, with its own band, is a schedule again
    own <- resuggest(tdmScheduleLower = "10", tdmScheduleUpper = "20")
    expect_match(own, "From 2.5: ", fixed = TRUE)
    expect_match(own, "the trough before each dose", fixed = TRUE)
    expect_false(grepl("36750", own, fixed = TRUE))
  })
})

test_that("the gentamicin peak teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/gentamicin-peak-guided.md quotes these, so a change
  # to the model, the update, the finite-infusion unit or the schedule that
  # moves them fails here before the page is wrong
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("gentamicin-peak-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("gentamicin", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(5000)

    # The peak and trough read as a nearly unchanged clearance and an enlarged
    # volume: the septic patient's volume of distribution is about a third high
    f <- bayesUpdate()$fits$gentamicin
    expect_equal(c(f$clearance, f$volume), c(0.962, 1.313), tolerance = 0.01)

    # The page's entries: the peak targeted via the time after each dose (1 h,
    # 30 min after the 30-min infusion), from a finite-infusion scheduled unit
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "gentamicin")
    session$setInputs(tdmScheduleStart = "1", tdmScheduleUnits = "mg over 30 min qd",
                      tdmScheduleLevels = tdmScheduleLevelIndex(24 * hour),
                      tdmScheduleMaintenance = "1", tdmScheduleMetric = "after",
                      tdmScheduleAfter = "1", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "16", tdmScheduleLower = "12", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "1", tdmScheduleHoldTo = "3",
                      tdmScheduleStep = "25", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, raised from 400 to 450 mg once a day; the peak held in the band
    expect_match(result, "From 1: 450 mg over 30 min qd From the reach-by", fixed = TRUE)
    expect_match(result, "the time after each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 15.9 mcg/ml", fixed = TRUE)
    expect_match(result, "it reaches 16 mcg/ml", fixed = TRUE)

    # The next level is the peak after a later dose, predicting about 15.8 mg/L
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "before the dose can next change, at 2", fixed = TRUE)
    expect_match(nextLevel, "predicts 15.8 mcg/ml", fixed = TRUE)
  })
})

test_that("the tacrolimus trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/tacrolimus-trough-guided.md quotes these, so a
  # change to the model, the update or the trough schedule that moves them
  # fails here before the page is wrong.  Tacrolimus is a transit-chain drug,
  # so this also guards that the schedule accepts the transit-chain engine.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("tacrolimus-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("tacrolimus", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # One whole-blood trough above the band reads as a slower clearance
    f <- bayesUpdate()$fits$tacrolimus
    expect_equal(c(f$clearance, f$volume), c(0.686, 1.046), tolerance = 0.01)

    # The page's entries: the trough targeted from the drawn range (4-11)
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "tacrolimus")
    session$setInputs(tdmScheduleStart = "5", tdmScheduleUnits = "mg PO bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "5", tdmScheduleMetric = "trough",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "7.5", tdmScheduleLower = "4", tdmScheduleUpper = "11",
                      tdmScheduleReachBy = "5", tdmScheduleHoldTo = "14",
                      tdmScheduleStep = "0.5", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, lowered from 3 to 2 mg twice a day; the trough held in the band
    expect_match(result, "From 5: 2 mg PO bid From the reach-by", fixed = TRUE)
    expect_match(result, "the trough before each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 10.5 ng/ml", fixed = TRUE)

    # The next level is a trough drawn on day 11 (just before a dose, six days
    # after the change), before the dose can next change at day 12
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "just before the dose at 11", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 12", fixed = TRUE)
    expect_match(nextLevel, "predicts 8.03 ng/ml", fixed = TRUE)
  })
})

test_that("the cyclosporine trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/cyclosporine-trough-guided.md quotes these, so a
  # change to the model, the update or the trough schedule that moves them
  # fails here before the page is wrong.  Cyclosporine is a linear
  # three-compartment oral drug, the companion to the tacrolimus trough case
  # in the other (lowering from above the band) direction.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("cyclosporine-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("cyclosporine", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # One whole-blood trough above the band reads as a slower clearance
    f <- bayesUpdate()$fits$cyclosporine
    expect_equal(c(f$clearance, f$volume), c(0.728, 1.144), tolerance = 0.01)

    # The page's entries: the trough targeted from the drawn range (100-200)
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "cyclosporine")
    session$setInputs(tdmScheduleStart = "5", tdmScheduleUnits = "mg PO bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "5", tdmScheduleMetric = "trough",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "150", tdmScheduleLower = "100", tdmScheduleUpper = "200",
                      tdmScheduleReachBy = "5", tdmScheduleHoldTo = "14",
                      tdmScheduleStep = "25", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, lowered from 250 to 150 mg twice a day; the trough held in band
    expect_match(result, "From 5: 150 mg PO bid From the reach-by", fixed = TRUE)
    expect_match(result, "the trough before each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 185 ng/ml", fixed = TRUE)

    # The next level is a trough drawn on day 11, before the dose can next
    # change at day 12, predicting about 140 ng/mL
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "just before the dose at 11", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 12", fixed = TRUE)
    expect_match(nextLevel, "predicts 140 ng/ml", fixed = TRUE)
  })
})

test_that("the sirolimus trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/sirolimus-trough-guided.md quotes these, so a
  # change to the model, the update or the trough schedule that moves them
  # fails here before the page is wrong.  Sirolimus is the long-half-life,
  # once-daily trough case: a day-7 trough just above the band is still
  # climbing, so the schedule lowers the once-daily dose.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("sirolimus-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("sirolimus", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # One whole-blood trough just above the band reads as a slower clearance
    f <- bayesUpdate()$fits$sirolimus
    expect_equal(c(f$clearance, f$volume), c(0.828, 1.018), tolerance = 0.01)

    # The page's entries: the trough targeted from the drawn range (12-20)
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "sirolimus")
    session$setInputs(tdmScheduleStart = "7", tdmScheduleUnits = "mg PO qd",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "7", tdmScheduleMetric = "trough",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "16", tdmScheduleLower = "12", tdmScheduleUpper = "20",
                      tdmScheduleReachBy = "7", tdmScheduleHoldTo = "28",
                      tdmScheduleStep = "1", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, lowered from 10 to 6 mg once a day; the trough held in band
    expect_match(result, "From 7: 6 mg PO qd From the reach-by", fixed = TRUE)
    expect_match(result, "the trough before each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 19.2 ng/ml", fixed = TRUE)

    # The next level is a trough drawn on day 13, before the dose can next
    # change at day 14, predicting about 16 ng/mL
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "just before the dose at 13", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 14", fixed = TRUE)
    expect_match(nextLevel, "predicts 16.2 ng/ml", fixed = TRUE)
  })
})

test_that("the everolimus trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/everolimus-trough-guided.md quotes these.
  # Everolimus is the twice-daily trough case and the mirror of sirolimus: the
  # patient is on reduced-exposure cyclosporine, which the oncology library
  # model does not carry, so the fit comes back at about 0.6x and the dose is
  # lowered.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("everolimus-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("everolimus", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # The cyclosporine interaction shows up as a slower fitted clearance
    f <- bayesUpdate()$fits$everolimus
    expect_equal(c(f$clearance, f$volume), c(0.566, 0.933), tolerance = 0.01)

    # The page's entries: the trough targeted from the drawn range (3-8)
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "everolimus")
    session$setInputs(tdmScheduleStart = "7", tdmScheduleUnits = "mg PO bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "7", tdmScheduleMetric = "trough",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "5.5", tdmScheduleLower = "3", tdmScheduleUpper = "8",
                      tdmScheduleReachBy = "7", tdmScheduleHoldTo = "28",
                      tdmScheduleStep = "0.25", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, lowered from 1 to 0.75 mg twice a day; the trough held in band
    expect_match(result, "From 7: 0.75 mg PO bid From the reach-by", fixed = TRUE)
    expect_match(result, "the trough before each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 7.01 ng/ml", fixed = TRUE)

    # The next level is a trough drawn on day 13, before the dose can next
    # change at day 14, predicting about 6 ng/mL
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "just before the dose at 13", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 14", fixed = TRUE)
    expect_match(nextLevel, "predicts 6.34 ng/ml", fixed = TRUE)
  })
})

test_that("the mycophenolate AUC24 teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/mycophenolate-auc-guided.md quotes these.
  # Mycophenolate is the AUC-guided member of the transplant set: MPA has no
  # trough band (none_established), so the AUC24 target is typed in the dialog
  # (= 2x the AUC0-12 30-60 target). A single plasma level reads a slightly
  # fast clearer, under-exposed on cyclosporine at the standard 1 g bid, and
  # the dose is raised to 1.5 g bid.
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("mycophenolate-auc-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("mycophenolate", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      creatinine = p$creatinine, albumin = p$albumin, internationalUnits = FALSE,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # The single level reads a slightly faster clearance than the population
    f <- bayesUpdate()$fits$mycophenolate
    expect_equal(c(f$clearance, f$volume), c(1.081, 1.008), tolerance = 0.01)

    # The page's entries: the AUC24 target typed in (mycophenolate has no band)
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "mycophenolate")
    session$setInputs(tdmScheduleStart = "7.5", tdmScheduleUnits = "mg PO mofetil bid",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "7.5", tdmScheduleMetric = "auc24",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "90", tdmScheduleLower = "60", tdmScheduleUpper = "120",
                      tdmScheduleReachBy = "7.5", tdmScheduleHoldTo = "28",
                      tdmScheduleStep = "250", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, raised from 1000 to 1500 mg bid; the AUC24 held in the band
    expect_match(result, "From 7.5: 1500 mg PO mofetil bid From the reach-by", fixed = TRUE)
    expect_match(result, "area under the curve over 24 hours is in the band 100% of the time",
                 fixed = TRUE)
    expect_match(result, "its highest is 91.8 mcg/ml", fixed = TRUE)   # mcg/ml x h

    # The next level reads a concentration (a draw reads mg/L, not an area), at
    # the middle of a dosing interval
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "at 13.25, the middle of a dosing interval", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 14.5", fixed = TRUE)
    expect_match(nextLevel, "predicts 2.22 mcg/ml", fixed = TRUE)
  })
})

test_that("the posaconazole prophylaxis trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/posaconazole-trough-guided.md quotes these.
  # Posaconazole is the schedule member of the mould-active azole pair: its
  # library model is the intravenous label derivation (linear two
  # compartments), so it IS schedulable, but its target is a one-sided floor
  # (no drawn band), so the target is typed in like mycophenolate's AUC.  A
  # fast clearer below the 0.7 mg/L prophylaxis floor has the daily dose raised
  # 300 -> 600 mg (= 300 mg twice daily; the vial is 300 mg).
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("posaconazole-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("posaconazole", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()

    # The typical patient's day-7 trough on 300 mg qd is above the 0.7 floor
    at <- function(name, days) {
      w <- drugs()[[name]]$wide
      stats::approx(w$Time, w$Plasma, days * day - 1)$y
    }
    expect_equal(at("posaconazole", 7), 1.10, tolerance = 0.02)

    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)

    # One sub-floor trough reads as a faster clearance
    f <- bayesUpdate()$fits$posaconazole
    expect_equal(c(f$clearance, f$volume), c(1.492, 0.853), tolerance = 0.01)

    # The page's entries: the trough target typed in (posaconazole has no band),
    # rounded to the 300 mg vial
    session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "posaconazole")
    session$setInputs(tdmScheduleStart = "7", tdmScheduleUnits = "mg qd",
                      tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                      tdmScheduleMaintenance = "7", tdmScheduleMetric = "trough",
                      tdmScheduleAfter = "", tdmScheduleAucFrom = "0",
                      tdmScheduleTarget = "1", tdmScheduleLower = "0.7", tdmScheduleUpper = "3.75",
                      tdmScheduleReachBy = "7", tdmScheduleHoldTo = "14",
                      tdmScheduleStep = "300", tdmScheduleMax = "",
                      tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
    session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
    result <- text(output$tdmScheduleResult$html)
    # One dose, raised from 300 to 600 mg a day; the trough held clear of the floor
    expect_match(result, "From 7: 600 mg qd From the reach-by", fixed = TRUE)
    expect_match(result, "the trough before each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 1.11 mcg/ml", fixed = TRUE)
  })
})

test_that("the cenobamate trough teaching scenario gives the numbers its page quotes", {
  # inst/app-help/scenarios/cenobamate-trough-guided.md quotes these, so a
  # change to the model, the update or the schedule that moves them fails
  # here before the page is wrong
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  s <- helpScenarioById("cenobamate-trough-guided")
  expect_length(helpScenarioCheck(s), 0)
  p <- s$patient
  # the label's titration: 12.5, 25, 50, 100, 150 and 200 mg, two weeks each
  expect_equal(s$doses$Dose, c(12.5, 25, 50, 100, 150, 200))
  expect_equal(s$doses$Time / day, c(0, 14, 28, 42, 56, 70))
  expect_true(all(s$doses$Units == "mg PO qd"))
  table <- doseTableInit
  n <- nrow(s$doses)
  table[seq_len(n), ] <- list(s$doses$Drug, as.character(s$doses$Time / day),
                              as.character(s$doses$Dose), s$doses$Units)
  table[-seq_len(n), ] <- list("", "", "", "")
  levels <- function(seq)
    list(rows = c(Map(function(t, c) list("cenobamate", as.character(t / day), as.character(c)),
                      s$measurements$Time, s$measurements$Concentration), list(list("", "", ""))),
         tag = "days/relative", seq = seq)
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  fit <- NULL
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "days", timeMode = "relative", referenceTime = "08:00",
                      maximum = as.character(s$options$maximum), plotWidth = 800,
                      yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
                      weight = p$weight, weightUnit = "1", height = p$height, heightUnit = "1",
                      age = p$age, ageUnit = "1", sex = p$sex,
                      showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE)
    setDoseTable(table, timeFormat("days", "relative"))
    session$flushReact()
    session$setInputs(bayesTable = levels(1))
    session$elapse(6000)
    at <- function(name, days) {
      w <- drugs()[[name]]$wide
      stats::approx(w$Time, w$Plasma, days * day)$y
    }

    # One trough above the range reads as a slower clearance; the model's
    # typical patient is low in the band, and the fitted trough is short of
    # the measured 27
    f <- bayesUpdate()$fits$cenobamate
    expect_equal(c(f$clearance, f$volume), c(0.611, 1.027), tolerance = 0.01)
    fit <<- list(clearance = f$clearance, volume = f$volume)
    expect_equal(at("cenobamate (population)", 98), 12.78, tolerance = 0.005)
    expect_equal(at("cenobamate", 98), 21.94, tolerance = 0.005)
    # the fitted exposure on 200 mg a day is a typical patient's on more than 300
    expect_gt(200 / f$clearance, 300)

    # The entries the page says the dialog opens with
    d <- tdmScheduleDefaults("cenobamate", bayesUpdate()$drugs$cenobamate, doseTableIV(),
                             s$measurements$Time, drugDefaults(), plotMaximum())
    expect_equal(c(d$start, d$maintenance, d$reachBy, d$holdTo) / day, c(99, 155, 120, 182))
    expect_identical(d$units, "mg PO qd")
    expect_equal(d$levels, 7 * day)
    expect_equal(d$step, 25)
    expect_identical(d$target$metric, "after")
    expect_equal(d$target$after, 24 * hour)
    expect_equal(c(d$target$value, d$target$lower, d$target$upper), c(18, 10, 25))

    suggest <- function(maintenance) {
      session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "cenobamate")
      session$setInputs(tdmScheduleStart = "99", tdmScheduleUnits = "mg PO qd",
                        tdmScheduleLevels = tdmScheduleLevelIndex(7 * day),
                        tdmScheduleMaintenance = maintenance, tdmScheduleMetric = "after",
                        tdmScheduleAfter = "24", tdmScheduleAucFrom = "0",
                        tdmScheduleTarget = "18", tdmScheduleLower = "10", tdmScheduleUpper = "25",
                        tdmScheduleReachBy = "120", tdmScheduleHoldTo = "182",
                        tdmScheduleStep = "25", tdmScheduleMax = "",
                        tdmScheduleCourse = FALSE, tdmScheduleNextLevel = FALSE)
      session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
      text(output$tdmScheduleResult$html)
    }
    # The page's entries: one dose from the start.  Lowered from 200 to 150
    # mg a day, every reading in the band
    result <- suggest("99")
    expect_match(result, "From 99: 150 mg PO qd From the reach-by", fixed = TRUE)
    expect_match(result, "the time after each dose is in the band 100% of the time", fixed = TRUE)
    expect_match(result, "its highest is 21.2 mcg/ml", fixed = TRUE)

    # The next level: a trough on day 105, before the dose can change at 106
    session$setInputs(tdmScheduleNextLevel = TRUE)
    nextLevel <- text(output$tdmScheduleNextLevelText$html)
    expect_match(nextLevel, "24 h after the dose before it, at 105", fixed = TRUE)
    expect_match(nextLevel, "before the dose can next change, at 106", fixed = TRUE)
    expect_match(nextLevel, "predicts 18.7 mcg/ml", fixed = TRUE)

    # Try next: left at the dialog's own Maintenance from, the tool cuts the
    # dose deeply for two weeks first, which the page says not to follow
    session$setInputs(tdmScheduleNextLevel = FALSE)
    twice <- suggest("155")
    expect_match(twice, "From 99: 75 mg PO qd From 113: 175 mg PO qd From the reach-by", fixed = TRUE)
  })

  # The fitted patient on the schedule: the trough a week and two weeks after
  # the change, and where it settles, three quarters of what 200 mg a day gives
  expect_false(is.null(fit))
  build <- function(doses, individual = NULL)
    recalculatePK(NULL, getDrugDefaultsGlobal(), doses, age = p$age, weight = p$weight,
                  height = p$height, sex = p$sex, individual = individual)
  none <- data.frame(Time = numeric(0), Event = character(0))
  trough <- function(doses, days, individual) {
    t <- days * day
    drugs <- build(doses, list(cenobamate = individual))
    w <- withOutputTimes(t, processdoseTable(doses, none, drugs, s$options$maximum, FALSE))$cenobamate$wide
    w$Plasma[match(t, w$Time)]
  }
  given <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                      Units = s$doses$Units, stringsAsFactors = FALSE)
  lowered <- rbind(given, data.frame(Drug = "cenobamate", Time = 99 * day, Dose = 150,
                                     Units = "mg PO qd"))
  on150 <- trough(lowered, c(106, 113, 181), fit)
  expect_equal(on150, c(18.44, 17.20, 16.5), tolerance = 0.005)
  expect_equal(on150[3] / trough(given, 181, fit), 0.75, tolerance = 0.005)

  # Try next: a second trough of 24 on day 105 moves the estimate further
  # from the model, to near the 0.53 the assessment report's 1.9-fold
  # exposure in mild hepatic impairment implies
  expect_equal(1 / 1.9, 0.53, tolerance = 0.01)
  two <- rbind(s$measurements[, c("Drug", "Time", "Concentration")],
               data.frame(Drug = "cenobamate", Time = 105 * day, Concentration = 24))
  res <- bayesianUpdateDrugs(
    build(lowered), lowered, none, two, maximum = s$options$maximum,
    rebuild = function(drug, individual)
      build(lowered[lowered$Drug == drug, , drop = FALSE], individual)[[drug]])
  again <- res$fits$cenobamate
  expect_equal(again$clearance, 0.556, tolerance = 0.01)
  expect_lt(again$clearance, fit$clearance)
  expect_equal(trough(lowered, 181, list(clearance = again$clearance, volume = again$volume)),
               18.3, tolerance = 0.01)
})
