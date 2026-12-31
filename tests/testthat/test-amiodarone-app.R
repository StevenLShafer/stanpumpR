# AmiodaroneR (R/amiodaroneApp.R): therapeutic drug monitoring of long-term
# oral amiodarone, an edition of the TDMEngineR page with the drug fixed
# (R/tdmEngineApp.R, tdmEngineEdition()).  It has no pharmacokinetics and no
# page of its own, so what is tested here is what differs: that the edition
# is amiodarone's, that a case may run for five years where every other
# caller's runs for one, that the model it draws for those years is the
# published one, and that nothing a browser sends reaches another drug.
# TDMEngineR's own tests are test-tdm-engine-app.R, which this must not move.
# Design: docs/amiodarone-r.md.

day <- 24 * 60
noEvents <- function() data.frame(Time = numeric(0), Event = character(0))

# The long-term example as the page keeps it, with the drug named
amiodaroneCase <- function(example = amiodaroneAppChronicExample()) {
  list(patient = example$patient,
       DT = cbind(Drug = "amiodarone", example$doses, stringsAsFactors = FALSE),
       obs = cbind(Drug = "amiodarone", example$levels, stringsAsFactors = FALSE))
}

# Pollak, Bouillon and Shafer 2000, Table II, per day: two compartments with a
# constant daily rate into the first.  An independent solution of that
# system, by the eigenvalues of its matrix, for a dose table of daily rates:
# the amounts are carried exactly across each interval between the times
# asked for and the times a dose changes.
pollakConcentration <- function(doseDays, doseRates, atDays,
                                v1 = 882, v2 = 12700, cl1 = 229, cl2 = 588) {
  M <- matrix(c(-(cl1 + cl2) / v1, cl2 / v1, cl2 / v2, -cl2 / v2), 2, 2)
  e <- eigen(M)
  V <- e$vectors; Vi <- solve(V)
  expM <- function(h) V %*% diag(exp(e$values * h)) %*% Vi
  Mi <- solve(M)
  times <- sort(unique(c(0, doseDays, atDays)))
  a <- c(0, 0)
  out <- numeric(0)
  for (i in seq_along(times)) {
    if (i > 1) {
      h <- times[i] - times[i - 1]
      rate <- doseRates[max(which(doseDays <= times[i - 1] + 1e-12))]
      E <- expM(h)
      a <- as.vector(E %*% a + Mi %*% (E - diag(2)) %*% c(rate, 0))
    }
    if (any(abs(atDays - times[i]) < 1e-9)) out <- c(out, a[1] / v1)
  }
  out
}

# testServer() reads the locals of the server function it is given, so the
# edition is made that function's own default rather than passed by a wrapper,
# whose locals would be the wrapper's
amiodaroneServer <- tdmEngineServer
formals(amiodaroneServer)$edition <- quote(amiodaroneEdition())

# ---- Which app, and which edition ----------------------------------------

test_that("the deployment's variable selects AmiodaroneR", {
  expect_message(expect_identical(selectedApp("amiodarone"), "run_amiodarone_app"),
                 "running run_amiodarone_app")
  expect_message(expect_identical(selectedApp("  Amiodarone "), "run_amiodarone_app"))
  # "AmiodaroneR" is the app's name and the site's, not the variable's value:
  # a typo the operator is told about, as "GasEngineR" is
  expect_message(expect_identical(selectedApp("AmiodaroneR"), "run_app"), "amiodarone")
  called <- NULL
  local_mocked_bindings(
    run_app = function(...) { called <<- "run_app"; invisible(TRUE) },
    run_tdm_app = function(...) { called <<- "run_tdm_app"; invisible(TRUE) },
    run_amiodarone_app = function(...) { called <<- "run_amiodarone_app"; invisible(TRUE) })
  withr::with_envvar(c(STANPUMPR_APP = "amiodarone"), expect_message(run_selected_app()))
  expect_identical(called, "run_amiodarone_app")
})

test_that("the app's own entry point file runs AmiodaroneR", {
  path <- system.file("amiodarone", "app.R", package = "stanpumpR")
  skip_if_not(nzchar(path), "inst/amiodarone/app.R is not installed")
  code <- grep("^\\s*#", readLines(path, warn = FALSE), invert = TRUE, value = TRUE)
  expect_identical(trimws(code[nzchar(trimws(code))]), "stanpumpR::run_amiodarone_app()")
})

test_that("the edition is amiodarone's, and every number in it is one the page can hold", {
  ed <- amiodaroneEdition()
  expect_identical(ed$name, "AmiodaroneR")
  expect_identical(ed$drug, "amiodarone")
  # The drug is one TDMEngineR offers too, so the two pages agree about it
  expect_true(ed$drug %in% tdmEngineDrugChoices())
  expect_identical(ed$units, c("days", "weeks"))
  expect_identical(ed$unit, "days")
  # The lengths: stanpumpR's own up to a year, then to five years, ascending
  for (u in ed$units) {
    own <- tdmEngineLengths(ed, u)
    expect_false(is.unsorted(own, strictly = TRUE))
    expect_true(all(MAX_TIMES[[u]]$times %in% own))
    # Every unit ends at the same time, the longest a case runs: in whole
    # weeks alone the weekly lengths ended five days short of the daily ones
    # (Devin's review of PR 1483)
    expect_equal(max(own), ed$longest)
    expect_true(max(own) > BAYES_MAX_TIME)
  }
  expect_equal(ed$longest, 5 * 365 * day)
  expect_equal(tail(tdmEngineLengths(ed, "days"), 5) / day, c(547, 730, 1095, 1460, 1825))
  expect_equal(tail(tdmEngineLengths(ed, "weeks"), 6) / day, c(546, 728, 1092, 1456, 1820, 1825))
  expect_true(ed$longest <= BAYES_LONGEST_LIMIT)
  # The sliders can show their starting values
  expect_true(all(unlist(ed$variability) >= 0 & unlist(ed$variability) <= 100))
  expect_identical(ed$variability, list(clearance = 33, volume = 100, residual = 29))
  # The schedule's defaults: a time between levels the form offers, and half
  # of the scored 200 mg tablet
  expect_true(ed$scheduleLevels %in% TDM_SCHEDULE_LEVEL_TIMES)
  expect_equal(ed$scheduleStep, 100)
  expect_true(is.function(ed$summary))
  # The plot shades the whole range and runs half a year ahead
  expect_identical(ed$band, "Range")
  expect_equal(ed$ahead, 182 * day)
})

test_that("the plot runs half a year past the last entry, within the page's five years", {
  ed <- amiodaroneEdition()
  lengths <- tdmEngineLengths(ed, "days")
  at <- function(lastDose, lastLevel = NULL) {
    DT <- data.frame(Drug = "amiodarone", Time = lastDose * day, Dose = 200, Units = "mg/day PO")
    obs <- if (is.null(lastLevel)) NULL
           else data.frame(Drug = "amiodarone", Time = lastLevel * day, Concentration = 1)
    tdmEngineMaximum(DT, obs, "days", lengths, ed$ahead) / day
  }
  expect_equal(at(0), 182)            # one row at day 0: half a year
  expect_equal(at(56, 28), 365)       # the loading example: 56 + 182 = 238
  expect_equal(at(42, 730), 1095)     # the long-term example: 730 + 182 = 912
  expect_equal(at(42, 1000), 1460)    # 1000 x 1.1 = 1100 and 1000 + 182 = 1182
  expect_equal(at(0, 1800), 1825)     # nothing longer: the page's five years
  # TDMEngineR's own rule is a tenth over, and no more
  DT <- data.frame(Drug = "amiodarone", Time = 56 * day, Dose = 200, Units = "mg/day PO")
  expect_equal(tdmEngineMaximum(DT, NULL, "days") / day, 91)
  expect_equal(tdmEngineMaximum(DT, NULL, "days", lengths) / day, 91)
})

test_that("the starting variabilities are the re-estimate's, as log-domain SDs", {
  # docs/bayesian-tdm-review/amiodarone.md: the paper's 76 patients, every
  # typical value fixed at Table II, a log-transformed residual.  The slider
  # holds a CV, which bayesianSD() turns back into the log-domain SD.
  v <- amiodaroneEdition()$variability
  # The values the page has opened with since it was written, 33%, 100% and
  # 29%.  They were a constant in R/amiodaroneApp.R until 2026-12-31 and are
  # now amiodarone's rows of the variability registry, which every drug's
  # page reads (tdmEnginePriors())
  expect_identical(v, list(clearance = 33, volume = 100, residual = 29))
  expect_identical(v, tdmEnginePriors("amiodarone")$variability)
  expect_equal(round(bayesianSD(v$clearance), 2), 0.32)
  expect_equal(round(bayesianSD(v$residual), 2), 0.28)
  # One slider for V2/F (0.86) and CL2/F (0.82): the slider's top, 100%, is
  # a log-domain SD of 0.83, between the two
  expect_equal(round(bayesianSD(v$volume), 2), 0.83)

  # The registry's rows are the re-estimate's own log-domain SDs, marked as a
  # re-estimate, which no source prints
  rows <- pkVariabilityTable()
  rows <- rows[rows$drug == "amiodarone", ]
  expect_identical(rows$parameter, c("cl1", "v2", "cl2", "residual_proportional"))
  expect_identical(rows$value, c(0.32, 0.86, 0.82, 0.28))
  expect_true(all(rows$scale == "omega_sd"))
  expect_true(all(rows$verification == PK_VARIABILITY_REESTIMATED))
  # the volume slider starts from V2/F's, the data supporting none on V1: 105%,
  # which the slider shows as 100
  prior <- pkVariabilityPrior("amiodarone")
  expect_identical(prior$volume$parameter, "v2")
  expect_equal(prior$volume$cv, 100 * sqrt(exp(0.86^2) - 1))
  expect_equal(round(prior$volume$cv), 105)
  expect_true(tdmEnginePriors("amiodarone")$own$volume$capped)
  expect_equal(round(prior$clearance$cv), 33)
  expect_equal(round(prior$residual$cv), 29)
  # and the page's own sentence still says what they are
  expect_match(amiodaroneEdition()$variabilityNote,
               "33% between patients on clearance, about 100% on the volumes, and 29% within a patient",
               fixed = TRUE)
})

test_that("every example is a case of amiodarone the page can hold", {
  ed <- amiodaroneEdition()
  ids <- vapply(ed$examples, function(e) e$id, character(1))
  expect_identical(ids, c("long-term-high-level", "amiodarone-level-taper",
                          "amiodarone-pollak-regimen"))
  offered <- tdmEngineDoseUnits("amiodarone")$units
  for (e in ed$examples) {
    expect_true(nzchar(e$label), info = e$id)
    expect_true(all(e$doses$Units %in% offered), info = e$id)
    expect_true(all(e$doses$Time >= 0 & e$doses$Time <= ed$longest), info = e$id)
    if (!is.null(e$levels) && nrow(e$levels)) {
      expect_true(all(e$levels$Time > min(e$doses$Time[e$doses$Dose > 0])), info = e$id)
      expect_true(all(e$levels$Time <= ed$longest), info = e$id)
      expect_true(all(e$levels$Concentration > 0), info = e$id)
    }
    rows <- tdmEngineExampleRows(e)
    expect_identical(names(rows$doses), c("Time", "Dose", "Units"))
    expect_equal(as.numeric(rows$doses$Dose), e$doses$Dose)
  }
  # The first is long-term therapy, past a year, which is what the page is for
  expect_true(max(ed$examples[[1]]$levels$Time) > BAYES_MAX_TIME)
  # A teaching scenario of another drug is not an example of this one's
  expect_null(tdmEngineScenarioExample("warfarin-bayesian-inr", "amiodarone"))
  expect_null(tdmEngineScenarioExample("not-a-scenario", "amiodarone"))
})

# ---- The page -------------------------------------------------------------

test_that("the page is AmiodaroneR's and has no control that chooses a drug", {
  rendered <- htmltools::renderTags(tdmEngineUI(amiodaroneEdition()))
  page <- paste(rendered$head, rendered$html)
  expect_match(page, "<title>AmiodaroneR</title>", fixed = TRUE)
  expect_match(page, "<h3>AmiodaroneR</h3>", fixed = TRUE)
  expect_false(grepl("tdmDrug", page, fixed = TRUE))
  expect_false(grepl("TDMEngineR", page, fixed = TRUE))
  # Days and weeks only, opening in days
  expect_match(page, '<option value="days" selected>Days</option>', fixed = TRUE)
  expect_match(page, '<option value="weeks">Weeks</option>', fixed = TRUE)
  expect_false(grepl('value="hours"', page, fixed = TRUE))
  expect_false(grepl('value="minutes"', page, fixed = TRUE))
  # The sliders start at amiodarone's own values
  expect_match(page, 'id="tdmPkCV"[^>]*data-from="33"')
  expect_match(page, 'id="tdmVolCV"[^>]*data-from="100"')
  expect_match(page, 'id="tdmResCV"[^>]*data-from="29"')
  # The examples, the summary under the estimate, and the source
  expect_match(page, 'id="tdmExample"', fixed = TRUE)
  expect_match(page, 'id="tdmExampleLoad"', fixed = TRUE)
  expect_match(page, 'id="tdmSummary"', fixed = TRUE)
  expect_match(page, "Pollak, Bouillon and Shafer", fixed = TRUE)
  expect_match(page, "?help=drugs/amiodarone", fixed = TRUE)
  # The link out opens without handing this page to the one it opens
  expect_match(page, 'rel="noopener noreferrer"', fixed = TRUE)
  # The project's intended-use statement, as every page says it
  expect_match(page, "has not been reviewed or cleared by", fixed = TRUE)
  expect_match(page, "pulmonary, hepatic, thyroid and visual toxicity", fixed = TRUE)
})

test_that("TDMEngineR's page is the default edition's, and is as it was", {
  ed <- tdmEngineEdition()
  expect_identical(ed$name, "TDMEngineR")
  expect_null(ed$drug)
  expect_identical(ed$units, names(TIME_UNITS))
  expect_identical(ed$unit, "hours")
  expect_null(ed$lengths)
  expect_equal(ed$longest, BAYES_MAX_TIME)
  expect_identical(ed$variability,
                   list(clearance = BAYES_PK_VARIABILITY_DEFAULT,
                        volume = BAYES_VOLUME_VARIABILITY_DEFAULT,
                        residual = BAYES_RESIDUAL_VARIABILITY_DEFAULT))
  expect_null(ed$examples); expect_null(ed$summary); expect_null(ed$about)
  # the range, as its introduction says (5% about the typical value until
  # 2026-12-30, test-tdm-engine-app.R)
  expect_identical(ed$band, "Range"); expect_equal(ed$ahead, 0)
  rendered <- htmltools::renderTags(tdmEngineUI())
  page <- paste(rendered$head, rendered$html)
  expect_match(page, "<title>TDMEngineR</title>", fixed = TRUE)
  expect_match(page, 'id="tdmDrug"', fixed = TRUE)
  expect_match(page, '<option value="hours" selected>Hours</option>', fixed = TRUE)
  expect_match(page, sprintf('id="tdmPkCV"[^>]*data-from="%d"', BAYES_PK_VARIABILITY_DEFAULT))
  expect_false(grepl("tdmExample", page, fixed = TRUE))
  expect_false(grepl("tdmSummary", page, fixed = TRUE))
  expect_false(grepl("AmiodaroneR", page, fixed = TRUE))
  # Its plot lengths and its axis are stanpumpR's own, and in weeks the year
  # after them, the 52 weeks ending a day short of it (test-tdm-engine-app.R)
  for (u in names(TIME_UNITS)) {
    expect_identical(tdmEngineLengths(ed, u),
                     if (u == "weeks") c(MAX_TIMES[[u]]$times, BAYES_MAX_TIME) else MAX_TIMES[[u]]$times)
    for (m in MAX_TIMES[[u]]$times)
      expect_identical(tdmEngineAxisStep(m, u), axisTimeStep(0, m, u))
  }
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 300, Units = "mg/day PO")
  obs <- data.frame(Drug = "amiodarone", Time = 700 * day, Concentration = 1.1)
  expect_equal(tdmEngineMaximum(DT, obs, "days"), max(MAX_TIMES[["days"]]$times))
})

test_that("an edition is refused where its fields contradict each other", {
  expect_error(tdmEngineEdition(unit = "fortnights"))
  expect_error(tdmEngineEdition(units = c("days", "weeks"), unit = "hours"))
  expect_error(tdmEngineEdition(name = ""))
  expect_error(tdmEngineEdition(units = c("days", "weeks"), unit = "days",
                                lengths = list(days = 365 * day)))
  expect_error(tdmEngineEdition(summary = "not a function"))
  expect_error(tdmEngineEdition(band = "Everything"))
  expect_error(tdmEngineEdition(ahead = -1))
  # Lengths of its own end at the longest time in every unit: a unit that ends
  # sooner shows less of a case than another, and sets aside a level the other
  # fits (Devin's review of PR 1483)
  five <- 5 * 365 * day
  expect_error(tdmEngineEdition(units = c("days", "weeks"), unit = "days", longest = five,
                                lengths = list(days = c(365, 1825) * day, weeks = c(364, 1820) * day)))
  expect_error(tdmEngineEdition(units = c("days", "weeks"), unit = "days", longest = five,
                                lengths = list(days = c(365, 1830) * day, weeks = c(364, 1825) * day)))
  expect_error(tdmEngineEdition(units = c("days", "weeks"), unit = "days", longest = five,
                                lengths = list(days = numeric(0), weeks = 1825 * day)))
  ok <- tdmEngineEdition(units = c("days", "weeks"), unit = "days", longest = five,
                         lengths = list(days = c(365, 1825) * day, weeks = c(364, 1825) * day))
  expect_equal(max(tdmEngineLengths(ok, "weeks")), five)
})

# ---- Five years -----------------------------------------------------------

test_that("a caller's own longest time is held to the limit, and anything else is the year", {
  expect_equal(bayesianLongest(), BAYES_MAX_TIME)
  expect_equal(bayesianLongest(5 * 365 * day), 5 * 365 * day)
  expect_equal(bayesianLongest(1e12), BAYES_LONGEST_LIMIT)
  expect_equal(bayesianLongest(Inf), BAYES_MAX_TIME)
  for (bad in list(NULL, NA, NA_real_, -1, 0, "ten years", c(1, 2), numeric(0)))
    expect_equal(bayesianLongest(bad), BAYES_MAX_TIME)
  expect_equal(BAYES_LONGEST_LIMIT, 10 * MINS_PER_YEAR)
  # The end of the plot is still the first limit
  expect_equal(bayesianLatestTime(100 * day, 5 * 365 * day), 100 * day)
  expect_equal(bayesianLatestTime(NULL, 5 * 365 * day), 5 * 365 * day)
  expect_equal(bayesianLatestTime(NULL), BAYES_MAX_TIME)
  expect_match(bayesianLateText(NULL, 5 * 365 * day), "after 5 years, the longest plot,", fixed = TRUE)
  expect_match(bayesianLateText(NULL), "after 1 year, the longest plot,", fixed = TRUE)
})

test_that("the model over five years is Pollak's, against an independent solution", {
  # With the fat-free-mass switch off the library's amiodarone is Table II
  # exactly, whatever the patient
  patient <- list(weight = 81, height = 173, age = 61, sex = "male", adjustToFFM = FALSE)
  DT <- data.frame(Drug = "amiodarone", Time = c(0, 14, 42, 400, 900, 1300) * day,
                   Dose = c(800, 600, 400, 0, 300, 200), Units = "mg/day PO",
                   stringsAsFactors = FALSE)
  at <- c(1, 7, 14, 30, 42, 180, 365, 399, 430, 700, 900, 901, 1100, 1300, 1500, 1825)
  fit <- tdmEngineFit("amiodarone", patient, DT, maximum = 1825 * day, longest = 1825 * day)
  sim <- withOutputTimes(at * day, processdoseTable(
    DT, noEvents(), drawnDrugEntries(fit$drugs, "amiodarone"), 1825 * day, FALSE))
  wide <- sim$amiodarone$wide
  got <- wide$Plasma[match(at * day, wide$Time)]
  expected <- pollakConcentration(DT$Time / day, DT$Dose, at)
  expect_equal(got, expected, tolerance = 1e-6)
  # The two are not trivially alike: the levels rise to 1.74 mg/L, fall to
  # 0.03 during a hold of 500 days, and rise again on two later doses
  expect_true(max(expected) > 1.7 && min(expected[at > 400 & at < 900]) < 0.05)
  expect_true(expected[at == 1100] > 1.2)
})

test_that("a level after a year is fitted here, and set aside by every other caller", {
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  m <- tdmEngineMaximum(case$DT, case$obs, "days", tdmEngineLengths(ed, "days"))
  expect_equal(m, 1095 * day)
  here <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                       pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                       maximum = m, longest = ed$longest)
  expect_length(here$problems, 0)
  expect_equal(here$drugs$amiodarone$bayesian$n, 3L)
  # TDMEngineR, stanpumpR and the HTTP API keep the year: the level at two
  # years is not used, and they say so
  there <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                        pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                        maximum = m)
  expect_equal(there$drugs$amiodarone$bayesian$n, 2L)
  expect_match(there$problems, "1 measurement after 1 year, the longest plot, is not used")
  # A level past this page's own five years is set aside here too
  late <- rbind(case$obs, data.frame(Drug = "amiodarone", Time = 1900 * day, Concentration = 3))
  past <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = late,
                       maximum = NULL, longest = ed$longest)
  expect_equal(past$drugs$amiodarone$bayesian$n, 3L)
  expect_match(past$problems, "after 5 years, the longest plot, is not used")
})

test_that("a level in the page's last days is fitted in weeks as it is in days", {
  # Devin's review of PR 1483: the weekly plot ended at 260 weeks, day 1,820,
  # and the daily one at day 1,825, so a level at day 1,824 was fitted while
  # the page was in days and set aside once it was in weeks
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  obs <- data.frame(Drug = "amiodarone", Time = c(90, 1821, 1825) * day,
                    Concentration = c(2.4, 3.1, 3.1), stringsAsFactors = FALSE)
  m <- vapply(ed$units, function(u)
    tdmEngineMaximum(case$DT, obs, u, tdmEngineLengths(ed, u), ed$ahead), numeric(1))
  expect_equal(unname(m), rep(ed$longest, length(ed$units)))
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = obs,
                      pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                      maximum = m[["weeks"]], longest = ed$longest)
  expect_length(fit$problems, 0)
  expect_equal(fit$drugs$amiodarone$bayesian$n, 3L)
  # Where the plot ends at day 1,820, as the weekly one did, the two later
  # levels are set aside: the fit is given the end of the plot, so the end has
  # to be the same in both units
  short <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = obs,
                        pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                        maximum = 1820 * day, longest = ed$longest)
  expect_match(short$problems, "2 measurements after the end of the plot")
})

test_that("a time re-expressed in another unit is read back as it was kept", {
  # A grid drawn again sends its rows back.  With seven digits, day 1,825 in
  # weeks came back as day 1,825.0001, past the end of the longest plot, and
  # day 100 as day 99.99997 (Devin's review of PR 1483)
  blank <- data.frame(Time = "", Dose = "", Units = "mg/day PO", stringsAsFactors = FALSE)
  kept <- c(0, 1, 14, 100, 365, 547, 1000.5, 1821, 1823, 1824, 1825) * day
  doses <- data.frame(Time = kept, Dose = "200", Units = "mg/day PO", stringsAsFactors = FALSE)
  levels <- data.frame(Time = kept, Concentration = 2, stringsAsFactors = FALSE)
  for (u in names(TIME_UNITS)) {
    shown <- tdmEngineGridData(doses, u, blank)$Time[seq_along(kept)]
    expect_true(all(tdmEngineGridMinutes(shown, u) == kept), info = u)
    shownLevels <- tdmEngineLevelsGridData(levels, u, 1)$Time[seq_along(kept)]
    expect_identical(shownLevels, shown, info = u)
    expect_true(all(tdmEngineGridMinutes(shownLevels, u) <= max(kept)), info = u)
  }
  # The boundary itself, as the weekly grid writes it, and a blank cell
  expect_identical(tdmEngineLevelsGridData(levels[11, ], "weeks", 1)$Time[1], "260.7142857")
  expect_equal(tdmEngineGridMinutes("260.7142857", "weeks"), 1825 * day, tolerance = 0)
  expect_true(is.na(tdmEngineGridMinutes("", "weeks")))
  # What is typed is read as before: whole and decimal days, hours
  expect_equal(tdmEngineGridMinutes(c("0", "14", "0.5"), "days"), c(0, 14, 0.5) * day)
  expect_equal(tdmEngineGridMinutes("36", "hours"), 36 * 60)
})

test_that("the engine's own limit is still the year, for a caller that names none", {
  # The longer limit is asked for, never the default: stanpumpR's panel, the
  # HTTP API and any script call these without `longest`
  case <- amiodaroneCase()
  buildPK <- function(doseTable, individual = NULL)
    do.call(recalculatePK, c(list(NULL, getDrugDefaultsGlobal(), doseTable), case$patient,
                             list(individual = individual)))
  plain <- bayesianUpdateDrugs(
    buildPK(case$DT), case$DT, NULL, case$obs,
    rebuild = function(d, individual) buildPK(case$DT[case$DT$Drug == d, , drop = FALSE], individual)[[d]])
  expect_equal(plain$drugs$amiodarone$bayesian$n, 2L)
  expect_match(plain$problems, "1 measurement after 1 year, the longest plot, is not used")
  expect_identical(formals(bayesianUpdateDrugs)$longest, quote(BAYES_MAX_TIME))
  expect_identical(formals(tdmSchedule)$longest, quote(BAYES_MAX_TIME))
  expect_identical(formals(tdmScheduleDefaults)$longest, quote(BAYES_MAX_TIME))
  expect_identical(formals(tdmEngineFit)$longest, quote(BAYES_MAX_TIME))
  expect_identical(formals(tdmEngineScheduleDefaults)$longest, quote(BAYES_MAX_TIME))
  # The schedule's default hold-to time stops at the year whatever the plot
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs[1:2, ],
                      maximum = 1095 * day)
  expect_equal(tdmEngineScheduleDefaults(fit, "amiodarone", case$DT, case$obs[1, ], 1095 * day)$holdTo,
               BAYES_MAX_TIME)
})

test_that("the fit over two years is the engine's own, and is pinned", {
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  m <- 1095 * day
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                      pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                      maximum = m, longest = ed$longest)
  # By hand: the same two calls stanpumpR makes, with the longer limit
  buildPK <- function(doseTable, individual = NULL)
    do.call(recalculatePK, c(list(NULL, getDrugDefaultsGlobal(), doseTable), case$patient,
                             list(individual = individual)))
  ref <- bayesianUpdateDrugs(
    buildPK(case$DT), case$DT, NULL, case$obs,
    pkVariability = 33, volumeVariability = 100, residualVariability = 29,
    rebuild = function(d, individual) buildPK(case$DT[case$DT$Drug == d, , drop = FALSE], individual)[[d]],
    antiseizureInteractions = TRUE, maximum = m, longest = ed$longest)
  expect_equal(fit$drugs$amiodarone$bayesian, ref$drugs$amiodarone$bayesian)
  b <- fit$drugs$amiodarone$bayesian
  expect_equal_rounded(0.769557, b$clearance, 1e-4)
  expect_equal_rounded(0.915708, b$volume, 1e-4)
  expect_match(tdmEngineEstimateText(fit, "amiodarone"), "from 3 levels")
})

test_that("within a year this page, TDMEngineR and stanpumpR give one answer", {
  # The loading scenario is inside a year, so the longer limit changes
  # nothing: at the same sliders the estimate is the one test-tdm-engine-app.R
  # pins for TDMEngineR and the scenario's page prints for stanpumpR
  s <- helpScenarioById("amiodarone-level-taper")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM")]
  ed <- amiodaroneEdition()
  here <- tdmEngineFit("amiodarone", patient, s$doses, observations = s$measurements,
                       maximum = s$options$maximum, longest = ed$longest)
  there <- tdmEngineFit("amiodarone", patient, s$doses, observations = s$measurements,
                        maximum = s$options$maximum)
  expect_identical(here$drugs$amiodarone$bayesian, there$drugs$amiodarone$bayesian)
  expect_equal_rounded(0.808337, here$drugs$amiodarone$bayesian$clearance, 1e-4)
  expect_equal_rounded(0.782108, here$drugs$amiodarone$bayesian$volume, 1e-4)
  # And the example the page loads is that scenario
  example <- tdmEngineScenarioExample("amiodarone-level-taper", "amiodarone")
  expect_equal(example$doses$Time, s$doses$Time)
  expect_equal(example$doses$Dose, s$doses$Dose)
  expect_equal(example$levels$Concentration, s$measurements$Concentration)
  expect_identical(example$patient$sex, s$patient$sex)
})

test_that("the long-term example's levels are the patient its text describes", {
  # A patient like her who clears amiodarone at 0.70 of the model's rate,
  # read off the model at the three days and rounded to one decimal
  case <- amiodaroneCase()
  build <- function(individual = NULL)
    do.call(recalculatePK, c(list(NULL, getDrugDefaultsGlobal(), case$DT), case$patient,
                             list(individual = individual)))
  her <- build(list(amiodarone = list(clearance = 0.70, volume = 1)))
  sim <- withOutputTimes(case$obs$Time, processdoseTable(
    case$DT, noEvents(), drawnDrugEntries(her, "amiodarone"), 1095 * day, FALSE))
  wide <- sim$amiodarone$wide
  expect_equal(round(wide$Plasma[match(case$obs$Time, wide$Time)], 1), case$obs$Concentration)
  # The model's typical patient of her size settles inside the range on the
  # same dose, and she above it, as the example says
  typical <- amiodaroneAppSteadyState(list(drugs = build(), priors = build()), "amiodarone", case$DT)
  expect_equal(round(typical$steady, 2), 2.14)
  hers <- amiodaroneAppSteadyState(list(drugs = her, priors = build()), "amiodarone", case$DT)
  expect_equal(round(hers$steady, 1), 3.1)
})

# ---- The numbers under the estimate --------------------------------------

test_that("what a dose settles at is the model's own steady state", {
  patient <- list(weight = 65, height = 160, age = 72, sex = "female", adjustToFFM = TRUE)
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 300, Units = "mg/day PO",
                   stringsAsFactors = FALSE)
  fit <- tdmEngineFit("amiodarone", patient, DT, maximum = 1825 * day, longest = 1825 * day)
  s <- amiodaroneAppSteadyState(fit, "amiodarone", DT)
  # Five years of one dose, simulated, is where the level settles
  sim <- withOutputTimes(1825 * day, processdoseTable(
    DT, noEvents(), drawnDrugEntries(fit$drugs, "amiodarone"), 1825 * day, FALSE))
  wide <- sim$amiodarone$wide
  expect_equal(s$steady, wide$Plasma[match(1825 * day, wide$Time)], tolerance = 1e-6)
  expect_equal(s$dose, 300)
  expect_false(s$individualized)
  expect_equal(s$clearance, s$population)
  # The doses that settle at the target and the range's two ends
  expect_equal(c(s$target, s$lower, s$upper), c(1.5, 1, 2.5))
  expect_equal(s$targetDose / s$clearance, 1.5)
  expect_equal(s$lowerDose / s$clearance, 1)
  expect_equal(s$upperDose / s$clearance, 2.5)
  # With the switch off the clearance is Table II's 229 L/day and the
  # half-life the paper's 55 days
  published <- tdmEngineFit("amiodarone", utils::modifyList(patient, list(adjustToFFM = FALSE)), DT)
  p <- amiodaroneAppSteadyState(published, "amiodarone", DT)
  expect_equal(p$clearance, 229, tolerance = 1e-9)
  expect_equal(round(p$halfLife, 1), 55.4)
  expect_equal(round(p$targetDose), 344)   # the paper's 343 mg/day, 1.5 x 229 = 343.5
})

test_that("the dose running is the last row entered, and a stop settles at nothing", {
  case <- amiodaroneCase()
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, maximum = 1095 * day)
  expect_equal(amiodaroneAppSteadyState(fit, "amiodarone", case$DT)$dose, 400)
  # Rows in any order: the last in time
  shuffled <- case$DT[c(3, 1, 2), ]
  expect_equal(amiodaroneAppSteadyState(fit, "amiodarone", shuffled)$dose, 400)
  stopped <- rbind(case$DT, data.frame(Drug = "amiodarone", Time = 800 * day, Dose = 0,
                                       Units = "mg/day PO"))
  s <- amiodaroneAppSteadyState(fit, "amiodarone", stopped)
  expect_equal(s$dose, 0); expect_equal(s$steady, 0)
  # No doses: the clearance and the doses for the range, and no settled level
  none <- amiodaroneAppSteadyState(fit, "amiodarone", NULL)
  expect_true(is.na(none$dose)); expect_true(is.na(none$steady))
  expect_true(is.finite(none$targetDose))
  # Nothing to say of a fit with no amiodarone in it
  expect_null(amiodaroneAppSteadyState(list(drugs = list(), priors = list()), "amiodarone", case$DT))
  expect_null(amiodaroneAppSummary(list(drugs = list(), priors = list()), "amiodarone", case$DT))
})

test_that("rows entered for one time add, in the summary as in the curve", {
  # Devin's review of PR 1483: the summary read the last ROW, while the
  # simulation adds the rows entered for one time.  With 400 and 300 mg/day
  # both entered for day 42 the curve settled at 3.06 mg/L, above the range,
  # and the summary said 1.31 mg/L, inside it
  patient <- list(weight = 81, height = 173, age = 61, sex = "male", adjustToFFM = FALSE)
  for (tied in list(c(400, 300), c(300, 400), c(400, 0))) {
    DT <- data.frame(Drug = "amiodarone", Time = c(0, 14, 42, 42) * day, Dose = c(800, 600, tied),
                     Units = "mg/day PO", stringsAsFactors = FALSE)
    fit <- tdmEngineFit("amiodarone", patient, DT, maximum = 1825 * day, longest = 1825 * day)
    sim <- withOutputTimes(1825 * day, processdoseTable(
      DT, noEvents(), drawnDrugEntries(fit$drugs, "amiodarone"), 1825 * day, FALSE))
    wide <- sim$amiodarone$wide
    settled <- wide$Plasma[match(1825 * day, wide$Time)]
    s <- amiodaroneAppSteadyState(fit, "amiodarone", DT)
    expect_equal(s$dose, sum(tied))
    expect_equal(s$rows, 2L)
    # The summary's level is the simulated one, five years on
    expect_equal(s$steady, settled, tolerance = 1e-4)
    expect_equal(settled, sum(tied) / 229, tolerance = 1e-4)
  }
  DT <- data.frame(Drug = "amiodarone", Time = c(0, 14, 42, 42) * day, Dose = c(800, 600, 400, 300),
                   Units = "mg/day PO", stringsAsFactors = FALSE)
  fit <- tdmEngineFit("amiodarone", patient, DT, maximum = 1825 * day, longest = 1825 * day)
  text <- as.character(amiodaroneAppSummary(fit, "amiodarone", DT))
  # It says the rows were added, a second row for one day being more often a
  # slip than a second tablet
  expect_match(text, paste("On 700 mg/day, the sum of the 2 doses entered for the last time",
                           "(doses entered for one time add), the level settles at 3.06 mg/L, above the range"),
               fixed = TRUE)
  expect_false(grepl("inside the range", text, fixed = TRUE))
  # Rows that tie at an earlier time are no part of the dose running now
  earlier <- data.frame(Drug = "amiodarone", Time = c(0, 14, 14, 42) * day, Dose = c(800, 600, 100, 400),
                        Units = "mg/day PO", stringsAsFactors = FALSE)
  e <- amiodaroneAppSteadyState(fit, "amiodarone", earlier)
  expect_equal(e$dose, 400); expect_equal(e$rows, 1L)
  expect_match(as.character(amiodaroneAppSummary(fit, "amiodarone", earlier)),
               "On 400 mg/day, the last dose entered, the level settles at", fixed = TRUE)
  # The page says so where the doses are entered
  expect_match(amiodaroneEdition()$doseNote, "two rows for the same time are added together", fixed = TRUE)
})

test_that("the summary says the three numbers, and where the level settles against the range", {
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                      pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                      maximum = 1095 * day, longest = ed$longest)
  text <- as.character(amiodaroneAppSummary(fit, "amiodarone", case$DT))
  expect_match(text, "This patient's clearance is estimated at 144 L/day", fixed = TRUE)
  expect_match(text, "for a patient of this size, is 187 L/day", fixed = TRUE)
  expect_match(text, "On 400 mg/day, the last dose entered, the level settles at 2.78 mg/L, above the range",
               fixed = TRUE)
  expect_match(text, "A settled level of 1.5 mg/L takes about 215 mg/day", fixed = TRUE)
  expect_match(text, "The range of 1 to 2.5 mg/L takes 145 to 360 mg/day", fixed = TRUE)
  expect_match(text, "terminal half-life is 59 days", fixed = TRUE)
  # With no level the clearance is said to be the model's, never the patient's
  prior <- tdmEngineFit("amiodarone", case$patient, case$DT, maximum = 1095 * day)
  plain <- as.character(amiodaroneAppSummary(prior, "amiodarone", case$DT))
  expect_match(plain, "With no level to fit, the clearance is the model's", fixed = TRUE)
  expect_false(grepl("This patient's clearance is estimated", plain, fixed = TRUE))
  expect_match(plain, "settles at 2.14 mg/L, inside the range", fixed = TRUE)
  low <- data.frame(Drug = "amiodarone", Time = 0, Dose = 100, Units = "mg/day PO",
                    stringsAsFactors = FALSE)
  expect_match(as.character(amiodaroneAppSummary(prior, "amiodarone", low)),
               "below the range", fixed = TRUE)
})

# ---- The schedule ---------------------------------------------------------

test_that("a schedule can be held past a year here, and nowhere else", {
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  m <- 1095 * day
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                      pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                      maximum = m, longest = ed$longest)
  seed <- tdmEngineScheduleDefaults(fit, "amiodarone", case$DT, case$obs, m,
                                    longest = ed$longest, given = list(levels = ed$scheduleLevels))
  expect_equal(seed$start, 730 * day)           # the last level
  expect_equal(seed$levels, 28 * day)
  expect_equal(seed$reachBy, (730 + 3 * 28) * day)
  expect_equal(seed$holdTo, m)                  # the end of the plot, two years past the app's own limit
  expect_equal(c(seed$target$value, seed$target$lower, seed$target$upper), c(1.5, 1, 2.5))
  suggest <- function(...) tdmSchedule(
    "amiodarone", fit$drugs, case$DT, noEvents(), start = seed$start, units = seed$units,
    change = seed$levels, maintenance = seed$maintenance, target = seed$target,
    reachBy = seed$reachBy, holdTo = seed$holdTo, step = ed$scheduleStep,
    notBefore = max(case$obs$Time), antiseizureInteractions = TRUE, ...)
  r <- suggest(longest = ed$longest)
  # The drug is held, then given at half the dose, on a tablet's half
  expect_equal(r$rows$Time / day, c(730, 786))
  expect_equal(r$rows$Dose, c(0, 200))
  expect_true(all(r$rows$Dose %% ed$scheduleStep == 0))
  expect_equal(r$inBand, 1)
  expect_true(r$highest < 2.5)
  # Judged at its steady state, five half-lives on, which is past a year too
  expect_true(r$steadyTime > seed$holdTo && r$steadyTime <= ed$longest)
  expect_true(r$steady > 1 && r$steady < 2.5)
  # Every other caller is refused past the year, in the engine's own words
  expect_error(suggest(), "The target can be held to 1 year at most", class = "tdmScheduleRefused")
  # And this page is refused past its own five years
  expect_error(tdmSchedule(
    "amiodarone", fit$drugs, case$DT, noEvents(), start = seed$start, units = seed$units,
    change = seed$levels, maintenance = seed$maintenance, target = seed$target,
    reachBy = seed$reachBy, holdTo = ed$longest + day, step = ed$scheduleStep,
    notBefore = max(case$obs$Time), antiseizureInteractions = TRUE, longest = ed$longest),
    "The target can be held to 5 years at most", class = "tdmScheduleRefused")
})

test_that("the schedule's form opens with the edition's own entries, and TDMEngineR's with the defaults", {
  case <- amiodaroneCase()
  ed <- amiodaroneEdition()
  m <- 1095 * day
  fit <- tdmEngineFit("amiodarone", case$patient, case$DT, observations = case$obs,
                      pkVariability = 33, volumeVariability = 100, residualVariability = 29,
                      maximum = m, longest = ed$longest)
  seed <- tdmEngineScheduleSeed(ed, fit, "amiodarone", case$DT, case$obs, m)
  expect_equal(seed$step, 100)                 # half of the scored 200 mg tablet
  expect_equal(seed$levels, 28 * day)          # a level every four weeks
  expect_equal(seed$reachBy, (730 + 3 * 28) * day)
  expect_equal(seed$holdTo, m)                 # past the year
  # The schedule's own defaults for this case: a step from the dose running,
  # a level a week
  own <- tdmEngineScheduleDefaults(fit, "amiodarone", case$DT, case$obs, m, longest = ed$longest)
  expect_equal(own$step, 25)
  expect_equal(own$levels, 7 * day)
  # TDMEngineR's edition names neither, so its entries ARE the defaults
  s <- helpScenarioById("amiodarone-level-taper")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM")]
  f <- tdmEngineFit("amiodarone", patient, s$doses, observations = s$measurements,
                    maximum = s$options$maximum)
  expect_identical(
    tdmEngineScheduleSeed(tdmEngineEdition(), f, "amiodarone", s$doses, s$measurements, s$options$maximum),
    tdmEngineScheduleDefaults(f, "amiodarone", s$doses, s$measurements, s$options$maximum))
})

test_that("the server opens the schedule's form with the edition's entries", {
  # What the server hands the form when Suggest a schedule is opened
  handed <- NULL
  local_mocked_bindings(tdmEngineScheduleForm = function(seed, entry, levels, format, reference,
                                                         concUnits, longest) {
    handed <<- list(seed = seed, longest = longest, levels = levels)
    shiny::tagList()
  })
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("14", "600", "mg/day PO"),
                                  list("42", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("90", "2.4"), list("365", "3.0"), list("730", "3.1"))))
    session$setInputs(tdmSchOpen = 1)
    expect_equal(handed$seed$step, 100)
    expect_equal(handed$seed$levels, 28 * 1440)
    expect_equal(handed$seed$start, 730 * 1440)
    expect_equal(handed$seed$holdTo, 1095 * 1440)
    # The form is told the page's own longest plot, five years, not the app's year
    expect_equal(handed$longest, 1825 * 1440)
    expect_equal(handed$levels, c(90, 365, 730) * 1440)
  })
})

test_that("within a year the schedule's defaults are as they were", {
  s <- helpScenarioById("amiodarone-level-taper")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM")]
  fit <- tdmEngineFit("amiodarone", patient, s$doses, observations = s$measurements,
                      maximum = s$options$maximum)
  plain <- tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements, s$options$maximum)
  longer <- tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements, s$options$maximum,
                                      longest = amiodaroneAppLongest())
  expect_identical(plain, longer)
  expect_equal(plain$holdTo, 182 * day)
})

test_that("the time axis past a year has few ticks, and up to a year is stanpumpR's", {
  ed <- amiodaroneEdition()
  for (u in ed$units) for (m in tdmEngineLengths(ed, u)) {
    step <- tdmEngineAxisStep(m, u)
    ticks <- axisTimeBreaks(0, m, step)
    expect_true(length(ticks) >= 5 && length(ticks) <= TDM_LONG_AXIS_MAX_TICKS + 1,
                info = paste(u, m / day))
    if (m <= max(MAX_TIMES[[u]]$times)) expect_identical(step, axisTimeStep(0, m, u))
    else expect_true(step %in% TDM_LONG_AXIS_STEPS[[u]], info = paste(u, m / day))
  }
})

# ---- The server -----------------------------------------------------------

test_that("the server fits a case entered in its grids, over two years", {
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("14", "600", "mg/day PO"),
                                  list("42", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("90", "2.4"), list("365", "3.0"), list("730", "3.1"))))
    expect_identical(drug(), "amiodarone")
    expect_equal(doseTable()$Time, c(0, 14, 42) * 1440)
    expect_equal(observations()$Time, c(90, 365, 730) * 1440)
    expect_equal(maximum(), 1095 * 1440)
    f <- fit()
    expect_false(inherits(f, "tdmError"))
    expect_equal(f$drugs$amiodarone$bayesian$n, 3L)
    expect_equal_rounded(0.769557, f$drugs$amiodarone$bayesian$clearance, 1e-4)
    expect_match(as.character(output$tdmEstimate$html), "from 3 levels")
    expect_match(as.character(output$tdmSummary$html), "settles at 2.78 mg/L, above the range")
    expect_match(as.character(output$tdmLevelsGrid$html), "Level (mcg/mL)", fixed = TRUE)
    # The plot draws, on an axis of three years
    expect_false(is.null(output$tdmPlot))
  })
})

test_that("the plot is asked for the whole range on an axis of years, and TDMEngineR's on its own of a year", {
  # What each page hands simulationPlot(): recorded, and an empty plot returned
  asked <- NULL
  local_mocked_bindings(simulationPlot = function(..., xBreaks, xMaximum, typical, observations) {
    asked <<- list(xBreaks = xBreaks, xMaximum = xMaximum, typical = typical,
                   observations = observations)
    list(plotObject = ggplot2::ggplot(), plotHeight = 400)
  })
  inputs <- list(
    tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
    tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
    tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("14", "600", "mg/day PO"),
                                list("42", "400", "mg/day PO"))),
    tdmLevels = list(rows = list(list("90", "2.4"), list("365", "3.0"), list("730", "3.1"))))
  shiny::testServer(amiodaroneServer, {
    do.call(session$setInputs, inputs)
    output$tdmPlot
    expect_identical(asked$typical, "Range")
    expect_equal(asked$xMaximum, 1095 * 1440)
    expect_equal(asked$xBreaks / 1440, seq(0, 1080, by = 90))
    expect_equal(asked$observations$Time, c(90, 365, 730) * 1440)
  })
  shiny::testServer(tdmEngineServer, {
    do.call(session$setInputs, c(list(tdmDrug = "amiodarone"), inputs))
    output$tdmPlot
    # TDMEngineR: the range too, and its own longest plot, a year
    expect_identical(asked$typical, "Range")
    expect_equal(asked$xMaximum, 365 * 1440)
    expect_equal(asked$xBreaks / 1440, seq(0, 360, by = 30))
  })
})

test_that("nothing a browser sends makes this page run another drug or another unit", {
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmDrug = "warfarin",                      # a forged input: the page has no such control
      tdmWeight = 70, tdmHeight = 170, tdmAge = 65, tdmSex = "male",
      tdmAdjustToFFM = TRUE, tdmUnit = "hours",  # not a unit this page offers
      tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "400", "mg/day PO"))),
      tdmLevels = list(rows = list()))
    expect_identical(drug(), "amiodarone")
    expect_identical(unit(), "days")
    expect_identical(unique(doseTable()$Drug), "amiodarone")
    session$setInputs(tdmDrug = list("warfarin", "amiodarone"))
    expect_identical(drug(), "amiodarone")
    session$setInputs(tdmUnit = "weeks")
    expect_identical(unit(), "weeks")
  })
})

test_that("an example is loaded into the grids, and an id the page does not offer is ignored", {
  shiny::testServer(amiodaroneServer, {
    # The page's fields already hold the long-term example's patient, as they
    # do once the browser has answered, so its rows are placed at the click
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "200", "mg/day PO"))),
      tdmLevels = list(rows = list()))
    expect_equal(doseTable()$Dose, 200)
    # An id the page does not offer, and a vector where one id belongs
    session$setInputs(tdmExample = "warfarin-bayesian-inr", tdmExampleLoad = 1)
    expect_equal(doseTable()$Dose, 200)
    session$setInputs(tdmExample = list("long-term-high-level", "x"), tdmExampleLoad = 2)
    expect_equal(doseTable()$Dose, 200)
    # The long-term example: its doses and levels, in minutes, replace the case
    session$setInputs(tdmExample = "long-term-high-level", tdmExampleLoad = 3)
    expect_equal(doseTable()$Time, c(0, 14, 42) * 1440)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    expect_equal(observations()$Concentration, c(2.4, 3.0, 3.1))
    expect_equal(observations()$Time, c(90, 365, 730) * 1440)
    expect_match(as.character(output$tdmExampleNote$html), "72-year-old woman")
    # The grids are drawn again with the example's rows, in days
    grid <- gsub("&quot;", '"', as.character(output$tdmDosesGrid$html), fixed = TRUE)
    expect_match(grid, '["42","400","mg/day PO"]', fixed = TRUE)
    levels <- gsub("&quot;", '"', as.character(output$tdmLevelsGrid$html), fixed = TRUE)
    expect_match(levels, '["730","3.1"]', fixed = TRUE)
    # and it is fitted for her, not for the patient before her
    expect_equal_rounded(0.769557, fit()$drugs$amiodarone$bayesian$clearance, 1e-4)
  })
})

test_that("an example waits for the patient's fields, and is never fitted to the patient before", {
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 70, tdmHeight = 170, tdmAge = 65, tdmSex = "male",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "200", "mg/day PO"))),
      tdmLevels = list(rows = list()))
    # The fields still hold the patient before: nothing is placed, so nothing
    # is fitted to the wrong patient
    session$setInputs(tdmExample = "long-term-high-level", tdmExampleLoad = 1)
    expect_equal(doseTable()$Dose, 200)
    expect_null(observations())
    # Part of the patient arrives, then the rest: placed only when all has
    session$setInputs(tdmSex = "female")
    expect_equal(doseTable()$Dose, 200)
    session$setInputs(tdmWeight = 65, tdmHeight = 160, tdmAge = 72)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    expect_equal(observations()$Time, c(90, 365, 730) * 1440)
    expect_match(as.character(output$tdmExampleNote$html), "72-year-old woman")

    # A field that never arrives.  The example was placed after the wait all
    # the same, which fitted its rows to the patient before, the very thing
    # the wait is for (CodeRabbit's review of PR 1483).  It is given up
    # instead: the case on the page stays, and the page says so
    session$setInputs(tdmExample = "amiodarone-pollak-regimen", tdmExampleLoad = 2)
    expect_equal(nrow(doseTable()), 3L)
    session$elapse(TDM_EXAMPLE_WAIT_MS - 200)
    expect_equal(nrow(doseTable()), 3L)
    expect_match(as.character(output$tdmExampleNote$html), "72-year-old woman")
    session$elapse(400)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    expect_equal(observations()$Time, c(90, 365, 730) * 1440)
    expect_equal(fit()$drugs$amiodarone$bayesian$n, 3L)
    expect_match(as.character(output$tdmExampleNote$html), "The example was not loaded", fixed = TRUE)
    expect_identical(TDM_EXAMPLE_NOT_LOADED, paste(
      "The example was not loaded: the patient's fields did not take its values.",
      "The doses and levels on the page are as they were. Choose Load this example again."))
    # Given up is given up: its patient arriving later places nothing, so an
    # example cannot replace a case typed since
    regimen <- exampleById("amiodarone-pollak-regimen")$patient
    session$setInputs(tdmWeight = regimen$weight, tdmHeight = regimen$height, tdmAge = regimen$age,
                      tdmSex = if (identical(regimen$sex, "female")) "female" else "male",
                      tdmAdjustToFFM = !isFALSE(regimen$adjustToFFM))
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    # Asked for again, with the fields now holding its patient, it is placed,
    # and the page stops saying that it was not
    session$setInputs(tdmExampleLoad = 3)
    expect_equal(nrow(doseTable()), 7L)
    # an example with no level clears the levels
    expect_null(observations())
    expect_false(grepl("was not loaded", as.character(output$tdmExampleNote$html), fixed = TRUE))
  })
})

test_that("an example loaded long after another still waits for its own patient", {
  # Seen in a browser, 2026-12-30: the second example loaded on a page was
  # treated at once as having waited too long, whenever the first had been
  # loaded more than the wait before it.  The wait was a debounced reactive,
  # which is recomputed when it is next READ, not when its time runs out, so
  # read during the second load it gave the second example's own stamp.  The
  # second example was then placed (or, once that was changed, given up)
  # before the browser had answered, each time
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "200", "mg/day PO"))),
      tdmLevels = list(rows = list()))
    # The first example: its patient is on the page, so it is placed at once
    session$setInputs(tdmExample = "long-term-high-level", tdmExampleLoad = 1)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    # Time passes, as it does while a clinician reads the plot
    session$elapse(3 * TDM_EXAMPLE_WAIT_MS)
    # The second: the fields still hold the first one's patient
    session$setInputs(tdmExample = "amiodarone-pollak-regimen", tdmExampleLoad = 2)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    expect_false(grepl("was not loaded", as.character(output$tdmExampleNote$html), fixed = TRUE))
    session$elapse(TDM_EXAMPLE_WAIT_MS / 2)
    expect_equal(doseTable()$Dose, c(800, 600, 400))
    expect_false(grepl("was not loaded", as.character(output$tdmExampleNote$html), fixed = TRUE))
    # The browser answers: placed, for its own patient
    regimen <- exampleById("amiodarone-pollak-regimen")$patient
    session$setInputs(tdmWeight = regimen$weight, tdmHeight = regimen$height, tdmAge = regimen$age,
                      tdmSex = if (identical(regimen$sex, "female")) "female" else "male")
    expect_equal(nrow(doseTable()), 7L)
    # A third, long after, that the browser never answers: given up only once
    # its own wait has run
    session$elapse(3 * TDM_EXAMPLE_WAIT_MS)
    session$setInputs(tdmExample = "long-term-high-level", tdmExampleLoad = 3)
    session$elapse(TDM_EXAMPLE_WAIT_MS - 300)
    expect_false(grepl("was not loaded", as.character(output$tdmExampleNote$html), fixed = TRUE))
    session$elapse(600)
    expect_match(as.character(output$tdmExampleNote$html), "The example was not loaded", fixed = TRUE)
    expect_equal(nrow(doseTable()), 7L)
  })
})

test_that("an example is shown in the unit the page is in", {
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 70, tdmHeight = 170, tdmAge = 60, tdmSex = "male",
      tdmAdjustToFFM = TRUE, tdmUnit = "weeks", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "200", "mg/day PO"))),
      tdmLevels = list(rows = list()))
    session$setInputs(tdmExample = "amiodarone-level-taper", tdmExampleLoad = 1)
    # The kept rows are minutes whatever the unit, so nothing is converted
    expect_equal(doseTable()$Time, c(0, 14, 28, 56) * 1440)
    expect_equal(observations()$Time, 28 * 1440)
    expect_identical(unit(), "weeks")
    # The grid carries its rows as JSON: day 56 is week 8, at 400 mg/day
    grid <- gsub("&quot;", '"', as.character(output$tdmDosesGrid$html), fixed = TRUE)
    expect_match(grid, "Time (weeks)", fixed = TRUE)
    expect_match(grid, '["8","400","mg/day PO"]', fixed = TRUE)
    expect_false(grepl('["56","400"', grid, fixed = TRUE))
  })
})

test_that("the server suggests a schedule past a year, on the page's own defaults", {
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("14", "600", "mg/day PO"),
                                  list("42", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("90", "2.4"), list("365", "3.0"), list("730", "3.1"))))
    ed <- amiodaroneEdition()
    seed <- tdmEngineScheduleDefaults(fit(), "amiodarone", doseTable(), observations(), maximum(),
                                      longest = ed$longest, given = list(levels = ed$scheduleLevels))
    asDay <- function(m) as.character(m / 1440)
    session$setInputs(
      tdmSchStart = asDay(seed$start), tdmSchUnits = seed$units,
      tdmSchLevels = as.character(seed$levels), tdmSchMaintenance = asDay(seed$maintenance),
      tdmSchMetric = seed$target$metric, tdmSchAfter = "", tdmSchAucFrom = "",
      tdmSchTarget = "1.5", tdmSchLower = "1", tdmSchUpper = "2.5",
      tdmSchReachBy = asDay(seed$reachBy), tdmSchHoldTo = asDay(seed$holdTo),
      tdmSchCourse = FALSE, tdmSchStep = as.character(ed$scheduleStep), tdmSchMax = "",
      tdmSchChange = as.character(TDM_SCHEDULE_CHANGE_COST))
    session$setInputs(tdmSchSuggest = 1)
    s <- scheduleSuggestion()
    expect_false(is.null(s))
    expect_equal(s$result$rows$Dose, c(0, 200))
    expect_equal(s$result$rows$Time / 1440, c(730, 786))
    # Held past the page's own five years: refused, and said, with no result
    session$setInputs(tdmSchHoldTo = "1900", tdmSchSuggest = 2)
    expect_null(scheduleSuggestion())
  })
})

test_that("the page in weeks keeps a level entered for its last day", {
  # The switch as a browser makes it: the grids are drawn again in weeks and
  # send their rows back.  Before, the weekly plot ended five days early and
  # the last day came back a tenth of a minute late, so the level was set
  # aside (Devin's review of PR 1483)
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "days", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("14", "600", "mg/day PO"),
                                  list("100", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("90", "2.4"), list("1821", "3.1"), list("1825", "3.1"))))
    expect_equal(maximum(), 1825 * 1440)
    expect_equal(fit()$drugs$amiodarone$bayesian$n, 3L)
    estimate <- fit()$drugs$amiodarone$bayesian$clearance
    session$setInputs(tdmUnit = "weeks")
    levelsGrid <- gsub("&quot;", '"', as.character(output$tdmLevelsGrid$html), fixed = TRUE)
    expect_match(levelsGrid, "Time (weeks)", fixed = TRUE)
    expect_match(levelsGrid, '["260.7142857","3.1"]', fixed = TRUE)
    dosesGrid <- gsub("&quot;", '"', as.character(output$tdmDosesGrid$html), fixed = TRUE)
    # day 100 is no whole number of weeks either
    expect_match(dosesGrid, '["14.28571429","400","mg/day PO"]', fixed = TRUE)
    # What the two grids now hold, sent back as the browser sends it
    session$setInputs(
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("2", "600", "mg/day PO"),
                                  list("14.28571429", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("12.85714286", "2.4"), list("260.1428571", "3.1"),
                                   list("260.7142857", "3.1"))))
    expect_equal(doseTable()$Time, c(0, 14, 100) * 1440, tolerance = 0)
    expect_equal(observations()$Time, c(90, 1821, 1825) * 1440, tolerance = 0)
    expect_equal(maximum(), 1825 * 1440)
    f <- fit()
    expect_length(f$problems, 0)
    expect_equal(f$drugs$amiodarone$bayesian$n, 3L)
    expect_equal(f$drugs$amiodarone$bayesian$clearance, estimate)
    expect_match(as.character(output$tdmEstimate$html), "from 3 levels")
  })
})

test_that("in weeks the schedule's own defaults are accepted to the page's last day", {
  # Devin's review of PR 1483: with the last level at week 245 the form opened
  # with a hold-to time of day 1,825, the page's longest, and refused it,
  # because in weeks the plot ended at day 1,820
  ed <- amiodaroneEdition()
  shiny::testServer(amiodaroneServer, {
    session$setInputs(
      tdmWeight = 65, tdmHeight = 160, tdmAge = 72, tdmSex = "female",
      tdmAdjustToFFM = TRUE, tdmUnit = "weeks", tdmPkCV = 33, tdmVolCV = 100, tdmResCV = 29,
      tdmDoses = list(rows = list(list("0", "800", "mg/day PO"), list("2", "600", "mg/day PO"),
                                  list("6", "400", "mg/day PO"))),
      tdmLevels = list(rows = list(list("13", "2.4"), list("52", "3.0"), list("245", "3.1"))))
    expect_equal(maximum(), ed$longest)
    seed <- tdmEngineScheduleSeed(ed, fit(), "amiodarone", doseTable(), observations(), maximum())
    expect_equal(seed$start, 245 * 7 * 1440)
    expect_equal(seed$holdTo, ed$longest)
    # The entries as the form shows them, in weeks, unedited
    asWeeks <- function(m) minutesToEntryTime(m, scheduleFormat(), NULL)
    expect_identical(asWeeks(seed$holdTo), "260.7142857")
    session$setInputs(
      tdmSchStart = asWeeks(seed$start), tdmSchUnits = seed$units,
      tdmSchLevels = as.character(seed$levels), tdmSchMaintenance = asWeeks(seed$maintenance),
      tdmSchMetric = seed$target$metric, tdmSchAfter = "", tdmSchAucFrom = "",
      tdmSchTarget = "1.5", tdmSchLower = "1", tdmSchUpper = "2.5",
      tdmSchReachBy = asWeeks(seed$reachBy), tdmSchHoldTo = asWeeks(seed$holdTo),
      tdmSchCourse = FALSE, tdmSchStep = as.character(seed$step), tdmSchMax = "",
      tdmSchChange = as.character(TDM_SCHEDULE_CHANGE_COST))
    entries <- readScheduleEntries()
    expect_true(is.list(entries))
    expect_equal(entries$holdTo, ed$longest, tolerance = 0)
    session$setInputs(tdmSchSuggest = 1)
    expect_false(is.null(scheduleSuggestion()))
  })
})
