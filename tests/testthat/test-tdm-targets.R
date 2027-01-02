# The recorded dosing targets (inst/extdata/tdmTargets.csv, R/tdmTargets.R):
# the table itself, the default target Suggest a schedule opens with, and
# what TDMEngineR does with a drug it offers through a recorded target and
# not a therapeutic range.  Vancomycin is the first such drug (Steven L.
# Shafer, 2027-01-01, "Offer it in TDMEngineR").

test_that("the table holds targets that can be read, each with its source", {
  all <- tdmTargets(verified = FALSE)
  expect_gt(nrow(all), 0)
  expect_true(all(c("drug", "metric", "value", "lower", "upper", "after_hours",
                    "concentration_units", "use", "source", "source_doi", "verification",
                    "notes") %in% names(all)))
  expect_equal(anyDuplicated(all$drug), 0L)
  defaults <- getDrugDefaultsGlobal()
  for (i in seq_len(nrow(all))) {
    row <- all[i, ]
    # a library drug, in units the library plots a concentration in
    expect_true(row$drug %in% defaults$Drug, info = row$drug)
    expect_true(row$concentration_units %in% c("mcg", "ng", "pg"), info = row$drug)
    # a reading the schedule has, and never a course's area
    expect_true(row$metric %in% TDM_TARGET_METRICS, info = row$drug)
    expect_true(is.finite(row$value) && row$value > 0, info = row$drug)
    expect_true(is.na(row$lower) || (row$lower > 0 && row$lower <= row$value), info = row$drug)
    expect_true(is.na(row$upper) || row$upper >= row$value, info = row$drug)
    expect_equal(identical(row$metric, "after"), is.finite(row$after_hours), info = row$drug)
    # where it was read, and what it is for
    for (column in c("use", "source", "verification", "notes"))
      expect_true(is.character(row[[column]]) && !is.na(row[[column]]) && nzchar(row[[column]]),
                  info = paste(row$drug, column))
  }
  # the readings are the schedule's own, less the course's area
  expect_setequal(TDM_TARGET_METRICS, setdiff(unname(TDM_SCHEDULE_METRICS), "auc"))
  expect_false("auc" %in% TDM_TARGET_METRICS)

  # vancomycin's: the 2020 consensus band, read as the area over 24 hours
  v <- tdmTarget("vancomycin")
  expect_identical(v$metric, "auc24")
  expect_equal(c(v$value, v$lower, v$upper), c(500, 400, 600))
  expect_identical(v$concentration_units, "mcg")
  expect_match(v$source, "Rybak", fixed = TRUE)
  expect_identical(v$source_doi, "10.1093/ajhp/zxaa036")
  expect_true(v$verification %in% TDM_TARGET_READ)
  expect_true("vancomycin" %in% tdmTargetDrugs())

  # a drug with no row, and what is no drug's name, have none
  expect_null(tdmTarget("propofol"))
  for (not in list(NULL, NA_character_, c("vancomycin", "propofol"), 7, ""))
    expect_null(tdmTarget(not))
})

test_that("a target that was not read in its source, or cannot be used, is not used", {
  row <- tdmTargets(verified = FALSE)
  row <- row[row$drug == "vancomycin", ]
  with <- function(...) {
    changed <- row
    given <- list(...)
    for (name in names(given)) changed[[name]] <- given[[name]]
    changed
  }
  used <- function(table) {
    local_mocked_bindings(tdmTargets = function(verified = TRUE)
      if (verified) table[table$verification %in% TDM_TARGET_READ, , drop = FALSE] else table)
    list(target = tdmTarget("vancomycin"), drugs = tdmTargetDrugs(),
         offered = "vancomycin" %in% tdmEngineDrugChoices(),
         default = tdmScheduleTargetDefault("vancomycin", getDrugDefaultsGlobal()))
  }
  ok <- used(row)
  expect_false(is.null(ok$target))
  expect_true(ok$offered)
  expect_equal(ok$default$value, 500)
  # recorded and not read: not used, and the drug is not offered for it
  pending <- used(with(verification = "pending_verification"))
  expect_null(pending$target)
  expect_length(pending$drugs, 0)
  expect_false(pending$offered)
  expect_true(is.na(pending$default$value))
  expect_null(pending$default$source)
  # a row that is no usable target
  for (bad in list(with(metric = "auc"), with(metric = "peak"), with(value = NA_real_),
                   with(value = 0), with(value = -5), with(lower = 700), with(upper = 450),
                   with(lower = 0), with(metric = "after"))) {
    out <- used(bad)
    expect_null(out$target)
    expect_false(out$offered)
    expect_true(is.na(out$default$value))
  }
  # a band left out is no band, and the target stands
  open <- used(with(lower = NA_real_, upper = NA_real_))
  expect_equal(open$default$value, 500)
  expect_true(is.na(open$default$lower) && is.na(open$default$upper))
  # a level a time after each dose carries its time
  after <- used(with(metric = "after", after_hours = 2, value = 30, lower = 20, upper = 40))
  expect_identical(after$default$metric, "after")
  expect_equal(after$default$after, 2 * MINS_PER_HOUR)
})

test_that("Suggest a schedule opens with the recorded target, in the units the session shows", {
  defaults <- getDrugDefaultsGlobal()
  target <- tdmScheduleTargetDefault("vancomycin", defaults)
  expect_identical(target$metric, "auc24")
  expect_true(is.na(target$after))
  expect_equal(c(target$value, target$lower, target$upper), c(500, 400, 600))
  expect_identical(target$basis, "recorded")
  expect_match(target$source, "Rybak MJ et al. 2020", fixed = TRUE)
  expect_match(target$source, "minimum inhibitory concentration of 1 mg/L", fixed = TRUE)

  # The Drug Library can show vancomycin in ng/mL: an area scales as its
  # concentration, and read unconverted the target would be a thousandfold low
  inNg <- defaults
  inNg$Concentration.Units[inNg$Drug == "vancomycin"] <- "ng"
  converted <- tdmScheduleTargetDefault("vancomycin", inNg)
  expect_equal(c(converted$value, converted$lower, converted$upper), c(5e5, 4e5, 6e5))

  # A drug with a range drawn keeps its range, whatever the table holds
  tacrolimus <- tdmScheduleTargetDefault("tacrolimus", defaults)
  expect_identical(tacrolimus$basis, "range")
  expect_identical(tacrolimus$metric, "trough")
  expect_equal(c(tacrolimus$value, tacrolimus$lower, tacrolimus$upper), c(7.5, 4, 11))
  local({
    both <- tdmTargets(verified = FALSE)
    both <- both[both$drug == "vancomycin", ]
    both$drug <- "tacrolimus"
    local_mocked_bindings(tdmTargets = function(verified = TRUE) both)
    kept <- tdmScheduleTargetDefault("tacrolimus", defaults)
    expect_identical(kept$basis, "range")
    expect_equal(kept$value, 7.5)
  })

  # A drug with neither has no target: the clinician types it
  none <- tdmScheduleTargetDefault("propofol", defaults)
  expect_true(is.na(none$value))
  expect_null(none$source)
  expect_null(none$basis)
  expect_null(tdmScheduleTargetDefault("notADrug", defaults)$source)

  # What a dialog says under the numbers
  expect_match(tdmScheduleTargetNote(target), "^A recorded target, not a therapeutic range: ")
  expect_match(tdmScheduleTargetNote(target), "Table 2, recommendation 1\\.$")
  expect_match(tdmScheduleTargetNote(tacrolimus), "^From the therapeutic range: ")
  expect_null(tdmScheduleTargetNote(none))
  expect_null(tdmScheduleTargetNote(NULL))

  # The dialog's defaults carry it: the entries vancomycin's teaching page
  # says the dialog opens with
  s <- helpScenarioById("vancomycin-auc-guided")
  p <- s$patient
  DT <- data.frame(Drug = s$doses$Drug, Time = s$doses$Time, Dose = s$doses$Dose,
                   Units = s$doses$Units, stringsAsFactors = FALSE)
  entry <- recalculatePK(NULL, defaults, DT, age = p$age, weight = p$weight, height = p$height,
                         sex = p$sex)$vancomycin
  d <- tdmScheduleDefaults("vancomycin", entry, DT, s$measurements$Time, defaults,
                           s$options$maximum)
  expect_identical(d$target$metric, "auc24")
  expect_equal(c(d$target$value, d$target$lower, d$target$upper), c(500, 400, 600))
  expect_equal(d$start, 2.5 * MINS_PER_DAY)
  expect_identical(d$units, "mg bid")
  expect_equal(d$step, 250)
})

test_that("TDMEngineR offers a drug with a recorded target, and shades no range for it", {
  choices <- tdmEngineDrugChoices()
  expect_true("vancomycin" %in% choices)
  expect_true(tdmEngineTargetOnly("vancomycin"))
  # every drug offered has a range drawn or a target recorded, and only
  # vancomycin is offered for its target alone
  expect_true(all(choices %in% union(tdmEngineRangeDrugs(), tdmTargetDrugs())))
  expect_identical(Filter(tdmEngineTargetOnly, choices), "vancomycin")
  for (not in list("tacrolimus", "propofol", "notADrug", NULL, NA_character_, c("a", "b")))
    expect_false(tdmEngineTargetOnly(not))

  # the band: the edition's for a drug with a range, none for vancomycin,
  # whose library band is free drug at the MBC of the common pathogens
  own <- tdmEngineEdition()
  expect_identical(own$band, "Range")
  expect_identical(tdmEngineBand(own, "tacrolimus"), "Range")
  expect_identical(tdmEngineBand(own, "vancomycin"), "none")
  expect_identical(tdmEngineBand(amiodaroneEdition(), "amiodarone"), amiodaroneEdition()$band)
  row <- getDrugDefaultsGlobal()
  row <- row[row$Drug == "vancomycin", ]
  expect_true(is.finite(as.numeric(row$Upper)) && as.numeric(row$Upper) > 0)
  expect_false(identical(therapeuticRange("vancomycin")$band_status, "drawn"))

  # what the page says under the estimate, in the units it shows
  note <- tdmEngineTargetNote("vancomycin")
  expect_match(note, "^vancomycin is dosed to its area under the curve over 24 hours, 400 to 600 ")
  expect_match(note, "mcg/ml \u00D7 h (", fixed = TRUE)
  expect_match(note, "Rybak MJ et al. 2020", fixed = TRUE)
  expect_match(note, "which Suggest a schedule starts from. No therapeutic range is shaded",
               fixed = TRUE)
  abroad <- tdmEngineTargetNote(
    "vancomycin", unitText = tdmEngineConcentrationUnit("vancomycin", getDrugDefaultsGlobal(), TRUE))
  expect_match(abroad, "400 to 600 mg/L \u00D7 h (", fixed = TRUE)
  expect_null(tdmEngineTargetNote("tacrolimus"))
  expect_null(tdmEngineTargetNote("propofol"))

  # its page: the drug fixed, no range promised, its teaching case as the
  # example, in the unit that case needs
  link <- tdmEngineLink("?drug=vancomycin", "https://stanpumpr.io/")
  expect_identical(link$drug, "vancomycin")
  expect_null(link$notice)
  edition <- link$edition
  expect_identical(edition$name, "TDMEngineR: vancomycin")
  intro <- paste(edition$intro, collapse = "")
  expect_match(intro, "The plot shows the model's prediction, this patient's and the levels.",
               fixed = TRUE)
  expect_false(grepl("therapeutic range", intro, fixed = TRUE))
  expect_false(grepl("therapeutic range", as.character(edition$about), fixed = TRUE))
  expect_match(as.character(edition$about), "The model and its source are stanpumpR's", fixed = TRUE)
  expect_identical(vapply(edition$examples, function(x) x$id, character(1)),
                   "vancomycin-auc-guided")
  expect_identical(edition$unit, "days")
  # the page that offers every drug promises a range only where there is one
  expect_match(paste(tdmEngineEdition()$intro, collapse = ""),
               "the levels and, where the drug has one, the therapeutic range.", fixed = TRUE)
  # a drug with a range still says so
  expect_match(paste(tdmEngineDrugEdition("tacrolimus")$intro, collapse = ""),
               "the levels and the therapeutic range.", fixed = TRUE)
  expect_match(as.character(tdmEngineDrugEdition("tacrolimus")$about),
               "its therapeutic range are stanpumpR's", fixed = TRUE)
})

test_that("the page draws vancomycin without a band and its schedule form opens at the target", {
  # the plot, as the page draws it: with the edition's own band vancomycin's
  # panel would shade the MBC band, and with the band the page uses, nothing
  defaults <- getDrugDefaultsGlobal()
  none <- data.frame(Time = numeric(0), Event = character(0))
  patient <- list(age = 62, weight = 80, height = 178, sex = "male", adjustToFFM = TRUE)
  DT <- data.frame(Drug = "vancomycin", Time = 0, Dose = 1000, Units = "mg bid",
                   stringsAsFactors = FALSE)
  fit <- suppressMessages(tdmEngineFit("vancomycin", patient, DT))
  sims <- suppressMessages(processdoseTable(DT, none, fit$drugs, 2 * MINS_PER_DAY, FALSE))
  rectangles <- function(band) {
    plot <- simulationPlot(drugs = sims, events = none, drugDefaults = defaults,
                           eventDefaults = getEventDefaults(), xBreaks = c(0, 1440, 2880),
                           xLabels = c(0, 1, 2), xAxisLabel = "Time (Days)",
                           xMaximum = 2 * MINS_PER_DAY, typical = band)$plotObject
    sum(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomRect"), logical(1)))
  }
  expect_gt(rectangles("Range"), 0)
  expect_equal(rectangles(tdmEngineBand(tdmEngineEdition(), "vancomycin")), 0)

  # the schedule form: the area over 24 hours, 500 in 400 to 600, and where
  # that came from
  s <- helpScenarioById("vancomycin-auc-guided")
  levels <- data.frame(Drug = "vancomycin", Time = s$measurements$Time,
                       Concentration = s$measurements$Concentration)
  fitted <- suppressMessages(tdmEngineFit("vancomycin", patient, DT, observations = levels,
                                          maximum = s$options$maximum))
  seed <- tdmEngineScheduleDefaults(fitted, "vancomycin", DT, levels, s$options$maximum)
  expect_identical(seed$target$metric, "auc24")
  expect_equal(c(seed$target$value, seed$target$lower, seed$target$upper), c(500, 400, 600))
  expect_null(tdmEngineScheduleEligibility(fitted, "vancomycin"))
})

test_that("a default target's numbers are kept to the reading they are for", {
  # A target is a number and what it is read as, together (R/tdm-schedule.R).
  # Vancomycin's 500 is an area over 24 hours; left in the fields with the
  # reading changed to a trough, the tool wrote 36,750 mg twice a day for a
  # trough of 500 mcg/mL (Devin's review of PR 1510, reproduced first).
  defaults <- getDrugDefaultsGlobal()
  vancomycin <- tdmScheduleShownTarget(tdmScheduleTargetDefault("vancomycin", defaults))
  expect_identical(vancomycin$metric, "auc24")
  expect_identical(vancomycin$shown, c(value = "500", lower = "400", upper = "600"))
  untouched <- list("500", "400", "600")
  blank <- c(value = "", lower = "", upper = "")

  # the kinds of quantity a target can be
  expect_identical(unname(TDM_SCHEDULE_METRICS),
                   c("curve", "trough", "after", "average", "auc24", "auc"))
  expect_identical(vapply(unname(TDM_SCHEDULE_METRICS), tdmScheduleMetricKind, character(1),
                          USE.NAMES = FALSE),
                   c("concentration", "concentration", "concentration", "concentration",
                     "auc24", "auc"))
  for (odd in list(NULL, NA_character_, 7, c("auc", "auc24"), "", "peak"))
    expect_identical(tdmScheduleMetricKind(odd), "concentration")

  # When the reading changes to another kind, the untouched default is emptied
  for (other in c("curve", "trough", "after", "average", "auc"))
    expect_identical(tdmScheduleTargetOnMetric(other, untouched, vancomycin), blank, info = other)
  expect_null(tdmScheduleTargetOnMetric("auc24", untouched, vancomycin))
  # as the browser may send the same numbers
  expect_identical(tdmScheduleTargetOnMetric("trough", list(" 500 ", "400.0", "6e2"), vancomycin),
                   blank)
  # what the user typed is left alone
  for (typed in list(list("15", "", ""), list("15", "400", "600"), list("500", "", ""),
                     list("500", "400", "650")))
    expect_null(tdmScheduleTargetOnMetric("trough", typed, vancomycin))
  # back at the default's reading with nothing typed, the default again
  expect_identical(tdmScheduleTargetOnMetric("auc24", list("", "", ""), vancomycin),
                   vancomycin$shown)
  expect_null(tdmScheduleTargetOnMetric("trough", list("", "", ""), vancomycin))
  expect_null(tdmScheduleTargetOnMetric("auc24", list("450", "", ""), vancomycin))

  # Suggest refuses any of the default's numbers under a reading of another
  # kind, whatever the page did with the fields
  refusal <- tdmScheduleCarriedTarget("trough", untouched, vancomycin)
  expect_match(refusal, paste("for a target read as area under the curve over 24 hours. Read as",
                              "trough before each dose they are a different quantity"),
               fixed = TRUE)
  for (carried in list(list("500", "", ""), list("15", "400", "600"), list("15", "", "600"),
                       list("15", "400", ""), list(" 500.0 ", "", "")))
    for (other in c("curve", "trough", "after", "average", "auc"))
      expect_false(is.null(tdmScheduleCarriedTarget(other, carried, vancomycin)),
                   info = paste(other, paste(carried, collapse = "/")))
  # its own numbers, or the default's own reading, pass
  expect_null(tdmScheduleCarriedTarget("trough", list("15", "10", "20"), vancomycin))
  expect_null(tdmScheduleCarriedTarget("trough", list("15", "", ""), vancomycin))
  expect_null(tdmScheduleCarriedTarget("auc24", untouched, vancomycin))
  # what a browser can send in a field's place is read, never an error, and
  # read as the dialog reads it: a field that is not one string is blank
  # (tdmScheduleNumber()), so there is no number in it to carry
  for (odd in list(list(NULL, NULL, NULL), list(c("500", "1"), list(), NA), list("", "", ""),
                   list(500, 400, 600))) {
    expect_null(tdmScheduleCarriedTarget("trough", odd, vancomycin))
    expect_true(all(is.na(vapply(odd, tdmScheduleNumber, numeric(1)))))
  }

  # A concentration range: its numbers are the user's to judge between
  # concentration readings, as they were, and are no area
  tacrolimus <- tdmScheduleShownTarget(tdmScheduleTargetDefault("tacrolimus", defaults))
  expect_identical(tacrolimus$shown, c(value = "7.5", lower = "4", upper = "11"))
  range <- list("7.5", "4", "11")
  for (reading in c("curve", "trough", "after", "average")) {
    expect_null(tdmScheduleTargetOnMetric(reading, range, tacrolimus), info = reading)
    expect_null(tdmScheduleCarriedTarget(reading, range, tacrolimus), info = reading)
  }
  for (area in c("auc24", "auc")) {
    expect_identical(tdmScheduleTargetOnMetric(area, range, tacrolimus), blank, info = area)
    expect_match(tdmScheduleCarriedTarget(area, range, tacrolimus),
                 "for a target read as trough before each dose", fixed = TRUE, info = area)
  }

  # A drug with no default has nothing to empty, put back or refuse
  none <- tdmScheduleShownTarget(tdmScheduleTargetDefault("posaconazole", defaults))
  expect_identical(none$shown, blank)
  expect_null(tdmScheduleTargetOnMetric("auc24", list("", "", ""), none))
  expect_null(tdmScheduleTargetOnMetric("trough", list("1", "", ""), none))
  expect_null(tdmScheduleCarriedTarget("auc24", list("1", "", ""), none))
  expect_null(tdmScheduleCarriedTarget("trough", untouched, NULL))

  # The sentence under the numbers is shown only for a reading of their kind
  expect_identical(tdmScheduleKindCondition("tdmSchMetric", "auc24"),
                   "['auc24'].indexOf(input.tdmSchMetric) >= 0")
  expect_identical(tdmScheduleKindCondition("m", "trough"),
                   "['curve','trough','after','average'].indexOf(input.m) >= 0")
})

test_that("TDMEngineR's Suggest refuses vancomycin's area read as a trough", {
  s <- helpScenarioById("vancomycin-auc-guided")
  p <- s$patient
  day <- MINS_PER_DAY
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "vancomycin", tdmWeight = p$weight, tdmHeight = p$height, tdmAge = p$age,
      tdmSex = p$sex, tdmAdjustToFFM = TRUE, tdmUnit = "days",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("0", "1000", "mg bid"))),
      tdmLevels = list(rows = Map(function(t, c) list(as.character(t / day), as.character(c)),
                                  s$measurements$Time, s$measurements$Concentration)))
    seed <- tdmEngineScheduleDefaults(fit(), "vancomycin", doseTable(), observations(),
                                      maximum(), getDrugDefaultsGlobal())
    expect_identical(seed$target$metric, "auc24")
    # the form: the sentence under the numbers is tied to the area's reading
    form <- as.character(tdmEngineScheduleForm(seed, fit()$drugs$vancomycin, numeric(0),
                                               timeFormat("days", "relative"), NULL, "mcg/ml"))
    expect_match(form, "[&#39;auc24&#39;].indexOf(input.tdmSchMetric) &gt;= 0", fixed = TRUE)
    expect_match(form, "A recorded target, not a therapeutic range", fixed = TRUE)
    entries <- function(metric, target, lower, upper)
      session$setInputs(
        tdmSchStart = as.character(seed$start / day), tdmSchUnits = seed$units,
        tdmSchLevels = as.character(seed$levels),
        tdmSchMaintenance = as.character(seed$maintenance / day),
        tdmSchMetric = metric, tdmSchAfter = "", tdmSchAucFrom = "",
        tdmSchTarget = target, tdmSchLower = lower, tdmSchUpper = upper,
        tdmSchReachBy = as.character(seed$start / day),
        tdmSchHoldTo = as.character(seed$holdTo / day),
        tdmSchCourse = FALSE, tdmSchStep = as.character(seed$step), tdmSchMax = "",
        tdmSchChange = as.character(TDM_SCHEDULE_CHANGE_COST))
    clicks <- 0
    suggest <- function() {
      clicks <<- clicks + 1
      session$setInputs(tdmSchSuggest = clicks)
      scheduleSuggestion()
    }
    # as the dialog opens: the area over 24 hours, and a schedule
    entries("auc24", "500", "400", "600")
    opened <- suggest()
    expect_false(is.null(opened))
    expect_equal(opened$result$rows$Dose, 750)
    # the reading changed, the numbers left: no schedule, whole or in part
    for (left in list(c("500", "400", "600"), c("500", "", ""), c("15", "400", "600"))) {
      entries("trough", left[1], left[2], left[3])
      expect_null(suggest(), info = paste(left, collapse = "/"))
    }
    # a trough of its own is a schedule again
    entries("trough", "15", "10", "20")
    own <- suggest()
    expect_false(is.null(own))
    expect_identical(own$entries$target$metric, "trough")
    expect_lt(max(own$result$rows$Dose), 3000)
  })
})
