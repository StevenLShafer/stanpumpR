# TDMEngineR phase 1 (R/tdmEngineApp.R): the eligibility rule, the covariate
# and unit helpers, the fit (which must give the same numbers as stanpumpR's
# own Bayesian update, since it calls the same functions), and the end-to-end
# draw.  Design: docs/tdm-engine-r.md.

test_that("the drug choices are the drawn-range drugs that can be dosed", {
  choices <- tdmEngineDrugChoices()
  # Classic drawn-range TDM drugs are offered
  expect_true(all(c("warfarin", "amiodarone", "tacrolimus", "cyclosporine",
                    "theophylline", "digoxin", "lithiumCarbonate", "voriconazole",
                    "carbamazepine", "valproate", "phenytoin") %in% choices))
  # A drug whose target is an AUC, not a drawn range, is not offered (its row
  # is not_applicable): vancomycin and methotrexate come in by the explicit-
  # target path later (decision 2).
  expect_false("vancomycin" %in% choices)
  expect_false("methotrexate" %in% choices)
  # A model candidate (chosen for the patient, never offered on its own) is
  # out.  (levodopaSimon is NOT a candidate -- the levodopa/levodopaSimon pair
  # is not folded into a model group -- so it is an offered drug and eligible.)
  expect_false(any(modelCandidates() %in% choices))
  # Every choice has a drawn range and is a dosable, non-illicit drug
  tr <- therapeuticRanges()
  drawn <- unique(as.character(tr$drug[tr$band_status %in% c("drawn", "drawn_on_metabolite")]))
  expect_true(all(choices %in% drawn))
  expect_true(all(choices %in% visibleDrugNames(FALSE)))
})

test_that("the concentration unit is the drug's plotted unit", {
  expect_equal(tdmEngineConcentrationUnit("warfarin"), "INR")
  expect_equal(tdmEngineConcentrationUnit("amiodarone"), "mcg")
  expect_equal(tdmEngineConcentrationUnit("heparinCPB"), "ACT")
})

test_that("the dose units are the drug's own, with a usable default", {
  du <- tdmEngineDoseUnits("amiodarone")
  expect_true("mg/day PO" %in% du$units)
  expect_true(du$default %in% du$units)
  expect_equal(du$default, "mg/day PO")
  # An unknown drug gives nothing rather than erroring
  expect_equal(tdmEngineDoseUnits("not-a-drug")$units, character(0))
})

test_that("only the covariates a drug's model reads are shown", {
  # Warfarin reads the vitamin-K-antagonist genotypes
  w <- tdmEngineCovariates("warfarin")
  expect_true(all(c("cyp2c9", "vkorc1") %in% w))
  # Amiodarone's model reads none of the covariate fields
  expect_equal(tdmEngineCovariates("amiodarone"), character(0))
  # Every field named is a real covariate argument of the drug's model
  for (field in w) expect_true(helpDrugDeclares("warfarin", field))
})

test_that("the plot length holds the last dose or level with room over", {
  DT <- data.frame(Drug = "amiodarone", Time = 0, Dose = 300, Units = "mg/day PO")
  obs <- data.frame(Drug = "amiodarone", Time = 28 * 1440, Concentration = 1.1)
  m <- tdmEngineMaximum(DT, obs, "days")
  expect_true(m >= 28 * 1440 * 1.1)
  expect_true(m %in% MAX_TIMES[["days"]]$times)
  # No doses or levels: the unit's shortest standard length
  expect_equal(tdmEngineMaximum(NULL, NULL, "hours"), min(MAX_TIMES[["hours"]]$times))
})

test_that("the fit matches a direct Bayesian update (aligned with stanpumpR)", {
  # The phase-1 promise: for a teaching scenario with levels, TDMEngineR's fit
  # is exactly what stanpumpR's bayesUpdate() computes -- both build the prior
  # with recalculatePK() and update it with bayesianUpdateDrugs(), at normal
  # physiology (TDMEngineR has no physiology sliders, decision 7).
  pkArgs <- names(formals(recalculatePK))
  for (id in c("amiodarone-level-taper", "warfarin-bayesian-inr")) {
    s <- helpScenarioById(id)
    drug <- s$doses$Drug[1]
    patient <- s$patient[intersect(names(s$patient), pkArgs)]
    DT <- s$doses
    maxm <- s$options$maximum

    fit <- tdmEngineFit(drug, patient, DT, ET = NULL, observations = s$measurements,
                        maximum = maxm)

    # Independent reference: the same two calls stanpumpR makes, by hand
    buildPK <- function(doseTable, individual = NULL)
      do.call(recalculatePK, c(list(NULL, getDrugDefaultsGlobal(), doseTable), patient,
                               list(individual = individual)))
    ref <- bayesianUpdateDrugs(
      buildPK(DT), DT, NULL, s$measurements,
      rebuild = function(d, individual) buildPK(DT[DT$Drug == d, , drop = FALSE], individual)[[d]],
      antiseizureInteractions = TRUE, maximum = maxm)

    expect_equal(fit$drugs[[drug]]$bayesian, ref$drugs[[drug]]$bayesian)
  }
})

test_that("the two TDM scenarios' fits are pinned", {
  amio <- tdmEngineFit("amiodarone",
    helpScenarioById("amiodarone-level-taper")$patient[c("age", "weight", "height", "sex", "adjustToFFM")],
    helpScenarioById("amiodarone-level-taper")$doses, ET = NULL,
    observations = helpScenarioById("amiodarone-level-taper")$measurements,
    maximum = helpScenarioById("amiodarone-level-taper")$options$maximum)$drugs[["amiodarone"]]$bayesian
  expect_equal_rounded(0.808337, amio$clearance, 1e-4)
  expect_equal_rounded(0.782108, amio$volume, 1e-4)
  expect_equal(amio$n, 1L)

  s <- helpScenarioById("warfarin-bayesian-inr")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM", "cyp2c9", "vkorc1")]
  warf <- tdmEngineFit("warfarin", patient, s$doses, ET = NULL,
                       observations = s$measurements, maximum = s$options$maximum)$drugs[["warfarin"]]$bayesian
  expect_equal_rounded(1.395818, warf$clearance, 1e-4)
  expect_equal_rounded(1.198177, warf$volume, 1e-4)
  expect_equal(warf$n, 4L)
})

test_that("the estimate text reads the fit", {
  s <- helpScenarioById("warfarin-bayesian-inr")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM", "cyp2c9", "vkorc1")]
  fit <- tdmEngineFit("warfarin", patient, s$doses, ET = NULL,
                      observations = s$measurements, maximum = s$options$maximum)
  txt <- tdmEngineEstimateText(fit, "warfarin")
  expect_match(txt, "Clearance")
  expect_match(txt, "from 4 levels")
  # No fit (no levels) gives no text
  nofit <- tdmEngineFit("warfarin", patient, s$doses, ET = NULL, observations = NULL)
  expect_null(tdmEngineEstimateText(nofit, "warfarin"))
})

test_that("a case draws end to end", {
  s <- helpScenarioById("amiodarone-level-taper")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM")]
  DT <- s$doses; maxm <- s$options$maximum
  fit <- tdmEngineFit("amiodarone", patient, DT, ET = NULL,
                      observations = s$measurements, maximum = maxm)
  entries <- drawnDrugEntries(fit$drugs, unique(DT$Drug))
  drawn <- processdoseTable(DT, data.frame(Time = numeric(0), Event = character(0)),
                            entries, maxm, FALSE)
  step <- axisTimeStep(0, maxm, "days")
  br <- axisTimeBreaks(0, maxm, step)
  res <- simulationPlot(drugs = drawn, events = data.frame(Time = numeric(0), Event = character(0)),
    drugDefaults = getDrugDefaultsGlobal(), eventDefaults = getEventDefaults(),
    xBreaks = br, xLabels = br / TIME_UNITS[["days"]], xAxisLabel = "Time (Days)",
    xMaximum = maxm, observations = s$measurements, typical = "Mid")
  expect_s3_class(res$plotObject, "gg")
  expect_true(is.numeric(res$plotHeight) && res$plotHeight > 0)
})

test_that("the schedule eligibility follows the engine, warfarin and phenytoin greyed", {
  s <- helpScenarioById("amiodarone-level-taper")
  fit <- tdmEngineFit("amiodarone", s$patient[c("age","weight","height","sex","adjustToFFM")],
                      s$doses, ET = NULL, observations = s$measurements, maximum = s$options$maximum)
  # A linear, drawn-range drug given at a rate is schedulable
  expect_null(tdmEngineScheduleEligibility(fit, "amiodarone"))
  # Warfarin (INR) and phenytoin (saturable) are not, and the reason points at
  # step 2 of the Bayesian review (decision 4)
  w <- helpScenarioById("warfarin-bayesian-inr")
  fw <- tdmEngineFit("warfarin", w$patient[c("age","weight","height","sex","adjustToFFM","cyp2c9","vkorc1")],
                     w$doses, ET = NULL, observations = w$measurements, maximum = w$options$maximum)
  why <- tdmEngineScheduleEligibility(fw, "warfarin")
  expect_false(is.null(why))
  expect_match(why, "clearance and EC50")
  fp <- tdmEngineFit("phenytoin", list(weight = 70, height = 170, age = 40, sex = "male",
                                       adjustToFFM = TRUE),
                     data.frame(Drug = "phenytoin", Time = 0, Dose = 300, Units = "mg/day PO"))
  expect_match(tdmEngineScheduleEligibility(fp, "phenytoin"), "Vmax and Km")
})

test_that("the schedule defaults and form come from the drawn range", {
  s <- helpScenarioById("amiodarone-level-taper")
  fit <- tdmEngineFit("amiodarone", s$patient[c("age","weight","height","sex","adjustToFFM")],
                      s$doses, ET = NULL, observations = s$measurements, maximum = s$options$maximum)
  seed <- tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements,
                                    s$options$maximum, getDrugDefaultsGlobal())
  expect_equal(seed$units, "mg/day PO")
  # The default start is the last measured level (day 28, in minutes)
  expect_equal(seed$start, max(s$measurements$Time))
  # The target comes from amiodarone's drawn therapeutic range
  expect_true(is.finite(seed$target$value))
  expect_false(is.null(seed$target$source))
  conc <- plottedUnitText(getDrugDefaultsGlobal()$Concentration.Units[
    match("amiodarone", getDrugDefaultsGlobal()$Drug)], "amiodarone")
  form <- tdmEngineScheduleForm(seed, fit$drugs[["amiodarone"]], s$measurements$Time,
                                c(unit = "days", mode = "relative"), NULL, conc)
  expect_s3_class(form, "shiny.tag.list")
})

test_that("the schedule form reads the fit status, not the levels entered", {
  s <- helpScenarioById("amiodarone-level-taper")
  fit <- tdmEngineFit("amiodarone", s$patient[c("age","weight","height","sex","adjustToFFM")],
                      s$doses, ET = NULL, observations = s$measurements, maximum = s$options$maximum)
  seed <- tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements,
                                    s$options$maximum, getDrugDefaultsGlobal())
  conc <- plottedUnitText(getDrugDefaultsGlobal()$Concentration.Units[
    match("amiodarone", getDrugDefaultsGlobal()$Drug)], "amiodarone")
  html <- function(entry, levels)
    paste(as.character(tdmEngineScheduleForm(seed, entry, levels,
      c(unit = "days", mode = "relative"), NULL, conc)), collapse = " ")
  entry <- fit$drugs[["amiodarone"]]
  # The fit used the level, so $bayesian$n is set -> the form says individualized
  expect_true(!is.null(entry$bayesian$n) && entry$bayesian$n >= 1)
  expect_match(html(entry, s$measurements$Time), "Individualized to 1 measured level")
  # A level was entered but the drug was not updated (no $bayesian): the form
  # must call it the typical patient, not "fitted" (Devin/CodeRabbit, PR #1350)
  unfitted <- entry; unfitted$bayesian <- NULL
  out <- html(unfitted, s$measurements$Time)
  expect_match(out, "typical patient")
  expect_false(grepl("[Ii]ndividualized|Fitted", out))
  # No level entered: typical patient, no false claim of a fit
  expect_match(html(unfitted, numeric(0)), "No measured level")
})

test_that("a schedule is suggested for the amiodarone case", {
  s <- helpScenarioById("amiodarone-level-taper")
  fit <- tdmEngineFit("amiodarone", s$patient[c("age","weight","height","sex","adjustToFFM")],
                      s$doses, ET = NULL, observations = s$measurements, maximum = s$options$maximum)
  seed <- tdmEngineScheduleDefaults(fit, "amiodarone", s$doses, s$measurements,
                                    s$options$maximum, getDrugDefaultsGlobal())
  res <- tdmSchedule("amiodarone", fit$drugs, s$doses,
                     data.frame(Time = numeric(0), Event = character(0)),
                     start = seed$start, units = seed$units, change = seed$levels,
                     maintenance = seed$maintenance, target = seed$target,
                     reachBy = seed$reachBy, holdTo = seed$holdTo, step = seed$step,
                     maxDose = NA_real_, notBefore = max(s$measurements$Time),
                     course = seed$course, changeCost = TDM_SCHEDULE_CHANGE_COST)
  expect_true(nrow(res$rows) >= 1)
  expect_true(all(res$rows$Units == "mg/day PO"))
  expect_true(all(res$rows$Dose >= 0))
  expect_true(is.finite(res$inBand) && res$inBand >= 0 && res$inBand <= 1)
})

test_that("the server suggests a schedule from the form inputs", {
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "amiodarone", tdmWeight = 70, tdmHeight = 170, tdmAge = 60,
      tdmSex = "male", tdmAdjustToFFM = TRUE, tdmUnit = "days",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("0", "1200", "mg/day PO"),
                                  list("14", "800", "mg/day PO"))),
      tdmLevels = list(rows = list(list("28", "2.8"))))
    seed <- tdmEngineScheduleDefaults(fit(), "amiodarone", doseTable(), observations(),
                                      maximum(), getDrugDefaultsGlobal())
    day <- function(m) as.character(m / (24 * 60))
    session$setInputs(
      tdmSchStart = day(seed$start), tdmSchUnits = seed$units,
      tdmSchLevels = as.character(seed$levels), tdmSchMaintenance = day(seed$maintenance),
      tdmSchMetric = seed$target$metric, tdmSchAfter = "", tdmSchAucFrom = "",
      tdmSchTarget = as.character(seed$target$value),
      tdmSchLower = as.character(seed$target$lower),
      tdmSchUpper = as.character(seed$target$upper),
      tdmSchReachBy = day(seed$reachBy), tdmSchHoldTo = day(seed$holdTo),
      tdmSchCourse = isTRUE(seed$course), tdmSchStep = as.character(seed$step),
      tdmSchMax = "", tdmSchChange = as.character(TDM_SCHEDULE_CHANGE_COST))
    session$setInputs(tdmSchSuggest = 1)
    sugg <- scheduleSuggestion()
    expect_false(is.null(sugg))
    expect_equal(sugg$drug, "amiodarone")
    expect_true(nrow(sugg$result$rows) >= 1)
  })
})

test_that("the server wires the grids to the fit", {
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "amiodarone", tdmWeight = 70, tdmHeight = 170, tdmAge = 60,
      tdmSex = "male", tdmAdjustToFFM = TRUE, tdmUnit = "days",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("0", "1200", "mg/day PO"),
                                  list("14", "800", "mg/day PO"))),
      tdmLevels = list(rows = list(list("28", "2.8"))))
    DT <- doseTable()
    expect_equal(nrow(DT), 2L)
    expect_equal(DT$Time, c(0, 14 * 1440))     # days -> minutes
    expect_equal(unique(DT$Drug), "amiodarone")
    obs <- observations()
    expect_equal(nrow(obs), 1L)
    expect_equal(obs$Time, 28 * 1440)
    f <- fit()
    expect_false(inherits(f, "tdmError"))
    expect_false(is.null(f$drugs[["amiodarone"]]$bayesian))
  })
})

test_that("the grid data re-expresses kept minutes in the display unit", {
  blank <- data.frame(Time = "", Dose = "", Units = "mg", stringsAsFactors = FALSE)
  # NULL kept -> all blank rows
  z <- tdmEngineGridData(NULL, "days", blank)
  expect_equal(nrow(z), 4L)
  expect_true(all(z$Time == ""))
  # Kept times are MINUTES; in days 720 min = 0.5, 40320 = 28; a non-finite -> ""
  kept <- data.frame(Time = c(720, 40320, NA), Dose = c("100", "200", ""),
                     Units = c("mg", "mg", "mg"), stringsAsFactors = FALSE)
  d <- tdmEngineGridData(kept, "days", blank)
  expect_equal(d$Time[1:3], c("0.5", "28", ""))
  expect_equal(d$Dose[1:3], c("100", "200", ""))
  # The same minutes shown in hours
  h <- tdmEngineGridData(kept, "hours", blank)
  expect_equal(h$Time[1:2], c("12", "672"))
  # Padded to at least one blank row for editing
  expect_true(nrow(d) >= nrow(kept) + 1L)
})

test_that("a change of display unit keeps the entered doses and levels", {
  # Devin, PR #1350: switching the page time unit used to rebuild the grids
  # from blank and lose the case.  The doses/levels are the source of truth in
  # minutes, so a unit change must not drop them or re-scale them.
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "amiodarone", tdmWeight = 70, tdmHeight = 170, tdmAge = 60,
      tdmSex = "male", tdmAdjustToFFM = TRUE, tdmUnit = "hours",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("12", "1200", "mg/day PO"))),
      tdmLevels = list(rows = list(list("24", "2.8"))))
    expect_equal(doseTable()$Time, 12 * 60)      # 720 minutes
    expect_equal(observations()$Time, 24 * 60)   # 1440 minutes
    # Switch the display unit to days: the data is kept in minutes, unchanged
    session$setInputs(tdmUnit = "days")
    expect_equal(doseTable()$Time, 12 * 60)      # still 720 minutes, not 12*1440
    expect_equal(observations()$Time, 24 * 60)   # still 1440 minutes
    expect_equal(doseTable()$Dose, 1200)
    # The grid re-seeds with the converted times (720 min = 0.5 days)
    grid <- as.character(output$tdmDosesGrid$html)
    expect_match(grid, "0.5")
  })
})

test_that("the SI box re-expresses the measured levels, it does not re-fit them", {
  # The unification (PR #1350): the levels grid is kept in the drug's OWN
  # concentration units, so ticking "units outside the United States" only
  # re-draws the grid in SI and never changes the stored level or the fit.
  # carbamazepine has a real molar factor (mg/L -> umol/L, about 4.23).
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "carbamazepine", tdmWeight = 70, tdmHeight = 170, tdmAge = 40,
      tdmSex = "male", tdmAdjustToFFM = TRUE, tdmUnit = "days",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("0", "200", "mg PO bid"))),
      tdmLevels = list(rows = list(list("5", "2.8"))))
    # Stored and read in the drug's own units (mcg/mL = mg/L)
    expect_equal(observations()$Concentration, 2.8)
    # Tick the SI box: the stored level (and so the fit) does not move
    session$setInputs(internationalUnits = TRUE)
    expect_true(isTRUE(shown()))
    expect_equal(observations()$Concentration, 2.8)
    # ... but the grid now shows the SI value, 2.8 * 4.2324 = 11.85 umol/L
    expect_match(as.character(output$tdmLevelsGrid$html), "11.85")
    # Untick: back to the drug's own units, still the same stored level
    session$setInputs(internationalUnits = FALSE)
    expect_false(isTRUE(shown()))
    expect_equal(observations()$Concentration, 2.8)
  })
})

test_that("a carbamazepine schedule is refused, not shipped uninduced (interactions on)", {
  # CodeRabbit, PR #1350: the app passes antiseizureInteractions = TRUE to the
  # fit and the schedule, so carbamazepine (which induces its own clearance) is
  # refused by the nonlinear guard -- the same as stanpumpR, which never ships
  # an uninduced carbamazepine schedule -- rather than a schedule that drifts
  # from the app's curve.
  shiny::testServer(tdmEngineServer, {
    session$setInputs(
      tdmDrug = "carbamazepine", tdmWeight = 70, tdmHeight = 170, tdmAge = 40,
      tdmSex = "male", tdmAdjustToFFM = TRUE, tdmUnit = "days",
      tdmPkCV = BAYES_PK_VARIABILITY_DEFAULT, tdmVolCV = BAYES_VOLUME_VARIABILITY_DEFAULT,
      tdmResCV = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
      tdmDoses = list(rows = list(list("0", "200", "mg PO bid"))),
      tdmLevels = list(rows = list()))
    seed <- tdmEngineScheduleDefaults(fit(), "carbamazepine", doseTable(), observations(),
                                      maximum(), getDrugDefaultsGlobal())
    day <- function(m) as.character(m / (24 * 60))
    session$setInputs(
      tdmSchStart = day(seed$start), tdmSchUnits = seed$units,
      tdmSchLevels = as.character(seed$levels), tdmSchMaintenance = day(seed$maintenance),
      tdmSchMetric = seed$target$metric, tdmSchAfter = "", tdmSchAucFrom = "",
      tdmSchTarget = as.character(seed$target$value),
      tdmSchLower = as.character(seed$target$lower),
      tdmSchUpper = as.character(seed$target$upper),
      tdmSchReachBy = day(seed$reachBy), tdmSchHoldTo = day(seed$holdTo),
      tdmSchCourse = isTRUE(seed$course), tdmSchStep = as.character(seed$step),
      tdmSchMax = "", tdmSchChange = as.character(TDM_SCHEDULE_CHANGE_COST))
    session$setInputs(tdmSchSuggest = 1)
    # The schedule is refused (nonlinear): no suggestion is produced
    expect_null(scheduleSuggestion())
  })
})
