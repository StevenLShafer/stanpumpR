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
      maximum = maxm)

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
