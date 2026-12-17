# The MAC-awake warning (Steven L. Shafer, 2026-12-07, after Richard
# Epstein's review; R/opioidMacInteraction.R)

test_that("every hypnotic that silences the warning is a library drug", {
  expect_true(all(MAC_AWAKE_HYPNOTICS %in% getDrugDefaultsGlobal()$Drug))
})

test_that("the warning's time: no movement by the opioid, the agent alone below MAC-awake", {
  mac <- list(macAwake = data.frame(Time = 0:4, unadjusted = c(0, 0.6, 0.45, 0.4, 0.3),
                                    adjusted = c(0, 0.9, 1.1, 0.95, 1.2)))
  expect_equal(macAwakeRisk(mac), 2)
  # never both: none
  mac$macAwake$adjusted <- 0.9
  expect_null(macAwakeRisk(mac))
  expect_null(macAwakeRisk(NULL))
  expect_null(macAwakeRisk(list()))
  expect_match(macAwakeMessage("12 minutes", 0.41), "Possible awareness from 12 minutes", fixed = TRUE)
  expect_match(macAwakeMessage("12 minutes", 0.41), "0.41 MAC, below MAC-awake (0.5 MAC)", fixed = TRUE)
})

macAwakeServer <- function(dt, check) {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(app_server, {
    session$setInputs(timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
                      maximum = "60", plotWidth = 800, yaxisHeight = 200,
                      plasmaLinetype = "solid", effectsiteLinetype = "solid", weight = 70,
                      weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
                      sex = "male", showThreshold = FALSE, normalization = "none",
                      typical = "Range", logY = FALSE, opioidMacInteraction = TRUE,
                      bayesPKVariability = 25, bayesResidualVariability = 5)
    session$env$setDoseTable(dt, timeFormat("minutes", "relative"))
    session$flushReact()
    check(drugs()[["MAC"]], macAwakeNotice())
  })
}

awakeTable <- function(extra = NULL)
  rbind(data.frame(Drug = c("ventilation", "oxygen", "air", "sevoflurane", "remifentanil"),
                   Time = "0", Dose = c("6.2", "2", "4.2", "0.8", "0.4"),
                   Units = c("L/min (FGC)", "L/min", "L/min", "%", "mcg/kg/min"),
                   stringsAsFactors = FALSE), extra)

test_that("high-dose remifentanil over a low agent is warned of, and drawn", {
  macAwakeServer(awakeTable(), function(mac, notice) {
    expect_false(is.null(mac$macAwake))
    expect_true(all(MAC_AWAKE_SITES %in% mac$results$Site))
    expect_equal(unique(mac$results$Y[mac$results$Site == MAC_AWAKE_SITES[["awake"]]]), MAC_AWAKE_WARNING)
    expect_match(notice, "^Possible awareness from ")
  })
})

test_that("an intravenous hypnotic silences it", {
  propofol <- data.frame(Drug = "propofol", Time = "0", Dose = "100", Units = "mcg/kg/min")
  macAwakeServer(awakeTable(propofol), function(mac, notice) {
    expect_null(mac$macAwake)
    expect_false(any(MAC_AWAKE_SITES %in% mac$results$Site))
    expect_null(notice)
  })
})

test_that("at a step the message quotes the row that met the criteria (Devin on PR 1225)", {
  mac <- list(macAwake = data.frame(Time = c(0, 20, 20, 30), unadjusted = c(0.6, 0.52, 0.48, 0.47),
                                    adjusted = c(0.9, 1.1, 1.05, 1.0)))
  expect_equal(macAwakeRiskRow(mac), 3)
  expect_equal(macAwakeRisk(mac), 20)
  expect_equal(mac$macAwake$unadjusted[[macAwakeRiskRow(mac)]], 0.48)
})

test_that("only an intravenous hypnotic within the run silences it (Devin on PR 1225)", {
  dt <- function(drug, time, dose, units)
    data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
  expect_true(macAwakeHypnoticGiven(dt("propofol", 0, 100, "mcg/kg/min"), 60))
  expect_false(macAwakeHypnoticGiven(dt("esketamine", 0, 28, "mg IN"), 60))
  expect_false(macAwakeHypnoticGiven(dt("propofol", 70, 100, "mg"), 60))
  expect_false(macAwakeHypnoticGiven(dt("propofol", 0, 0, "mg"), 60))
  expect_false(macAwakeHypnoticGiven(NULL, 60))
})

test_that("a TCI target the controller discards gives no hypnotic (CodeRabbit on PR 1225)", {
  dt <- function(drug, time, dose, units)
    data.frame(Drug = drug, Time = time, Dose = dose, Units = units, stringsAsFactors = FALSE)
  expect_false(macAwakeHypnoticGiven(dt("propofol", c(0, 0), c(3, 0), "Plasma target"), 60))
  expect_true(macAwakeHypnoticGiven(dt("propofol", c(0, 0), c(0, 3), "Plasma target"), 60))
  expect_true(macAwakeHypnoticGiven(dt("propofol", 0, 3, "Effect site target"), 60))
  expect_false(macAwakeHypnoticGiven(
    dt("propofol", c(0, 0), c(3, 0), c("Plasma target", "Effect site target")), 60))
  expect_true(macAwakeHypnoticGiven(dt("propofol", c(0, 10), c(3, 0), "Plasma target"), 60))
})

test_that("an opioid in the table at 0 draws nothing of it (Devin on PR 1225)", {
  dt <- awakeTable()
  dt$Dose[dt$Drug == "remifentanil"] <- "0"
  macAwakeServer(dt, function(mac, notice) {
    expect_null(mac$macAwake)
    expect_false(any(MAC_AWAKE_SITES %in% mac$results$Site))
    expect_null(notice)
  })
})
