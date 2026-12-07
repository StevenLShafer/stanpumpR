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
