# GasEngineR's teaching cases (R/gasEngineCases.R; step 9, Steven L. Shafer,
# 2026-12-07): stanpumpR's own scenarios that run on the gas engine alone

test_that("the menu offers every scenario that runs on the gas engine alone", {
  cases <- gasLiveScenarios()
  ids <- vapply(cases, `[[`, "", "id")
  expect_true(all(c("low-flow-anesthesia", "diffusion-hypoxia", "endobronchial-intubation",
                    "low-cardiac-output", "desflurane-at-altitude", "rising-metabolism",
                    "emergence-sevoflurane", "sevoflurane-washin") %in% ids))
  expect_false(anyDuplicated(ids) > 0)
  for (x in cases) {
    expect_true("ventilation" %in% x$doses$Drug)
    expect_true(all(x$doses$Drug %in% gasLiveDrugs()))
  }
  # a scenario with any other drug is not a case: opioid-mac-interaction has
  # remifentanil beside its gases
  expect_false("opioid-mac-interaction" %in% ids)
  choices <- gasLiveCaseChoices()
  expect_identical(names(choices)[1], "Choose a teaching case")
  expect_identical(choices[[1]], "")
  expect_setequal(unname(unlist(choices[-1])), ids)
})

test_that("an id the menu does not offer opens no case", {
  # the select's value is untrusted
  for (id in list(NULL, NA, 1, "", c("low-flow-anesthesia", "diffusion-hypoxia"),
                  "propofol-bolus", "opioid-mac-interaction", "no-such-case"))
    expect_null(gasLiveFromScenario(id))
})

test_that("a case runs as stanpumpR runs its scenario", {
  # the scripted changes at 10 and 40 minutes; physiology events at 20 and
  # 30; an event at time 0
  for (id in c("low-flow-anesthesia", "endobronchial-intubation", "desflurane-at-altitude")) {
    x <- gasLiveFromScenario(id)
    s <- x$session
    expect_equal(s$patient$weight, x$scenario$patient$weight)
    to <- x$scenario$options$maximum
    live <- gasLiveSimulate(s, 0, to)$results
    ref <- helpScenarioGasRun(x$scenario)$results
    agent <- s$agent
    for (gas in c(agent, "oxygen")) {
      at <- function(r, t) {
        d <- r[r$Drug == gas & r$Site == "Alveolar", ]
        stats::approx(d$Time, d$Y, t, ties = "ordered")$y
      }
      times <- c(5, 15, 25, 35, 50, to)
      # the live case steps in GasEngineR's own step, the scenario in the
      # plot's: the coupling's step error, no more
      expect_equal(at(live, times), at(ref, times), tolerance = 2e-3, info = paste(id, gas))
    }
  }
})

test_that("a case starts the scenario's patient, machine and physiology", {
  x <- gasLiveFromScenario("desflurane-at-altitude")
  s <- x$session
  expect_equal(s$agent, "desflurane")
  # every flowmeter and vaporizer the scenario does not set starts at 0
  at0 <- s$DT[s$DT$Time == 0, ]
  expect_equal(at0$Dose[at0$Drug == "nitrousOxide"], 0)
  expect_equal(at0$Dose[at0$Drug == "sevoflurane"], 0)
  expect_equal(at0$Dose[at0$Drug == "desflurane"], 6)
  expect_equal(physiologyEventInForce(s$events, 0)[["altitude"]], 3000)
})

test_that("Open this case loads the case into GasEngineR", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    n <- length(sent)
    # nothing chosen: nothing opens
    session$setInputs(gasCase = "", gasCaseOpen = 1)
    expect_equal(length(sent), n)
    session$setInputs(gasCase = "endobronchial-intubation")
    expect_match(as.character(output$gasCaseSummary$html), "pulled back at 30", fixed = TRUE)
    expect_match(as.character(output$gasCaseSummary$html), "help=scenarios/endobronchial-intubation",
                 fixed = TRUE)
    session$setInputs(gasCaseOpen = 2)
    runs <- Filter(function(m) m$type == "gas-run", sent)
    last <- runs[[length(runs)]]$message
    expect_equal(last$kind, "load")
    expect_equal(last$run$drug, "sevoflurane")
    # the case the page keeps is the scenario's (gasLiveCaseQuery())
    kept <- Filter(function(m) m$type == "gas-case", sent)
    case <- gasLiveFromLink(kept[[length(kept)]]$message$query, local = TRUE)$session
    expect_equal(case$events$Time, c(20, 30))
    expect_equal(case$DT$Dose[case$DT$Drug == "ventilation"], 5)
    expect_equal(case$patient$weight, 70)
  })
})

test_that("nitrous oxide alone is a case, drawn on sevoflurane at 0 (Shafer, 2026-12-10)", {
  # "Nobody is used to seeing nitrous oxide in these compartmental models"
  expect_true("visualizer-nitrous-oxide" %in% vapply(gasLiveScenarios(), `[[`, "", "id"))
  x <- gasLiveFromScenario("visualizer-nitrous-oxide")
  expect_equal(x$session$agent, "sevoflurane")
  out <- gasLiveStart(x$session)
  expect_equal(out$run$drug, "sevoflurane")
  expect_equal(out$run$live$top, GAS_LIVE_TOP[["sevoflurane"]])
  # the nitrous oxide is still given and modeled
  expect_true(any(x$session$DT$Drug == "nitrousOxide" & x$session$DT$Dose > 0))
  # in a case of the machine's own, nitrous oxide is never drawn: the views
  # stay on the volatile agent (Shafer, 2026-12-10: "nobody really cares
  # about seeing nitrous oxide in tissues")
  s <- gasLiveNew()
  gasLiveStart(s)
  expect_equal(gasLiveSet(s, "nitrousOxide", 4, 1)$run$drug, "sevoflurane")
  expect_equal(gasLiveSet(s, "sevoflurane", 2, 3)$run$drug, "sevoflurane")
  # with a vaporizer open, nitrous oxide does not take the drawing over
  expect_equal(gasLiveSet(s, "nitrousOxide", 2, 5)$run$drug, "sevoflurane")
})
