# Richard Epstein's first impressions of GasEngineR (his email of
# 2026-12-09), and Steven L. Shafer's decisions on them the same day: the
# oxygen ratio controller, the patient locked, the altitude one setting for
# the whole case, the cue for an unapplied change, and the inhaled agents'
# lines named in stanpumpR's plot.  The machine screen's half is in
# tools/viewer/tests/viewer-machine.test.mjs.

inForce <- function(s, drug, T) {
  d <- s$DT[s$DT$Drug == drug & s$DT$Time <= T + 1e-9, , drop = FALSE]
  d <- d[order(d$Time), , drop = FALSE]
  if (nrow(d) == 0) 0 else d$Dose[nrow(d)]
}

test_that("nitrous oxide raised takes oxygen up to a quarter of the two", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "nitrousOxide", 3, 1)
  expect_equal(inForce(s, "oxygen", 1), 1)
  gasLiveSet(s, "nitrousOxide", 0.3, 2)       # oxygen already enough: left alone
  expect_equal(inForce(s, "oxygen", 2), 1)
  # on the 0.1 L/min marks, never below the share
  s2 <- gasLiveNew(); gasLiveStart(s2)
  gasLiveSet(s2, "nitrousOxide", 0.4, 1)
  expect_equal(inForce(s2, "oxygen", 1), 0.2)
  expect_gte(inForce(s2, "oxygen", 1) / (inForce(s2, "oxygen", 1) + 0.4), GAS_LIVE_N2O_OXYGEN_SHARE)
})

test_that("oxygen lowered takes nitrous oxide down with it, and air does not count", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "nitrousOxide", 4, 1)
  expect_equal(inForce(s, "oxygen", 1), 1.4)
  gasLiveSet(s, "oxygen", 0.5, 2)
  expect_equal(inForce(s, "nitrousOxide", 2), 1.5)
  # nitrous oxide with air is allowed (Shafer: "I actually used that all the
  # time"); the air the case starts on is still flowing
  expect_gt(inForce(s, "air", 2), 0)
  # 100% nitrous oxide cannot be set
  gasLiveSet(s, "oxygen", 0, 3)
  expect_equal(inForce(s, "nitrousOxide", 3), 0)
})

test_that("a new altitude runs the case again from 0 and stays the case's", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  x <- gasLiveCaseSettings(s, 2, altitude = 3000)
  expect_equal(x$from, 0)
  expect_equal(s$altitude, 3000)
  expect_equal(s$events$Time, 0)
  expect_equal(s$events$altitude, 3000)
  # the settings made before the change are kept
  expect_equal(inForce(s, "sevoflurane", 2), 2)
  expect_equal(x$run$physiology$altitude, 3000)
  # a later physiology event carries the case's altitude
  st <- unlist(physiologyEventInForce(s$events, 3))[PHYSIOLOGY_EVENT_FIELDS]
  st[["cardiac"]] <- 0.8
  gasLivePhysiology(s, st, 3)
  expect_equal(s$events$altitude, c(3000, 3000))
  # a new altitude rewrites every event, and sea level with nothing else is none
  gasLiveCaseSettings(s, 4, altitude = 1000)
  expect_equal(s$events$altitude, c(1000, 1000))
  s3 <- gasLiveNew(); gasLiveStart(s3)
  gasLiveCaseSettings(s3, 1, altitude = 2000)
  gasLiveCaseSettings(s3, 2, altitude = 0)
  expect_null(s3$events)
})

test_that("a case carries its altitude through a link and keeps one altitude", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveCaseSettings(s, 2, altitude = 2500)
  l <- gasLiveFromLink(gasLiveCaseQuery(s), local = TRUE)
  expect_equal(l$session$altitude, 2500)
  # a stanpumpR case whose altitude steps partway runs at its starting one, and says so
  ev <- s$events
  ev <- rbind(ev, transform(ev, Time = 5, altitude = 4000))
  s$events <- ev
  l <- gasLiveFromLink(gasLiveCaseQuery(s), local = TRUE)
  expect_equal(l$session$events$altitude, c(2500, 2500))
  expect_true(any(grepl("one altitude", l$notes)))
})

test_that("Apply that moves only the altitude records no event of its own", {
  called <- NULL
  with_mocked_bindings(
    gasLiveFromLink = function(query) NULL,
    gasLiveStart = function(s, at = 0) NULL,
    gasLiveCaseSettings = function(s, T, ieRatio = NULL, altitude = NULL) { called <<- c("case", altitude); NULL },
    gasLivePhysiology = function(s, settings, T, ieRatio = NULL) { called <<- "phys"; NULL },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasReady = 1)
      v <- gasLiveControlValues(physiologyEventNormal())
      v[["gasAltitude"]] <- 1500
      do.call(session$setInputs, c(as.list(v[names(v) != "gasEndobronchial"]),
                                   list(gasEndobronchial = FALSE, gasIE = "2")))
      session$setInputs(gasApplyAt = list(time = 60))
      expect_equal(called, c("case", "1500"))
    }))
})

test_that("the patient is locked while a case runs, and a moved control is marked", {
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    locks <- Filter(function(x) identical(x$type, "gas-patient"), sent)
    expect_true(locks[[length(locks)]]$message$locked)
    session$setInputs(gasEditPatient = 1)
    locks <- Filter(function(x) identical(x$type, "gas-patient"), sent)
    expect_false(locks[[length(locks)]]$message$locked)
    v <- gasLiveControlValues(physiologyEventNormal())
    do.call(session$setInputs, c(as.list(v[names(v) != "gasEndobronchial"]),
                                 list(gasEndobronchial = FALSE, gasIE = "2")))
    pending <- Filter(function(x) identical(x$type, "gas-pending"), sent)
    expect_length(pending[[length(pending)]]$message$ids, 0)
    session$setInputs(gasCardiac = 0.5)
    pending <- Filter(function(x) identical(x$type, "gas-pending"), sent)
    expect_equal(unlist(pending[[length(pending)]]$message$ids), "gasCardiac")
    # applied, nothing is pending
    session$setInputs(gasApplyAt = list(time = 0))
    pending <- Filter(function(x) identical(x$type, "gas-pending"), sent)
    expect_length(pending[[length(pending)]]$message$ids, 0)
    # the hypoxia stop is said on the machine screen, not in the panel
    expect_null(status())
  })
})

# "Brain" until 2027-01-02, when the panel's strip began to say which line it
# draws and Steven L. Shafer asked for "(VRG)" and then "(VRG and Brain)"
# there: the legend and the hover use the strip's words
# (tests/testthat/test-gas-panel-labels.R has the rest)
test_that("an inhaled agent's lines are named end-tidal and VRG and Brain", {
  r <- data.frame(Time = c(0, 10, 0, 10), Y = c(0, 2, 0, 1.5),
                  Site = c("Plasma", "Plasma", "Effect Site", "Effect Site"))
  expect_equal(gasAgentHover(r, 10, "sevoflurane", "%"),
               "sevoflurane end-tidal: 2 %, VRG and brain: 1.5 %")
  expect_equal(gasAgentHover(r, 10, "MAC", ""), "MAC end-tidal: 2, VRG and brain: 1.5")
  alone <- gasLegendLabels(data.frame(Drug = "sevoflurane", Site = c("Plasma", "Effect Site")))
  expect_equal(alone(c("Plasma", "Effect Site", "FiO2")), c("End-tidal", "VRG and Brain", "FiO2"))
  both <- gasLegendLabels(data.frame(Drug = c("sevoflurane", "propofol"), Site = "Plasma"))
  expect_equal(both("Plasma"), "Plasma (gas: end-tidal)")
  expect_equal(both("Effect Site"), "Effect site\n(gas: VRG and brain)")
  expect_s3_class(gasLegendLabels(data.frame(Drug = "propofol", Site = "Plasma")), "waiver")
})

# Devin's review of PR 1253
test_that("a case brought in keeps the oxygen ratio controller's share", {
  s <- gasLiveNew()
  DT <- data.frame(Drug = c("ventilation", "nitrousOxide", "oxygen"), Time = 0,
                   Dose = c(6.2, 2, 0.53), Units = c("L/min (FGC)", "L/min", "L/min"),
                   stringsAsFactors = FALSE)
  note <- gasLiveTakeTable(s, DT)
  o <- s$DT[s$DT$Drug == "oxygen", ]
  expect_equal(o$Dose[nrow(o)], 0.7)
  expect_true(any(grepl("ratio controller", note)))
  # a table already within it is left alone, and says nothing
  s2 <- gasLiveNew()
  DT$Dose[3] <- 1
  expect_false(any(grepl("ratio controller", gasLiveTakeTable(s2, DT))))
})

test_that("a reopened case draws its volatile, not an older timeline's", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  s$agents <- data.frame(Time = c(0, 3), agent = c("sevoflurane", "desflurane"))
  l <- gasLiveFromLink(gasLiveCaseQuery(s), local = TRUE)
  expect_equal(l$session$agent, "sevoflurane")
  expect_equal(l$session$agents$agent, "sevoflurane")
})

test_that("the altitude's event at 0 counts toward the case's physiology events", {
  s <- gasLiveNew()
  gasLiveStart(s)
  normal <- physiologyEventNormal()
  ev <- data.frame(Time = seq(0.1, 5, by = 0.1))
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- normal[[f]]
  s$events <- ev
  expect_equal(nrow(s$events), PHYSIOLOGY_EVENT_MAX)
  expect_error(gasLiveCaseSettings(s, 6, altitude = 1000), "altitude's event")
  expect_equal(nrow(s$events), PHYSIOLOGY_EVENT_MAX)
})

test_that("an imported oxygen setting above the ratio's floor is kept (CodeRabbit on PR 1253)", {
  s <- gasLiveNew()
  DT <- data.frame(Drug = c("ventilation", "nitrousOxide", "oxygen", "nitrousOxide", "oxygen"),
                   Time = c(0, 0, 0, 5, 5), Dose = c(6.2, 3, 0.5, 8, 6),
                   Units = c("L/min (FGC)", rep("L/min", 4)), stringsAsFactors = FALSE)
  gasLiveTakeTable(s, DT)
  o <- s$DT[s$DT$Drug == "oxygen", ]
  expect_equal(o$Dose[o$Time == 0], 1)
  expect_equal(o$Dose[o$Time == 5], 6)
})
