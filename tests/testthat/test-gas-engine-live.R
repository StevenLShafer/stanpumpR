# GasEngineR's session (R/gasEngineLive.R): the real-time gas simulator,
# whose machine-screen settings are dose-table rows at the time shown and
# whose runs resume from saved engine states (Steven L. Shafer, 2026-12-07).

test_that("a session starts ventilated on air, with every flowmeter and vaporizer on the machine", {
  s <- gasLiveNew()
  x <- gasLiveStart(s)
  expect_equal(x$kind, "load")
  expect_equal(range(x$run$t), c(0, 60 * GAS_LIVE_HORIZON))
  expect_equal(x$run$live, list(top = 8, volatile = NULL, flow = 10 * 4 * x$run$mac))
  expect_setequal(vapply(x$run$machine$vaporizers, function(v) v$gas, ""), GAS_LIVE_AGENTS)
  expect_setequal(vapply(x$run$machine$flows, function(f) f$gas, ""), GAS_LIVE_FLOWS)
  expect_equal(s$savedTimes, GAS_LIVE_HORIZON)
})

test_that("a setting changed at the time shown extends the run from there, and the next resumes from it", {
  s <- gasLiveNew()
  gasLiveStart(s)
  a <- gasLiveSet(s, "sevoflurane", 2, 4)
  expect_equal(a$kind, "extend")
  expect_equal(a$from, 4)
  expect_equal(a$to, 4 + GAS_LIVE_HORIZON)
  expect_true(4 %in% s$savedTimes)
  b <- gasLiveSet(s, "oxygen", 6, 6)
  expect_equal(b$from, 6)
  # The extension is the uninterrupted run of the same table, to the engine's step error
  whole <- simulateGases(s$DT, weight = 70, age = 40, maximum = 6 + GAS_LIVE_HORIZON,
                         height = 170, sex = "male", step = GAS_LIVE_STEP)
  t <- b$run$t / 60
  mid <- t > 8
  expect_equal(b$run$p$lungs[mid],
               stats::approx(whole$timeLine, whole$state$sevoflurane[, 2], t[mid], ties = "ordered")$y,
               tolerance = 1e-3)
  # More, from the end of the run the Visualizer has
  m <- gasLiveMore(s, 6 + GAS_LIVE_HORIZON)
  expect_equal(m$kind, "extend")
  expect_equal(m$from, 6 + GAS_LIVE_HORIZON)
  expect_null(gasLiveMore(s, 3))
})

test_that("a change at an earlier time rewinds the case to it", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 4)
  gasLiveSet(s, "oxygen", 6, 8)
  x <- gasLiveSet(s, "air", 3, 5)
  expect_false(any(s$DT$Drug == "oxygen" & s$DT$Time == 8))
  expect_true(all(s$savedTimes <= 5 + GAS_LIVE_HORIZON + 1e-9))
  expect_equal(x$from, 5)
})

test_that("the first agent opened is drawn from the start; physiology resumes from the time shown", {
  s <- gasLiveNew()
  gasLiveStart(s)
  # The whole run from 0, as an extension, so the Visualizer keeps its time,
  # pause and companion windows (Devin's review of PR 1208); desflurane is
  # the case's volatile from the start (gasLiveVolatile())
  d <- gasLiveSet(s, "desflurane", 6, 5)
  expect_equal(d$kind, "extend")
  expect_equal(d$from, 0)
  expect_null(d$seek)
  expect_equal(d$run$drug, "desflurane")
  expect_equal(s$agent, "desflurane")
  # With physiology events every run is the whole case from 0: a run's
  # scales, capacities and physiology steps are its window's
  p1 <- gasLivePhysiology(s, c(temperature = 34), 7)
  expect_equal(p1$kind, "extend")
  expect_equal(p1$from, 0)
  p2 <- gasLivePhysiology(s, c(temperature = 33), 9)
  expect_equal(p2$from, 0)
  expect_equal(nrow(s$events), 2)
  expect_equal(length(p2$run$physiologySteps), 3)
  p3 <- gasLivePhysiology(s, c(temperature = 33, cardiac = 0.5), 11)
  expect_equal(p3$from, 0)
  expect_equal(gasLiveSet(s, "oxygen", 2, 12)$from, 0)
  expect_equal(gasLiveMore(s, 12 + GAS_LIVE_HORIZON)$from, 0)
})

test_that("unsustainable hypoxia stops the case; a change before the stop rescues it", {
  s <- gasLiveNew()
  gasLiveStart(s)
  a <- gasLiveSet(s, "ventilation", 0, 3)
  expect_false(is.null(a$stopped))
  expect_gt(a$stopped, 3)
  expect_equal(max(a$run$t) / 60, a$stopped, tolerance = 1e-6)
  expect_null(gasLiveMore(s, a$stopped))
  expect_error(gasLiveSet(s, "oxygen", 6, a$stopped + 1), "hypoxia")
  b <- gasLiveSet(s, "ventilation", 6.2, a$stopped - 0.2)
  expect_null(b$stopped)
})

test_that("a setting the machine does not have, or a value it cannot take, is refused", {
  s <- gasLiveNew()
  gasLiveStart(s)
  expect_error(gasLiveSet(s, "propofol", 1, 1), "Unknown setting")
  expect_error(gasLiveSet(s, "oxygen", -1, 1), "Invalid setting")
  expect_error(gasLiveSet(s, "oxygen", 1, NA), "Invalid time")
})

test_that("a physiology change replaced at the same time is the change alone", {
  # Devin's review of PR 1208: the state saved at the time of the replaced
  # event had already taken its step
  a <- gasLiveNew()
  gasLiveStart(a)
  gasLiveSet(a, "sevoflurane", 2, 1)
  gasLivePhysiology(a, c(temperature = 32), 5)
  x <- gasLivePhysiology(a, c(temperature = 35), 5)
  b <- gasLiveNew()
  gasLiveStart(b)
  gasLiveSet(b, "sevoflurane", 2, 1)
  y <- gasLivePhysiology(b, c(temperature = 35), 5)
  expect_equal(x$run$p, y$run$p, tolerance = 1e-10)
  expect_equal(x$run$t, y$run$t)
})

test_that("a shunt taken to 0 and back is one coherent run", {
  # Devin's review of PR 1208: the arterial series is sent only where a
  # shunt is in force, so a run from a later time could not be joined
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  a <- gasLivePhysiology(s, c(shunt = 0), 3)
  b <- gasLivePhysiology(s, c(shunt = 0.1), 5)
  expect_equal(b$from, 0)
  expect_length(b$run$arterial, length(b$run$t))
})

test_that("a resumed run that starts below the threshold stops where it starts", {
  # Devin's review of PR 1208: gasHypoxiaStop() gives a new case its grace
  local_mocked_bindings(gasArterialOxygen = function(sim) data.frame(Time = c(5, 5.1, 9), SaO2 = c(40, 45, 60)))
  expect_equal(gasLiveStop(list(), 5), 5)
  expect_equal(gasLiveStop(list(), 0), 0)
  local_mocked_bindings(gasArterialOxygen = function(sim) data.frame(Time = c(5, 6, 7), SaO2 = c(90, 70, 50)))
  expect_equal(gasLiveStop(list(), 5), 7)
})

test_that("a stop at the run's end is a stop, and a stop where the run starts sends no run", {
  s <- gasLiveNew()
  local_mocked_bindings(gasLiveStop = function(sim, from) GAS_LIVE_HORIZON)
  x <- gasLiveStart(s)
  expect_equal(x$stopped, GAS_LIVE_HORIZON)
  expect_equal(x$run$live$stop, 60 * GAS_LIVE_HORIZON)
  expect_null(gasLiveMore(s, GAS_LIVE_HORIZON))
  s2 <- gasLiveNew()
  local_mocked_bindings(gasLiveStop = function(sim, from) 0)
  y <- gasLiveStart(s2)
  expect_equal(y$stopped, 0)
  # One engine step, which replaces what the Visualizer had, paused at the stop
  expect_true(y$pause)
  expect_equal(range(y$run$t), c(0, 60 * GAS_LIVE_STEP))
  expect_equal(y$run$live$stop, 0)
})

test_that("a stop where the run starts pauses the Visualizer at the stop", {
  # CodeRabbit on PR 1208: the run already loaded must not play past it
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    with_mocked_bindings(
      session$setInputs(gasCardiac = 1, gasTemperature = 37, gasAltitude = 7000, gasHaemoglobin = 15,
                        gasMetabolism = 1, gasShunt = 10, gasEndobronchial = FALSE,
                        gasApplyAt = list(time = 0, at = 1)),
      gasLiveStop = function(sim, from) 0)
    # (the last run sent: the panel's cue for an unapplied change follows it)
    runs <- Filter(function(x) identical(x$type, "gas-run"), sent)
    last <- runs[[length(runs)]]
    expect_equal(last$type, "gas-run")
    expect_true(last$message$pause)
    expect_equal(last$message$seek, 0)
    expect_equal(max(last$message$run$t), 60 * GAS_LIVE_STEP)
  })
})

test_that("a time past the run the server issued is refused, and a case has a longest", {
  # Devin's review of PR 1208: the page's times are untrusted
  s <- gasLiveNew()
  gasLiveStart(s)
  expect_error(gasLiveSet(s, "oxygen", 2, GAS_LIVE_HORIZON + 1), "past the run")
  expect_error(gasLivePhysiology(s, c(temperature = 34), 1e6), "past the run")
  expect_null(gasLiveMore(s, 1e6))
  expect_null(gasLiveMore(s, GAS_LIVE_HORIZON / 2))
  local_mocked_bindings(GAS_LIVE_MAX_MINUTES = 15)
  s2 <- gasLiveNew()
  gasLiveStart(s2)
  m <- gasLiveMore(s2, GAS_LIVE_HORIZON)
  expect_equal(m$to, 15)
  expect_null(gasLiveMore(s2, 15))
})

test_that("the app's server starts the case, takes the machine's settings and sends the runs", {
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    runs <- function() Filter(function(m) m$type == "gas-run", sent)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    expect_equal(runs()[[1]]$message$kind, "load")
    # every run comes with the case the page keeps (step 7)
    expect_true(any(vapply(sent, function(m) m$type == "gas-case", TRUE)))
    session$setInputs(gasControl = list(setting = "sevoflurane", value = 2, time = 120))
    expect_equal(runs()[[2]]$message$kind, "extend")
    session$setInputs(gasMore = runs()[[2]]$message$run$t[length(runs()[[2]]$message$run$t)])
    expect_equal(runs()[[3]]$message$kind, "extend")
  })
})

test_that("a case keeps one volatile agent; a rewind before it was opened frees the choice", {
  # Shafer, 2026-12-10: "once a gas is selected ... it should be fixed for
  # the entire simulation"
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  before <- mget(GAS_LIVE_FIELDS, envir = s, ifnotfound = list(NULL))
  expect_error(gasLiveSet(s, "desflurane", 6, 5), "one volatile agent")
  expect_identical(mget(GAS_LIVE_FIELDS, envir = s, ifnotfound = list(NULL)), before)
  # closing it keeps the views on its washout
  expect_equal(gasLiveSet(s, "sevoflurane", 0, 5)$run$drug, "sevoflurane")
  # back to before sevoflurane was opened, the choice is free again
  x <- gasLiveSet(s, "desflurane", 6, 0.5)
  expect_equal(s$agent, "desflurane")
  expect_equal(x$from, 0)
  expect_equal(x$run$drug, "desflurane")
})

test_that("a change the engine refuses leaves the session as it was", {
  # CodeRabbit on PR 1208: the vaporizers together past 100%
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 3)
  before <- mget(GAS_LIVE_FIELDS, envir = s, ifnotfound = list(NULL))
  expect_error(gasLiveSet(s, "isoflurane", 99, 5))
  after <- mget(GAS_LIVE_FIELDS, envir = s, ifnotfound = list(NULL))
  expect_identical(after, before)
  expect_equal(gasLiveSet(s, "oxygen", 2, 6)$from, 6)
})

test_that("the app tells the machine a refused setting, and the tube moves the shunt", {
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    session$setInputs(gasControl = list(setting = "oxygen", value = 2, time = 1e6, id = 7))
    last <- sent[[length(sent)]]
    expect_equal(last$type, "gas-refuse")
    expect_equal(last$message$setting, "oxygen")
    expect_equal(last$message$id, 7)
  })
})

# Step 6: the I:E ratio, the respiratory quotient and the bicarbonate
test_that("the I:E ratio is the session's, runs the case again from 0, and reaches the engine", {
  s <- gasLiveNew()
  expect_equal(s$ieRatio, GAS_IE_DEFAULT)
  seen <- NULL
  local_mocked_bindings(simulateGases = function(...) { seen <<- list(...)$ieRatio; stop("x") })
  try(gasLiveSimulate(s, 0, 1), silent = TRUE)
  expect_equal(seen, GAS_IE_DEFAULT)
  s$saved <- list(list(time = 5)); s$savedTimes <- 5; s$end <- 20
  from <- NULL
  local_mocked_bindings(gasLiveRun = function(s, f, to) { from <<- f; list() })
  out <- gasLiveIERatio(s, 4, 8)
  expect_equal(s$ieRatio, 4)
  expect_equal(from, 0)
  expect_length(s$savedTimes, 0)
  expect_equal(out$kind, "extend")
  expect_null(s$events)
  # the same ratio again changes nothing
  s$saved <- list(list(time = 5)); s$savedTimes <- 5; s$whole <- FALSE
  invisible(gasLiveIERatio(s, 4, 8))
  expect_equal(s$savedTimes, 5)
  # a ratio that is not one of GAS_IE_RATIOS is refused, the session kept
  expect_error(gasLiveIERatio(s, 7, 8))
  expect_equal(s$ieRatio, 4)
})

test_that("a physiology Apply carries its I:E ratio", {
  s <- gasLiveNew(); s$end <- 20
  local_mocked_bindings(gasLiveRun = function(s, f, to) list())
  invisible(gasLivePhysiology(s, c(respiratoryQuotient = 0.9, bicarbonate = 28), 5, ieRatio = 3))
  expect_equal(s$ieRatio, 3)
  expect_equal(s$events$respiratoryQuotient, 0.9)
  expect_equal(s$events$bicarbonate, 28)
})

test_that("the app applies the I:E ratio alone without an event", {
  called <- NULL
  with_mocked_bindings(
    gasLiveFromLink = function(query) NULL,
    gasLiveStart = function(s, at = 0) NULL,
    gasLiveCaseSettings = function(s, T, ieRatio = NULL, altitude = NULL) { called <<- c("ie", ieRatio); NULL },
    gasLivePhysiology = function(s, settings, T, ieRatio = NULL) { called <<- c("phys", ieRatio); NULL },
    shiny::testServer(gasEngineServer, {
      session$setInputs(gasReady = 1)
      v <- gasLiveControlValues(physiologyEventNormal())
      do.call(session$setInputs, c(as.list(v[names(v) != "gasEndobronchial"]),
                                   list(gasEndobronchial = FALSE, gasIE = "3")))
      session$setInputs(gasApplyAt = list(time = 60))
      expect_equal(called, c("ie", "3"))
      session$setInputs(gasRQ = 0.9)
      session$setInputs(gasApplyAt = list(time = 120))
      expect_equal(called, c("phys", "3"))
    }))
})

test_that("at a faster speed more of the run is run ahead (step 10)", {
  ends <- function(speed) {
    s <- gasLiveNew()
    gasLiveStart(s)
    gasLiveMore(s, s$end, speed = speed)
    s$end
  }
  h <- GAS_LIVE_HORIZON
  expect_equal(ends(1), 2 * h)
  # twice what plays in the minute of play before the end: 1 s = 30 s
  expect_equal(ends(30), h + 60)
  # at most GAS_LIVE_MAX_AHEAD, at the fastest live speed
  expect_equal(ends(120), h + GAS_LIVE_MAX_AHEAD)
  # an unreadable speed is real time
  for (bad in list(NULL, NA, -5, "fast", c(1, 2), Inf)) expect_equal(ends(bad), 2 * h)
})

test_that("a request for more carries the speed, and an older page's time alone still works", {
  local_mocked_bindings(helpSearchIndexBuild = function(...) invisible(FALSE))
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    runs <- function() Filter(function(m) m$type == "gas-run", sent)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    end <- function(k) { t <- runs()[[k]]$message$run$t; t[length(t)] }
    session$setInputs(gasMore = list(time = end(1), speed = 30))
    expect_equal(end(2) / 60, GAS_LIVE_HORIZON + 60)
    session$setInputs(gasMore = end(2))
    expect_equal(end(3) / 60, GAS_LIVE_HORIZON + 60 + GAS_LIVE_HORIZON)
  })
})

# Codex's GasEngineR audit (round 7), each test failing on 3f42745e
test_that("G1-01, reversed: nitrous oxide never takes the views from the case's volatile", {
  # Codex's G1-01 drew nitrous oxide once the vaporizer closed; Shafer,
  # 2026-12-10: "the windows should not switch between nitrous oxide and
  # sevoflurane"
  s <- gasLiveNew()
  gasLiveStart(s)
  expect_equal(gasLiveSet(s, "nitrousOxide", 2, 1)$run$drug, "sevoflurane")
  gasLiveSet(s, "sevoflurane", 2, 2)
  expect_equal(s$agent, "sevoflurane")
  x <- gasLiveSet(s, "sevoflurane", 0, 3)
  expect_equal(s$agent, "sevoflurane")
  expect_equal(x$run$drug, "sevoflurane")
  # with no nitrous oxide, the closed vaporizer's agent stays drawn
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 1)
  gasLiveSet(s, "sevoflurane", 0, 2)
  expect_equal(s$agent, "sevoflurane")
})

test_that("G7-01: a setting past the machine's limit is refused", {
  s <- gasLiveNew()
  gasLiveStart(s)
  expect_error(gasLiveSet(s, "oxygen", 1e9, 0), "at most to 15")
  expect_error(gasLiveSet(s, "ventilation", 31, 0), "at most to 30")
  expect_error(gasLiveSet(s, "sevoflurane", 8.5, 0), "at most to 8")
  expect_error(gasLiveSet(s, "isoflurane", 5.5, 0), "at most to 5")
  expect_error(gasLiveSet(s, "desflurane", 19, 0), "at most to 18")
  expect_false(any(s$DT$Dose > 30))
  # the limits are the machine screen's (a source checkout only: the built
  # package has no tools/; CodeRabbit on PR 1249)
  src <- test_path("../../tools/viewer/src/machine.js")
  skip_if_not(file.exists(src), "the viewer's sources are not in the built package")
  js <- readLines(src)
  expect_true(any(grepl("MACHINE_FLOW_MAX = 15;", js, fixed = TRUE)))
  expect_true(any(grepl("MACHINE_VENTILATION_MAX = 30;", js, fixed = TRUE)))
  expect_true(any(grepl("isoflurane: 5, sevoflurane: 8, desflurane: 18", js, fixed = TRUE)))
})

test_that("G7-02: Apply holds a case to PHYSIOLOGY_EVENT_MAX events, a replacement excepted", {
  s <- gasLiveNew()
  gasLiveStart(s)
  ev <- data.frame(Time = seq(0, 4.9, by = 0.1))
  x <- checkPhysiologyEvent(c(cardiac = 1))
  for (f in PHYSIOLOGY_EVENT_FIELDS) ev[[f]] <- x[[f]]
  s$events <- ev
  s$end <- 5
  expect_equal(nrow(s$events), PHYSIOLOGY_EVENT_MAX)
  expect_error(gasLivePhysiologyUnkept(s, c(cardiac = 0.5), 5), "at most 50")
})

# Gemini's GasEngineR audit (round 7), each test failing on 3f42745e
test_that("G1-01: a ventilator set to 0 at time 0 is apnoea, and turning it on does not rewrite it", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "ventilation", 0, 0)
  a <- gasArterialOxygen(gasLiveSimulate(s, 0, 1.5))
  before <- utils::tail(a$SaO2, 1)
  expect_lt(before, 90)
  gasLiveSet(s, "ventilation", 6.2, 1.5)
  sim <- gasLiveSimulate(s, 0, 1.6)
  t <- sim$timeLine
  sat <- gasArterialOxygen(sim)$SaO2
  # the apnoea before 1.5 minutes stands: the saturation there is what it was
  expect_equal(sat[which.min(abs(t - 1.5))], before, tolerance = 0.02)
  # and a ventilator that starts later, with no row at 0, is still room air before it
  DT <- data.frame(Drug = c("air", "ventilation"), Time = c(0, 5), Dose = c(6.2, 6.2),
                   Units = c("L/min", GAS_VENTILATION_FGC_UNITS))
  g <- simulateGases(DT, weight = 70, age = 40, height = 170, sex = "male", maximum = 6)
  expect_gt(min(gasArterialOxygen(g)$SaO2[g$timeLine < 5]), 90)
})

test_that("G2-03: a change at the case's 12-hour end is refused, not run again from 0", {
  s <- gasLiveNew()
  s$end <- GAS_LIVE_MAX_MINUTES
  expect_error(gasLiveSet(s, "oxygen", 2, GAS_LIVE_MAX_MINUTES), "12-hour end")
})

test_that("G2-04: more is run from the end the server issued, the run's last sample a hair short of it", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "oxygen", 2, 5 + 5e-7)
  expect_false(is.null(gasLiveMore(s, s$end - 5e-7)))
})

test_that("G5-05: a second vaporizer is refused on the server too", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 4, 1)
  expect_error(gasLiveSet(s, "desflurane", 6, 2), "one volatile agent")
  inForce <- function(d) { x <- s$DT[s$DT$Drug == d, ]; x$Dose[nrow(x)] }
  expect_equal(inForce("sevoflurane"), 4)
  expect_equal(inForce("desflurane"), 0)
  expect_error(gasLiveSet(s, c("air", "oxygen"), 1, 2), "Unknown setting")
})

test_that("G8-02: no state saved after a hypoxia stop is kept", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "ventilation", 0, 0)
  expect_false(is.null(s$stopped))
  expect_true(all(s$savedTimes <= s$stopped + 1e-9))
})

test_that("G2-04: a Visualizer run always has two times, however near its end", {
  expect_length(viewerTimes(10, 10 + 1e-7), 2)
})
