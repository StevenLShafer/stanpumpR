# GasEngineR's session (R/gasEngineLive.R): the real-time gas simulator,
# whose machine-screen settings are dose-table rows at the time shown and
# whose runs resume from saved engine states (Steven L. Shafer, 2026-12-07).

test_that("a session starts ventilated on air, with every flowmeter and vaporizer on the machine", {
  s <- gasLiveNew()
  x <- gasLiveStart(s)
  expect_equal(x$kind, "load")
  expect_equal(range(x$run$t), c(0, 60 * GAS_LIVE_HORIZON))
  expect_equal(x$run$live, list(top = 8, flow = 10 * 4 * x$run$mac))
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

test_that("another agent opened is drawn from the start; physiology resumes from the time shown", {
  s <- gasLiveNew()
  gasLiveStart(s)
  gasLiveSet(s, "sevoflurane", 2, 3)
  d <- gasLiveSet(s, "desflurane", 6, 5)
  expect_equal(d$kind, "load")
  expect_equal(d$seek, 5)
  expect_equal(d$run$drug, "desflurane")
  expect_equal(s$agent, "desflurane")
  # A physiology event extends the run from the time shown, nothing before
  # it changing
  p1 <- gasLivePhysiology(s, c(temperature = 34), 7)
  expect_equal(p1$kind, "extend")
  expect_equal(p1$from, 7)
  p2 <- gasLivePhysiology(s, c(temperature = 33), 9)
  expect_equal(p2$kind, "extend")
  expect_equal(p2$from, 9)
  expect_equal(nrow(s$events), 2)
  # A change of cardiac output splits the vessel-rich group: the engine
  # starts again, and the whole run is replaced
  p3 <- gasLivePhysiology(s, c(temperature = 33, cardiac = 0.5), 11)
  expect_equal(p3$from, 0)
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

test_that("the app's server starts the case, takes the machine's settings and sends the runs", {
  shiny::testServer(gasEngineServer, {
    sent <- list()
    session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
    session$setInputs(gasWeight = 70, gasAge = 40, gasHeight = 170, gasSex = "male", gasReady = 1)
    expect_equal(sent[[1]]$type, "gas-run")
    expect_equal(sent[[1]]$message$kind, "load")
    session$setInputs(gasControl = list(setting = "sevoflurane", value = 2, time = 120))
    expect_equal(sent[[2]]$message$kind, "extend")
    session$setInputs(gasMore = sent[[2]]$message$run$t[length(sent[[2]]$message$run$t)])
    expect_equal(sent[[3]]$message$kind, "extend")
  })
})
