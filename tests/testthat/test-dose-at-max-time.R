# A dose at exactly Max time is given (Steven L. Shafer, 2026-12-13: "A
# dose at Max time should be included in the max calculation.  The
# rationale is that the first dose for an intravenous drug is given at
# time 0, and time 0 is the max time.  Even 1 instant later is a lower
# concentration").  A bolus produces its peak at the instant it is given,
# which is why the plot opens at the post-dose value; the window's other
# end takes the same convention.

simTo <- function(dose, maximum = 1440, drug = "morphine")
  simulateDrugsWithCovariates(dose, eventTableInit, 70, 170, 35, "male",
                              maximum, FALSE)[[drug]]$wide

test_that("a bolus at the end is given, and the value there is the one after it", {
  at <- simTo(data.frame(Drug = "morphine", Time = c(0, 1440), Dose = c(10, 10),
                         Units = "mg", stringsAsFactors = FALSE))
  without <- simTo(data.frame(Drug = "morphine", Time = 0, Dose = 10,
                              Units = "mg", stringsAsFactors = FALSE))
  end <- tail(at$Plasma, 1)
  # The rise is at the right-hand edge: the point before it is the decay
  expect_gt(end, 100 * at$Plasma[nrow(at) - 1])
  expect_gt(end, 100 * tail(without$Plasma, 1))
  # ...and nothing of it is smeared backwards: at the instant before the
  # dose the curve is still the dose-free one.  Compared at the same TIME,
  # not the same row: a dose adds knots (its own time, and the instant
  # before it), so the two time lines differ.
  before <- at$Time[nrow(at) - 1]
  expect_lt(before, 1440)
  # 1e-4, not tighter: the dose-free curve is read between its own grid
  # points, and linear interpolation of an exponential is not exact.  The
  # dose would move this by a factor of a thousand, so the comparison is
  # nowhere near that fine.
  expect_equal(at$Plasma[nrow(at) - 1],
               suppressWarnings(stats::approx(without$Time, without$Plasma,
                                              xout = before)$y),
               tolerance = 1e-4)
})

test_that("a dose after the end is still ignored, which is what F20 fixed", {
  after <- simTo(data.frame(Drug = "morphine", Time = c(0, 1441), Dose = c(10, 10),
                            Units = "mg", stringsAsFactors = FALSE))
  without <- simTo(data.frame(Drug = "morphine", Time = 0, Dose = 10,
                              Units = "mg", stringsAsFactors = FALSE))
  expect_equal(tail(after$Plasma, 1), tail(without$Plasma, 1))
  # And the series still stops at the window's end, no knot past it
  expect_lte(max(after$Time), 1440)
})

test_that("the same rule on an extravascular route changes nothing visible", {
  # Shafer: "An oral dose needs absorption to happen, so the dose at time 0
  # returns a concentration of 0."  The dose is given; what is drawn at
  # that instant is the post-administration value, which is unchanged.
  at <- simTo(data.frame(Drug = "morphine", Time = c(0, 1440), Dose = c(30, 30),
                         Units = "mg PO", stringsAsFactors = FALSE))
  without <- simTo(data.frame(Drug = "morphine", Time = 0, Dose = 30,
                              Units = "mg PO", stringsAsFactors = FALSE))
  expect_equal(tail(at$Plasma, 1), tail(without$Plasma, 1))
})

test_that("the plot counts a dose at its end as given, not as beyond it", {
  c1 <- plotTimeCounts(c(0, 1440), numeric(0), 1440)
  expect_equal(unname(c1$beyond[["doses"]]), 0L)
  expect_equal(c1$atEnd, 1L)

  c2 <- plotTimeCounts(c(0, 1441), numeric(0), 1440)
  expect_equal(unname(c2$beyond[["doses"]]), 1L)
  expect_equal(c2$atEnd, 0L)

  # An event at the end is still beyond it: its segment has no time to run
  c3 <- plotTimeCounts(numeric(0), 1440, 1440)
  expect_equal(unname(c3$beyond[["events"]]), 1L)

  # Untrusted input: the dose table holds text, and an unreadable time is
  # neither at the end nor beyond it
  c4 <- plotTimeCounts(c("0", "1440", "", "later", NA), c("1440"), 1440)
  expect_equal(c4$atEnd, 1L)
  expect_equal(unname(c4$beyond[["doses"]]), 0L)
  expect_equal(unname(c4$beyond[["events"]]), 1L)
  for (bad in list(NA, Inf, NULL, "x", c(1, 2)))
    expect_equal(plotTimeCounts(c(0, 1440), numeric(0), bad)$atEnd, 0L)
})

# ---------------------------------------------------------------------------
# What the inclusive boundary had to be made consistent with
# ---------------------------------------------------------------------------
# Four reviews of PR 1305 found places that still read the boundary the old
# way, so the same regimen differed depending on how it was entered.  Each was
# reproduced before it was fixed.

test_that("a generated repeat on the boundary is given, as a typed dose is", {
  # Devin found the two disagreed, and Shafer chose to leave the sliver
  # (2026-12-13): a repeat landing exactly on the window's end is given, drawn
  # as a few pixels of vertical rise, because the instantly-mixed model is
  # itself false at the instant of a bolus and a few pixels assert only that a
  # dose was given.
  expect_equal(sequenceRepeats(0, Inf, 240, 240), 240)
  expect_equal(sequenceRepeats(0, Inf, 240, 241), 240)
  expect_equal(sequenceRepeats(0, Inf, 240, 480), c(240, 480))
  expect_equal(sequenceRepeats(0, Inf, 240, 239), numeric(0))
  # The row that ends a schedule is a STRICT cutoff either way: a regimen
  # change at 240 must not give both its own dose and the repeat there
  expect_equal(sequenceRepeats(0, 240, 240, 480), numeric(0))
  expect_equal(sequenceRepeats(0, 480, 240, 480), 240)
  expect_equal(sequenceRepeats(0, 1000, 240, 240), 240)
})

test_that("a schedule ending on the boundary matches the doses typed by hand", {
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  run <- function(DT) {
    out <- simulateDrugsWithCovariates(DT, noEvents, weight = 70, height = 170,
                                      age = 50, sex = "male", maximum = 240,
                                      plotRecovery = FALSE)
    w <- out[["morphine"]]$wide
    w$Plasma[[length(w$Plasma)]]
  }
  scheduled <- data.frame(Drug = "morphine", Time = 0, Dose = 10,
                          Units = "mg q4h", stringsAsFactors = FALSE)
  byHand <- data.frame(Drug = "morphine", Time = c(0, 240), Dose = 10,
                       Units = "mg", stringsAsFactors = FALSE)
  expect_equal(run(scheduled), run(byHand), tolerance = 1e-8)
  # ... and both show the second dose, well above the decay from the first
  expect_gt(run(scheduled), 0.4)
})

test_that("a duration and a dose time given as the same number are the same minute", {
  # Devin: duration 0.48 hours multiplied to 28.799999999999997 while a dose
  # at 0.48 hours rounded to 28.8, so the dose read as later than the
  # simulation and was dropped
  expect_equal(minutesInUnit(0.48, "hours"), 28.8)
  expect_identical(minutesInUnit(0.48, "hours"),
                   displayTimeToMinutes("0.48", REFERENCE_TIME_NONE, "hours"))
  expect_identical(minutesInUnit(180, "minutes"), 180)
  req <- list(patient = list(age = 50, weight = 70, height = 170, sex = "male"),
              doses = list(list(Drug = "morphine", Time = 0.48, Dose = 10, Units = "mg")),
              duration = 0.48, timeUnit = "hours")
  out <- apiSimulate(req)
  expect_true(all(out$doses$Simulated))
  expect_false(any(grepl("after the end", unlist(out$warnings), fixed = TRUE)))
})

test_that("the API's last sample is the endpoint, so the series and the peak agree", {
  # Devin: the last grid point fell a few 1e-15 below the endpoint, on the
  # wrong side of a dose given there, so the series ended pre-dose while the
  # reported peak was post-dose
  req <- list(patient = list(age = 50, weight = 70, height = 170, sex = "male"),
              doses = list(list(Drug = "morphine", Time = 9.9, Dose = 10, Units = "mg")),
              duration = 9.9, timeUnit = "minutes", output = list(interval = 3.3))
  out <- apiSimulate(req)
  ts <- out$timeseries
  expect_identical(ts$Time[[length(ts$Time)]], 9.9)
  plasma <- ts[[grep("Plasma", names(ts), value = TRUE)[[1]]]]
  expect_equal(plasma[[length(plasma)]], out$drugs$PeakPlasma[[1]], tolerance = 1e-8)
  expect_gt(plasma[[length(plasma)]], 0.4)
})

test_that("the endpoint notice does not speak over a simulation that stopped early", {
  # CodeRabbit: with a hypoxia stop every simulation runs only to
  # simulationMaximum(), so a row at the plot's end is not simulated and the
  # notice would contradict the hypoxia notice.  A source check, app_server()'s
  # observers not being reachable from testServer() here.
  # The sources are not in the installed package, so this skips under
  # R CMD check, as every other source-reading test here does -- without
  # the guard the read ERRORS there and reddens the required check
  # (CodeRabbit on PR 1312, which would have caught it on three branches)
  f <- "../../R/app_server.R"
  if (!file.exists(f)) skip("package source not available")
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  observer <- regmatches(src, regexpr("doseAtPlotEnd.*?duration = NULL", src))[[1]]
  expect_true(nzchar(observer))
  guard <- substr(src, 1, regexpr("doseAtPlotEnd", src)[[1]])
  tail <- substr(guard, max(1, nchar(guard) - 1200), nchar(guard))
  expect_true(grepl("hypoxiaStop()", tail, fixed = TRUE))
  expect_true(grepl("plotMaximum()", tail, fixed = TRUE))
})
