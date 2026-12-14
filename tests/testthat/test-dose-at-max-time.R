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
