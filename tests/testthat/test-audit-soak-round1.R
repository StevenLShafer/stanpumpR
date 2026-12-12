# Regression tests for the Connect Cloud soak audit, round 1 (2026-12-11).
# Each is red on soak build 1, the commit the three auditors read.

test_that("an event stays anchored to the start when the doses do (gemini F-02)", {
  # Gemini's reproduction: propofol at 0 and 30 entered in elapsed time, a
  # physiology event at t = 0, then Actual time and the Procedure start moved
  # to 08:00.  Switching the display does not rewrite a bare dose time
  # (rebaseDoseTimes() converts the unit, not the mode), so the doses are
  # still offsets from the start and stay where they are.  The event must
  # stay with them: it was never given a clock time to keep.
  elapsed <- c("0", "30")
  expect_equal(eventTimesForStart(0, "20:45", "08:00", doses = elapsed), 0)
  expect_equal(eventTimesForStart(0, "21:00", "08:00", doses = elapsed), 0)
  expect_equal(eventTimesForStart(0, "18:15", "08:00", doses = elapsed), 0)
  # the three figures it reported, which the unanchored rule still gives
  expect_equal(eventTimesForStart(0, "20:45", "08:00"), 765)
  expect_equal(eventTimesForStart(0, "21:00", "08:00"), 780)
  expect_equal(eventTimesForStart(0, "18:15", "08:00"), 615)
})

test_that("an event keeps its clock time when the doses are clock times (carbon 3, M2)", {
  # The audit this rule was built for: a dose typed as a clock time keeps its
  # wall clock when the start moves, and an event must move with it, or the
  # two part company in the other direction.
  clock <- c("08:00", "08:30")
  expect_equal(eventTimesForStart(60, "08:00", "08:30", doses = clock), 30)
  expect_equal(eventTimesForStart(c(60, 2000), "08:00", "10:00", doses = clock), c(1380, 2000))
})

test_that("a table with no dose times anchors its events", {
  expect_equal(eventTimesForStart(60, "08:00", "10:00", doses = character(0)), 60)
  expect_equal(eventTimesForStart(60, "08:00", "10:00", doses = c("", NA)), 60)
})

test_that("anchoring does not accumulate as a start is typed (carbon 4, H3)", {
  # The bug the clock rule fixed: every readable start typed on the way moved
  # the events again.  Anchored, nothing moves at all, which is the strongest
  # form of that guarantee.
  t <- 60
  for (s in c("0", "08", "08:3", "08:30")) {
    old <- if (s == "0") "20:45" else s
    t <- eventTimesForStart(t, old, s, doses = c("0", "30"))
  }
  expect_equal(t, 60)
})

test_that("a bare number is not read as a clock-typed dose", {
  expect_false(anyClockDoseTimes(c("0", "30", "1440")))
  expect_true(anyClockDoseTimes(c("0", "08:30")))
  expect_false(anyClockDoseTimes(character(0)))
  expect_false(anyClockDoseTimes(c(NA, "", "  ")))
})

test_that("a citation's surname does not link to a different person (gemini F-15)", {
  # The registry holds exactly one Lim, H. S. Lim (2013 haloperidol), and the
  # bare-surname rule read that as the only Lim in the world, so vilobelimab's
  # Lim EHT was linked to him.
  out <- helpLinkInvestigators("Lim EHT, et al. Intensive Care Med Exp 2023;11:37.",
                               context = "citation")
  expect_false(grepl("lim-h", out, fixed = TRUE))
})

test_that("the series a normalization is about is drawn (gemini F-06)", {
  # The app's own default plasma line is blank, so "Peak plasma" blanked
  # both curves and the panel drew nothing, with no message.
  peak <- setLinetypes("Peak plasma", "blank", "solid")
  expect_equal(peak$plasmaLinetype, "solid")
  expect_equal(peak$effectsiteLinetype, "blank")
  # a line type the user can see is kept as the user set it
  expect_equal(setLinetypes("Peak plasma", "dashed", "solid")$plasmaLinetype, "dashed")
  # and the same the other way round
  expect_equal(setLinetypes("Peak effect site", "solid", "blank")$effectsiteLinetype, "solid")
  expect_equal(setLinetypes("MEAC", "solid", "blank")$effectsiteLinetype, "solid")
  # not under "none", where both lines are the user's to blank
  expect_equal(setLinetypes("none", "blank", "solid")$plasmaLinetype, "blank")
  expect_equal(setLinetypes("none", "solid", "blank")$effectsiteLinetype, "blank")
  # no normalization draws something: neither curve is blank in both
  for (n in c("Peak plasma", "Peak effect site", "MEAC")) {
    lt <- setLinetypes(n, "blank", "blank")
    expect_false(identical(lt$plasmaLinetype, "blank") &&
                 identical(lt$effectsiteLinetype, "blank"))
  }
})
