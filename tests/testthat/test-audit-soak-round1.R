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

# --- Devin's review of PR 1269, each reproduced before it was fixed ---------

test_that("a surname before a scientific abbreviation still links", {
  # The lean body mass scenario's column headings are two investigators'
  # surnames in front of an abbreviation, and both lost their links when a
  # run of capitals alone was enough to refuse one.
  for (s in c("James LBM (kg)", "Al-Sallami FFM (kg)")) {
    for (ctx in c("prose", "citation")) {
      out <- helpLinkInvestigators(s, context = ctx)
      expect_true(grepl("investigator-link", out, fixed = TRUE),
                  info = paste(s, ctx))
    }
  }
  # and the citation it was built for is still refused, in both contexts,
  # because a drug page prints its model source as a citation and a narrative
  # may name the same paper in prose
  for (ctx in c("prose", "citation")) {
    out <- helpLinkInvestigators("Lim EHT, et al. Intensive Care Med Exp 2023;11:37.",
                                 context = ctx)
    expect_false(grepl("lim-h", out, fixed = TRUE), info = ctx)
  }
  # the right Lim still links
  expect_true(grepl("lim-h", helpLinkInvestigators("Lim HS, et al. 2013.",
                                                   context = "citation"), fixed = TRUE))
})

test_that("a drug with no effect site has no zero curve to normalise", {
  # mepivacaine has no effect site, so its effect-site column is NA at every
  # point; both series normalised to a peak effect site were coming back as
  # real zeros, which the plot draws as a flat line at 0% once the series a
  # normalisation is about is drawn whatever the line type.
  DT <- data.frame(Drug = "mepivacaine", Time = 0, Dose = 600, Units = "mg RA",
                   stringsAsFactors = FALSE)
  d <- simulateDrugsWithCovariates(DT, weight = 70, height = 170, age = 35,
                                   sex = "male", maximum = 480,
                                   events = eventTableInit,
                                   plotRecovery = FALSE)[["mepivacaine"]]
  expect_true(all(is.na(d$wide[["Effect Site"]])))
  site <- as.character(d$results$Site)
  for (st in c("CeNormCe", "CpNormCe")) {
    y <- d$results$Y[site == st]
    expect_true(length(y) > 0, info = st)
    expect_true(all(is.na(y)), info = st)
  }
  # the drug's own plasma curve, and its normalisation to its own peak, are
  # untouched: only what is normalised to a peak that does not exist is NA
  cp <- d$results$Y[site == "CpNormCp"]
  expect_true(length(cp) > 0)
  expect_true(any(cp > 0))
})

# --- CodeRabbit's review of PR 1269 ----------------------------------------

test_that("a clock dose anywhere in the table keeps the events on clock", {
  # the decision is about what the user has expressed, so one clock time is
  # enough wherever it sits among the doses
  expect_equal(eventTimesForStart(60, "08:00", "07:30", doses = c("0", "30", "08:00")), 90)
  expect_equal(eventTimesForStart(60, "08:00", "07:30", doses = c("08:00", "30")), 90)
  expect_equal(eventTimesForStart(60, "08:00", "07:30", doses = c("0", "30")), 60)
})

test_that("a clock dose typed but not applied still holds the events (CodeRabbit)", {
  # The grid keeps an edit in the draft until Apply, so a clock time already
  # typed was invisible to the decision: the events were anchored, Apply then
  # committed a dose that keeps its wall clock, and the two parted company.
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  inputs <- list(
    timeUnits = "minutes", timeMode = "clock", referenceTime = "08:00",
    maximum = "1440", plotWidth = 800, yaxisHeight = 200,
    plasmaLinetype = "blank", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1",
    age = 40, ageUnit = "1", sex = "male", showThreshold = FALSE,
    normalization = "none", typical = "Range", logY = FALSE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    # committed: a plain offset, so nothing here is a clock time
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "0", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    # typed into the grid and NOT applied: a clock time
    session$env$doseTableHistory()$do(
      data.frame(Drug = "propofol", Time = "08:00", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE))
    session$flushReact()
    eventTable(data.frame(Time = 60, Event = "Intubation",
                          stringsAsFactors = FALSE))
    session$setInputs(referenceTime = "07:30")
    # the dose the user typed keeps its wall clock, so the event must too:
    # 60 minutes after 08:00 is 90 minutes after 07:30
    expect_equal(eventTable()$Time, 90)
  })
})
