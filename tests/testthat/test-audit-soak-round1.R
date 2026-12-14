# Regression tests for the Connect Cloud soak audit, round 1 (2026-12-11).
# Each is red on soak build 1, the commit the three auditors read.

# EVERYTHING IN stanpumpR IS ELAPSED TIME FROM 0 (Steven L. Shafer,
# 2026-12-14): "never, ever, ever should the program think that doses, events,
# or physiological changes as happening at fixed time."  The five tests that
# stood here pinned the anchoring of 2026-12-12 -- a dose typed as a clock
# time kept its wall clock when the Procedure start moved, and the events were
# moved to keep step -- which that ruling reverses.  What replaces them is the
# stronger guarantee: a change of the start moves NOTHING.

test_that("a change of the Procedure start moves no event (gemini F-02)", {
  # Gemini's reproduction: a physiology event at t = 0, the Procedure start
  # then moved to 08:00 from each of three times.  It reported the event
  # landing 765, 780 and 615 minutes away from the doses it belonged with.
  # Events are kept in minutes after the start, which is elapsed time
  # already, so under this rule nothing is done to them at all and the
  # finding cannot arise -- for any start, any event, and whatever the doses
  # were typed as.
  expect_false(exists("eventTimesForStart"))
  expect_false(exists("anyClockDoseTimes"))
})

test_that("a clock dose keeps its elapsed time, not its wall clock (carbon 3, M2)", {
  # The audit the anchoring was built for was the two parting company.  They
  # cannot: the event does not move, and the dose's clock string is rewritten
  # so that the elapsed time it stands for is unchanged.
  fmt <- c(unit = "minutes", mode = "clock")
  before <- c("08:00", "08:30", "60")
  after <- rebaseDoseTimesForStart(before, "08:00", "08:30", fmt)
  expect_equal(after, c("08:30", "09:00", "60"))
  expect_equal(displayTimeToMinutes(after, "08:30", "minutes"),
               displayTimeToMinutes(before, "08:00", "minutes"))
  # two hours on, and the bare number -- already elapsed -- is untouched
  expect_equal(displayTimeToMinutes(rebaseDoseTimesForStart(before, "08:00", "10:00", fmt),
                                    "10:00", "minutes"),
               c(0, 30, 60))
})

test_that("a bare number and an elapsed display are left alone", {
  fmt <- c(unit = "minutes", mode = "clock")
  expect_equal(rebaseDoseTimesForStart(c("0", "30", "1440"), "08:00", "10:00", fmt),
               c("0", "30", "1440"))
  # nothing is touched while the Time Display is elapsed, whatever it holds
  expect_equal(rebaseDoseTimesForStart(c("08:00", "30"), "08:00", "10:00",
                                       c(unit = "minutes", mode = "relative")),
               c("08:00", "30"))
  expect_equal(rebaseDoseTimesForStart(character(0), "08:00", "10:00", fmt), character(0))
  expect_equal(rebaseDoseTimesForStart(c(NA, "", "  "), "08:00", "10:00", fmt),
               as.character(c(NA, "", "  ")))
})

test_that("nothing accumulates as a start is typed (carbon 4, H3)", {
  # The bug the clock rule was built to fix: every readable start typed on
  # the way moved the events again, and typing ratcheted them days ahead.
  # The elapsed times are the invariant now, so each keystroke leaves them
  # exactly where they were.
  fmt <- c(unit = "minutes", mode = "clock")
  times <- c("20:45", "21:15", "60")
  elapsed <- displayTimeToMinutes(times, "20:45", "minutes")
  old <- "20:45"
  for (s in c("08", "08:3", "08:30")) {
    # The observer returns before it advances lastProcedureStart, so an
    # unreadable value on the way is not taken as the base of the next
    # rebase.  That guard is load-bearing: advancing through "08" and then
    # rebasing "20:45" from "08:3" put it at 21:12.
    if (!isValidReferenceTime(s)) next
    times <- rebaseDoseTimesForStart(times, old, s, fmt)
    old <- s
  }
  expect_equal(displayTimeToMinutes(times, "08:30", "minutes"), elapsed)
  # and the base an unreadable start would have given is refused outright
  expect_false(isValidReferenceTime("08"))
  expect_equal(rebaseDoseTimesForStart(c("20:45", "60"), "20:45", "08", fmt),
               c("20:45", "60"))
  expect_equal(rebaseDoseTimesForStart(c("20:45", "60"), "", "08:30", fmt),
               c("20:45", "60"))
})

test_that("moving the start and moving it back leaves every row as it was", {
  fmt <- c(unit = "minutes", mode = "clock")
  before <- c("08:00", "08:30", "23:59", "60", "")
  there <- rebaseDoseTimesForStart(before, "08:00", "17:20", fmt)
  back <- rebaseDoseTimesForStart(there, "17:20", "08:00", fmt)
  expect_equal(back, before)
})

test_that("a citation's surname does not link to a different person (gemini F-15)", {
  # The registry holds exactly one Lim, H. S. Lim (2013 haloperidol), and the
  # bare-surname rule read that as the only Lim in the world, so vilobelimab's
  # Lim EHT was linked to him.  The string is the citation as
  # R/drugs_vilobelimab.R writes it: initials, a SPACE, then "et al." -- this
  # test's first version paraphrased it with a comma after the initials, which
  # the rule caught while every real citation went on misattributing (Devin's
  # round-2 audit, finding 1).
  out <- helpLinkInvestigators("Lim EHT et al., Intensive Care Med Exp 2023;11:37.",
                               context = "citation")
  expect_false(grepl("lim-h", out, fixed = TRUE))
  # the comma form too
  expect_false(grepl("lim-h", helpLinkInvestigators(
    "Lim EHT, et al. Intensive Care Med Exp 2023;11:37.",
    context = "citation"), fixed = TRUE))
})

test_that("the six misattributed citations of devin's round 2 do not link", {
  # Each is the citation as its drug file writes it, surname then another
  # author's initials then "et al.", and each linked to the registry's only
  # holder of that surname.
  wrong <- list(
    c("Li Y et al., Clin Pharmacokinet 2024;63:1597-1608", "li-l"),
    c("Koh A et al., J Clin Pharmacol 2019;59:532-540", "koh-j"),
    c("Lee HS et al., Br J Clin Pharmacol 2002;54:31-37", "lee-s"),
    c("Simon N et al., Eur J Clin Pharmacol 2016;72:423-430", "simon-m"),
    c("Sun K et al., CPT Pharmacometrics Syst Pharmacol 2025;14:1346-1358", "sun-l"),
    c("Xu N et al., Antimicrob Agents Chemother 2026;70:e01277-25", "xu-j")
  )
  for (w in wrong) {
    out <- helpLinkInvestigators(w[[1]], context = "citation")
    expect_false(grepl(w[[2]], out, fixed = TRUE),
                 info = paste(w[[1]], "->", w[[2]]))
  }
  # and the author's own initials still link to the author
  expect_true(grepl("eleveld-d", helpLinkInvestigators(
    "Eleveld DJ et al., Br J Anaesth 2018;120:942-959",
    context = "citation"), fixed = TRUE))
  expect_true(grepl("struys-m", helpLinkInvestigators(
    "Struys MMRF et al., Anesthesiology 2000", context = "citation"),
    fixed = TRUE))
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

# --- The Procedure start, in the running server -----------------------------

test_that("moving the Procedure start moves no event and no dose (Shafer, 2026-12-14)", {
  # "Everything is elapsed time from 0."  Both halves in one server: the
  # events are left exactly as they are, and the committed dose table's clock
  # strings are rewritten so that the elapsed time each stands for does not
  # change.  Under the anchoring this replaced, the event moved from 60 to 90
  # and the dose kept 08:00, which meant -30.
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
    session$env$setDoseTable(
      data.frame(Drug = c("propofol", "propofol"), Time = c("08:00", "30"),
                 Dose = c("1", "1"), Units = c("mg", "mg"),
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    eventTable(data.frame(Time = 60, Event = "Intubation", stringsAsFactors = FALSE))
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # the event is untouched
    expect_equal(eventTable()$Time, 60)
    # the clock dose now shows 07:30 -- the same elapsed 0 -- and the dose
    # typed as an offset is left alone
    expect_equal(as.character(doseTable()$Time), c("07:30", "30"))
    expect_equal(displayTimeToMinutes(doseTable()$Time, "07:30", "minutes"), c(0, 30))
    # and back again, with nothing having drifted
    session$setInputs(referenceTime = "08:00")
    session$flushReact()
    expect_equal(as.character(doseTable()$Time), c("08:00", "30"))
    expect_equal(eventTable()$Time, 60)
  })
})

# --- Devin's review of PR 1329: four leaks of one root ----------------------
# The dose table keeps its times as the strings the user typed, so the rule is
# held by rewriting them.  Each of these is a place the rewrite had to reach
# and did not.  They are what the structural change -- storing elapsed minutes
# and converting only at the grid's boundaries -- would make impossible.

bayesInputs <- list(
  timeUnits = "minutes", timeMode = "clock", referenceTime = "08:00",
  maximum = "1440", plotWidth = 800, yaxisHeight = 200,
  plasmaLinetype = "blank", effectsiteLinetype = "solid",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1",
  age = 40, ageUnit = "1", sex = "male", showThreshold = FALSE,
  normalization = "none", typical = "Range", logY = FALSE)

test_that("the committed table is rebased even while the grid holds unapplied edits", {
  # The committed table is what the plot and a copied link read
  # (doseTableClean()).  Leaving it alone left its clock strings to be read
  # against the NEW start, so every applied dose moved while the draft stayed
  # put: an applied 08:30 read as 60 minutes instead of 30.
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    expect_equal(displayTimeToMinutes(doseTable()$Time, "08:00", "minutes"), 30)
    # an edit typed into the grid and not applied
    session$env$doseTableHistory()$do(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "2", Units = "mg",
                 stringsAsFactors = FALSE))
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # the applied dose keeps its elapsed 30 minutes, which is the rule
    expect_equal(as.character(doseTable()$Time), "08:00")
    expect_equal(displayTimeToMinutes(doseTable()$Time, "07:30", "minutes"), 30)
    # and the unapplied edit is still there, rebased with it
    draft <- session$env$doseTableDraft()
    expect_equal(as.character(draft$Dose), "2")
    expect_equal(displayTimeToMinutes(draft$Time, "07:30", "minutes"), 30)
  })
})

test_that("a measured level keeps its interval from the dose", {
  # The levels are kept as the text that was typed, so a clock time was read
  # against the new start while the doses no longer moved: an 08:00 dose and
  # an 08:30 level, with the start moved to 07:30, put the level at 60
  # minutes after a dose still at 0.
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "08:00", Dose = "100", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    session$env$bayes$restore(
      data.frame(Drug = "propofol", Time = 30, Concentration = 2,
                 stringsAsFactors = FALSE))
    session$flushReact()
    expect_equal(session$env$bayes$observations()$Time, 30)
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # the dose did not move, so neither may the level
    expect_equal(displayTimeToMinutes(doseTable()$Time, "07:30", "minutes"), 0)
    expect_equal(session$env$bayes$observations()$Time, 30)
  })
})

test_that("an undone clock time does not come back meaning something else", {
  # The history is cleared for every real change of start in clock format,
  # not only one that rewrote the current draft: with the current tables
  # holding only offsets, a clock time in the redo stack survived and Apply
  # then scheduled it at the wrong elapsed time.
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "0", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    # a clock time typed, then undone: the draft is back to offsets only
    session$env$doseTableHistory()$do(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE))
    session$env$doseTableHistory()$undo()
    session$flushReact()
    expect_true(session$env$doseTableHistory()$can_redo)
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    expect_false(session$env$doseTableHistory()$can_redo)
    expect_false(session$env$doseTableHistory()$can_undo)
  })
})

test_that("an edit drawn under the old start cannot put the old times back", {
  # The grid keeps the time-format stamp the server sent and echoes it back
  # without reading it, so the stamp now carries the Procedure start the row
  # was drawn against.  Without it, an edit committed in the moment between a
  # change of start and the rebased draft arriving carried the OLD clock
  # strings past the format check -- the unit and mode had not changed -- and
  # Apply moved those doses (CodeRabbit on PR 1329).
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # the grid, still showing the old rendering, commits an edit to the dose
    stale <- data.frame(Drug = "propofol", Time = "08:30", Dose = "2", Units = "mg",
                        stringsAsFactors = FALSE)
    session$env$storeGridEdit(stale, timeFormat("minutes", "clock"), "08:00")
    session$flushReact()
    draft <- session$env$doseTableDraft()
    # the edit is kept and its time re-rendered, so the dose has not moved
    expect_equal(as.character(draft$Dose[1]), "2")
    expect_equal(as.character(draft$Time[1]), "08:00")
    expect_equal(displayTimeToMinutes(draft$Time[1], "07:30", "minutes"), 30)
  })
})

test_that("an emptied Procedure start does not strip the stamp's reference", {
  # The rows are stamped with the start they were RENDERED against, which is
  # the last readable one.  Stamping them with the box's current contents left
  # the grid showing clock strings under a stamp that named no start, so an
  # edit committed after the start was set again carried no reference, skipped
  # the re-rendering, and Apply read 08:30 as 60 minutes instead of 30
  # (CodeRabbit on PR 1329).
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    # the start is emptied, then set to a new value
    session$setInputs(referenceTime = "")
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # an edit drawn while the box was empty still names the start its rows
    # were rendered against
    stale <- data.frame(Drug = "propofol", Time = "08:30", Dose = "3", Units = "mg",
                        stringsAsFactors = FALSE)
    session$env$storeGridEdit(stale, timeFormat("minutes", "clock"), "08:00")
    session$flushReact()
    draft <- session$env$doseTableDraft()
    expect_equal(as.character(draft$Dose[1]), "3")
    expect_equal(displayTimeToMinutes(draft$Time[1], "07:30", "minutes"), 30)
  })
})

test_that("an edit committed while the start is blank is still re-rendered", {
  # Both ends of the stamp use the last READABLE start.  Rebasing towards the
  # box's current contents was skipped while it was blank, the stale string
  # was stored, and setting the start back to the value lastProcedureStart
  # already held left the observer nothing to do -- so the dose kept a time
  # that meant something else (CodeRabbit on PR 1329).
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, bayesInputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "08:30", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    # the start is cleared, and an edit arrives from the grid as it was
    # before the rebased rows reached it
    session$setInputs(referenceTime = "")
    session$flushReact()
    stale <- data.frame(Drug = "propofol", Time = "08:30", Dose = "4", Units = "mg",
                        stringsAsFactors = FALSE)
    session$env$storeGridEdit(stale, timeFormat("minutes", "clock"), "08:00")
    session$flushReact()
    # and the start is put back to what it already was
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    draft <- session$env$doseTableDraft()
    expect_equal(as.character(draft$Dose[1]), "4")
    expect_equal(displayTimeToMinutes(draft$Time[1], "07:30", "minutes"), 30)
  })
})

test_that("the grid stamp carries the start only where a start is shown", {
  clock <- doseGridRowsMessage(data.frame(Drug = "propofol", Time = "08:00", Dose = "1",
                                          Units = "mg", stringsAsFactors = FALSE),
                               timeFormat("minutes", "clock"), 0, "08:00")
  expect_equal(clock$timeFormat, "minutes/clock/08:00")
  read <- doseGridValue(list(rows = list(c("propofol", "08:00", "1", "mg")),
                             timeFormat = clock$timeFormat, seq = 1))
  expect_equal(read$format, timeFormat("minutes", "clock"))
  expect_equal(read$reference, "08:00")
  # an elapsed display, and an older page that sends two parts, are unchanged
  elapsed <- doseGridRowsMessage(data.frame(Drug = "propofol", Time = "30", Dose = "1",
                                            Units = "mg", stringsAsFactors = FALSE),
                                 timeFormat("minutes", "relative"), 0, "08:00")
  expect_equal(elapsed$timeFormat, "minutes/relative")
  old <- doseGridValue(list(rows = list(c("propofol", "08:00", "1", "mg")),
                            timeFormat = "minutes/clock", seq = 1))
  expect_equal(old$format, timeFormat("minutes", "clock"))
  expect_null(old$reference)
})

test_that("an unapplied grid edit is rebased and not discarded", {
  # A write to doseTable() makes the draft the committed table, so rebasing
  # the committed table while the grid holds unapplied edits would throw the
  # user's typing away.  The draft is rebased instead, so Apply commits times
  # whose elapsed values never moved.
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
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "0", Dose = "1", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "clock"))
    session$flushReact()
    session$env$doseTableHistory()$do(
      data.frame(Drug = c("propofol", "remifentanil"), Time = c("0", "09:00"),
                 Dose = c("1", "1"), Units = c("mg", "mcg"),
                 stringsAsFactors = FALSE))
    session$flushReact()
    session$setInputs(referenceTime = "07:30")
    session$flushReact()
    draft <- session$env$doseTableDraft()
    # the typed row is still there, and its elapsed 60 minutes is unchanged
    expect_equal(nrow(draft), 2)
    expect_equal(as.character(draft$Drug), c("propofol", "remifentanil"))
    expect_equal(as.character(draft$Time), c("0", "08:30"))
    expect_equal(displayTimeToMinutes(draft$Time, "07:30", "minutes"), c(0, 60))
  })
})
