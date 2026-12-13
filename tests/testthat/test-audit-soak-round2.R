# Round 2 of the Connect Cloud soak audit (2026-12-12), of soak build 2.
# The findings each auditor reported, and the rules the fixes keep.  Nothing
# here was written before the finding was reproduced.

# --- The Procedure start, typed one character at a time -----------------------
#
# Found independently by ALL THREE auditors, which is the strongest signal the
# round produced: ChatGPT "21:00" -> typed "20:30" -> saved "20:03" (3 of 3
# trials), Devin "09:30" -> "09:03" (2 of 4 human-speed trials), Gemini
# "10:30" -> "10:03" with the intermediate strings "10:031", "10:03", "10:303"
# seen in the box.  The cause is in procedureStartTidied()'s comment.
#
# The faithful test is to type: the browser's text binding sends each
# keystroke, the server's answer replaces the whole value, and the caret lands
# at the end, so whatever the user types next is appended to the server's
# answer rather than to their own entry.
typeProcedureStart <- function(target, tidy = procedureStartTidied) {
  box <- ""
  for (ch in strsplit(target, "", fixed = TRUE)[[1]]) {
    box <- paste0(box, ch)
    answer <- tidy(box)
    if (!is.null(answer)) box <- answer
  }
  box
}

test_that("a clock time typed one character at a time reads as what was typed", {
  for (target in c("10:30", "20:30", "09:30", "08:32", "14:00", "1000",
                   "8:00", "8:30", "2:30 pm", "8.00", "0830")) {
    box <- typeProcedureStart(target)
    expect_equal(referenceMinutes(box), referenceMinutes(target),
                 info = paste0("typed ", target, ", box holds ", box))
  }
})

test_that("the keystroke the three auditors lost is left alone", {
  # The fourth keystroke of "10:30".  hourMinute() reads it as a complete
  # 10:03, which is why the old write-back answered it.
  expect_equal(hourMinute("10:3"), 603)
  expect_true(isValidReferenceTime("10:3"))
  expect_null(procedureStartTidied("10:3"))
  expect_null(procedureStartTidied("20:3"))
  expect_null(procedureStartTidied("09:3"))
  # And the bare-digit form, which was an hour out mid-entry
  expect_equal(hourMinute("100"), 60)
  expect_null(procedureStartTidied("100"))
  expect_null(procedureStartTidied("1000"))
})

test_that("only a single-digit hour with two minutes is tidied", {
  expect_equal(procedureStartTidied("8:00"), "08:00")
  expect_equal(procedureStartTidied("9:05"), "09:05")
  expect_equal(procedureStartTidied(" 8:30 "), "08:30")
  # Already canonical: nothing to write, so nothing is written
  expect_null(procedureStartTidied("08:00"))
  expect_null(procedureStartTidied("10:30"))
  # Forms that could each be the prefix of a different time
  expect_null(procedureStartTidied("8.00"))
  expect_null(procedureStartTidied("8h00"))
  expect_null(procedureStartTidied("2:30 pm"))
  # Not a time at all
  expect_null(procedureStartTidied(""))
  expect_null(procedureStartTidied("abc"))
  expect_null(procedureStartTidied("8:99"))
  expect_null(procedureStartTidied(NULL))
  expect_null(procedureStartTidied(NA))
})

test_that("the plot does not write into the Procedure start", {
  # The write-back lived in simulationPlotRetval() until 2026-12-12.  A plot
  # reactive that writes into an input writes into it on every redraw, which
  # is what put the server's answer into a box the user was typing in, and is
  # also the shape of Gemini's R2-01 (the start flickering back to the
  # client's own clock on a plot click).
  # R/ is not in the installed package, so this one runs only from a source
  # checkout (devtools::test()) and skips under R CMD check, as
  # test-agent-docs.R and test-workflow-security.R do.
  file <- testthat::test_path("..", "..", "R", "app_server.R")
  if (!file.exists(file)) skip("no R/app_server.R (not a source checkout)")
  src <- readLines(file, warn = FALSE)
  plotStart <- grep("^  simulationPlotRetval <- ", src)
  expect_length(plotStart, 1)
  plotEnd <- grep('name = "simulationPlotRetval\\(\\) reactive"', src)
  plotEnd <- plotEnd[plotEnd > plotStart][1]
  expect_true(!is.na(plotEnd))
  body <- src[plotStart:plotEnd]
  # Reading referenceTime() for the axis labels is the point of it; writing
  # the input is what must not happen here.
  expect_false(any(grepl('update[A-Za-z]*Input\\(\\s*session\\s*,\\s*"referenceTime"',
                         body)),
               info = "the plot reactive writes the Procedure start input")
  # Nor anywhere else in the file but the two observers that own it: the
  # client's clock at startup, and the tidy.
  writes <- grep('update[A-Za-z]*Input\\(session, "referenceTime"', src)
  expect_length(writes, 2)
})

# --- Both curve line types blank ----------------------------------------------
#
# Reported by two auditors (Devin finding 3, Gemini R2-07).  Round 1 decided
# that under no normalization both lines are the user's to blank, so the fix
# is not to force a line but to say why the panels are empty.
test_that("blanking both line types says why the plot is empty", {
  skip_if_not_installed("shiny")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig, add = TRUE)
  inputs <- list(
    timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00",
    maximum = "180", plotWidth = 800, yaxisHeight = 200,
    plasmaLinetype = "solid", effectsiteLinetype = "solid",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1",
    age = 40, ageUnit = "1", sex = "male", showThreshold = FALSE,
    normalization = "none", typical = "Range", logY = FALSE)
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    session$env$setDoseTable(
      data.frame(Drug = "propofol", Time = "0", Dose = "100", Units = "mg",
                 stringsAsFactors = FALSE),
      timeFormat("minutes", "relative"))
    session$flushReact()
    expect_null(session$env$blankLinesNotice())
    # One blank is still a drawn curve
    session$setInputs(plasmaLinetype = "blank")
    expect_null(session$env$blankLinesNotice())
    # Both blank draws nothing, and must say so
    session$setInputs(effectsiteLinetype = "blank")
    expect_equal(session$env$blankLinesNotice(), BLANK_LINES_MESSAGE)
    # A normalization draws its own series whatever the user chose (round 1),
    # so there is nothing to explain
    session$setInputs(normalization = "Peak plasma")
    expect_null(session$env$blankLinesNotice())
  })
})

# --- The previous paper's report goes when the next review starts -------------
#
# ChatGPT's round-1 finding 6, confirmed with evidence in its round-2 report:
# after starting a second review the page said "Claude is reading the paper"
# while the report on screen still began with the FIRST paper's title, and
# that report's download links still worked.  So the findings of one paper
# read as the findings of another, and the file saved then was the earlier
# manuscript's.  Nothing of a paper outlives its own review in this tab.
# Run the event loop until a review's promise settles and its observers run.
# A local copy: test-paper-review-privacy.R's settle() is that file's own, so
# this file run on its own does not see it.
settleRound2 <- function(session) {
  for (i in 1:200) {
    later::run_now(0.01)
    session$flushReact()
    if (later::loop_empty()) break
  }
}

test_that("starting a review drops the previous paper's report and its downloads", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("promises")
  dir <- file.path(tempdir(), shinyUploadDirName())
  dir.create(dir, showWarnings = FALSE)
  path <- file.path(dir, "0.pdf")
  writeBin(c(charToRaw("%PDF-1.7\n"), as.raw(1:50)), path)
  second <- file.path(dir, "1.pdf")
  writeBin(c(charToRaw("%PDF-1.7\n"), as.raw(51:90)), second)
  calls <- 0
  resolveSecond <- NULL
  testthat::local_mocked_bindings(
    paperReviewApiKey = function(sessionKey = NULL, ...) sessionKey %or% "operator-key",
    paperReviewSharedKeyAdmit = function(...) promises::promise_resolve(TRUE),
    paperReviewUsageReport = function(record, ...) invisible(record),
    paperReviewExtractAsync = function(pdf, supplement = NULL, key, ..., effort, onJob = NULL) {
      calls <<- calls + 1
      # The first paper answers; the second is still being read, which is the
      # state the report of the first was visible in.
      if (calls == 1)
        promises::promise_resolve(list(extraction = paperReviewExample(), usage = list()))
      else
        # Held open so the assertions below run while it is still reading;
        # resolved at the end, so the session is not torn down with an
        # unsettled promise.
        promises::promise(function(resolve, reject) resolveSecond <<- resolve)
    })
  shiny::testServer(paperReviewServer, {
    session$setInputs(manuscript = list(name = "first.pdf", size = 59,
                                        type = "application/pdf", datapath = path),
                      consent = TRUE)
    session$setInputs(review = 1)
    settleRound2(session)
    expect_equal(calls, 1)
    expect_false(is.null(review()))
    expect_true(exists("review", envir = store))

    # A second paper is uploaded and sent.  While it is being read the first
    # paper's report must be gone, so that nothing on screen and nothing
    # downloadable belongs to a paper other than the one being read.
    session$setInputs(manuscript = list(name = "second.pdf", size = 49,
                                        type = "application/pdf", datapath = second),
                      consent = TRUE)
    session$setInputs(review = 1)
    session$flushReact()
    expect_equal(calls, 2)
    expect_true(reviewing())
    expect_null(review())
    expect_false(exists("review", envir = store))

    # The second paper answers: its own report appears, and it is the only
    # one there.
    resolveSecond(list(extraction = paperReviewExample(), usage = list()))
    settleRound2(session)
    expect_false(is.null(review()))
  })
})
