# The plot's lengthening rule must never see a dose the PROGRAM generated, only
# a time the user typed.  If it saw a generated repeat, lengthening the plot
# would admit another repeat, which would lengthen it again: Steven L. Shafer,
# 2026-12-13, "generated repeats must not automatically expand the X axis,
# which simply adds more repeats and causes endless cycling".
#
# That holds today, and holds by construction rather than by a check: the
# repeats are made inside simCpCe() and never enter the editable dose table,
# and app_server() takes maxTime from doseTableClean() and eventTableClean().
# These tests exist so that a change which materialised a schedule into the
# table -- the one way to open the loop -- fails here instead of in use.

test_that("the lengthening is a fixed point: a second pass does not move it", {
  typed <- c(0, 13 * 60)                       # a q4h row at 0, a dose at 13 h
  maxTime <- max(typed)
  first <- lengthenedPlot(13 * 60, maxTime, "hours", 0)
  expect_false(is.null(first))
  expect_equal(first$plotMaximum, 15 * 60)
  # the app's maxTime does not move, so the rule gives the same answer again
  again <- lengthenedPlot(13 * 60, maxTime, "hours", 0)
  expect_equal(again$plotMaximum, first$plotMaximum)
  # ... and asking it at its OWN answer asks for no more
  expect_null(lengthenedPlot(first$plotMaximum, maxTime, "hours", 0))
})

test_that("a repeat generated inside the lengthened window is not a typed time", {
  DT <- data.frame(Drug = "morphine", Time = c(0, 13 * 60), Dose = c(10, 10),
                   Units = c("mg q4h", "mg"), stringsAsFactors = FALSE)
  lengthened <- lengthenedPlot(13 * 60, max(as.numeric(DT$Time)), "hours", 0)$plotMaximum
  sc <- expandScheduledDoses(DT, maximum = lengthened)
  reps <- as.numeric(sc$scheduled$Time)
  expect_true(length(reps) > 0)
  # The repeats are returned for export and simulation; they are NOT rows of
  # the table the lengthening reads
  expect_false(any(reps %in% as.numeric(DT$Time)))
  # Were they read, the rule would run away; this records what it would do
  runaway <- lengthenedPlot(13 * 60, max(reps), "hours", 0)
  expect_true(is.null(runaway) || runaway$plotMaximum >= lengthened)
})

test_that("app_server() reads the committed tables, not the expansion", {
  # The sources are not in the installed package, so this skips under
  # R CMD check, as every other source-reading test here does -- without
  # the guard the read ERRORS there and reddens the required check
  # (CodeRabbit on PR 1312, which would have caught it on three branches)
  f <- "../../R/app_server.R"
  if (!file.exists(f)) skip("package source not available")
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  at <- regexpr("maxTime <- max(", src, fixed = TRUE)[[1]]
  expect_gt(at, 0)
  block <- substr(src, at, at + 220)
  expect_true(grepl("doseTableClean()", block, fixed = TRUE))
  expect_true(grepl("eventTableClean()", block, fixed = TRUE))
  # and nothing writes a simulation's generated repeats back into the table
  expect_false(grepl("doseTable\\(.*\\$scheduled", src))
})
