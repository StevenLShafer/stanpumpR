# The ventilation row the rules wrote follows a change of patient (Shafer,
# 2026-12-13, asked whether it should be recomputed when the weight changes:
# "Yes").  The rules otherwise only ever RAISE a rate, so a row written for
# the 60 kg default stayed at that rate for a 70 kg patient and settled his
# arterial carbon dioxide at 43.1 rather than 40 (the round-1 soak audit).
#
# Ownership is RECORDED, not inferred.  It was first inferred -- the rate
# equalling the default for the patient the rules last ran on -- and both
# reviewers of PR 1307 broke that with the same shape of example, each kept
# below as a test.

gasTable <- function(rate, units = GAS_VENTILATION_FGC_UNITS[1], time = "0")
  data.frame(Drug = c("sevoflurane", "ventilation"), Time = c("0", time),
             Dose = c("2", rate), Units = c("%", units), stringsAsFactors = FALSE)

ventOf <- function(DT) as.character(DT$Dose[DT$Drug == "ventilation"])
defaultAt <- function(w, compensated = TRUE)
  as.character(defaultGasVentilation(w, compensated = compensated))

# The rules as the app runs them: what they wrote is remembered only when the
# table is kept, so a test threads the record by hand.
runRules <- function(DT, weight, written = NULL) {
  record <- new.env(parent = emptyenv())
  out <- applyGasTableRules(DT, weight, written = written, record = record)
  list(DT = out, wrote = record$wrote, vent = ventOf(out))
}

test_that("a row the rules wrote follows the patient, up and down", {
  at60 <- defaultAt(60); at70 <- defaultAt(70); at100 <- defaultAt(100)
  expect_false(identical(at60, at70))

  # Written at 60, the patient becomes 70
  first <- runRules(gasTable(at60), 60, written = gasVentilationRow(gasTable(at60)))
  expect_equal(first$vent, at60)
  expect_equal(first$wrote$dose, at60)          # still theirs
  expect_equal(runRules(gasTable(at60), 70, written = first$wrote)$vent, at70)

  # DOWN, which raising alone could never do
  owned100 <- gasVentilationRow(gasTable(at100))
  expect_equal(runRules(gasTable(at100), 70, written = owned100)$vent, at70)

  # Nothing moves when the patient has not changed
  expect_equal(runRules(gasTable(at70), 70, written = gasVentilationRow(gasTable(at70)))$vent, at70)
})

test_that("a rate the clinician typed is never adopted, whatever it equals", {
  # CodeRabbit's counter-example: at 60 kg the clinician enters the 100 kg
  # default.  A rules run at 100 kg leaves it alone -- and must NOT come away
  # owning it, or the next change to 70 kg overwrites the clinician's rate.
  at100 <- defaultAt(100)
  run <- runRules(gasTable(at100), 100, written = NULL)
  expect_equal(run$vent, at100)
  expect_null(run$wrote)
  expect_equal(runRules(gasTable(at100), 70, written = run$wrote)$vent, at100)

  # Devin's: a bookmarked rate equal to the previous patient's default
  at70 <- defaultAt(70)
  bookmarked <- runRules(gasTable(at70), 70, written = NULL)
  expect_null(bookmarked$wrote)
  expect_equal(runRules(gasTable(at70), 60, written = bookmarked$wrote)$vent, at70)

  # And an ordinary rate nobody's default equals
  expect_equal(runRules(gasTable("5"), 70, written = NULL)$vent, "5")
})

test_that("an edit to the rules' own row takes it back from them", {
  at60 <- defaultAt(60)
  written <- gasVentilationRow(gasTable(at60))
  # the clinician changes the rate; the recorded row no longer matches
  edited <- runRules(gasTable("7"), 70, written = written)
  expect_equal(edited$vent, "7")
  expect_null(edited$wrote)
  # ... nor does a change of its unit or its time
  expect_equal(runRules(gasTable(at60, "L/min"), 70, written = written)$vent, at60)
  expect_equal(runRules(gasTable(at60, time = "30"), 70, written = written)$vent, at60)
})

test_that("an owned row takes the new default rather than being clamped to the floor", {
  # Devin's third finding: from 60 kg to 100 kg the new minimum (about 6.3)
  # exceeds the old default (5.5), so the row was clamped to the minimum --
  # and then equalled no default at all, losing ownership for good.
  at60 <- defaultAt(60)
  at100 <- defaultAt(100)
  floor100 <- as.character(minimumGasVentilation(100, compensated = TRUE))
  expect_true(as.numeric(floor100) > as.numeric(at60))
  expect_true(as.numeric(at100) > as.numeric(floor100))
  run <- runRules(gasTable(at60), 100, written = gasVentilationRow(gasTable(at60)))
  expect_equal(run$vent, at100)
  expect_equal(run$wrote$dose, at100)
  # ... and so going back to 60 kg returns the 60 kg default
  expect_equal(runRules(gasTable(at100), 60, written = run$wrote)$vent, at60)
})

test_that("a rate raised to the floor stays the clinician's", {
  # The rules may raise a clinician's rate for safety, but the number is
  # still theirs: dropping it to a later patient's default would invent one.
  floor70 <- as.character(minimumGasVentilation(70, compensated = TRUE))
  run <- runRules(gasTable("1"), 70, written = NULL)
  expect_equal(run$vent, floor70)
  expect_null(run$wrote)
})

test_that("with no record nothing is rewritten, which is what a link gets", {
  at60 <- defaultAt(60)
  expect_equal(ventOf(applyGasTableRules(gasTable(at60), 70)), at60)
  expect_equal(runRules(gasTable(at60), 70, written = NULL)$vent, at60)
})

test_that("the unit decides which default the row is compared with", {
  plain60 <- defaultAt(60, compensated = FALSE)
  plain70 <- defaultAt(70, compensated = FALSE)
  expect_false(identical(plain60, defaultAt(60)))
  DT <- gasTable(plain60, "L/min")
  expect_equal(runRules(DT, 70, written = gasVentilationRow(DT))$vent, plain70)
})

test_that("a later row is the clinician's, whatever the earliest one does", {
  at60 <- defaultAt(60)
  DT <- data.frame(Drug = c("sevoflurane", "ventilation", "ventilation"),
                   Time = c("0", "0", "30"), Dose = c("2", at60, at60),
                   Units = c("%", GAS_VENTILATION_FGC_UNITS[1], GAS_VENTILATION_FGC_UNITS[1]),
                   stringsAsFactors = FALSE)
  run <- runRules(DT, 70, written = gasVentilationRow(DT))
  expect_equal(run$vent[[1]], defaultAt(70))
  expect_equal(run$vent[[2]], at60)
})

test_that("the rules report nothing when the caller asks for no record", {
  # gasRowsProblem() calls them only to compare, and must not advance
  # anything: an unrecorded call is what makes that safe
  at60 <- defaultAt(60)
  DT <- gasTable(at60)
  expect_silent(applyGasTableRules(DT, 70, written = gasVentilationRow(DT)))
  # the same call with a record says what it wrote; without one it says nothing
  record <- new.env(parent = emptyenv())
  applyGasTableRules(DT, 70, written = gasVentilationRow(DT), record = record)
  expect_equal(record$wrote$dose, defaultAt(70))
})

test_that("a row the rules insert is theirs from the start", {
  DT <- data.frame(Drug = c("sevoflurane", ""), Time = c("0", ""), Dose = c("2", ""),
                   Units = c("%", ""), stringsAsFactors = FALSE)
  run <- runRules(DT, 70, written = NULL)
  expect_equal(run$vent, defaultAt(70))
  expect_equal(run$wrote$dose, defaultAt(70))
  # ... so it follows the next patient
  expect_equal(runRules(run$DT, 60, written = run$wrote)$vent, defaultAt(60))
})

test_that("a deferred rate update is not a full table", {
  # gasRowsProblem() says the table has no room for the rows an inhaled agent
  # needs.  It read ANY difference between the table and the rules' version as
  # that, and since the ventilation row follows the patient, every change of
  # weight leaves such a difference while the grid holds unapplied edits (the
  # patient observer defers then) -- so it reported a full table and stopped
  # the simulation until the edits were applied or undone (CodeRabbit on PR
  # 1307, the half of its finding that outlived the record fix).
  at60 <- defaultAt(60)
  DT <- gasTable(at60)
  fixed <- runRules(DT, 70, written = gasVentilationRow(DT))$DT
  expect_false(identicalTable(fixed, DT))          # the rules want to change it
  expect_false(is.null(doseTableWithinLimit(fixed)))  # ... and it fits, so no problem
  # The diagnostic asks the second question now, not only the first
  # The sources are not in the installed package, so this skips under
  # R CMD check, as every other source-reading test here does -- without
  # the guard the read ERRORS there and reddens the required check
  # (CodeRabbit on PR 1312, which would have caught it on three branches)
  f <- "../../R/app_server.R"
  if (!file.exists(f)) skip("package source not available")
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  at <- regexpr("gasRowsProblem <- reactive", src)[[1]]
  block <- substr(src, at, at + 1800)
  expect_true(grepl("doseTableWithinLimit(fixed)", block, fixed = TRUE))
})

test_that("repairing one row does not claim another", {
  # CodeRabbit on PR 1307: the recursion was handed the EARLIEST row as
  # `written` whenever any row had been repaired, so repairing a later row
  # claimed the earliest -- a clinician's, if theirs -- and replaced its rate
  # on the spot.  Reproduced before the fix: a clinician's 8.1 L/min (the
  # 100 kg default) beside a later row with a blank dose became 6.2 at 70 kg.
  fgcU <- GAS_VENTILATION_FGC_UNITS[1]
  at100 <- defaultAt(100)
  withLaterBlank <- function(firstDose)
    data.frame(Drug = c("sevoflurane", "ventilation", "ventilation"),
               Time = c("0", "0", "30"), Dose = c("2", firstDose, ""),
               Units = c("%", fgcU, fgcU), stringsAsFactors = FALSE)

  run <- runRules(withLaterBlank(at100), 70, written = NULL)
  expect_equal(run$vent[[1]], at100)          # the clinician's row, untouched
  expect_equal(run$vent[[2]], defaultAt(70))  # the blank row, repaired
  expect_null(run$wrote)                      # and nothing claimed

  # ... and the complement: when the EARLIEST row is the one repaired, it IS
  # the rules' own and must be claimed, or the recursion disowns a row written
  # a moment earlier.
  blankFirst <- data.frame(Drug = c("sevoflurane", "ventilation"),
                           Time = c("0", "0"), Dose = c("2", ""),
                           Units = c("%", fgcU), stringsAsFactors = FALSE)
  repaired <- runRules(blankFirst, 70, written = NULL)
  expect_equal(repaired$vent, defaultAt(70))
  expect_equal(repaired$wrote$dose, defaultAt(70))
  # so it follows the next patient
  expect_equal(runRules(repaired$DT, 60, written = repaired$wrote)$vent[[1]], defaultAt(60))
})
