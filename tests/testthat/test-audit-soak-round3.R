# The fixes for round 3 of the Connect Cloud soak audit
# (docs/audits/ui-soak/round-3-assessment.md).  Each test was red on
# 97d55861, the commit the round was assessed on.

# --- The Drug Thresholds dialog showed different numbers from the ones it held
# (Gemini F-10, with Devin's finding 5 as its other half) -----------------

test_that("a table grid has one scroller, and it is the one the table is sized to", {
  html <- as.character(tableGridInput("g", thresholdGridColumns(),
                                      data.frame(Drug = "propofol", Threshold = "1"),
                                      height = 350))
  # The limit reaches the grid's own scroll container as a custom property...
  expect_true(grepl("--table-grid-max-height:350px", html, fixed = TRUE))
  # ...and the outer div does not scroll as well.  Two scrollers put the
  # table's last column 13 px under the inner scrollbar.
  expect_false(grepl("overflow-y:auto", html, fixed = TRUE))
  # and no bare max-height either, which with overflow visible would spill
  # the grid over the dialog.  The custom property is preceded by "--".
  expect_false(grepl('[;"]max-height:', html))
})

test_that("a table grid with no height asks for no limit", {
  html <- as.character(tableGridInput("g", thresholdGridColumns(),
                                      data.frame(Drug = "propofol", Threshold = "1")))
  expect_false(grepl("--table-grid-max-height", html, fixed = TRUE))
  expect_false(grepl("overflow-y", html, fixed = TRUE))
})

test_that("the stylesheet applies the limit to the element that scrolls", {
  css <- paste(readLines(system.file("www", "grids.css", package = "stanpumpR"),
                         warn = FALSE), collapse = "\n")
  # The height is inert unless the scroll container reads it.
  expect_true(grepl(".stanpumpr-table-grid > .table-grid-scroll", css, fixed = TRUE))
  expect_true(grepl("max-height: var(--table-grid-max-height, none)", css, fixed = TRUE))
})

test_that("the Drug Thresholds dialog is wide enough for the library's longest name", {
  html <- as.character(drugThresholdsModal(showBox = TRUE, showThreshold = FALSE))
  # modalDialog(size = "s") is 350 px, which cut two drug names.
  expect_false(grepl("modal-sm", html, fixed = TRUE))
  expect_true(grepl("Drug Thresholds", html, fixed = TRUE))
  expect_true(grepl("editThresholdsUI", html, fixed = TRUE))
  expect_true(grepl("thresholdEditsOK", html, fixed = TRUE))
})

test_that("the dialog's box is offered only when the caller asks for it", {
  expect_true(grepl("showThresholdModal",
                    as.character(drugThresholdsModal(TRUE, TRUE)), fixed = TRUE))
  expect_false(grepl("showThresholdModal",
                     as.character(drugThresholdsModal(FALSE, TRUE)), fixed = TRUE))
  # The box carries the value it was given, as it did under normalization
  # (adversarial UI review, 2026-11, finding 13)
  expect_true(grepl("checked", as.character(drugThresholdsModal(TRUE, TRUE)), fixed = TRUE))
  expect_false(grepl("checked", as.character(drugThresholdsModal(TRUE, FALSE)), fixed = TRUE))
})

test_that("every drug name fits the widened dialog", {
  # Measured in the browser at 1280x712: at the ordinary 500 px the Drug
  # cell holds 352 px, and levodopaEntacaponeIntestinalGel, the library's
  # longest name at 31 characters, draws 252 px -- about 8.1 px a
  # character.  A name past THRESHOLD_DIALOG_NAME_CHARS needs the dialog
  # measured again rather than this number raised.
  names <- as.character(getDrugDefaultsGlobal()$Drug)
  longest <- names[which.max(nchar(names))]
  expect_lte(nchar(longest), THRESHOLD_DIALOG_NAME_CHARS)
})

# --- A paper regimen naming two drugs loaded every dose onto whichever
# single model was selected (ChatGPT F-1) --------------------------------

# Kleijn's sugammadex regimen, which legitimately doses rocuronium first.
reversalRegimen <- function(otherDrug = "rocuronium") list(
  id = "R1",
  description = "Rocuronium 0.6 mg/kg, then sugammadex 2 mg/kg at 3 min",
  doses = list(
    list(route = "iv_bolus", time = 0, amount = 0.6, other_drug = otherDrug,
         mass_unit = "mg", per_kg = "yes", per_time = "none", time_units = "min"),
    list(route = "iv_bolus", time = 3, amount = 2, other_drug = "",
         mass_unit = "mg", per_kg = "yes", per_time = "none", time_units = "min")
  ))

test_that("a regimen's doses are only the modelled drug's", {
  r <- reversalRegimen()
  expect_equal(length(paperReviewModelledDoses(r)), 1L)
  expect_equal(paperReviewModelledDoses(r)[[1]]$amount, 2)
  expect_equal(paperReviewOtherDrugs(r), "rocuronium")

  d <- paperReviewRegimenDoses(r)
  expect_equal(nrow(d$doses), 1L)
  expect_equal(d$doses$Dose, 2)
  expect_equal(d$doses$Time, 3)
  expect_equal(d$doses$Units, "mg/kg")
  expect_equal(d$others, "rocuronium")
})

test_that("a dose with no other_drug is the modelled drug's own", {
  # What a reply that leaves the field out says for every dose, and what
  # every regimen of a single-drug paper says.
  bare <- list(id = "R1", doses = list(
    list(route = "iv_bolus", time = 0, amount = 10, mass_unit = "mg",
         per_kg = "no", per_time = "none", time_units = "min")))
  expect_equal(length(paperReviewModelledDoses(bare)), 1L)
  expect_equal(paperReviewOtherDrugs(bare), character(0))
  expect_equal(nrow(paperReviewRegimenDoses(bare)$doses), 1L)
  expect_equal(paperReviewRegimenDoses(bare)$others, character(0))
})

test_that("paperReviewDoseOther() reads the field itself, never a partial match", {
  expect_equal(paperReviewDoseOther(list(other_drug = " rocuronium ")), "rocuronium")
  expect_equal(paperReviewDoseOther(list(other_drug = "")), "")
  expect_equal(paperReviewDoseOther(list(other_drug = NA)), "")
  expect_equal(paperReviewDoseOther(list(other_drug = character(0))), "")
  expect_equal(paperReviewDoseOther(list(other_drug = c("a", "b"))), "")
  # $ would have matched these; [["other_drug"]] does not.
  expect_equal(paperReviewDoseOther(list(other = "rocuronium")), "")
  expect_equal(paperReviewDoseOther(list(route = "iv_bolus")), "")
  expect_equal(paperReviewDoseOther(NULL), "")
  expect_equal(paperReviewDoseOther("rocuronium"), "")
})

test_that("the schema tells the model about the field", {
  # The schema travels in the prompt, so the field exists for the reply only
  # if it is here.
  schema <- paperReviewSchema()
  json <- jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null")
  expect_true(grepl("other_drug", json, fixed = TRUE))
  expect_true(grepl("co-administered", json, fixed = TRUE))
})

test_that("the checks read a regimen's routes without the other drug's", {
  # An oral dose of a co-administered drug made the paper's intravenous
  # model need an absorption, and the routes of a regimen read as mixed.
  mixed <- list(id = "R1", doses = list(
    list(route = "po", time = 0, amount = 100, other_drug = "probenecid",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min"),
    list(route = "iv_bolus", time = 0, amount = 10, other_drug = "",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))
  expect_false(paperReviewNeedsAbsorption(mixed))
  expect_true(paperReviewRegimenRoutable(mixed, NULL)$ok)
})

test_that("the report says what else the regimen dosed", {
  html <- as.character(paperReviewExtractionTables(
    list(regimens = list(reversalRegimen()), parameters = list(), covariate_effects = list())))
  expect_true(grepl("Also dosed", html, fixed = TRUE))
  expect_true(grepl("rocuronium", html, fixed = TRUE))
})

# --- Devin's review of the fix: a regimen left with no modelled doses was
# read as intravenous, because all() of nothing is TRUE ------------------

test_that("a regimen with no dose of the modelled drug is no intravenous candidate", {
  probeOnly <- list(id = "CONTROL", doses = list(
    list(route = "po", time = 0, amount = 500, other_drug = "probenecid",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))
  realIv <- list(id = "IV", doses = list(
    list(route = "iv_bolus", time = 0, amount = 10, other_drug = "",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))
  oral <- list(id = "PO", doses = list(
    list(route = "po", time = 0, amount = 20, other_drug = "",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))

  # The control arm sorts first, which is what hid the real one.
  ids <- vapply(paperReviewIvRegimens(list(probeOnly, realIv, oral)),
                function(r) r$id, character(1))
  expect_equal(ids, "IV")

  # And a regimen that doses the modelled drug intravenously beside another
  # substance is still a candidate: the other substance is not its route.
  withCoDrug <- list(id = "IV2", doses = list(
    list(route = "po", time = 0, amount = 500, other_drug = "probenecid",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min"),
    list(route = "iv_infusion", time = 0, amount = 10, other_drug = "",
         mass_unit = "mg", per_kg = "no", per_time = "none", duration = 30,
         time_units = "min")))
  expect_equal(vapply(paperReviewIvRegimens(list(withCoDrug)), function(r) r$id, character(1)),
               "IV2")

  expect_equal(paperReviewIvRegimens(NULL), list())
  expect_equal(paperReviewIvRegimens(list(list(id = "EMPTY", doses = list()))), list())
})

# --- CodeRabbit's review of the fix: all() of nothing again, and a dose
# row that repeats counted as one dose --------------------------------

test_that("a repeated bolus is not one administration", {
  once <- list(route = "iv_bolus", time = 0, amount = 10, other_drug = "",
               mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")
  expect_equal(paperReviewDoseCount(once), 1L)
  # An interval with no duration is a single dose, as the expansion reads it.
  expect_equal(paperReviewDoseCount(utils::modifyList(once, list(interval = 60))), 1L)
  # Three doses, at 0, 60 and 120 minutes.
  thrice <- utils::modifyList(once, list(interval = 60, duration = 180))
  expect_equal(paperReviewDoseCount(thrice), 3L)
  # A constant input runs on; it is one administration.
  expect_equal(paperReviewDoseCount(utils::modifyList(once,
    list(route = "iv_infusion", per_time = "per_h", interval = 60, duration = 180))), 1L)

  # The single-dose guard counts administrations, not rows: a mixed regimen
  # whose modelled row repeats must not be fitted as one bolus.
  other <- list(route = "po", time = 0, amount = 500, other_drug = "probenecid",
                mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")
  expect_null(paperReviewSingleDose(list(id = "R", doses = list(other, thrice))))
  expect_equal(paperReviewSingleDose(list(id = "R", doses = list(other, once)))$amount, 10)
  expect_null(paperReviewSingleDose(list(id = "R", doses = list(other))))
  expect_null(paperReviewSingleDose(list(id = "R", doses = list(once, once))))
})

test_that("a regimen with no dose of the modelled drug has no MRT and is not routable", {
  probeOnly <- list(id = "CONTROL", doses = list(
    list(route = "po", time = 0, amount = 500, other_drug = "probenecid",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))
  # It read as intravenous, so the disposition's own MRT was returned as
  # though the regimen matched it.
  expect_true(is.na(paperReviewRegimenMRT(probeOnly, NULL, 42)))
  r <- paperReviewRegimenRoutable(probeOnly, NULL)
  expect_false(r$ok)
  expect_match(r$why, "no drug this paper models")

  # A real intravenous regimen still gets the disposition's MRT.
  iv <- list(id = "IV", doses = list(
    list(route = "iv_bolus", time = 0, amount = 10, other_drug = "",
         mass_unit = "mg", per_kg = "no", per_time = "none", time_units = "min")))
  expect_equal(paperReviewRegimenMRT(iv, NULL, 42), 42)
  expect_true(paperReviewRegimenRoutable(iv, NULL)$ok)
})
