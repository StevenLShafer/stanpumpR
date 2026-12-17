# Single Paper Review: the paper's drug built in memory
# (R/paper-review-model.R), run through getDrugPK(model = ...) and simCpCe().

test_that("units convert to stanpumpR's internal units", {
  expect_equal(paperReviewUnit("mL/min/kg")$factor, 1e-3)
  expect_true(paperReviewUnit("mL/min/kg")$perKg)
  expect_equal(paperReviewUnit("L/h")$factor, 1 / 60)
  expect_equal(paperReviewUnit("1/h")$kind, "rate")
  expect_equal(paperReviewUnit("h")$factor, 60)
  expect_true(is.na(paperReviewUnit("other")$kind))
  expect_equal(paperReviewConcentrationFactor("mg/L", "ng"), 1000)
  expect_equal(paperReviewConcentrationFactor("ng/L", "ng"), 1e-3)
  expect_equal(paperReviewConcentrationFactor("nmol/L", "ng", 300), 0.3)
  expect_true(is.na(paperReviewConcentrationFactor("nmol/L", "ng", NULL)))
})

test_that("a parameter printed in a unit of the wrong kind is refused, not converted", {
  ex <- paperReviewExample()
  ex$parameters[[4]]$units <- "L"          # CL printed as a volume
  v <- paperReviewParameterValue(ex, "CL", 70)
  expect_true(is.na(v$value))
  expect_match(v$problem, "not a clearance unit")
  drug <- paperReviewDrug(ex, paperReviewReferencePatient(ex))
  expect_false(drug$ok)
})

test_that("the reference patient comes from the printed reference values first", {
  ref <- paperReviewReferencePatient(paperReviewExample())
  expect_equal(ref$weight, 70)          # CL's weight reference, not the population mean 75
  expect_equal(ref$age, 40)             # V1's age reference
  expect_equal(ref$height, 174)         # no height covariate: population mean
  expect_match(ref$source[["height"]], "population mean")
})

test_that("covariates scale the typical values for another patient", {
  ex <- paperReviewExample()
  p <- list(weight = 90, height = 180, age = 60, sex = "female")
  set <- paperReviewDrug(ex, p)$model$PK$default
  expect_equal(set$cl1, 1.2 * (90 / 70)^0.75)
  expect_equal(set$v1, 8 * (1 - 0.005 * (60 - 40)))
  expect_equal(set$v3, 120)
})

test_that("the in-memory drug simulates exactly the analytical triexponential", {
  ex <- paperReviewExample()
  ref <- paperReviewReferencePatient(ex)
  drug <- paperReviewDrug(ex, ref)
  sim <- paperReviewSimulate(drug, ref, data.frame(Time = 0, Dose = 1, Units = "mg/kg"), 360)
  lambda <- c(0.533393937932, 0.043363495467, 0.003242566601)
  A <- c(0.1101863309487, 0.0138143541574, 0.0009993148939)
  t <- sim$curve$Time
  analytical <- 70 * colSums(A * exp(-outer(lambda, t))) * 1000     # ng/mL
  expect_equal(sim$curve$Cp, analytical, tolerance = 1e-8)
  # tPeak 3 min: the effect site peaks there.
  expect_equal(sim$curve$Time[which.max(sim$curve$Ce)], 3, tolerance = 0.05)
})

test_that("one- and two-compartment models build and simulate (an absent compartment is not a zero volume)", {
  # The first live review, of a two-compartment paper, failed here:
  # getDrugPK() refuses v3 = 0, and the library writes an absent compartment
  # as a placeholder volume with no clearance into it.
  two <- jsonlite::fromJSON(test_path("fixtures", "paper-review-well-conditioned.json"),
                            simplifyVector = FALSE)
  review <- paperReviewRun(two)
  expect_true(review$drug$ok)
  set <- review$drug$model$PK$default
  expect_equal(set$v3, PAPER_REVIEW_ABSENT_VOLUME)
  expect_equal(set$cl3, 0)
  ref <- review$reference
  sim <- paperReviewSimulate(review$drug, ref,
                             data.frame(Time = c(0, 3), Dose = c(1, 0), Units = c("mg/kg/min", "mg/kg/min")), 120)
  expect_gt(max(sim$curve$Cp), 0)
  expect_false(any(vapply(review$findings, function(f) grepl("could not", f$title), logical(1))))

  one <- paperReviewExample()
  one$structure$compartments <- 1
  one$parameters <- Filter(function(p) p$role %in% c("CL", "V1"), one$parameters)
  one$derived_quantities <- list(list(quantity = "t_half_terminal", value = log(2) * 8 / 1.2,
    value_text = format(log(2) * 8 / 1.2, digits = 6), units = "min", statistic = "typical_value",
    uncertainty = list(type = "not_reported"), location = "Table 3"))
  r1 <- paperReviewRun(one)
  expect_equal(r1$consistency$status, "matches")
  expect_equal(r1$drug$model$PK$default$v2, PAPER_REVIEW_ABSENT_VOLUME)
})

test_that("the drug never takes a library drug's name, and getDrugPK still refuses unknown drugs", {
  ex <- paperReviewExample()
  ex$drug$name <- "propofol"
  drug <- paperReviewDrug(ex, paperReviewReferencePatient(ex))
  expect_equal(drug$defaults$Drug, "propofol (paper)")
  expect_false(drug$defaults$Drug %in% getDrugDefaultsGlobal()$Drug)
  expect_error(getDrugPK("propofol (paper)", 70, 170, 40, "male", drug$defaults), "Unknown drug")
})

test_that("an extravascular paper offers its route with ka, F and lag", {
  ex <- paperReviewExample()
  ex$structure$routes <- list("oral")
  ex$parameters <- c(ex$parameters, list(
    list(name_in_paper = "ka", role = "ka", route = "oral", value = 1.2, value_text = "1.2",
         units = "1/h", uncertainty = list(type = "not_reported"), status = "estimated", location = "T2"),
    list(name_in_paper = "F", role = "F", route = "oral", value = 60, value_text = "60",
         units = "percent", uncertainty = list(type = "not_reported"), status = "estimated", location = "T2"),
    list(name_in_paper = "tlag", role = "tlag", route = "oral", value = 0.25, value_text = "0.25",
         units = "h", uncertainty = list(type = "not_reported"), status = "estimated", location = "T2")))
  review <- paperReviewRun(ex)
  ref <- review$reference
  drug <- review$drug
  # No oral regimen: the route's printed ka, F and lag make one absorption.
  expect_true(review$absorptions$route$ok)
  expect_equal(review$absorptions$route$sources[["ka"]], "printed")
  set <- drug$model$PK$default
  expect_equal(set$ka_PO, 1.2 / 60)
  expect_equal(set$bioavailability_PO, 0.6)
  expect_equal(set$tlag_PO, 15)
  expect_true("mg PO" %in% drug$units)
  expect_false("mg" %in% drug$units)
  sim <- paperReviewSimulate(drug, ref, data.frame(Time = 0, Dose = 100, Units = "mg PO"), 600)
  expect_equal(max(sim$curve$Cp[sim$curve$Time < 15]), 0)
  expect_gt(max(sim$curve$Cp), 0)
})

test_that("a paper's regimen becomes a stanpumpR dose table", {
  ex <- paperReviewExample()
  infusion <- paperReviewRegimenDoses(ex$regimens[[2]])$doses
  expect_equal(infusion$Time, c(0, 60))
  expect_equal(infusion$Dose, c(0.1, 0))
  expect_equal(infusion$Units, c("mg/kg/min", "mg/kg/min"))
  hours <- list(doses = list(list(route = "iv_infusion", time = 1, amount = 30, mass_unit = "mg",
                                  per_kg = "no", per_time = "none", duration = 0.5, time_units = "h")))
  d <- paperReviewRegimenDoses(hours)$doses
  expect_equal(d$Time, c(60, 90))
  expect_equal(d$Dose, c(1, 0))       # 30 mg over 30 min
  expect_equal(d$Units[1], "mg/min")
})

test_that("an effect site from ke0 is carried as ke0", {
  ex <- paperReviewExample()
  ex$structure$effect_site <- "ke0"
  ex$parameters <- c(Filter(function(p) p$role != "tPeak", ex$parameters), list(
    list(name_in_paper = "ke0", role = "ke0", route = NULL, value = 0.2732108072,
         value_text = "0.273", units = "1/min", uncertainty = list(type = "not_reported"),
         status = "estimated", location = "T2")))
  ref <- paperReviewReferencePatient(ex)
  drug <- paperReviewDrug(ex, ref)
  expect_equal(drug$model$ke0, 0.2732108072)
  expect_null(drug$model$tPeak)
  pk <- getDrugPK(drug$defaults$Drug, ref$weight, ref$height, ref$age, ref$sex,
                  drug$defaults, model = drug$model)
  expect_equal(pk$tPeak, 3, tolerance = 1e-4)
})

test_that("the simulator's time unit follows the paper's for each regimen", {
  ex <- paperReviewExample()
  # Its regimens and figures are in minutes.
  expect_equal(paperReviewRegimenTimeUnit(ex, ex$regimens[[1]]), "min")
  # A figure showing the regimen sets the unit before its doses do.
  ex$regimens[[2]]$doses[[1]]$time_units <- "day"
  ex$figures[[2]]$time_units <- "week"
  expect_equal(paperReviewRegimenTimeUnit(ex, ex$regimens[[2]]), "week")
  ex$figures[[2]]$regimen_id <- "other"
  expect_equal(paperReviewRegimenTimeUnit(ex, ex$regimens[[2]]), "day")
  expect_equal(paperReviewRegimenTimeUnit(ex, NULL), "min")
  # Weeks are a unit the extraction can now carry.
  expect_equal(paperReviewMinutes("week"), 7 * 1440)
  r <- list(doses = list(list(route = "oral", time = 1, amount = 400, mass_unit = "mg", per_kg = "no",
                              per_time = "per_day", duration = 2, interval = NULL, time_units = "week")))
  d <- paperReviewRegimenDoses(r)$doses
  expect_equal(d$Time, c(1, 3) * 7 * 1440)
})

test_that("the dose table converts when the unit changes, and runs in minutes underneath", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) NULL)
  shiny::testServer(paperReviewServer, {
    session$setInputs(example = 1)
    expect_equal(tableUnit(), "min")
    session$setInputs(regimen = "R2", loadRegimen = 1)
    expect_equal(doseTable()$Time, c(0, 60))
    session$setInputs(timeUnit = "h")
    expect_equal(tableUnit(), "h")
    expect_equal(doseTable()$Time, c(0, 60))          # still minutes underneath
    expect_equal(dosesNow()$Time, c(0, 60))
  })
})

# The UI review of 2026-11-04: clearing Max time after loading the example's
# regimen showed R's "missing value where TRUE/FALSE needed" in the plot, a
# blank numeric input being NA, which %or% passes through.
test_that("the simulator's Max time is read, or refused, before it reaches the engine", {
  expect_equal(paperReviewMaxTimeMinutes(240, 1), 240)
  expect_equal(paperReviewMaxTimeMinutes(4, 60), 240)
  for (bad in list(NA, NA_real_, NULL, "", "abc", 0, -1, Inf, NaN, 1e308, c(1, 2))) {
    expect_true(is.na(paperReviewMaxTimeMinutes(bad, 1)), info = deparse(bad))
  }
  expect_true(is.na(paperReviewMaxTimeMinutes(PAPER_REVIEW_MAX_TIME_LIMIT + 1, 1)))
  expect_equal(paperReviewMaxTimeMinutes(PAPER_REVIEW_MAX_TIME_LIMIT, 1), PAPER_REVIEW_MAX_TIME_LIMIT)
})

test_that("a blank Max time says what to enter, survives a change of unit, and recovers", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) NULL)
  shiny::testServer(paperReviewServer, {
    session$setInputs(weight = 70, height = 170, age = 40, sex = "male", maximum = 240)
    session$setInputs(example = 1)
    session$setInputs(regimen = "R2", loadRegimen = 1)
    expect_type(simulation(), "list")
    session$setInputs(maximum = NA)
    expect_error(simulation(), "Enter a Max time greater than 0")
    session$setInputs(maximum = -5)
    expect_error(simulation(), "Enter a Max time greater than 0")
    # Switching units while it is blank neither fails nor carries NA along
    session$setInputs(maximum = NA)
    session$setInputs(timeUnit = "h")
    expect_equal(tableUnit(), "h")
    session$setInputs(maximum = 4)
    expect_type(simulation(), "list")
    expect_equal(max(simulation()$sim$curve$Time), 240)
  })
})

test_that("the Max time limit is the main simulator's longest, as the message says", {
  expect_equal(PAPER_REVIEW_MAX_TIME_LIMIT, 365 * MINS_PER_DAY)
})

# ChatGPT's fourth review of PR #683 (F01): a unit the paper's drug does not
# offer, or a dose the grid refuses, sent by a browser that may send
# anything, was simulated without a word ("g" as grams, anything else as mg).
test_that("a dose row the grid would not send is said, not simulated", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) NULL)
  shiny::testServer(paperReviewServer, {
    session$setInputs(weight = 70, height = 170, age = 40, sex = "male", maximum = 240, example = 1)
    units <- currentReview()$drug$units
    expect_true("mg" %in% units)
    expect_false("g" %in% units)
    send <- function(...) session$setInputs(doses = tableGridInputValue(list(...)))
    send(list("0", "1", "mg"))
    expect_type(simulation(), "list")
    for (row in list(list("0", "1", "g"), list("0", "1", "<img src=x onerror=alert(1)>"),
                     list("0", "1000000001", "mg"), list("-1", "1", "mg"), list("1e10", "1", "mg"))) {
      send(row, list("", "", ""))
      expect_match(attr(dosesNow(), "problem"), "Row 1 cannot be simulated", info = row[[3]])
      expect_error(simulation(), "Row 1 cannot be simulated", info = row[[3]])
    }
    # a row still being filled in is passed over, as before
    send(list("0", "1", "mg"), list("10", "", ""))
    expect_null(attr(dosesNow(), "problem"))
    expect_type(simulation(), "list")
    # and a change of unit carries only what could be read
    send(list("0", "1", "mg"), list("5", "2", "g"))
    session$setInputs(timeUnit = "h")
    expect_equal(doseTable()$Units, "mg")
    expect_null(attr(doseTable(), "problem"))
  })
})

# Devin's stress test (2026-11-08), the smaller items.
test_that("without a key the tab says so before anything is uploaded", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(sessionKey = NULL, ...) sessionKey)
  shiny::testServer(paperReviewServer, {
    expect_match(as.character(output$keyNotice$html), "need your own Anthropic API key")
    expect_false(keyed())
    # A key the user enters turns reviewing on; text that is not a key does not.
    session$setInputs(ownKey = "not a key")
    expect_false(keyed())
    expect_match(as.character(output$ownKeyNote$html), "not an Anthropic API key")
    session$setInputs(ownKey = "  sk-ant-api03-abcdefghijklmnop  ")
    expect_true(keyed())
    expect_equal(ownKey(), "sk-ant-api03-abcdefghijklmnop")
  })
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) "test-key")
  shiny::testServer(paperReviewServer, {
    html <- paste(as.character(output$keyNotice$html), collapse = "")
    expect_false(grepl("need your own", html))
    expect_match(html, PAPER_REVIEW_OWN_KEY_LABEL, fixed = TRUE)
    expect_true(keyed())
  })
})

# Shafer, 2026-11-17: with stanpumpR's own key, a countdown of the reviews
# left this month, a box to supply one's own key in its place, and a note.
test_that("with stanpumpR's key the tab counts down this month's reviews, and a ticked box takes the user's", {
  left <- list(remaining = 197L, limit = 200L, renews = as.Date("2026-12-01"))
  testthat::local_mocked_bindings(
    paperReviewApiKey = function(sessionKey = NULL, ...) sessionKey %or% "operator-key",
    paperReviewSharedKeyRemaining = function(...) promises::promise_resolve(left))
  shiny::testServer(paperReviewServer, {
    html <- paste(as.character(output$keyNotice$html), collapse = "")
    expect_match(html, PAPER_REVIEW_OWN_KEY_LABEL, fixed = TRUE)
    expect_match(as.character(output$sharedNote$html),
                 "Dr. Shafer is providing 200 Single Paper Reviews per month through stanpumpR")
    expect_match(as.character(output$sharedCount$html), "Counting")
    countShared()
    while (!later::loop_empty()) later::run_now(0.01)
    session$flushReact()
    count <- gsub("\\s+", " ", as.character(output$sharedCount$html))
    expect_match(count, "Reviews left this month: <strong>197</strong> of 200", fixed = TRUE)
    expect_match(count, paste0('href="#', session$ns("sharedNote"), '"'), fixed = TRUE)
    expect_true(keyed())
    # A key typed while the box is unticked is not used.
    session$setInputs(ownKey = "sk-ant-api03-abcdefghijklmnop")
    expect_null(ownKey())
    session$setInputs(ownKeyUse = TRUE)
    expect_equal(ownKey(), "sk-ant-api03-abcdefghijklmnop")
    # Ticked with no key, nothing can be reviewed, and Review says why.
    session$setInputs(ownKey = "")
    expect_false(keyed())
    session$setInputs(ownKeyUse = FALSE)
    expect_true(keyed())
    # None left: reviewing needs the user's key, and the tab says when they renew.
    sharedLeft(list(remaining = 0L, limit = 200L, renews = as.Date("2026-12-01")))
    session$flushReact()
    expect_false(keyed())
    expect_match(gsub("\\s+", " ", as.character(output$sharedCount$html)), "renew on 1 December")
    sharedLeft(list(error = TRUE))
    session$flushReact()
    expect_true(keyed())
    expect_match(as.character(output$sharedCount$html), "could not be counted")
  })
})

test_that("a small upload is in kB, and a review says the tokens it used", {
  expect_equal(paperReviewSize(30 * 1024), "30 kB")
  expect_equal(paperReviewSize(100), "1 kB")
  expect_equal(paperReviewSize(2.5 * 1024^2), "2.5 MB")
  expect_equal(paperReviewUsageText(list(input_tokens = 12000, cache_read_input_tokens = 345, output_tokens = 6789)),
               " (12,345 tokens read, 6,789 written)")
  expect_equal(paperReviewUsageText(list()), "")
})

test_that("a document with no model gets one line, not a review built around nothing", {
  x <- paperReviewValidate(list(paper = list(title = "Sourdough"), drug = list(name = ""),
                                structure = list(compartments = 0), extraction_limitations = "Not a PK paper.",
                                reviewer_notes = list(list(topic = "Wrong document", finding = "A recipe.",
                                                           severity = "error", location = "p. 1"))))
  html <- as.character(paperReviewReportTags(paperReviewQuietly(function() paperReviewRun(x)), plots = FALSE))
  expect_match(html, "found no pharmacokinetic model")
  expect_match(html, "Wrong document")
  expect_false(grepl("compartment\\(s\\)", html))
  expect_false(paperReviewNoModel(paperReviewExample()))
  # A front-end model keeps its numbers in front_end, not parameters.
  frontEnd <- list(parameters = list(), structure = list(compartments = 0),
                   front_end = list(model_type = "recirculatory"))
  expect_false(paperReviewNoModel(frontEnd))
  frontEnd$front_end$model_type <- "none"
  expect_true(paperReviewNoModel(frontEnd))
})

test_that("a miss of more than tenfold is reported as a likely misreading", {
  expect_true(paperReviewTenfold(2078.56))
  expect_true(paperReviewTenfold(0.05))
  expect_false(paperReviewTenfold(3))
  ex <- paperReviewExample()
  ex$derived_quantities[[4]]$value <- 148000          # Vss printed in mL, read as L
  f <- Filter(function(z) grepl("^Vss as printed", z$title), paperReviewRun(ex)$findings)[[1]]
  expect_equal(f$severity, "concern")
  expect_match(f$title, "more than tenfold")
  expect_match(f$detail, "misreading by Claude")
})

# Gemini's production audit of the new grids (2026-11-08, finding 6): a time
# or dose validateDose() reads ("1,000") was dropped by as.numeric() without
# a word, and a table cut to fit was read as if whole.
test_that("Single Paper Review reads its doses as validateDose() does, and says a cut table", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) NULL)
  shiny::testServer(paperReviewServer, {
    session$setInputs(weight = 70, height = 170, age = 40, sex = "male", maximum = 240, example = 1)
    session$setInputs(doses = tableGridInputValue(list(list("0", "1,000", "mg"))))
    expect_equal(dosesNow()$Dose, 1000)
    expect_null(attr(dosesNow(), "problem"))
    # a row still being filled in is passed over, never read as time 0 (CodeRabbit)
    session$setInputs(doses = tableGridInputValue(list(list("0", "1", "mg"), list("", "5", "mg"),
                                                       list("10", "", "mg"))))
    expect_equal(dosesNow()$Dose, 1)
    expect_null(attr(dosesNow(), "problem"))
    session$setInputs(doses = tableGridInputValue(rep(list(list("0", "1", "mg")), MAX_DOSE_ROWS)))
    expect_match(attr(dosesNow(), "problem"), "at most 499 rows")
  })
})

# CodeRabbit on PR #691: the grid was redrawn with four blank rows below the
# doses whatever their number, so 496 to 499 doses came back over the limit
# and were refused as a cut table; and a regimen longer than the grid holds
# was loaded, to be cut by the browser or, silently, by a change of unit.
test_that("Single Paper Review never draws or loads more rows than its grid holds", {
  testthat::local_mocked_bindings(paperReviewApiKey = function(...) NULL)
  limit <- MAX_DOSE_ROWS - 1L
  shownRows <- function(ui) {
    spec <- regmatches(ui$html, regexpr("data-spec=\"[^\"]*\"", ui$html))
    spec <- gsub("&quot;", "\"", sub("^data-spec=\"(.*)\"$", "\\1", spec), fixed = TRUE)
    spec <- gsub("&amp;", "&", spec, fixed = TRUE)
    length(jsonlite::fromJSON(spec, simplifyVector = FALSE)$rows)
  }
  shiny::testServer(paperReviewServer, {
    session$setInputs(weight = 70, height = 170, age = 40, sex = "male", maximum = 240, example = 1)
    for (n in c(1L, limit - 4L, limit - 2L, limit)) {
      doseTable(data.frame(Time = seq_len(n) - 1, Dose = 1, Units = "mg", stringsAsFactors = FALSE))
      session$flushReact()
      expect_equal(shownRows(output$dosesUI), min(n + 4L, limit), info = paste(n, "doses"))
    }
    # what the browser then sends back is whole, and simulates
    session$setInputs(doses = tableGridInputValue(rep(list(list("0", "1", "mg")), limit)))
    expect_null(attr(dosesNow(), "problem"))
  })
  regimenRows <- limit + 1L
  testthat::local_mocked_bindings(paperReviewRegimenDoses = function(regimen) {
    list(doses = data.frame(Time = 60 * (seq_len(regimenRows) - 1), Dose = 1, Units = "mg",
                            stringsAsFactors = FALSE))
  })
  shiny::testServer(paperReviewServer, {
    session$setInputs(weight = 70, height = 170, age = 40, sex = "male", maximum = 240, example = 1)
    before <- doseTable()
    session$setInputs(regimen = "R2", loadRegimen = 1)
    expect_identical(doseTable(), before)
    regimenRows <<- limit
    session$setInputs(loadRegimen = 2)
    expect_equal(nrow(doseTable()), limit)
    # a forged value longer than the grid is not stored cut by a change of
    # time unit (CodeRabbit, PR #691)
    stored <- doseTable()
    unit <- tableUnit()
    session$setInputs(doses = tableGridInputValue(rep(list(list("0", "1", "mg")), limit + 1L)))
    session$setInputs(timeUnit = if (identical(unit, "h")) "min" else "h")
    expect_identical(doseTable(), stored)
    expect_identical(tableUnit(), unit)
    expect_match(attr(dosesNow(), "problem"), "at most 499 rows")
  })
})
