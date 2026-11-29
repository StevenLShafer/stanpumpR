# The Patient Profile's Race and Hispanic or Latino ethnicity (R/race.R;
# Steven L. Shafer, 2026-11-29).  Each field reaches only the models that name
# it, on every path a covariate takes; isavuconazole (Desai 2016: Asian CL
# 1.51 against 2.36 L/h) is the reader these tests use for race.

test_that("the categories, the defaults and the Asian group", {
  expect_identical(RACE_VALUES, c("notEntered", "white", "black", "asianChinese",
                                  "asianJapanese", "asianSouth", "asianOther", "other"))
  expect_identical(ETHNICITY_VALUES, c("notEntered", "hispanic", "notHispanic"))
  expect_false(anyDuplicated(names(RACE_LABELS)) > 0)
  # Shafer's decision of 2026-11-29: not entered, each model's own reference
  expect_identical(RACE_DEFAULT, RACE_NOT_ENTERED)
  expect_identical(ETHNICITY_DEFAULT, ETHNICITY_NOT_ENTERED)
  expect_identical(RACE_ASIAN, c("asianChinese", "asianJapanese", "asianSouth", "asianOther"))
  for (r in RACE_VALUES) expect_identical(raceIsAsian(r), r %in% RACE_ASIAN, info = r)
  expect_false(raceIsAsian(RACE_NOT_ENTERED))
  # South Asian alone (dabigatran); East/South-East Asian alone (ertugliflozin)
  for (r in RACE_VALUES) expect_identical(raceIsSouthAsian(r), r == "asianSouth", info = r)
  for (r in RACE_VALUES)
    expect_identical(raceIsEastSoutheastAsian(r),
                     r %in% c("asianChinese", "asianJapanese", "asianOther"), info = r)
  expect_false(raceIsSouthAsian(RACE_NOT_ENTERED))
  expect_false(raceIsEastSoutheastAsian(RACE_NOT_ENTERED))
  expect_false(raceIsEastSoutheastAsian("asianSouth"))   # South Asian is not E/SE
  expect_false(raceIsSouthAsian("asianChinese"))
  expect_true(ethnicityIsHispanic(ETHNICITY_HISPANIC))
  expect_false(ethnicityIsHispanic(ETHNICITY_NOT_ENTERED))
  expect_false(ethnicityIsHispanic(ETHNICITY_NOT_HISPANIC))
  expect_identical(raceLabel("asianSouth"), "Asian: South Asian")
  expect_identical(ethnicityLabel("hispanic"), "Hispanic or Latino")
  source <- test_path("..", "..", "R", "race.R")
  skip_if_not(file.exists(source), "R/race.R is not in the built package")
  header <- readLines(source)
  expect_true(any(grepl("THE DEFAULT (Steven L. Shafer's decision of 2026-11-29)", header,
                        fixed = TRUE)))
  expect_true(any(grepl("TWO FIELDS, NOT ONE (Steven L. Shafer's decision of 2026-11-29)",
                        header, fixed = TRUE)))
})

test_that("checkRace() and checkEthnicity() take one category and nothing else", {
  for (x in RACE_VALUES) expect_identical(checkRace(x), x)
  for (x in ETHNICITY_VALUES) expect_identical(checkEthnicity(x), x)
  expect_identical(checkRace(NULL), RACE_DEFAULT)
  expect_identical(checkEthnicity(NULL), ETHNICITY_DEFAULT)
  for (bad in list("Asian", "asian", "", NA_character_, NA, 1, TRUE,
                   RACE_VALUES, list("white"), character(0)))
    expect_error(checkRace(bad), "Invalid race")
  for (bad in list("yes", "Hispanic", "", NA, ETHNICITY_VALUES, list("hispanic")))
    expect_error(checkEthnicity(bad), "Invalid ethnicity")
})

test_that("getDrugPK() refuses an unknown category and passes a known one only to a reader", {
  expect_error(getDrugPK("propofol", 70, 170, 50, "male", race = "Asian"), "Invalid race")
  expect_error(getDrugPK("propofol", 70, 170, 50, "male", ethnicity = "yes"), "Invalid ethnicity")
  base <- getDrugPK("propofol", 70, 170, 50, "male")$PK
  for (x in RACE_VALUES)
    expect_identical(getDrugPK("propofol", 70, 170, 50, "male", race = x)$PK, base, info = x)
  for (x in ETHNICITY_VALUES)
    expect_identical(getDrugPK("propofol", 70, 170, 50, "male", ethnicity = x)$PK, base, info = x)
  ref <- getDrugPK("isavuconazole", 70, 170, 50, "male")$PK$default$cl1
  expect_equal(getDrugPK("isavuconazole", 70, 170, 50, "male", race = "asianOther")$PK$default$cl1,
               ref * 1.51 / 2.36)
  expect_identical(getDrugPK("isavuconazole", 70, 170, 50, "male", race = "black")$PK$default$cl1, ref)
  expect_identical(getDrugPK("isavuconazole", 70, 170, 50, "male", race = "white")$PK$default$cl1, ref)
})

test_that("each field is shown, and its tip names its readers, only while a reader is in the table", {
  # Race has a reader now (isavuconazole, Desai 2016); Hispanic or Latino was
  # built ahead of its first reader (as the Infection field was) and has none
  # yet, so it is never shown.  Its readers are wired in a follow-up.
  expect_identical(patientFieldReaders("race"),
                   c("apixaban", "apixabanVTE", "dabigatran", "edoxaban",
                     "ertugliflozin", "isavuconazole", "istradefylline",
                     "rocuronium", "sugammadex"))
  expect_true("race" %in% RELEVANT_FIELDS)
  expect_true("ethnicity" %in% RELEVANT_FIELDS)
  expect_true(relevantFields(c("propofol", "isavuconazole"))[["race"]])
  expect_true(relevantFields(c("propofol", "rocuronium"))[["race"]])
  expect_true(relevantFields(c("propofol", "sugammadex"))[["race"]])
  expect_true(relevantFields(c("propofol", "edoxaban"))[["race"]])
  expect_true(relevantFields(c("propofol", "apixaban"))[["race"]])
  expect_true(relevantFields(c("propofol", "dabigatran"))[["race"]])
  expect_true(relevantFields(c("propofol", "ertugliflozin"))[["race"]])
  expect_false(relevantFields(c("propofol", "fentanyl"))[["race"]])
  # istradefylline is the first reader of the ethnicity field, and reads race too
  expect_identical(patientFieldReaders("ethnicity"), "istradefylline")
  expect_true(relevantFields(c("propofol", "istradefylline"))[["ethnicity"]])
  expect_true(relevantFields(c("propofol", "istradefylline"))[["race"]])
  expect_false(relevantFields("isavuconazole")[["ethnicity"]])
  expect_match(patientFieldTooltip("race"),
               paste0("Read by apixaban, apixabanVTE, dabigatran, edoxaban, ertugliflozin, ",
                      "isavuconazole, istradefylline, rocuronium and sugammadex; ",
                      "no other drug is affected."),
               fixed = TRUE)
  expect_match(patientFieldTooltip("ethnicity"),
               "Read by istradefylline; no other drug is affected.", fixed = TRUE)
  table <- helpFieldReadersTableMarkdown()
  expect_match(table,
               paste0("| Race | 9 | [apixaban](help:drugs/apixaban), ",
                      "[apixabanVTE](help:drugs/apixabanVTE), [dabigatran](help:drugs/dabigatran), ",
                      "[edoxaban](help:drugs/edoxaban), [ertugliflozin](help:drugs/ertugliflozin), ",
                      "[isavuconazole](help:drugs/isavuconazole), ",
                      "[istradefylline](help:drugs/istradefylline), ",
                      "[rocuronium](help:drugs/rocuronium), [sugammadex](help:drugs/sugammadex) |"),
               fixed = TRUE)
  expect_match(table,
               "| Hispanic or Latino | 1 | [istradefylline](help:drugs/istradefylline) |",
               fixed = TRUE)
})

test_that("the Patient Profile offers every category, not entered selected, in hideable wrappers", {
  skip_if_not_installed("shiny", "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  html <- as.character(htmltools::renderTags(app_ui()(list()))$html)
  expect_match(html, 'id="field_race"', fixed = TRUE)
  expect_match(html, 'id="field_ethnicity"', fixed = TRUE)
  for (v in c(RACE_VALUES, ETHNICITY_VALUES))
    expect_match(html, sprintf('<option value="%s"', v), fixed = TRUE)
  expect_match(html, '<option value="notEntered" selected>', fixed = TRUE)
})

test_that("the server reads only a category the control offers (a link is untrusted)", {
  shiny::testServer(app_server, {
    expect_identical(race(), RACE_DEFAULT)
    expect_identical(ethnicity(), ETHNICITY_DEFAULT)
    session$setInputs(race = "asianJapanese", ethnicity = "hispanic")
    expect_identical(race(), "asianJapanese")
    expect_identical(ethnicity(), "hispanic")
    for (forged in list("Asian", c("white", "black"), list("white"), 3, "")) {
      session$setInputs(race = forged, ethnicity = forged)
      expect_identical(race(), RACE_DEFAULT)
      expect_identical(ethnicity(), ETHNICITY_DEFAULT)
    }
  })
})

test_that("a link carrying the fields opens, whatever it carries", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  ui <- app_ui()
  build <- function(query) {
    ctx <- shiny:::RestoreContext$new(query)
    shiny:::withRestoreContext(ctx, ui(list(QUERY_STRING = query)))
  }
  page <- build("?_inputs_&race=%22asianSouth%22&ethnicity=%22hispanic%22")
  expect_false(inherits(page, "httpResponse"))
  html <- as.character(htmltools::renderTags(page)$html)
  expect_match(html, '<option value="asianSouth" selected>', fixed = TRUE)
  expect_match(html, '<option value="hispanic" selected>', fixed = TRUE)
  bad <- build("?_inputs_&race=%5B1%2C2%5D")
  if (inherits(bad, "httpResponse")) expect_equal(bad$status, 400L)
  expect_false(inherits(build("?_inputs_&race=%22martian%22"), "httpResponse"))
})

test_that("simulateDrugsWithCovariates() and the Simulation API pass race to a reader", {
  dose <- data.frame(Drug = "isavuconazole", Time = c(0, 60), Dose = c(200, 0), Units = "mg/hr")
  at <- function(race) {
    out <- simulateDrugsWithCovariates(dose, data.frame(Time = double(), Event = character()),
                                       70, 170, 50, "male", 24 * 60, FALSE, race = race)
    out$isavuconazole$wide$Plasma[match(24 * 60, out$isavuconazole$wide$Time)]
  }
  expect_gt(at("asianChinese"), at("notEntered"))
  expect_equal(at("white"), at("notEntered"))

  req <- function(...) list(patient = c(list(weight = 70, height = 170, age = 50, sex = "male"),
                                        list(...)),
                            duration = 1440, doses = dose, output = list(times = 1440))
  r <- apiSimulate(req(race = "asianJapanese", ethnicity = "notHispanic"))
  expect_identical(r$patient$race, "asianJapanese")
  expect_identical(r$patient$ethnicity, "notHispanic")
  expect_false(any(grepl("race|ethnicity", r$warnings)))
  plain <- apiSimulate(req())
  expect_identical(plain$patient$race, RACE_DEFAULT)
  expect_identical(plain$patient$ethnicity, ETHNICITY_DEFAULT)
  expect_gt(r$timeseries$Plasma, plain$timeseries$Plasma)
  for (field in c("race", "ethnicity")) {
    err <- tryCatch(apiSimulate(do.call(req, stats::setNames(list("martian"), field))),
                    stanpumpr_api_error = function(e) e)
    expect_s3_class(err, "stanpumpr_api_error")
    expect_match(conditionMessage(err), sprintf("patient.%s must be one of", field))
  }
})

test_that("a teaching scenario carries them, checks them and sets them on load", {
  s <- helpScenario("x-y", "T", HELP_SCENARIO_GROUPS[1], "S",
                    doses = helpDoses(c("propofol", 0, 100, "mg")))
  expect_identical(s$patient$race, RACE_DEFAULT)
  expect_identical(s$patient$ethnicity, ETHNICITY_DEFAULT)
  expect_length(helpScenarioCheck(s), 0)
  s$patient$race <- "Asian"
  s$patient$ethnicity <- "yes"
  problems <- helpScenarioCheck(s)
  expect_true(any(grepl("invalid race", problems)))
  expect_true(any(grepl("invalid ethnicity", problems)))

  session <- shiny::MockShinySession$new()
  session$messages <- list()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) {
    session$messages[[inputId]] <- message
    invisible()
  }
  lockBinding("sendInputMessage", session)
  scenario <- helpScenarioById("pregabalin-linear-absorption")
  scenario$patient$race <- RACE_BLACK
  applyHelpScenario(session, scenario, shiny::reactiveVal(doseTableInit),
                    shiny::reactiveVal(eventTableInit))
  expect_identical(session$messages$race$value, RACE_BLACK)
  # a scenario that names none sends the default, so the last patient's
  # race does not carry over
  expect_identical(session$messages$ethnicity$value, ETHNICITY_DEFAULT)
  expect_false(grepl(">Race<", helpScenarioPageHTML("pregabalin-linear-absorption"), fixed = TRUE))
})

test_that("the workbook records both, not entered by default", {
  values <- list(race = "asianSouth", ethnicity = NULL)
  expect_identical(raceLabel(choiceOf(values$race, RACE_VALUES, RACE_DEFAULT)), "Asian: South Asian")
  expect_identical(ethnicityLabel(choiceOf(values$ethnicity, ETHNICITY_VALUES, ETHNICITY_DEFAULT)),
                   "Not entered")
})
