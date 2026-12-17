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
  # A named value is stripped, so the models' identical() comparisons still fire
  # (Devin, PR #1059)
  expect_identical(checkRace(c(x = "black")), "black")
  expect_identical(checkEthnicity(c(y = "hispanic")), "hispanic")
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

test_that("the 2026-11-29 batch applies each source factor and leaves Not entered unchanged", {
  pk <- function(drug, ...) getDrugPK(drug, 70, 170, 50, "male", ...)$PK$default
  # Not entered draws the pre-field reference for every batch drug
  for (drug in c("emicizumab", "olanzapine", "safinamide", "liraglutideOvergaard",
                 "semaglutide", "semaglutideOral", "opicapone", "macitentan", "ceftazidime",
                 "cenobamate")) {
    base <- pk(drug)
    expect_identical(pk(drug, race = "white"), base, info = drug)        # White is the reference
  }

  # emicizumab: Black lowers V1 by 21.5%
  expect_equal(pk("emicizumab", race = "black")$v1, pk("emicizumab")$v1 * (1 - 0.215))
  expect_identical(pk("emicizumab", race = "asianChinese")$v1, pk("emicizumab")$v1)

  # olanzapine: Black raises CL by 10%
  expect_equal(pk("olanzapine", race = "black")$cl1, pk("olanzapine")$cl1 * 1.10)

  # safinamide: Asian is the reference (frel 1); White divides by 1.04, others by 1.16
  cA <- pk("safinamide", race = "asianSouth"); cW <- pk("safinamide", race = "white")
  cO <- pk("safinamide", race = "other")
  expect_equal(cW$cl1, cA$cl1 / 1.04); expect_equal(cO$cl1, cA$cl1 / 1.16)
  expect_identical(pk("safinamide")$cl1, cW$cl1)        # Not entered is White

  # liraglutideOvergaard: race and ethnicity are independent exp() terms on CL
  lRef <- pk("liraglutideOvergaard")$cl1
  expect_equal(pk("liraglutideOvergaard", race = "black")$cl1, lRef * exp(-0.09))
  expect_equal(pk("liraglutideOvergaard", race = "other")$cl1, lRef * exp(-0.08))
  expect_equal(pk("liraglutideOvergaard", ethnicity = "hispanic")$cl1, lRef * exp(0.08))
  expect_equal(pk("liraglutideOvergaard", race = "black", ethnicity = "hispanic")$cl1,
               lRef * exp(-0.09) * exp(0.08))
  expect_identical(pk("liraglutideOvergaard", race = "asianChinese")$cl1, lRef)   # Asian null

  # semaglutideOral: Asian F x 1.10 (apparent, so lifts the curve, not cl1)
  expect_equal(pk("semaglutideOral", race = "asianJapanese")$bioavailability_PO,
               pk("semaglutideOral")$bioavailability_PO * 1.10)

  # opicapone: Asian lowers CL by 30.7% and V by 38.9%
  oRef <- pk("opicapone")
  expect_equal(pk("opicapone", race = "asianOther")$cl1, oRef$cl1 * (1 - 0.307))
  expect_equal(pk("opicapone", race = "asianOther")$v1, oRef$v1 * (1 - 0.389))

  # macitentan: Asian lowers its own V1 by 21.9%
  expect_equal(pk("macitentan", race = "asianSouth")$v1, pk("macitentan")$v1 * (1 - 0.219))

  # aprocitentan: Asian lowers CL2 by 15.8% and V2 by 16.3%
  aRef <- pk("aprocitentan")
  expect_equal(pk("aprocitentan", race = "asianChinese")$cl1, aRef$cl1 * (1 - 0.158))
  expect_equal(pk("aprocitentan", race = "asianChinese")$v1, aRef$v1 * (1 - 0.163))

  # cenobamate: African American (Black) on CL/F and V1/F; Hispanic on V1/F; independent
  cnRef <- pk("cenobamate")
  expect_equal(pk("cenobamate", race = "black")$cl1, cnRef$cl1 * (1 - 0.147))
  expect_equal(pk("cenobamate", race = "black")$v1,  cnRef$v1  * (1 - 0.0935))
  expect_equal(pk("cenobamate", ethnicity = "hispanic")$v1, cnRef$v1 * (1 - 0.133))
  expect_equal(pk("cenobamate", ethnicity = "hispanic")$cl1, cnRef$cl1)   # Hispanic is on V1/F, not CL/F
  expect_equal(pk("cenobamate", race = "black", ethnicity = "hispanic")$v1,
               cnRef$v1 * (1 - 0.0935) * (1 - 0.133))
  expect_identical(pk("cenobamate", race = "asianChinese")$cl1, cnRef$cl1)   # non-Black: reference
  expect_identical(pk("cenobamate", race = "white")$v1, cnRef$v1)

  # The plotted aprocitentan is formed in macitentan's engine, so race must reach
  # the metabolite block (macitentan passes it to aprocitentan()): dropping it
  # from the parent's call would leave the direct aprocitentan test green but the
  # drawn curve wrong (Devin, PR #1059).
  mMet <- function(...) getDrugPK("macitentan", 70, 170, 50, "male", ...)$michaelisMenten$metabolite
  expect_equal(mMet(race = "asianChinese")$cl, mMet()$cl * (1 - 0.158))
  expect_equal(mMet(race = "asianChinese")$v1, mMet()$v1 * (1 - 0.163))
  expect_identical(mMet(race = "white")$cl, mMet()$cl)

  # ceftazidime: Vc for any Asian, CL by Asian subgroup (Japanese the reference)
  cRef <- pk("ceftazidime")
  expect_equal(pk("ceftazidime", race = "asianJapanese")$cl1, cRef$cl1)              # Japanese: CL ref
  expect_equal(pk("ceftazidime", race = "asianJapanese")$v1, cRef$v1 * (1 - 0.135))  # but Vc lowered
  expect_equal(pk("ceftazidime", race = "asianChinese")$cl1, cRef$cl1 * (1 - 0.0844))
  expect_equal(pk("ceftazidime", race = "asianSouth")$cl1, cRef$cl1 * (1 - 0.136))
  expect_identical(pk("ceftazidime", race = "white")$cl1, cRef$cl1)                  # non-Asian: ref

  # semaglutide (weekly): race and ethnicity are independent factors on CL/F
  sRef <- pk("semaglutide")$cl1
  expect_equal(pk("semaglutide", race = "black")$cl1, sRef * 0.974)
  expect_equal(pk("semaglutide", race = "asianJapanese")$cl1, sRef * 0.989)
  expect_equal(pk("semaglutide", ethnicity = "hispanic")$cl1, sRef * 1.06)
  expect_equal(pk("semaglutide", race = "black", ethnicity = "hispanic")$cl1, sRef * 0.974 * 1.06)
  expect_identical(pk("semaglutide", race = "other")$cl1, sRef)   # source has no Other level
  expect_identical(pk("semaglutide", race = "white")$cl1, sRef)

  # empagliflozin: Asian factors on CL/F, central and peripheral volume, and ka
  eRef <- pk("empagliflozin")
  eA   <- pk("empagliflozin", race = "asianChinese")
  expect_equal(eA$cl1, eRef$cl1 * 0.880)
  expect_equal(eA$v1,  eRef$v1  * 1.27)
  expect_equal(eA$v2,  eRef$v2  * 0.959)
  expect_equal(eA$ka_PO, eRef$ka_PO * 1.23)
  expect_identical(pk("empagliflozin", race = "black")$cl1, eRef$cl1)   # non-Asian: reference
  expect_identical(pk("empagliflozin", race = "white")$cl1, eRef$cl1)
})

test_that("each field is shown, and its tip names its readers, only while a reader is in the table", {
  # The race readers after the 2026-11-29 wiring batch: the infrastructure
  # readers (isavuconazole, rocuronium, sugammadex, the anticoagulants,
  # ertugliflozin) plus the batch (emicizumab, olanzapine, safinamide,
  # liraglutideOvergaard, semaglutideOral, opicapone, macitentan, aprocitentan,
  # ceftazidime), and esketamine with noresketamine (Perez-Ruixo 2021,
  # 2026-11-30).  aprocitentan (macitentan's metabolite), noresketamine
  # (esketamine's) and ceftazidime (a component of Avycaz) have a drugDefaults
  # row and so appear, as ceftazidime already does for the Infection field.
  # baloxavir (Koshimichi 2020 and Retout 2026, 2026-12-01) is a model group,
  # listed under its own name; its candidates are not offered.
  expect_identical(patientFieldReaders("race"),
                   c("apixaban", "apixabanVTE", "aprocitentan", "baloxavir", "ceftazidime",
                     "cenobamate", "dabigatran", "edoxaban", "emicizumab",
                     "empagliflozin", "ertugliflozin", "esketamine", "isavuconazole",
                     "istradefylline", "letermovir", "liraglutideOvergaard", "macitentan",
                     "noresketamine", "olanzapine", "opicapone", "pantoprazole",
                     "rocuronium", "safinamide", "semaglutide", "semaglutideOral",
                     "sugammadex", "tenofovir", "tenofovirAlafenamide"))
  expect_true("race" %in% RELEVANT_FIELDS)
  expect_true("ethnicity" %in% RELEVANT_FIELDS)
  expect_true(relevantFields(c("propofol", "isavuconazole"))[["race"]])
  expect_true(relevantFields(c("propofol", "rocuronium"))[["race"]])
  expect_true(relevantFields(c("propofol", "sugammadex"))[["race"]])
  expect_true(relevantFields(c("propofol", "edoxaban"))[["race"]])
  expect_true(relevantFields(c("propofol", "apixaban"))[["race"]])
  expect_true(relevantFields(c("propofol", "dabigatran"))[["race"]])
  expect_true(relevantFields(c("propofol", "ertugliflozin"))[["race"]])
  expect_true(relevantFields(c("propofol", "empagliflozin"))[["race"]])
  expect_true(relevantFields(c("propofol", "safinamide"))[["race"]])
  expect_true(relevantFields(c("propofol", "macitentan"))[["race"]])
  expect_true(relevantFields(c("propofol", "semaglutideOral"))[["race"]])
  expect_true(relevantFields(c("propofol", "cenobamate"))[["race"]])
  expect_false(relevantFields(c("propofol", "fentanyl"))[["race"]])
  # cenobamate, istradefylline, liraglutideOvergaard and semaglutide read the
  # ethnicity field, and race too; tenofovir alafenamide names both so that the
  # fields show for the tenofovir it forms, which reads them (Thoueille 2023)
  expect_identical(patientFieldReaders("ethnicity"),
                   c("cenobamate", "istradefylline", "liraglutideOvergaard", "semaglutide",
                     "tenofovir", "tenofovirAlafenamide"))
  expect_true(relevantFields(c("propofol", "istradefylline"))[["ethnicity"]])
  expect_true(relevantFields(c("propofol", "istradefylline"))[["race"]])
  expect_true(relevantFields(c("propofol", "liraglutideOvergaard"))[["ethnicity"]])
  expect_true(relevantFields(c("propofol", "semaglutide"))[["ethnicity"]])
  expect_true(relevantFields(c("propofol", "cenobamate"))[["ethnicity"]])
  expect_false(relevantFields("isavuconazole")[["ethnicity"]])
  expect_match(patientFieldTooltip("race"),
               paste0("Read by apixaban, apixabanVTE, aprocitentan, baloxavir, ",
                      "ceftazidime (given as Avycaz), cenobamate, dabigatran, edoxaban, emicizumab, ",
                      "empagliflozin, ertugliflozin, esketamine, isavuconazole, istradefylline, ",
                      "letermovir, liraglutideOvergaard, macitentan, noresketamine, olanzapine, opicapone, ",
                      "pantoprazole, rocuronium, ",
                      "safinamide, semaglutide, semaglutideOral, sugammadex, tenofovir and ",
                      "tenofovirAlafenamide (also given as Biktarvy); ",
                      "no other drug is affected."),
               fixed = TRUE)
  expect_match(patientFieldTooltip("ethnicity"),
               paste0("Read by cenobamate, istradefylline, liraglutideOvergaard, semaglutide, ",
                      "tenofovir and tenofovirAlafenamide (also given as Biktarvy); ",
                      "no other drug is affected."),
               fixed = TRUE)
  table <- helpFieldReadersTableMarkdown()
  expect_match(table,
               paste0("| Race | 28 | [apixaban](help:drugs/apixaban), ",
                      "[apixabanVTE](help:drugs/apixabanVTE), ",
                      "[aprocitentan](help:drugs/aprocitentan), ",
                      "[baloxavir](help:drugs/baloxavir), ",
                      "[ceftazidime](help:drugs/ceftazidime), [cenobamate](help:drugs/cenobamate), ",
                      "[dabigatran](help:drugs/dabigatran), ",
                      "[edoxaban](help:drugs/edoxaban), [emicizumab](help:drugs/emicizumab), ",
                      "[empagliflozin](help:drugs/empagliflozin), ",
                      "[ertugliflozin](help:drugs/ertugliflozin), ",
                      "[esketamine](help:drugs/esketamine), ",
                      "[isavuconazole](help:drugs/isavuconazole), ",
                      "[istradefylline](help:drugs/istradefylline), ",
                      "[letermovir](help:drugs/letermovir), ",
                      "[liraglutideOvergaard](help:drugs/liraglutideOvergaard), ",
                      "[macitentan](help:drugs/macitentan), ",
                      "[noresketamine](help:drugs/noresketamine), [olanzapine](help:drugs/olanzapine), ",
                      "[opicapone](help:drugs/opicapone), [pantoprazole](help:drugs/pantoprazole), ",
                      "[rocuronium](help:drugs/rocuronium), ",
                      "[safinamide](help:drugs/safinamide), ",
                      "[semaglutide](help:drugs/semaglutide), ",
                      "[semaglutideOral](help:drugs/semaglutideOral), ",
                      "[sugammadex](help:drugs/sugammadex), ",
                      "[tenofovir](help:drugs/tenofovir), ",
                      "[tenofovirAlafenamide](help:drugs/tenofovirAlafenamide) |"),
               fixed = TRUE)
  expect_match(table,
               paste0("| Hispanic or Latino | 6 | ",
                      "[cenobamate](help:drugs/cenobamate), ",
                      "[istradefylline](help:drugs/istradefylline), ",
                      "[liraglutideOvergaard](help:drugs/liraglutideOvergaard), ",
                      "[semaglutide](help:drugs/semaglutide), ",
                      "[tenofovir](help:drugs/tenofovir), ",
                      "[tenofovirAlafenamide](help:drugs/tenofovirAlafenamide) |"),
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
