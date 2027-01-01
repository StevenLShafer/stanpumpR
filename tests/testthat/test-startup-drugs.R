# The startup drug menu (startup-drugs.R).  Drafted by Claude Code,
# 2026-10-07, at the request of Steven L. Shafer.

local_mocked_bindings(outputComments = function(...) {})

dd <- getDrugDefaultsGlobal()

test_that("every drug that can be dosed has a category the menu knows", {
  # Not offered: the metabolites with no units of their own, and the carrier gases
  # and ventilation, which the gas rules add themselves
  notOffered <- c("desmetramadol", "desethylamiodarone", "hydroxybupropion", "norfluoxetine",
                  "desvenlafaxine", "salicylate", "hydroxyrisperidone", "dehydroaripiprazole",
                  "enalaprilat", "doxorubicinol", "doxorubicinolPediatric", "doxorubicinolPerezBlanco",
                  "irinotecanSN38", "cisplatinBound", "gemcitabineDFDU", "capecitabine5FU",
                  "norclozapine", "doxorubicinLiposomalFree", "ACT333679", "M6SUZ",
                  "aprocitentan", "colistin", "MEGX", "norpethidine", "PPX", "OR1896", "tenofovir", "canrenone",
                  # oseltamivir's active metabolite (R/drugs_oseltamivir.R)
                  "oseltamivirCarboxylate",
                  # remdesivir's nucleoside metabolite (R/drugs_remdesivir.R)
                  "remdesivirGS441524",
                  # clopidogrel's active thiol metabolite (R/drugs_clopidogrel.R)
                  "clopidogrelH4",
                  # losartan's active metabolite (R/drugs_losartan.R)
                  "EXP3174",
                  # esketamine's metabolite, formed in its hepatic compartment
                  # (R/drugs_noresketamine.R)
                  "noresketamine",
                  # the factor VIII a VWF concentrate protects (R/vwfFactorVIII.R)
                  "factorVIIIvwf",
                  # the components of a combination product, given only in it
                  # (R/combination-products.R)
                  "artemether", "dihydroartemisinin", "lumefantrine", "ceftolozane", "ceftazidime", "piperacillin",
                  "ampicillin",
                  "nirmatrelvir", "lopinavir",
                  "bictegravir", "trimethoprim", "sulfamethoxazole",
                  "ethinylEstradiol", "drospirenone",
                  "factorII", "factorVII", "factorIX", "factorX",
                  "air", "oxygen", "ventilation",
                  # retired on 2026-12-27, caffeine having gained a clearance
                  # maturation that covers preterm neonates: its row keeps its
                  # colour and concentration units with no Category or Units,
                  # as piperacillin's does (R/drugs_caffeine.R)
                  "caffeineNeonatal")
  # and the candidate models of a drug whose model the program chooses
  # (R/modelSelection.R), offered only through their drug's name
  notOffered <- c(notOffered, modelCandidates())
  dosed <- setdiff(dd$Drug, notOffered)
  expect_true(all(lengths(dd$Units[match(dosed, dd$Drug)]) > 0))
  expect_true(all(dd$Category[match(dosed, dd$Drug)] %in% DRUG_CATEGORIES))
  expect_true(all(is.na(dd$Category[match(notOffered, dd$Drug)])))
  # and every category has a drug in it
  expect_setequal(stats::na.omit(dd$Category), DRUG_CATEGORIES)
})

test_that("the menu lists the categories in order, each sorted by name", {
  choices <- startupDrugChoices(dd)
  # The illicit-drug category is opt-in and never offered in the startup menu
  expect_identical(names(choices), setdiff(DRUG_CATEGORIES, ILLICIT_DRUG_CATEGORY))
  expect_false(ILLICIT_DRUG_CATEGORY %in% names(choices))
  expect_false("diamorphine" %in% unlist(choices))
  for (drugs in choices) {
    titles <- tolower(helpDrugTitle(drugs))
    expect_identical(titles, sort(titles))
  }
  # The non-opioid analgesics given by mouth (acetaminophen, ibuprofen,
  # diclofenac and ketorolac IV too); the oral opioids stay under Opioids
  expect_identical(choices[["Oral analgesics"]],
                   c("acetaminophen", "celecoxib", "diclofenac", "diclofenacEC",
                     "gabapentin", "ibuprofen", "ketorolac", "meloxicam", "naproxen",
                     "pregabalin", "suzetrigine"))
  expect_identical(choices[["Hypnotics and sedatives"]],
                   c("alprazolam", "ciprofol", "clonazepam", "dexmedetomidine", "diazepam", "diphenhydramine",
                     "esketamine", "etomidate",
                     "ketamine", "lorazepam", "midazolam", "propofol",
                     "remimazolam", "temazepam", "zolpidem"))
  expect_identical(choices[["Antidepressants"]],
                   c("amitriptyline", "bupropion", "citalopram", "desvenlafaxineER", "duloxetine", "escitalopram",
                     "fluoxetine", "mirtazapine", "nortriptyline", "paroxetine",
                     "sertraline", "trazodone", "venlafaxine"))
  expect_true(all(STARTUP_DRUGS_DEFAULT %in% unlist(choices)))
  expect_false(any(c("desmetramadol", "desethylamiodarone", "hydroxybupropion", "norfluoxetine", "desvenlafaxine")
                   %in% unlist(choices)))
  # The carrier gases and the ventilator are offered with the inhaled agents,
  # though they have no category in the library (Shafer, 2026-12-04)
  expect_true(all(c("air", "oxygen", "ventilation", "nitrousOxide", "sevoflurane") %in%
                    choices[["Inhaled anesthetics"]]))
  expect_identical(sum(unlist(choices) == "ventilation"), 1L)
  # A library without the column (an old edited copy) offers nothing, quietly
  expect_identical(startupDrugChoices(dd[, names(dd) != "Category"]), list())
})

test_that("ticking the four old defaults gives the dose table the app used to open with", {
  expect_identical(startupDoseTable(STARTUP_DRUGS_DEFAULT, dd), doseTableInit)
  # in whatever order the boxes were ticked
  expect_identical(startupDoseTable(rev(STARTUP_DRUGS_DEFAULT), dd), doseTableInit)
})

test_that("nothing ticked gives the empty table the session starts with", {
  expect_identical(startupDoseTable(character(0), dd), doseTableBlank)
  expect_identical(startupDoseTable(NULL, dd), doseTableBlank)
  expect_identical(nrow(doseTableBlank), STARTUP_BLANK_ROWS)
  expect_true(all(unlist(doseTableBlank) == ""))
})

test_that("names the menu does not offer are dropped, and duplicates collapse", {
  dt <- startupDoseTable(c("cefazolin", "notADrug", "desmetramadol", "cefazolin",
                           "enalaprilat", "<script>"), dd)
  expect_identical(dt$Drug[dt$Drug != ""], "cefazolin")
})

test_that("each drug starts with one zero-dose row in its default units", {
  dt <- startupDoseTable(c("vancomycin", "oxycodone", "dexmedetomidine"), dd)
  dt <- dt[dt$Drug != "", ]
  expect_identical(dt$Drug, c("dexmedetomidine", "oxycodone", "vancomycin"))
  expect_identical(dt$Units, c("mcg/kg/hr", "mg PO", "mg"))
  expect_true(all(dt$Time == "0" & dt$Dose == "0"))
})

test_that("every drug on the menu, all ticked at once, is a valid dose table", {
  everything <- unlist(startupDrugChoices(dd), use.names = FALSE)
  dt <- startupDoseTable(everything, dd)
  expect_true(validateDoseTableInput(dt, dd))
  for (drug in everything) {
    offered <- unlist(dd$Units[dd$Drug == drug])
    expect_true(all(dt$Units[dt$Drug == drug] %in% offered), info = drug)
  }
  for (drug in names(STARTUP_UNITS)) {
    expect_true(all(STARTUP_UNITS[[drug]] %in% unlist(dd$Units[dd$Drug == drug])), info = drug)
  }
})

# Steven L. Shafer, 2026-11-29: "When any gas is started, air is selected
# automatically ... Start Air at the same rate as the ventilator. Set the gas
# to 0 ... That will open the plot with a patient who is ventilated and at
# least on room air."
test_that("an inhaled agent starts at 0, and the gas rules add air at the ventilator's rate", {
  dt <- startupDoseTable(c("sevoflurane", "rocuronium"), dd)
  filled <- dt[dt$Drug != "", ]
  expect_identical(filled$Drug, c("rocuronium", "sevoflurane"))
  expect_identical(filled$Dose[filled$Drug == "sevoflurane"], "0")
  ruled <- applyGasTableRules(dt, 70)
  expect_identical(ruled$Drug[ruled$Drug != ""], c("rocuronium", "sevoflurane", "air", "ventilation"))
  expect_identical(ruled$Dose[ruled$Drug == "air"], ruled$Dose[ruled$Drug == "ventilation"])
  expect_identical(ruled$Units[ruled$Drug == "air"], "L/min")
  # the ventilation in its default unit, fresh gas compensation, at 6.2 L/min
  # for 70 kg (Shafer, 2026-12-02; the default since 2026-12-03)
  expect_identical(ruled$Dose[ruled$Drug == "ventilation"], "6.2")
  expect_identical(ruled$Units[ruled$Drug == "ventilation"], GAS_VENTILATION_FGC_UNITS)
  expect_identical(dd$Default.Units[dd$Drug == "ventilation"], GAS_VENTILATION_FGC_UNITS)
  expect_true(validateDoseTableInput(ruled, dd))
  # air named by hand, its flow not yet typed, is given the ventilator's rate
  typed <- data.frame(Drug = c("air", ""), Time = "", Dose = "", Units = "")
  air <- applyGasTableRules(typed, 70)
  expect_identical(air$Drug, c("air", "ventilation", ""))
  expect_identical(air$Dose[1], air$Dose[2])
  expect_identical(air[1, c("Time", "Units")], data.frame(Time = "0", Units = "L/min"), ignore_attr = TRUE)
})

test_that("with nitrous oxide the blank oxygen flow fills in at 21%, counting the air", {
  dt <- applyGasTableRules(startupDoseTable("nitrousOxide", dd), 70)
  expect_identical(sum(dt$Drug == "oxygen"), 1L)
  expect_identical(dt$Dose[dt$Drug == "oxygen"], "")
  expect_identical(dt$Dose[dt$Drug == "air"], dt$Dose[dt$Drug == "ventilation"])
  dt$Dose[dt$Drug == "nitrousOxide"] <- "4"
  dt <- applyGasTableRules(dt, 70)
  # the oxygen that takes the fresh gas to 21%, the air's own counted
  air <- as.numeric(dt$Dose[dt$Drug == "air"])
  expected <- round((0.21 * (4 + air) - AIR_FRACTION_O2 * air) / 0.79, 1)
  expect_identical(dt$Dose[dt$Drug == "oxygen"], as.character(expected))
})

test_that("only a URL holding a dose table counts as a bookmark", {
  expect_false(isBookmarkRestore(NULL))
  # Shiny restores from any query string; ?debug=1 alone carries nothing
  debugOnly <- shiny:::RestoreContext$new("?debug=1")
  expect_true(debugOnly$active)
  expect_false(isBookmarkRestore(debugOnly$values))
  expect_true(opensOnStartupMenu(debugOnly$values))
  expect_true(opensOnStartupMenu(NULL))

  bookmark <- list(DT = as.list(doseTableInit))
  expect_true(isBookmarkRestore(bookmark))
  expect_false(opensOnStartupMenu(bookmark))

  # The URL is rewritten while the menu is open, with the empty table in it:
  # reloading then must still open on the menu
  empty <- list(DT = as.list(doseTableBlank))
  expect_true(isBookmarkRestore(empty))
  expect_true(opensOnStartupMenu(empty))
})

test_that("a real bookmark URL is recognised, through Shiny's own decoding", {
  qs <- paste0(
    "?_inputs_&age=50&_values_&DT=",
    utils::URLencode(as.character(jsonlite::toJSON(doseTableInit, dataframe = "columns")),
                     reserved = TRUE)
  )
  rc <- shiny:::RestoreContext$new(qs)
  expect_true(isBookmarkRestore(rc$values))
  expect_false(opensOnStartupMenu(rc$values))
})

test_that("the menu's inputs are kept out of the bookmark URL", {
  expect_true(all(startupDrugInputId(DRUG_CATEGORIES) %in% bookmarksToExclude))
  expect_true(STARTUP_ALL_DRUGS_INPUT %in% bookmarksToExclude)
  expect_true(all(c("startup_ok", "startup_tour", "show_intro_modal") %in% bookmarksToExclude))
})

test_that("the menu opens collapsed, with nothing ticked, and has no way out but Start", {
  choices <- startupDrugChoices(dd)
  html <- as.character(startupDrugModal(choices))
  # Every offered category is in the menu; the opt-in illicit category is not
  for (category in names(choices)) {
    expect_match(html, sprintf('id="%s"', startupDrugInputId(category)), fixed = TRUE)
  }
  expect_false(grepl(sprintf('id="%s"', startupDrugInputId(ILLICIT_DRUG_CATEGORY)),
                     html, fixed = TRUE))
  # One collapsed section per category, its summary naming it and its drug count
  expect_identical(lengths(regmatches(html, gregexpr("<details", html, fixed = TRUE))),
                   length(choices))
  expect_false(grepl("<details[^>]* open", html))
  expect_match(html, sprintf('class="startup-drug-count">%d<', length(choices[["Opioids"]])),
               fixed = TRUE)
  expect_false(grepl("checked", html, fixed = TRUE))
  expect_match(html, 'id="startup_ok"', fixed = TRUE)
  expect_match(html, 'data-bs-backdrop="static"', fixed = TRUE)
  expect_false(grepl("data-bs-dismiss", html, fixed = TRUE))
})

test_that("a category with a drug ticked opens and says so", {
  html <- as.character(startupDrugModal(startupDrugChoices(dd), selected = STARTUP_DRUGS_DEFAULT))
  ticked <- regmatches(html, gregexpr('value="[^"]+" checked', html))[[1]]
  expect_setequal(sub('value="([^"]+)" checked', "\\1", ticked), STARTUP_DRUGS_DEFAULT)
  # propofol; fentanyl and remifentanil; rocuronium
  expect_identical(lengths(regmatches(html, gregexpr("<details[^>]* open", html))), 3L)
  expect_match(html, 'class="startup-drug-ticked">2 ticked<', fixed = TRUE)
})

# Steven L. Shafer, 2026-12-04: three buttons at the top, Drugs by Category
# (the default), All Drugs (every drug in alphabetical order, because some are
# hidden in "Other") and Start.
test_that("the menu has Drugs by Category, All Drugs and Start at the top", {
  choices <- startupDrugChoices(dd)
  html <- as.character(startupDrugModal(choices))
  buttons <- regexpr('class="startup-drug-buttons"', html, fixed = TRUE)
  lead <- regexpr('class="startup-drug-lead"', html, fixed = TRUE)
  expect_true(buttons > 0 && buttons < lead)
  top <- substr(html, buttons, lead)
  expect_match(top, ">Drugs by Category<", fixed = TRUE)
  expect_match(top, ">All Drugs<", fixed = TRUE)
  expect_match(top, 'id="startup_ok"', fixed = TRUE)
  # the category view is shown first, the list hidden
  expect_match(html, 'class="btn btn-outline-primary startup-view-button active" data-startup-view="category"',
               fixed = TRUE)
  expect_match(html, 'data-startup-view="all" style="display: none;"', fixed = TRUE)
  # no footer: Start is at the top
  expect_false(grepl("modal-footer", html, fixed = TRUE))
})

test_that("All Drugs lists every drug the categories offer, once, alphabetically", {
  choices <- startupDrugChoices(dd)
  all <- startupAllDrugs(choices)
  expect_setequal(all, unlist(choices, use.names = FALSE))
  expect_false(anyDuplicated(all) > 0)
  titles <- tolower(helpDrugTitle(all))
  expect_identical(titles, sort(titles))
  expect_true(all(c("air", "oxygen", "ventilation", "nitrousOxide") %in% all))
  expect_true(all(choices[["Other"]] %in% all))
  expect_false("diamorphine" %in% all)
  html <- as.character(startupDrugModal(choices))
  expect_match(html, sprintf('id="%s"', STARTUP_ALL_DRUGS_INPUT), fixed = TRUE)
  allHtml <- sub('.*class="startup-drug-all', "", html)
  expect_identical(lengths(regmatches(allHtml, gregexpr('type="checkbox"', allHtml, fixed = TRUE))),
                   length(all))
})

test_that("a drug ticked in either view is started, once", {
  input <- list(startupDrugs_all = c("ventilation", "propofol"))
  input[[startupDrugInputId("Hypnotics and sedatives")]] <- "propofol"
  expect_setequal(startupChosenDrugs(input), c("ventilation", "propofol"))
  dt <- startupDoseTable(startupChosenDrugs(input), dd)
  expect_identical(sum(dt$Drug == "propofol"), 2L)  # its bolus and infusion rows
  expect_identical(sum(dt$Drug == "ventilation"), 1L)
  # the ventilator chosen at the menu starts at its default rate, with air
  ruled <- applyGasTableRules(startupDoseTable(c("ventilation", "oxygen", "air"), dd), 70)
  expect_identical(ruled$Dose[ruled$Drug == "ventilation"], "6.2")
  expect_true(validateDoseTableInput(ruled, dd))
})
